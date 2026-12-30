-- | Validation and Ascend C code generation for logical kernels.
module Futhark.CodeGen.Backends.Ascend.Kernel
  ( KernelPlan (..),
    compileKernel,
    wrapperName,
    wrapperParamType,
    wrapperParamName,
  )
where

import Control.Exception (SomeException, evaluate, fromException, throwIO, try)
import Control.Monad
import Control.Monad.State.Strict
import Data.List (intercalate)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Futhark.Analysis.PrimExp (PrimExp (..), primExpType)
import Futhark.CodeGen.ImpCode
  ( ArrayContents (..),
    Code (..),
    Count (..),
    Elements,
    ErrorMsg (..),
    ErrorMsgPart (..),
    Exp,
    Space (..),
    TExp,
    TPrimExp (..),
    VName,
    baseTag,
    untyped,
  )
import Futhark.CodeGen.ImpCode.Ascend qualified as Ascend
import Futhark.Error (ErrorClass (..), InternalError (..), compilerBugS, compilerLimitationS)
import Futhark.IR.GPU.Sizes
import Data.Loc (Loc)
import Futhark.Util (zEncodeText)
import Futhark.Util.Pretty (prettyString, prettyText)
import System.IO.Unsafe (unsafePerformIO)
import Language.Futhark.Core (Name)
import Language.Futhark.Primitive

-- | A validated, tiled kernel description.
data KernelPlan = KernelPlan
  { planKernelName :: Name,
    -- | Total bytes of UB needed per logical element, summed over all
    -- simultaneously live buffers.
    planUBBytesPerElem :: Int,
    -- | The tile length is always a multiple of this many elements,
    -- so every UB allocation is 32-byte aligned.
    planTileAlign :: Int,
    planNumInputQueues :: Int,
    planNumOutputQueues :: Int,
    planNumTempSlots :: Int,
    planUsesUB :: Bool,
    planSingleBlock :: Bool,
    planFailures :: [Ascend.KernelFailure],
    planSource :: T.Text
  }

compileKernel :: Ascend.Kernel -> KernelPlan
compileKernel kernel =
  case tryVectorized kernel of
    Just plan -> plan
    Nothing -> compileScalarKernel kernel

tryVectorized :: Ascend.Kernel -> Maybe KernelPlan
tryVectorized kernel = unsafePerformIO $ do
  r <-
    try (evaluate (forcePlan (compileVectorizedKernel kernel)))
      :: IO (Either SomeException KernelPlan)
  case r of
    Right plan -> pure $ Just plan
    Left e
      | Just (Error CompilerLimitation _) <- fromException e ->
          pure Nothing
      | otherwise -> throwIO e
  where
    forcePlan p = T.length (planSource p) `seq` p

compileVectorizedKernel :: Ascend.Kernel -> KernelPlan
compileVectorizedKernel kernel =
  let st = execState (planKernel kernel) (initialPlanState kernel)
      rplans = reverse $ psReads st
      wplans = reverse $ psWrites st
      vops = reverse $ psVecOps st
      source = renderKernel kernel st rplans wplans vops
      num_bufs =
        psNumInputQueues st
          + psNumOutputQueues st
          + psNumTemps st
   in checkNoAliasing rplans wplans
        `seq` KernelPlan
          { planKernelName = Ascend.kernelName kernel,
            planUBBytesPerElem = num_bufs * 4,
            planTileAlign = 32,
            planNumInputQueues = psNumInputQueues st,
            planNumOutputQueues = psNumOutputQueues st,
            planNumTempSlots = psNumTemps st,
            planUsesUB = True,
            planSingleBlock = False,
            planFailures = [],
            planSource = source
          }

data Affine = Affine
  { affCoeff :: Integer,
    affBase :: Exp
  }
  deriving (Eq, Show)

data TensorRef
  = InQueue Int
  | TempSlot Int
  deriving (Eq, Ord, Show)

data Sym
  = SymUniform PrimType
  | SymAffine PrimType Affine
  | SymTensor TensorRef
  deriving (Eq, Show)

data Operand
  = TensorOperand TensorRef
  | ScalarOperand String
  deriving (Eq, Show)

data VecOpKind = VAdd | VSub | VMul
  deriving (Eq, Show)

data VecOp = VecOp
  { voDst :: Int,
    voKind :: VecOpKind,
    voX :: Operand,
    voY :: Operand
  }
  deriving (Show)

data ReadPlan = ReadPlan
  { rpQueue :: Int,
    rpMem :: VName,
    rpMemIndex :: Int,
    rpBase :: Exp
  }
  deriving (Show)

data WritePlan = WritePlan
  { wpQueue :: Int,
    wpMem :: VName,
    wpMemIndex :: Int,
    wpBase :: Exp,
    wpValue :: Operand
  }
  deriving (Show)

data PlanState = PlanState
  { psSym :: M.Map VName Sym,
    psLocalTypes :: M.Map VName PrimType,
    psUniformAssigns :: [(VName, String)],
    psReads :: [ReadPlan],
    psWrites :: [WritePlan],
    psVecOps :: [VecOp],
    psNumInputQueues :: Int,
    psNumOutputQueues :: Int,
    psNumTemps :: Int
  }

initialPlanState :: Ascend.Kernel -> PlanState
initialPlanState kernel =
  PlanState
    { psSym =
        M.fromList
          [ (v, SymUniform pt)
            | Ascend.ScalarKArg v pt <- Ascend.kernelArgs kernel
          ],
      psLocalTypes = mempty,
      psUniformAssigns = mempty,
      psReads = mempty,
      psWrites = mempty,
      psVecOps = mempty,
      psNumInputQueues = 0,
      psNumOutputQueues = 0,
      psNumTemps = 0
    }

scalarArgMap :: Ascend.Kernel -> M.Map VName (Int, PrimType)
scalarArgMap kernel =
  M.fromList
    [ (v, (i, pt))
      | (i, Ascend.ScalarKArg v pt) <- zip [0 ..] (Ascend.kernelArgs kernel)
    ]

memArgMap :: Ascend.Kernel -> M.Map VName (Int, Space)
memArgMap kernel =
  M.fromList
    [ (v, (i, space))
      | (i, Ascend.MemKArg v space) <- zip [0 ..] (Ascend.kernelArgs kernel)
    ]

argParamName :: Ascend.KernelArg -> Int -> String
argParamName (Ascend.ScalarKArg {}) i = "arg" ++ show i
argParamName (Ascend.MemKArg {}) i = "mem" ++ show i

localIdent :: VName -> String
localIdent v = "local_" ++ show (baseTag v)

varIdent :: Ascend.Kernel -> VName -> String
varIdent kernel v
  | Just (i, _) <- M.lookup v (scalarArgMap kernel) = "arg" ++ show i
  | Just (i, _) <- M.lookup v (memArgMap kernel) = "mem" ++ show i
  | otherwise = localIdent v

planKernel :: Ascend.Kernel -> State PlanState ()
planKernel kernel = do
  let flat = Ascend.kernelFlat kernel
  processCode kernel flat (Ascend.kernelBody kernel)

processCode :: Ascend.Kernel -> VName -> Code Ascend.KernelOp -> State PlanState ()
processCode kernel flat = go
  where
    go Skip = pure ()
    go (Meta _) = pure ()
    go (x :>>: y) = go x >> go y
    go (DeclareScalar v _ pt) =
      modify $ \s -> s {psLocalTypes = M.insert v pt (psLocalTypes s)}
    go (SetScalar dst e) = processSet kernel flat dst e
    go (Read dst mem (Count off) pt space _vol) =
      processRead kernel flat dst mem off pt space
    go (Write mem (Count off) pt space _vol e) =
      processWrite kernel flat mem off pt space e
    go (Op _) =
      compilerLimitationS "Ascend backend does not yet support kernel operations."
    go (DeclareMem {}) =
      compilerLimitationS "Ascend backend does not yet support kernel-local memory declarations."
    go (DeclareArray {}) =
      compilerLimitationS "Ascend backend does not yet support kernel-local arrays."
    go (Allocate {}) =
      compilerLimitationS "Ascend backend does not yet support kernel-local allocation."
    go (Free {}) =
      compilerLimitationS "Ascend backend does not yet support kernel-local free."
    go (Copy {}) =
      compilerLimitationS "Ascend backend does not yet support Copy inside kernels."
    go (SetMem {}) =
      compilerLimitationS "Ascend backend does not yet support SetMem inside kernels."
    go (Call {}) =
      compilerLimitationS "Ascend backend does not yet support device function calls."
    go (Assert {}) =
      compilerLimitationS "Ascend backend does not yet support assertions inside kernels."
    go (OnFailure {}) =
      compilerLimitationS "Ascend backend does not yet support OnFailure inside kernels."
    go (DebugPrint {}) = pure ()
    go (TracePrint _) =
      compilerLimitationS "Ascend backend does not yet support trace printing inside kernels."
    go (GetUserParam {}) =
      compilerLimitationS "Ascend backend does not yet support user parameters inside kernels."
    go (For {}) =
      compilerLimitationS "Ascend backend does not yet support loops inside kernels."
    go (While {}) =
      compilerLimitationS "Ascend backend does not yet support while loops inside kernels."
    go (If {}) =
      compilerLimitationS "Ascend backend does not yet support branches inside kernels."

data ExprKind = KUniform | KIndex | KTensor
  deriving (Eq, Ord, Show)

classifyExp :: VName -> M.Map VName Sym -> Exp -> ExprKind
classifyExp flat sym = go
  where
    go (LeafExp v _)
      | v == flat = KIndex
      | otherwise =
          case M.lookup v sym of
            Just (SymUniform _) -> KUniform
            Just (SymAffine {}) -> KIndex
            Just (SymTensor _) -> KTensor
            Nothing ->
              compilerLimitationS $
                "Ascend backend encountered an unbound scalar variable: "
                  ++ T.unpack (prettyText v)
    go (ValueExp _) = KUniform
    go (BinOpExp _ x y) = max (go x) (go y)
    go (CmpOpExp _ x y) = max (go x) (go y)
    go (UnOpExp _ x) = go x
    go (ConvOpExp _ x) = go x
    go (FunExp _ args _) = foldr (\x y -> max (go x) y) KUniform args

processSet ::
  Ascend.Kernel ->
  VName ->
  VName ->
  Exp ->
  State PlanState ()
processSet kernel flat dst e = do
  sym <- gets psSym
  case classifyExp flat sym e of
    KUniform -> do
      let pt = primExpType e
      checkScalarType pt
      let expr_only = renderExpWith (varIdent kernel) e
      modify $ \s ->
        s
          { psSym = M.insert dst (SymUniform pt) (psSym s),
            psUniformAssigns = psUniformAssigns s ++ [(dst, expr_only)]
          }
    KIndex -> do
      let a = analyzeAffine flat sym e
      if affCoeff a == 0
        then do
          let pt = primExpType e
          checkScalarType pt
          let expr_only = renderExpWith (varIdent kernel) (affBase a)
          modify $ \s ->
            s
              { psSym = M.insert dst (SymUniform pt) (psSym s),
                psUniformAssigns = psUniformAssigns s ++ [(dst, expr_only)]
              }
        else case primExpType e of
          IntType _ ->
            modify $ \s ->
              s {psSym = M.insert dst (SymAffine (primExpType e) a) (psSym s)}
          pt ->
            compilerLimitationS $
              "Ascend backend does not yet support index-dependent values of type "
                ++ T.unpack (prettyText pt)
    KTensor -> do
      unless (primExpType e == FloatType Float32) $
        compilerLimitationS $
          "Ascend backend initially supports only f32 arithmetic inside kernels, not "
            ++ T.unpack (prettyText (primExpType e))
      op <- translateTensorExp kernel flat e
      case op of
        TensorOperand ref ->
          modify $ \s ->
            s {psSym = M.insert dst (SymTensor ref) (psSym s)}
        ScalarOperand _ ->
          compilerLimitationS
            "Ascend backend produced a scalar operand for a tensor expression."

processRead ::
  Ascend.Kernel ->
  VName ->
  VName ->
  VName ->
  TExp Int64 ->
  PrimType ->
  Space ->
  State PlanState ()
processRead kernel flat dst mem off pt space = do
  unless (space == Space "device") $
    compilerLimitationS $
      "Ascend backend does not support kernel reads from space "
        ++ T.unpack (prettyText space)
  unless (pt == FloatType Float32) $
    compilerLimitationS $
      "Ascend backend initially supports only f32 array reads, not "
        ++ T.unpack (prettyText pt)
  (mem_idx, _) <- case M.lookup mem (memArgMap kernel) of
    Just x -> pure x
    Nothing ->
      compilerLimitationS $
        "Ascend backend read from non-argument memory " ++ T.unpack (prettyText mem)
  sym <- gets psSym
  let a = analyzeAffine flat sym (untyped off)
  unless (affCoeff a == 1) $
    compilerLimitationS $
      "Ascend backend initially requires unit-stride contiguous reads, got stride "
        ++ show (affCoeff a)
  q <- gets psNumInputQueues
  when (q >= 8) $
    compilerLimitationS
      "Ascend kernel requires more than eight input queue buffers."
  modify $ \s ->
    s
      { psNumInputQueues = q + 1,
        psReads = ReadPlan q mem mem_idx (affBase a) : psReads s,
        psSym = M.insert dst (SymTensor (InQueue q)) (psSym s)
      }

processWrite ::
  Ascend.Kernel ->
  VName ->
  VName ->
  TExp Int64 ->
  PrimType ->
  Space ->
  Exp ->
  State PlanState ()
processWrite kernel flat mem off pt space e = do
  unless (space == Space "device") $
    compilerLimitationS $
      "Ascend backend does not support kernel writes to space "
        ++ T.unpack (prettyText space)
  unless (pt == FloatType Float32) $
    compilerLimitationS $
      "Ascend backend initially supports only f32 array writes, not "
        ++ T.unpack (prettyText pt)
  (mem_idx, _) <- case M.lookup mem (memArgMap kernel) of
    Just x -> pure x
    Nothing ->
      compilerLimitationS $
        "Ascend backend write to non-argument memory " ++ T.unpack (prettyText mem)
  sym <- gets psSym
  let a = analyzeAffine flat sym (untyped off)
  unless (affCoeff a == 1) $
    compilerLimitationS $
      "Ascend backend initially requires unit-stride contiguous writes, got stride "
        ++ show (affCoeff a)
  value <- case classifyExp flat sym e of
    KUniform -> pure $ ScalarOperand (renderExpWith (varIdent kernel) e)
    KTensor -> translateTensorExp kernel flat e
    KIndex ->
      compilerLimitationS
        "Ascend backend does not yet support index-dependent values in writes."
  q <- gets psNumOutputQueues
  when (q >= 8) $
    compilerLimitationS
      "Ascend kernel requires more than eight output queue buffers."
  modify $ \s ->
    s
      { psNumOutputQueues = q + 1,
        psWrites =
          WritePlan q mem mem_idx (affBase a) value : psWrites s
      }

translateTensorExp ::
  Ascend.Kernel ->
  VName ->
  Exp ->
  State PlanState Operand
translateTensorExp kernel flat e = do
  sym <- gets psSym
  case classifyExp flat sym e of
    KUniform -> pure $ ScalarOperand (renderExpWith (varIdent kernel) e)
    KIndex ->
      compilerLimitationS
        "Ascend backend does not yet support index-dependent values in arithmetic."
    KTensor -> case e of
      LeafExp v _
        | Just (SymTensor ref) <- M.lookup v sym ->
            pure $ TensorOperand ref
      BinOpExp op x y
        | op `elem` supportedFloatOps -> do
            ox <- translateTensorExp kernel flat x
            oy <- translateTensorExp kernel flat y
            slot <- freshTemp
            modify $ \s ->
              s
                { psVecOps =
                    VecOp slot (floatOp op) ox oy : psVecOps s
                }
            pure $ TensorOperand (TempSlot slot)
      _ ->
        compilerLimitationS $
          "Ascend backend does not yet support this kernel expression: "
            ++ T.unpack (prettyText e)
  where
    supportedFloatOps =
      [ FAdd Float32,
        FSub Float32,
        FMul Float32
      ]
    floatOp (FAdd _) = VAdd
    floatOp (FSub _) = VSub
    floatOp (FMul _) = VMul
    floatOp op = compilerBugS $ "unexpected float op: " ++ show op

freshTemp :: State PlanState Int
freshTemp = do
  n <- gets psNumTemps
  modify $ \s -> s {psNumTemps = n + 1}
  pure n

zeroExp :: Exp
zeroExp = ValueExp (IntValue (Int64Value 0))

analyzeAffine :: VName -> M.Map VName Sym -> Exp -> Affine
analyzeAffine flat sym = go
  where
    go (LeafExp v pt)
      | v == flat = Affine 1 zeroExp
      | otherwise = case M.lookup v sym of
          Just (SymAffine _ a) -> a
          Just (SymUniform _) -> Affine 0 (LeafExp v pt)
          Just (SymTensor _) ->
            compilerLimitationS
              "Ascend backend found a tensor in a memory address expression."
          Nothing ->
            compilerLimitationS $
              "Ascend backend found unbound variable in address: "
                ++ T.unpack (prettyText v)
    go (ValueExp pv) = Affine 0 (ValueExp pv)
    go (BinOpExp op x y) =
      let a = go x
          b = go y
          ca = affCoeff a
          cb = affCoeff b
          ba = affBase a
          bb = affBase b
       in case op of
            Add it _ -> addAffine it a b
            Sub it _ -> subAffine it a b
            Mul _ _
              | ca == 0,
                cb == 0 ->
                  Affine 0 (BinOpExp op ba bb)
              | Just k <- constInt bb -> scaleAffine (ca * k) a
              | Just k <- constInt ba -> scaleAffine k b
              | otherwise ->
                  compilerLimitationS
                    "Ascend backend requires constant strides in memory addresses."
            _
              | ca == 0,
                cb == 0 ->
                  Affine 0 (BinOpExp op ba bb)
              | otherwise ->
                  compilerLimitationS $
                    "Ascend backend does not support index-dependent operation "
                      ++ show op
    go (UnOpExp op x) =
      let a = go x
       in case op of
            Neg (IntType it)
              | affCoeff a /= 0 ->
                  Affine (-affCoeff a) (negBase it (affBase a))
            _
              | affCoeff a == 0 ->
                  Affine 0 (UnOpExp op (affBase a))
              | otherwise ->
                  compilerLimitationS
                    "Ascend backend does not support index-dependent unary operations."
    go (CmpOpExp op x y) =
      let a = go x
          b = go y
       in if affCoeff a == 0 && affCoeff b == 0
            then Affine 0 (CmpOpExp op (affBase a) (affBase b))
            else
              compilerLimitationS
                "Ascend backend does not support index-dependent comparisons."
    go (ConvOpExp op x) =
      let a = go x
       in if affCoeff a == 0
            then Affine 0 (ConvOpExp op (affBase a))
            else
              compilerLimitationS
                "Ascend backend does not support index-dependent conversions."
    go (FunExp _ _ _) =
      compilerLimitationS
        "Ascend backend does not support function calls in memory addresses."

    addAffine it a b =
      let ca = affCoeff a
          cb = affCoeff b
       in Affine (ca + cb) (baseAdd it (baseIfZero ca (affBase a)) (baseIfZero cb (affBase b)))
    subAffine it a b =
      let ca = affCoeff a
          cb = affCoeff b
       in Affine (ca - cb) (baseSub it (baseIfZero ca (affBase a)) (baseIfZero cb (affBase b)))
    scaleAffine k a
      | k == 0 = Affine 0 zeroExp
      | k == 1 = a {affCoeff = affCoeff a}
      | otherwise =
          Affine
            (k * affCoeff a)
            (if isZero (affBase a)
              then zeroExp
              else
                BinOpExp
                  (Mul (expIntType (affBase a)) OverflowUndef)
                  (ValueExp (IntValue (intValue (expIntType (affBase a)) k)))
                  (affBase a))
    baseIfZero k e
      | k == 0 = zeroExp
      | otherwise = e
    isZero (ValueExp (IntValue iv)) = valueIntegral iv == (0 :: Integer)
    isZero _ = False
    baseAdd it x y
      | isZero x = y
      | isZero y = x
      | otherwise = BinOpExp (Add it OverflowUndef) x y
    baseSub it x y
      | isZero y = x
      | isZero x = negBase it y
      | otherwise = BinOpExp (Sub it OverflowUndef) x y
    negBase it x
      | isZero x = x
      | otherwise = BinOpExp (Mul it OverflowUndef) (ValueExp (IntValue (intValue it ((-1) :: Integer)))) x

expIntType :: Exp -> IntType
expIntType e = case primExpType e of
  IntType it -> it
  pt -> compilerBugS $ "expected integer expression, got " ++ show pt

constInt :: Exp -> Maybe Integer
constInt (ValueExp (IntValue iv)) = Just $ toInteger (valueIntegral iv :: Integer)
constInt _ = Nothing

checkScalarType :: PrimType -> State PlanState ()
checkScalarType pt =
  case pt of
    FloatType Float64 ->
      compilerLimitationS
        "Ascend backend does not support f64 values inside kernels."
    FloatType Float16 ->
      compilerLimitationS
        "Ascend backend does not yet support f16 values inside kernels."
    _ -> pure ()

-- | Render an imperative expression as plain C++ for use inside an
-- Ascend C kernel.
renderExpWith :: (VName -> String) -> Exp -> String
renderExpWith var = go
  where
    go (LeafExp v _) = var v
    go (ValueExp pv) = renderPrimValue pv
    go (BinOpExp op x y) = case op of
      Add {} -> "(" ++ go x ++ " + " ++ go y ++ ")"
      Sub {} -> "(" ++ go x ++ " - " ++ go y ++ ")"
      Mul {} -> "(" ++ go x ++ " * " ++ go y ++ ")"
      FAdd {} -> "(" ++ go x ++ " + " ++ go y ++ ")"
      FSub {} -> "(" ++ go x ++ " - " ++ go y ++ ")"
      FMul {} -> "(" ++ go x ++ " * " ++ go y ++ ")"
      FDiv {} -> "(" ++ go x ++ " / " ++ go y ++ ")"
      SDiv {} -> "(" ++ go x ++ " / " ++ go y ++ ")"
      SQuot {} -> "(" ++ go x ++ " / " ++ go y ++ ")"
      UDiv {} -> "((unsigned)" ++ go x ++ " / (unsigned)" ++ go y ++ ")"
      UCeilDiv {} -> "((unsigned)(" ++ go x ++ " + " ++ go y ++ " - 1) / (unsigned)" ++ go y ++ ")"
      SCeilDiv {} -> "((" ++ go x ++ " + " ++ go y ++ " - 1) / " ++ go y ++ ")"
      SRem {} -> "(" ++ go x ++ " % " ++ go y ++ ")"
      SMod {} ->
        "(((" ++ go x ++ " % " ++ go y ++ ") + " ++ go y ++ ") % " ++ go y ++ ")"
      UMod {} -> "((unsigned)" ++ go x ++ " % (unsigned)" ++ go y ++ ")"
      And {} -> "(" ++ go x ++ " & " ++ go y ++ ")"
      Or {} -> "(" ++ go x ++ " | " ++ go y ++ ")"
      Xor {} -> "(" ++ go x ++ " ^ " ++ go y ++ ")"
      Shl {} -> "(" ++ go x ++ " << " ++ go y ++ ")"
      LShr {} -> "((unsigned)" ++ go x ++ " >> " ++ go y ++ ")"
      AShr {} -> "(" ++ go x ++ " >> " ++ go y ++ ")"
      LogAnd -> "(" ++ go x ++ " && " ++ go y ++ ")"
      LogOr -> "(" ++ go x ++ " || " ++ go y ++ ")"
      SMin _ -> minmax "<" x y
      SMax _ -> minmax ">" x y
      UMin _ -> minmax "<" x y
      UMax _ -> minmax ">" x y
      FMin _ -> minmax "<" x y
      FMax _ -> minmax ">" x y
      op' ->
        compilerLimitationS $
          "Ascend backend cannot render uniform integer operation " ++ show op'
    go (CmpOpExp op x y) = case op of
      CmpEq _ -> "(" ++ go x ++ " == " ++ go y ++ ")"
      CmpUlt {} -> "((unsigned)" ++ go x ++ " < (unsigned)" ++ go y ++ ")"
      CmpUle {} -> "((unsigned)" ++ go x ++ " <= (unsigned)" ++ go y ++ ")"
      CmpSlt {} -> "(" ++ go x ++ " < " ++ go y ++ ")"
      CmpSle {} -> "(" ++ go x ++ " <= " ++ go y ++ ")"
      FCmpLt {} -> "(" ++ go x ++ " < " ++ go y ++ ")"
      FCmpLe {} -> "(" ++ go x ++ " <= " ++ go y ++ ")"
      CmpLlt -> "(!(" ++ go x ++ ") && (" ++ go y ++ "))"
      CmpLle -> "(!(" ++ go x ++ ") || (" ++ go y ++ "))"
    go (UnOpExp op x) = case op of
      Neg Bool -> "(!" ++ go x ++ ")"
      Neg _ -> "(-" ++ go x ++ ")"
      Complement _ -> "(~" ++ go x ++ ")"
      Abs _ -> "abs(" ++ go x ++ ")"
      FAbs _ -> "fabsf(" ++ go x ++ ")"
      SSignum _ ->
        "((" ++ go x ++ " > 0 ? 1 : 0) - (" ++ go x ++ " < 0 ? 1 : 0))"
      USignum _ ->
        "((" ++ go x ++ " > 0 ? 1 : 0) - (" ++ go x ++ " < 0 ? 1 : 0) != 0)"
      FSignum _ ->
        "((" ++ go x ++ " > 0.0f ? 1.0f : 0.0f) - (" ++ go x ++ " < 0.0f ? 1.0f : 0.0f))"
    go (ConvOpExp op x) = case op of
      ZExt _ _ -> "((uint64_t)(" ++ go x ++ "))"
      SExt _ _ -> "((int64_t)(" ++ go x ++ "))"
      FPConv _ _ -> "((" ++ go x ++ "))"
      FPToUI {} -> "((uint64_t)(" ++ go x ++ "))"
      FPToSI {} -> "((int64_t)(" ++ go x ++ "))"
      UIToFP {} -> "((float)(" ++ go x ++ "))"
      SIToFP {} -> "((float)(" ++ go x ++ "))"
      IToB {} -> "((" ++ go x ++ ") != 0)"
      BToI {} -> "((" ++ go x ++ ") ? 1 : 0)"
      op' ->
        compilerLimitationS $
          "Ascend backend cannot render conversion " ++ show op'
    go (FunExp f _ _) =
      compilerLimitationS $
        "Ascend backend does not support function " ++ T.unpack f ++ " in kernels."
    minmax cmp x y =
      "((" ++ go x ++ ") " ++ cmp ++ " (" ++ go y ++ ") ? (" ++ go x ++ ") : (" ++ go y ++ "))"
    renderPrimValue (IntValue (Int8Value k)) = show k ++ "LL"
    renderPrimValue (IntValue (Int16Value k)) = show k ++ "LL"
    renderPrimValue (IntValue (Int32Value k)) = show k
    renderPrimValue (IntValue (Int64Value k)) =
      if k == minBound
        then "(-9223372036854775807LL - 1LL)"
        else show k ++ "LL"
    renderPrimValue (FloatValue (Float32Value k)) = renderFloat32 k
    renderPrimValue (FloatValue (Float64Value k)) = show k
    renderPrimValue (FloatValue (Float16Value _)) =
      compilerLimitationS "Ascend backend does not yet render f16 constants."
    renderPrimValue (BoolValue True) = "true"
    renderPrimValue (BoolValue False) = "false"
    renderPrimValue UnitValue = "0"

renderFloat32 :: Float -> String
renderFloat32 x
  | isNaN x = "(0.0f / 0.0f)"
  | isInfinite x && x > 0 = "(1.0f / 0.0f)"
  | isInfinite x = "(-1.0f / 0.0f)"
  | otherwise =
      let s = show x
       in if any (`elem` (".eE" :: String)) s
            then s ++ "f"
            else s ++ ".0f"

checkNoAliasing :: [ReadPlan] -> [WritePlan] -> ()
checkNoAliasing rplans wplans
  | any (`elem` read_mems) write_mems =
      compilerLimitationS
        "Ascend backend does not yet support maps that read and write the same memory block."
  | length (nubOrdSimple write_mems) /= length write_mems =
      compilerLimitationS
        "Ascend backend does not yet support multiple writes to the same memory block."
  | otherwise = ()
  where
    read_mems = map rpMem rplans
    write_mems = map wpMem wplans
    nubOrdSimple = foldr (\x xs -> if x `elem` xs then xs else x : xs) []

renderKernel ::
  Ascend.Kernel ->
  PlanState ->
  [ReadPlan] ->
  [WritePlan] ->
  [VecOp] ->
  T.Text
renderKernel kernel st rplans wplans vecops =
  T.unlines $ map T.pack $ concat [header, kernel_fun, wrapper]
  where
    kernel_name = zEncodeText $ prettyText (Ascend.kernelName kernel)
    kargs = zip [0 ..] (Ascend.kernelArgs kernel)
    header =
      [ "#include \"kernel_operator.h\"",
        "",
        "using namespace AscendC;",
        ""
      ]

    kernel_params =
      [ "int64_t n",
        "int64_t tile_len",
        "GM_ADDR failure_flag",
        "GM_ADDR failure_args"
      ]
        ++ [ case arg of
               Ascend.ScalarKArg _ pt -> cType pt ++ " " ++ argParamName arg i
               Ascend.MemKArg {} -> "GM_ADDR " ++ argParamName arg i
             | (i, arg) <- kargs
           ]

    kernel_fun =
      [ "extern \"C\" __global__ __aicore__ void "
          ++ T.unpack kernel_name
          ++ "("
          ++ intercalate ", " kernel_params
          ++ ") {",
        "  KERNEL_TASK_TYPE_DEFAULT(KERNEL_TYPE_AIV_ONLY);",
        "  TPipe pipe;"
      ]
        ++ concatMap memTensorDecl memArgs
        ++ concatMap inQueue [(0 :: Int) .. psNumInputQueues st - 1]
        ++ concatMap outQueue [(0 :: Int) .. psNumOutputQueues st - 1]
        ++ tempBuffer
        ++ map uniformDecl (uniformLocals kernel st)
        ++ map uniformAssign (psUniformAssigns st)
        ++ concatMap readBase (zip [(0 :: Int) ..] rplans)
        ++ concatMap writeBase (zip [(0 :: Int) ..] wplans)
        ++ [ "  if (n <= 0 || tile_len <= 0) { return; }",
             "  const int64_t num_tiles = (n + tile_len - 1) / tile_len;",
             "  for (int64_t tile_i = (int64_t)GetBlockIdx(); tile_i < num_tiles; tile_i += (int64_t)GetBlockNum()) {",
             "    const int64_t tile_start = tile_i * tile_len;",
             "    int64_t len = n - tile_start;",
             "    if (len > tile_len) { len = tile_len; }"
           ]
        ++ concatMap renderReadLoad (zip [(0 :: Int) ..] rplans)
        ++ map renderReadDeque rplans
        ++ tempViews
        ++ concatMap renderVecOp vecops
        ++ concatMap renderWrite (zip [(0 :: Int) ..] wplans)
        ++ map renderReadFree rplans
        ++ [ "  }",
             "}"
           ]

    memArgs =
      [ i
        | (i, Ascend.MemKArg {}) <- kargs
      ]

    memTensorDecl i =
      [ "  GlobalTensor<float> gm_" ++ show i ++ ";",
        "  gm_" ++ show i
          ++ ".SetGlobalBuffer((__gm__ float*)mem"
          ++ show i
          ++ ");"
      ]

    inQueue i =
      [ "  TQue<TPosition::VECIN, 1> inq_" ++ show i ++ ";",
        "  pipe.InitBuffer(inq_" ++ show i ++ ", 1, (uint32_t)(tile_len * sizeof(float)));"
      ]

    outQueue i =
      [ "  TQue<TPosition::VECOUT, 1> outq_" ++ show i ++ ";",
        "  pipe.InitBuffer(outq_" ++ show i ++ ", 1, (uint32_t)(tile_len * sizeof(float)));"
      ]

    tempBuffer
      | psNumTemps st == 0 = []
      | otherwise =
          [ "  TBuf<TPosition::VECCALC> tmp_buf;",
            "  pipe.InitBuffer(tmp_buf, (uint32_t)("
              ++ show (psNumTemps st)
              ++ " * tile_len * sizeof(float)));",
            "  LocalTensor<float> tmp_all = tmp_buf.Get<float>();"
          ]

    tempViews =
      [ "    LocalTensor<float> t_" ++ show i
          ++ " = tmp_all[(uint32_t)("
          ++ show i
          ++ " * tile_len)];"
        | i <- [(0 :: Int) .. psNumTemps st - 1]
      ]

    uniformLocals k s =
      [ (v, pt)
        | (v, pt) <- M.toList (psLocalTypes s),
          v /= Ascend.kernelFlat k,
          case M.lookup v (psSym s) of
            Just (SymUniform _) -> True
            _ -> False
      ]

    uniformDecl (v, pt) = "  " ++ cType pt ++ " " ++ localIdent v ++ ";"
    uniformAssign (v, e) = "  " ++ localIdent v ++ " = " ++ e ++ ";"

    readBase (i, r) =
      [ "  const int64_t base_r" ++ show i ++ " = (int64_t)("
          ++ renderExpWith (varIdent kernel) (rpBase r)
          ++ ");"
      ]
    writeBase (i, w) =
      [ "  const int64_t base_w" ++ show i ++ " = (int64_t)("
          ++ renderExpWith (varIdent kernel) (wpBase w)
          ++ ");"
      ]

    renderReadLoad (i, r) =
      [ "    LocalTensor<float> r_" ++ show (rpQueue r) ++ " = inq_"
          ++ show (rpQueue r)
          ++ ".AllocTensor<float>();",
        "    const uint64_t off_r" ++ show i ++ " = (uint64_t)(tile_start + base_r" ++ show i ++ ");",
        "    if (len == tile_len) {",
        "      DataCopy(r_" ++ show (rpQueue r) ++ ", gm_" ++ show (rpMemIndex r)
          ++ "[off_r" ++ show i ++ "], (uint32_t)tile_len);",
        "    } else {",
        "      DataCopyExtParams copyParams{1, (uint32_t)(len * sizeof(float)), 0, 0, 0};",
        "      DataCopyPadExtParams<float> padParams{false, 0, 0, 0};",
        "      DataCopyPad(r_" ++ show (rpQueue r) ++ ", gm_" ++ show (rpMemIndex r)
          ++ "[off_r" ++ show i ++ "], copyParams, padParams);",
        "    }",
        "    inq_" ++ show (rpQueue r) ++ ".EnQue(r_" ++ show (rpQueue r) ++ ");"
      ]

    renderReadDeque r =
      "    r_" ++ show (rpQueue r) ++ " = inq_" ++ show (rpQueue r)
        ++ ".DeQue<float>();"

    renderReadFree r =
      "    inq_" ++ show (rpQueue r) ++ ".FreeTensor(r_" ++ show (rpQueue r) ++ ");"

    tensorName (InQueue q) = "r_" ++ show q
    tensorName (TempSlot t) = "t_" ++ show t

    renderVecOp (VecOp dst kind x y) = case (kind, x, y) of
      (VAdd, TensorOperand a, TensorOperand b) ->
        [ "    Add(t_" ++ show dst ++ ", " ++ tensorName a ++ ", " ++ tensorName b ++ ", (int32_t)len);",
          "    PipeBarrier<PIPE_V>();"
        ]
      (VMul, TensorOperand a, TensorOperand b) ->
        [ "    Mul(t_" ++ show dst ++ ", " ++ tensorName a ++ ", " ++ tensorName b ++ ", (int32_t)len);",
          "    PipeBarrier<PIPE_V>();"
        ]
      (VSub, TensorOperand a, TensorOperand b) ->
        [ "    Sub(t_" ++ show dst ++ ", " ++ tensorName a ++ ", " ++ tensorName b ++ ", (int32_t)len);",
          "    PipeBarrier<PIPE_V>();"
        ]
      (VAdd, TensorOperand a, ScalarOperand b) ->
        scalarOp "Adds" dst a b
      (VAdd, ScalarOperand a, TensorOperand b) ->
        scalarOp "Adds" dst b a
      (VMul, TensorOperand a, ScalarOperand b) ->
        scalarOp "Muls" dst a b
      (VMul, ScalarOperand a, TensorOperand b) ->
        scalarOp "Muls" dst b a
      (VSub, TensorOperand a, ScalarOperand b) ->
        [ "    Adds(t_" ++ show dst ++ ", " ++ tensorName a ++ ", (-(" ++ b ++ ")), (int32_t)len);",
          "    PipeBarrier<PIPE_V>();"
        ]
      (VSub, ScalarOperand a, TensorOperand b) ->
        [ "    Muls(t_" ++ show dst ++ ", " ++ tensorName b ++ ", (-1.0f), (int32_t)len);",
          "    PipeBarrier<PIPE_V>();",
          "    Adds(t_" ++ show dst ++ ", t_" ++ show dst ++ ", (" ++ a ++ "), (int32_t)len);",
          "    PipeBarrier<PIPE_V>();"
        ]
      _ ->
        compilerLimitationS
          "Ascend backend could not lower a vector operation to scalar/vector instructions."
      where
        scalarOp fn d t s =
          [ "    " ++ fn ++ "(t_" ++ show d ++ ", " ++ tensorName t ++ ", "
              ++ "(" ++ s ++ "), (int32_t)len);",
            "    PipeBarrier<PIPE_V>();"
          ]

    renderWrite (i, w) =
      let q = wpQueue w
          val = wpValue w
          fill = case val of
            TensorOperand ref ->
              [ "    DataCopy(o_" ++ show q ++ ", " ++ tensorName ref
                  ++ ", (uint32_t)(((len + 7) / 8) * 8));",
                "    PipeBarrier<PIPE_V>();"
              ]
            ScalarOperand s ->
              [ "    Duplicate(o_" ++ show q ++ ", (" ++ s ++ "), (int32_t)len);",
                "    PipeBarrier<PIPE_V>();"
              ]
       in [ "    LocalTensor<float> o_" ++ show q ++ " = outq_" ++ show q ++ ".AllocTensor<float>();"
          ]
            ++ fill
            ++ [ "    outq_" ++ show q ++ ".EnQue(o_" ++ show q ++ ");",
                 "    o_" ++ show q ++ " = outq_" ++ show q ++ ".DeQue<float>();",
                 "    const uint64_t off_w" ++ show i ++ " = (uint64_t)(tile_start + base_w" ++ show i ++ ");",
                 "    if (len == tile_len) {",
                 "      DataCopy(gm_" ++ show (wpMemIndex w) ++ "[off_w" ++ show i
                   ++ "], o_" ++ show q ++ ", (uint32_t)tile_len);",
                 "    } else {",
                 "      DataCopyExtParams copyParams{1, (uint32_t)(len * sizeof(float)), 0, 0, 0};",
                 "      DataCopyPad(gm_" ++ show (wpMemIndex w) ++ "[off_w" ++ show i
                   ++ "], o_" ++ show q ++ ", copyParams);",
                 "    }",
                 "    outq_" ++ show q ++ ".FreeTensor(o_" ++ show q ++ ");"
               ]

    wrapper =
      let wname = T.unpack $ wrapperName (Ascend.kernelName kernel)
          params =
            [ "void* stream",
              "uint32_t blocks",
              "int64_t n",
              "int64_t tile_len",
              "void* failure_flag",
              "void* failure_args"
            ]
              ++ [ wrapperParamType arg ++ " " ++ wrapperParamName i arg
                   | (i, arg) <- kargs
                 ]
          call_args =
            [ "n",
              "tile_len",
              "(GM_ADDR)failure_flag",
              "(GM_ADDR)failure_args"
            ]
              ++ [ case arg of
                     Ascend.MemKArg {} -> "(GM_ADDR)" ++ wrapperParamName i arg
                     Ascend.ScalarKArg {} -> wrapperParamName i arg
                   | (i, arg) <- kargs
                 ]
       in [ "extern \"C\" int " ++ wname ++ "(" ++ intercalate ", " params ++ ") {",
            "  " ++ T.unpack kernel_name ++ "<<<blocks, nullptr, stream>>>(" ++ intercalate ", " call_args ++ ");",
            "  return 0;",
            "}"
          ]

wrapperName :: Name -> T.Text
wrapperName name =
  "futhark_ascend_launch_" <> zEncodeText (prettyText name)

wrapperParamName :: Int -> Ascend.KernelArg -> String
wrapperParamName i (Ascend.ScalarKArg {}) = "arg" ++ show i
wrapperParamName i (Ascend.MemKArg {}) = "mem" ++ show i

wrapperParamType :: Ascend.KernelArg -> String
wrapperParamType (Ascend.ScalarKArg _ pt) = cType pt
wrapperParamType (Ascend.MemKArg _ _) = "void*"

cType :: PrimType -> String
cType (IntType Int8) = "int8_t"
cType (IntType Int16) = "int16_t"
cType (IntType Int32) = "int32_t"
cType (IntType Int64) = "int64_t"
cType (FloatType Float16) = "uint16_t"
cType (FloatType Float32) = "float"
cType (FloatType Float64) = "double"
cType Bool = "uint8_t"
cType Unit = "uint8_t"

-- | Scalar fallback code generation.  This emitter supports arbitrary
-- imperative kernel code by executing it sequentially on one Vector
-- core, using direct scalar global-memory accesses.  It is used when
-- the vectorised planner cannot prove that a kernel fits its subset.
compileScalarKernel :: Ascend.Kernel -> KernelPlan
compileScalarKernel kernel =
  KernelPlan
    { planKernelName = Ascend.kernelName kernel,
      planUBBytesPerElem = 1,
      planTileAlign = 1,
      planNumInputQueues = 0,
      planNumOutputQueues = 0,
      planNumTempSlots = 0,
      planUsesUB = False,
      planSingleBlock = True,
      planFailures = Ascend.kernelFailures kernel,
      planSource = renderScalarSource kernel
    }

scalarName :: Ascend.Kernel -> VName -> String
scalarName kernel v
  | v == Ascend.kernelFlat kernel = "flat_i"
  | Just (i, _) <- M.lookup v (scalarArgMap kernel) = "arg" ++ show i
  | otherwise = localIdent v

memName :: Ascend.Kernel -> VName -> String
memName kernel v
  | Just (i, _) <- M.lookup v (memArgMap kernel) = "mem" ++ show i
  | otherwise = localIdent v

renderScalarSource :: Ascend.Kernel -> T.Text
renderScalarSource kernel =
  T.unlines $
    map T.pack $
      concat
        [ scalarHeader,
          scalarKernelFun kernel,
          scalarWrapper kernel
        ]

scalarHeader :: [String]
scalarHeader =
  [ "#include \"kernel_operator.h\"",
    "",
    "using namespace AscendC;",
    "",
    scalarPrelude
  ]

scalarPrelude :: String
scalarPrelude =
  unlines
    [ "#ifndef FUTHARK_ASCEND_SCALAR_PRELUDE",
      "#define FUTHARK_ASCEND_SCALAR_PRELUDE",
      "template<typename T> __aicore__ inline T futhark_sdiv(T x, T y) {",
      "  T q = x / y; T r = x % y;",
      "  return (r != 0 && ((x < 0) != (y < 0))) ? q - 1 : q;",
      "}",
      "template<typename T> __aicore__ inline T futhark_smod(T x, T y) {",
      "  T r = x % y;",
      "  return (r != 0 && ((x < 0) != (y < 0))) ? r + y : r;",
      "}",
      "template<typename T> __aicore__ inline T futhark_sceildiv(T x, T y) {",
      "  T q = x / y; T r = x % y;",
      "  return (r != 0 && ((x < 0) == (y < 0))) ? q + 1 : q;",
      "}",
      "template<typename T> __aicore__ inline T futhark_uceildiv(T x, T y) {",
      "  return x / y + (x % y != 0 ? 1 : 0);",
      "}",
      "template<typename T> __aicore__ inline T futhark_smin(T x, T y) { return x < y ? x : y; }",
      "template<typename T> __aicore__ inline T futhark_smax(T x, T y) { return x > y ? x : y; }",
      "template<typename T> __aicore__ inline T futhark_umin(T x, T y) { return x < y ? x : y; }",
      "template<typename T> __aicore__ inline T futhark_umax(T x, T y) { return x > y ? x : y; }",
      "template<typename T> __aicore__ inline T futhark_fmin(T x, T y) { return x < y ? x : y; }",
      "template<typename T> __aicore__ inline T futhark_fmax(T x, T y) { return x > y ? x : y; }",
      "template<typename T> __aicore__ inline T futhark_spow(T x, T y) {",
      "  T r = 1; T b = x; unsigned long e = (unsigned long)y;",
      "  while (e) { if (e & 1) r *= b; b *= b; e >>= 1; }",
      "  return r;",
      "}",
      "__aicore__ inline float futrts_sqrt32(float x) { return sqrt(x); }",
      "#endif",
      ""
    ]

scalarKernelFun :: Ascend.Kernel -> [String]
scalarKernelFun kernel =
  [ "extern \"C\" __global__ __aicore__ void "
      ++ T.unpack (zEncodeText $ prettyText (Ascend.kernelName kernel))
      ++ "("
      ++ intercalate ", " (scalarKernelParams kernel)
      ++ ") {",
    "  KERNEL_TASK_TYPE_DEFAULT(KERNEL_TYPE_AIV_ONLY);",
    "  if (GetBlockIdx() != 0) { return; }"
  ]
    ++ scalarBodyLines kernel
    ++ ["}"]

scalarKernelParams :: Ascend.Kernel -> [String]
scalarKernelParams kernel =
  [ "int64_t n",
    "int64_t tile_len",
    "GM_ADDR failure_flag",
    "GM_ADDR failure_args"
  ]
    ++ [ case arg of
           Ascend.ScalarKArg _ pt -> cType pt ++ " " ++ argParamName arg i
           Ascend.MemKArg {} -> "GM_ADDR " ++ argParamName arg i
         | (i, arg) <- zip [(0 :: Int) ..] (Ascend.kernelArgs kernel)
       ]

scalarBodyLines :: Ascend.Kernel -> [String]
scalarBodyLines kernel =
  let body_lines = evalState (renderScalarCode kernel 0 (Ascend.kernelBody kernel)) 0
   in case Ascend.kernelKind kernel of
        Ascend.BatchKernel -> body_lines
        Ascend.ElementKernel ->
          [ "  for (int64_t flat_i = 0; flat_i < n; flat_i++) {"
          ]
            ++ map ("  " ++) body_lines
            ++ ["  }"]

renderScalarCode :: Ascend.Kernel -> Int -> Code Ascend.KernelOp -> State Int [String]
renderScalarCode kernel depth = go
  where
    go Skip = pure []
    go (Meta _) = pure []
    go (x :>>: y) = do
      a <- go x
      b <- go y
      pure (a ++ b)
    go (DeclareScalar v _ pt)
      | v == Ascend.kernelFlat kernel = pure []
      | otherwise = pure ["  " ++ cType pt ++ " " ++ localIdent v ++ ";"]
    go (SetScalar v e) =
      pure ["  " ++ scalarName kernel v ++ " = " ++ scalarExp kernel e ++ ";"]
    go (Read dst mem (Count off) pt space _vol) =
      pure $ renderScalarRead kernel dst mem off pt space
    go (Write mem (Count off) pt space _vol e) =
      pure $ renderScalarWrite kernel mem off pt space e
    go (For i bound body) = do
      body_lines <- renderScalarCode kernel (depth + 1) body
      let it = primExpType bound
          iv = scalarName kernel i
      pure $
        [ "  for ("
            ++ cType it
            ++ " "
            ++ iv
            ++ " = 0; "
            ++ iv
            ++ " < ("
            ++ scalarExp kernel bound
            ++ "); "
            ++ iv
            ++ "++) {"
        ]
          ++ map ("  " ++) body_lines
          ++ ["  }"]
    go (While cond body) = do
      body_lines <- renderScalarCode kernel (depth + 1) body
      pure $
        ["  while (" ++ scalarExp kernel (untyped cond) ++ ") {"]
          ++ map ("  " ++) body_lines
          ++ ["  }"]
    go (If cond t f) = do
      t_lines <- renderScalarCode kernel (depth + 1) t
      f_lines <- renderScalarCode kernel (depth + 1) f
      pure $
        ["  if (" ++ scalarExp kernel (untyped cond) ++ ") {"]
          ++ map ("  " ++) t_lines
          ++ ["  } else {"]
          ++ map ("  " ++) f_lines
          ++ ["  }"]
    go (SetMem dst src _) =
      pure ["  " ++ memName kernel dst ++ " = " ++ memName kernel src ++ ";"]
    go (DeclareMem v space)
      | Just _ <- M.lookup v (memArgMap kernel) = pure []
      | otherwise =
          pure ["  " ++ memDeclType space ++ " " ++ localIdent v ++ " = 0;"]
    go (Allocate v (Count size) (ScalarSpace {})) =
      pure
        [ "  // scalar-space allocation for " ++ localIdent v
            ++ " uses declaration (size " ++ scalarExp kernel (untyped size) ++ ")"
        ]
    go (Allocate _ _ space) =
      compilerLimitationS $
        "Ascend scalar kernel does not support allocation in space "
          ++ prettyString space
    go (Free _ _) = pure []
    go (Copy t shape (dst, dstspace) (dstoff, dststrides) (src, srcspace) (srcoff, srcstrides)) =
      pure $
        renderScalarCopy kernel depth t shape (dst, dstspace) (dstoff, dststrides) (src, srcspace) (srcoff, srcstrides)
    go (Assert cond msg locs) = do
      idx <- get
      put (idx + 1)
      pure $ renderScalarAssert kernel idx cond msg locs
    go (OnFailure body _) = go body
    go (DebugPrint _ _) = pure []
    go (TracePrint _) = pure []
    go (Call {}) =
      compilerLimitationS "Ascend scalar kernel does not support device calls yet."
    go (GetUserParam {}) =
      compilerLimitationS "Ascend scalar kernel does not support user parameters inside kernels."
    go (DeclareArray v pt vs) =
      let elems =
            case vs of
              ArrayValues vals -> map (scalarPrimValue pt) vals
              ArrayZeros n -> replicate n "0"
       in pure
            [ "  " ++ cType pt ++ " " ++ localIdent v ++ "[] = {"
                ++ intercalate ", " elems
                ++ "};"
            ]
    go (Op _) =
      compilerLimitationS "Ascend scalar kernel does not support kernel operations."

memDeclType :: Space -> String
memDeclType (Space "device") = "GM_ADDR"
memDeclType _ = "uint8_t*"

renderScalarRead :: Ascend.Kernel -> VName -> VName -> TExp Int64 -> PrimType -> Space -> [String]
renderScalarRead kernel dst mem off pt space
  | pt == Unit = ["  " ++ scalarName kernel dst ++ " = 0;"]
  | otherwise =
      let idx = scalarExp kernel (untyped off)
          src = memPointer kernel this_space pt mem
       in ["  " ++ scalarName kernel dst ++ " = " ++ src ++ "[" ++ idx ++ "];"]
  where
    this_space = space

renderScalarWrite :: Ascend.Kernel -> VName -> TExp Int64 -> PrimType -> Space -> Exp -> [String]
renderScalarWrite kernel mem off pt space e
  | pt == Unit = []
  | otherwise =
      let idx = scalarExp kernel (untyped off)
          dst = memPointer kernel space pt mem
       in ["  " ++ dst ++ "[" ++ idx ++ "] = " ++ scalarExp kernel e ++ ";"]
  where
    _ = kernel

memPointer :: Ascend.Kernel -> Space -> PrimType -> VName -> String
memPointer kernel space pt mem =
  case space of
    Space "device" ->
      "((__gm__ " ++ cType pt ++ "*)(" ++ memName kernel mem ++ "))"
    _ ->
      "((" ++ cType pt ++ "*)(" ++ memName kernel mem ++ "))"

renderScalarCopy ::
  Ascend.Kernel ->
  Int ->
  PrimType ->
  [Count Elements (TExp Int64)] ->
  (VName, Space) ->
  (Count Elements (TExp Int64), [Count Elements (TExp Int64)]) ->
  (VName, Space) ->
  (Count Elements (TExp Int64), [Count Elements (TExp Int64)]) ->
  [String]
renderScalarCopy kernel depth t shape (dst, dstspace) (Count dstoff, dststride) (src, srcspace) (Count srcoff, srcstride)
  | t == Unit = []
  | otherwise =
      let r = length shape
          shapes = [scalarExp kernel (untyped (unCount s)) | s <- shape]
          dstterms =
            [ "cp_i" ++ show k ++ " * (" ++ scalarExp kernel (untyped (unCount s)) ++ ")"
              | (k, s) <- zip [(0 :: Int) ..] dststride
            ]
          srcterms =
            [ "cp_i" ++ show k ++ " * (" ++ scalarExp kernel (untyped (unCount s)) ++ ")"
              | (k, s) <- zip [(0 :: Int) ..] srcstride
            ]
          doff = addTerms (scalarExp kernel (untyped dstoff)) dstterms
          soff = addTerms (scalarExp kernel (untyped srcoff)) srcterms
          dstp = memPointer kernel dstspace t dst
          srcp = memPointer kernel srcspace t src
          opens =
            [ "  for (int64_t cp_i" ++ show k ++ " = 0; cp_i" ++ show k
                ++ " < (" ++ s ++ "); cp_i" ++ show k ++ "++) {"
              | (k, s) <- zip [(0 :: Int) ..] shapes
            ]
          indent = replicate (r + 1) ' '
          assign =
            indent
              ++ dstp
              ++ "["
              ++ doff
              ++ "] = "
              ++ srcp
              ++ "["
              ++ soff
              ++ "];"
       in ["  {"]
            ++ map ("  " ++) opens
            ++ [assign]
            ++ replicate r "  }"
            ++ ["  }"]

addTerms :: String -> [String] -> String
addTerms base [] = base
addTerms base terms = "(" ++ base ++ " + " ++ intercalate " + " terms ++ ")"

renderScalarAssert ::
  Ascend.Kernel ->
  Int ->
  Exp ->
  ErrorMsg Exp ->
  (Loc, [Loc]) ->
  [String]
renderScalarAssert kernel idx cond (ErrorMsg parts) _locs =
  ["  if (!(" ++ scalarExp kernel cond ++ ")) {"]
    ++ concatMap onVal (zip [(0 :: Int) ..] [e | ErrorVal _ e <- parts])
    ++ [ "    ((__gm__ int32_t*)failure_flag)[0] = " ++ show idx ++ ";",
         "    return;",
         "  }"
       ]
  where
    onVal (i, e) =
      [ "    ((__gm__ int64_t*)failure_args)[" ++ show i ++ "] = (int64_t)("
          ++ scalarExp kernel e ++ ");"
      ]

scalarExp :: Ascend.Kernel -> Exp -> String
scalarExp kernel = go
  where
    go (LeafExp v _) = scalarName kernel v
    go (ValueExp pv) = scalarPrimValue (primValueType pv) pv
    go (BinOpExp op x y) = scalarBinOp op (go x) (go y)
    go (CmpOpExp op x y) = scalarCmpOp op (go x) (go y)
    go (UnOpExp op x) = scalarUnOp op (go x)
    go (ConvOpExp op x) = scalarConvOp op (go x)
    go (FunExp h args _) =
      "futrts_" ++ zEncodeTextString h
        ++ "("
        ++ intercalate ", " (map go args)
        ++ ")"

zEncodeTextString :: T.Text -> String
zEncodeTextString = T.unpack . zEncodeText

scalarPrimValue :: PrimType -> PrimValue -> String
scalarPrimValue pt pv = case pv of
  IntValue (Int8Value k) -> "((int8_t)" ++ show k ++ ")"
  IntValue (Int16Value k) -> "((int16_t)" ++ show k ++ ")"
  IntValue (Int32Value k) -> "((int32_t)" ++ show k ++ ")"
  IntValue (Int64Value k) ->
    if k == minBound
      then "((int64_t)(-9223372036854775807LL - 1LL))"
      else "((int64_t)" ++ show k ++ "LL)"
  FloatValue (Float32Value k) -> renderFloat32Scalar k
  FloatValue (Float64Value k) -> show k
  FloatValue (Float16Value _) -> "((uint16_t)0)"
  BoolValue True -> "((uint8_t)1)"
  BoolValue False -> "((uint8_t)0)"
  UnitValue -> "((uint8_t)0)"
  where
    _ = pt

scalarBinOp :: BinOp -> String -> String -> String
scalarBinOp op x y = case op of
  Add Int8 _ -> "((int8_t)(uint8_t)((uint8_t)(" ++ x ++ ") + (uint8_t)(" ++ y ++ ")))"
  Add Int16 _ -> "((int16_t)(uint16_t)((uint16_t)(" ++ x ++ ") + (uint16_t)(" ++ y ++ ")))"
  Add Int32 _ -> "((int32_t)(uint32_t)((uint32_t)(" ++ x ++ ") + (uint32_t)(" ++ y ++ ")))"
  Add Int64 _ -> "((int64_t)(uint64_t)((uint64_t)(" ++ x ++ ") + (uint64_t)(" ++ y ++ ")))"
  Sub Int8 _ -> "((int8_t)(uint8_t)((uint8_t)(" ++ x ++ ") - (uint8_t)(" ++ y ++ ")))"
  Sub Int16 _ -> "((int16_t)(uint16_t)((uint16_t)(" ++ x ++ ") - (uint16_t)(" ++ y ++ ")))"
  Sub Int32 _ -> "((int32_t)(uint32_t)((uint32_t)(" ++ x ++ ") - (uint32_t)(" ++ y ++ ")))"
  Sub Int64 _ -> "((int64_t)(uint64_t)((uint64_t)(" ++ x ++ ") - (uint64_t)(" ++ y ++ ")))"
  Mul Int8 _ -> "((int8_t)(uint8_t)((uint8_t)(" ++ x ++ ") * (uint8_t)(" ++ y ++ ")))"
  Mul Int16 _ -> "((int16_t)(uint16_t)((uint16_t)(" ++ x ++ ") * (uint16_t)(" ++ y ++ ")))"
  Mul Int32 _ -> "((int32_t)(uint32_t)((uint32_t)(" ++ x ++ ") * (uint32_t)(" ++ y ++ ")))"
  Mul Int64 _ -> "((int64_t)(uint64_t)((uint64_t)(" ++ x ++ ") * (uint64_t)(" ++ y ++ ")))"
  FAdd _ -> "(" ++ x ++ " + " ++ y ++ ")"
  FSub _ -> "(" ++ x ++ " - " ++ y ++ ")"
  FMul _ -> "(" ++ x ++ " * " ++ y ++ ")"
  FDiv _ -> "(" ++ x ++ " / " ++ y ++ ")"
  FMod _ -> "fmod(" ++ x ++ ", " ++ y ++ ")"
  SDiv _ _ -> "futhark_sdiv(" ++ x ++ ", " ++ y ++ ")"
  SCeilDiv _ _ -> "futhark_sceildiv(" ++ x ++ ", " ++ y ++ ")"
  SQuot _ _ -> "(" ++ x ++ " / " ++ y ++ ")"
  SRem _ _ -> "(" ++ x ++ " % " ++ y ++ ")"
  SMod _ _ -> "futhark_smod(" ++ x ++ ", " ++ y ++ ")"
  UDiv it _ -> "((uint" ++ intBits it ++ ")" ++ x ++ " / (uint" ++ intBits it ++ ")" ++ y ++ ")"
  UCeilDiv it _ -> "futhark_uceildiv((uint" ++ intBits it ++ ")" ++ x ++ ", (uint" ++ intBits it ++ ")" ++ y ++ ")"
  UMod it _ -> "((uint" ++ intBits it ++ ")" ++ x ++ " % (uint" ++ intBits it ++ ")" ++ y ++ ")"
  FPow _ -> "pow(" ++ x ++ ", " ++ y ++ ")"
  SPow _ -> "futhark_spow(" ++ x ++ ", " ++ y ++ ")"
  UPow _ -> "futhark_spow(" ++ x ++ ", " ++ y ++ ")"
  And _ -> "(" ++ x ++ " & " ++ y ++ ")"
  Or _ -> "(" ++ x ++ " | " ++ y ++ ")"
  Xor _ -> "(" ++ x ++ " ^ " ++ y ++ ")"
  Shl it -> "((" ++ cType (IntType it) ++ ")((uint" ++ intBits it ++ ")(" ++ x ++ ") << ((" ++ y ++ ") & " ++ show (intWidth it - 1) ++ ")))"
  LShr it -> "((uint" ++ intBits it ++ ")(" ++ x ++ ") >> ((" ++ y ++ ") & " ++ show (intWidth it - 1) ++ "))"
  AShr it -> "(" ++ x ++ " >> ((" ++ y ++ ") & " ++ show (intWidth it - 1) ++ "))"
  LogAnd -> "(" ++ x ++ " && " ++ y ++ ")"
  LogOr -> "(" ++ x ++ " || " ++ y ++ ")"
  SMin it -> "futhark_smin(" ++ x ++ ", " ++ y ++ ")"
  SMax it -> "futhark_smax(" ++ x ++ ", " ++ y ++ ")"
  UMin it -> "futhark_umin((uint" ++ intBits it ++ ")" ++ x ++ ", (uint" ++ intBits it ++ ")" ++ y ++ ")"
  UMax it -> "futhark_umax((uint" ++ intBits it ++ ")" ++ x ++ ", (uint" ++ intBits it ++ ")" ++ y ++ ")"
  FMin _ -> "futhark_fmin(" ++ x ++ ", " ++ y ++ ")"
  FMax _ -> "futhark_fmax(" ++ x ++ ", " ++ y ++ ")"

intBits :: IntType -> String
intBits Int8 = "8"
intBits Int16 = "16"
intBits Int32 = "32"
intBits Int64 = "64"

intWidth :: IntType -> Int
intWidth Int8 = 8
intWidth Int16 = 16
intWidth Int32 = 32
intWidth Int64 = 64

scalarCmpOp :: CmpOp -> String -> String -> String
scalarCmpOp op x y = case op of
  CmpEq _ -> "(" ++ x ++ " == " ++ y ++ ")"
  CmpUlt it -> "((uint" ++ intBits it ++ ")(" ++ x ++ ") < (uint" ++ intBits it ++ ")(" ++ y ++ "))"
  CmpUle it -> "((uint" ++ intBits it ++ ")(" ++ x ++ ") <= (uint" ++ intBits it ++ ")(" ++ y ++ "))"
  CmpSlt _ -> "(" ++ x ++ " < " ++ y ++ ")"
  CmpSle _ -> "(" ++ x ++ " <= " ++ y ++ ")"
  FCmpLt _ -> "(" ++ x ++ " < " ++ y ++ ")"
  FCmpLe _ -> "(" ++ x ++ " <= " ++ y ++ ")"
  CmpLlt -> "(!(" ++ x ++ ") && (" ++ y ++ "))"
  CmpLle -> "(!(" ++ x ++ ") || (" ++ y ++ "))"

scalarUnOp :: UnOp -> String -> String
scalarUnOp op x = case op of
  Neg Bool -> "(!" ++ x ++ ")"
  Neg (IntType it) ->
    "(" ++ cType (IntType it) ++ ")(0 - (uint" ++ intBits it ++ ")(" ++ x ++ "))"
  Neg (FloatType _) -> "(-" ++ x ++ ")"
  Complement _ -> "(~" ++ x ++ ")"
  Abs it ->
    "((" ++ x ++ ") < 0 ? (" ++ cType (IntType it) ++ ")(0 - (uint" ++ intBits it ++ ")(" ++ x ++ ")) : (" ++ x ++ "))"
  FAbs _ -> "(" ++ x ++ " < 0 ? -" ++ x ++ " : " ++ x ++ ")"
  SSignum _ -> "((" ++ x ++ " > 0 ? 1 : 0) - (" ++ x ++ " < 0 ? 1 : 0))"
  USignum _ -> "((" ++ x ++ " != 0) ? 1 : 0)"
  FSignum _ -> "((" ++ x ++ " > 0 ? 1 : 0) - (" ++ x ++ " < 0 ? 1 : 0))"

scalarConvOp :: ConvOp -> String -> String
scalarConvOp op x = case op of
  ZExt t0 t1 -> "((" ++ cType (IntType t1) ++ ")((uint" ++ intBits t0 ++ ")(" ++ x ++ ")))"
  SExt _ t1 -> "((" ++ cType (IntType t1) ++ ")(" ++ x ++ "))"
  FPConv _ t1 -> "((" ++ cType (FloatType t1) ++ ")(" ++ x ++ "))"
  FPToUI _ t -> "(uint" ++ intBits t ++ ")(" ++ x ++ ")"
  FPToSI _ t -> "((" ++ cType (IntType t) ++ ")(" ++ x ++ "))"
  UIToFP it ft -> "((" ++ cFloatType ft ++ ")((uint" ++ intBits it ++ ")(" ++ x ++ ")))"
  SIToFP _ ft -> "((" ++ cFloatType ft ++ ")(" ++ x ++ "))"
  FPToBits _ -> "futhark_fptobits_f32_i32(" ++ x ++ ")"
  BitsToFP _ -> "futhark_bitstofp_i32_f32(" ++ x ++ ")"
  IToB _ -> "((" ++ x ++ ") != 0)"
  BToI t -> "((" ++ cType (IntType t) ++ ")((" ++ x ++ ") ? 1 : 0))"
  FToB _ -> "((" ++ x ++ ") != 0)"
  BToF _ -> "((" ++ x ++ ") ? 1.0f : 0.0f)"

cFloatType :: FloatType -> String
cFloatType Float16 = "uint16_t"
cFloatType Float32 = "float"
cFloatType Float64 = "double"

scalarWrapper :: Ascend.Kernel -> [String]
scalarWrapper kernel =
  let wname = T.unpack $ wrapperName (Ascend.kernelName kernel)
      kargs = zip [(0 :: Int) ..] (Ascend.kernelArgs kernel)
      kname = T.unpack (zEncodeText $ prettyText (Ascend.kernelName kernel))
      params =
        [ "void* stream",
          "uint32_t blocks",
          "int64_t n",
          "int64_t tile_len",
          "void* failure_flag",
          "void* failure_args"
        ]
          ++ [ wrapperParamType arg ++ " " ++ wrapperParamName i arg
               | (i, arg) <- kargs
             ]
      call_args =
        [ "n",
          "tile_len",
          "(GM_ADDR)failure_flag",
          "(GM_ADDR)failure_args"
        ]
          ++ [ case arg of
                 Ascend.MemKArg {} -> "(GM_ADDR)" ++ wrapperParamName i arg
                 Ascend.ScalarKArg {} -> wrapperParamName i arg
               | (i, arg) <- kargs
             ]
   in [ "extern \"C\" int " ++ wname ++ "(" ++ intercalate ", " params ++ ") {",
        "  " ++ kname ++ "<<<blocks, nullptr, stream>>>(" ++ intercalate ", " call_args ++ ");",
        "  return 0;",
        "}"
      ]

renderFloat32Scalar :: Float -> String
renderFloat32Scalar x
  | isNaN x = "(0.0f / 0.0f)"
  | isInfinite x && x > 0 = "(1.0f / 0.0f)"
  | isInfinite x = "(-1.0f / 0.0f)"
  | otherwise =
      let s = show x
       in if any (`elem` (".eE" :: String)) s
            then s ++ "f"
            else s ++ ".0f"
