-- | Validation and Ascend C code generation for logical kernels.
module Futhark.CodeGen.Backends.Ascend.Kernel
  ( KernelPlan (..),
    compileKernel,
    renderDeviceFunction,
    deviceFunName,
    wrapperName,
    wrapperParamType,
    wrapperParamName,
  )
where

import Control.Exception (SomeException, evaluate, fromException, throwIO, try)
import Control.Monad
import Control.Monad.State.Strict
import Data.List (intercalate, isSuffixOf, stripPrefix)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Futhark.Analysis.PrimExp (PrimExp (..), primExpType)
import Futhark.CodeGen.ImpCode
  ( Arg (..),
    ArrayContents (..),
    Code (..),
    Count (..),
    Elements,
    ErrorMsg (..),
    ErrorMsgPart (..),
    Exp,
    Space (..),
    SubExp (..),
    TExp,
    TPrimExp (..),
    VName,
    baseTag,
    untyped,
  )
import Futhark.CodeGen.ImpCode.Ascend qualified as Ascend
import Futhark.CodeGen.RTS.C (backendsAscendPreludeH)
import Futhark.Error (ErrorClass (..), InternalError (..), compilerBugS, compilerLimitationS)
import Futhark.IR.GPU.Sizes
import Data.Loc (Loc)
import Futhark.Util (zEncodeText)
import Futhark.Util.Pretty (prettyString, prettyText)
import System.IO.Unsafe (unsafePerformIO)
import Language.Futhark.Core (Name, VName (..), locText, nameFromString, prettyStacktrace)
import Language.Futhark.Primitive
import Numeric.Half (fromHalf)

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
    planFailures :: M.Map Int Ascend.KernelFailure,
    planSource :: T.Text
  }

compileKernel :: S.Set Name -> Ascend.Kernel -> KernelPlan
compileKernel deviceFuns kernel =
  checkKernelTypes kernel `seq`
    case tryVectorized kernel of
      Just plan -> plan
      Nothing -> compileScalarKernel deviceFuns kernel

checkKernelTypes :: Ascend.Kernel -> ()
checkKernelTypes kernel = checkPrimTypes (kernelTypes kernel)

kernelTypes :: Ascend.Kernel -> [PrimType]
kernelTypes kernel =
  [ pt
    | Ascend.ScalarKArg _ pt <- Ascend.kernelArgs kernel
  ]
    ++ codeTypes (Ascend.kernelBody kernel)

codeTypes :: Code op -> [PrimType]
codeTypes = go
  where
    go Skip = []
    go (Meta _) = []
    go (x :>>: y) = go x ++ go y
    go (DeclareScalar _ _ pt) = [pt]
    go (SetScalar _ e) = expTypes e
    go (Read _ _ _ pt _ _) = [pt]
    go (Write _ _ pt _ _ e) = pt : expTypes e
    go (For _ bound body) = expTypes bound ++ go body
    go (While cond body) = expTypes (untyped cond) ++ go body
    go (If cond t f) = expTypes (untyped cond) ++ go t ++ go f
    go (SetMem {}) = []
    go (DeclareMem _ (ScalarSpace _ pt)) = [pt]
    go (DeclareMem _ _) = []
    go (Allocate _ _ (ScalarSpace _ pt)) = [pt]
    go (Allocate _ _ _) = []
    go (Free {}) = []
    go (Copy t _ _ _ _ _) = [t]
    go (Assert cond msg _) = expTypes cond ++ errorTypes msg
    go (OnFailure body handler) = go body ++ go handler
    go (DebugPrint _ me) = maybe [] expTypes me
    go (TracePrint msg) = errorTypes msg
    go (Call _ _ as) = concatMap argTypes as
    go (DeclareArray _ pt _) = [pt]
    go (GetUserParam {}) = []
    go (Op _) = []
    argTypes (ExpArg e) = expTypes e
    argTypes (MemArg _) = []
    expTypes e =
      let t = primExpType e
          subs = case e of
            LeafExp _ _ -> []
            ValueExp _ -> []
            BinOpExp _ x y -> expTypes x ++ expTypes y
            CmpOpExp _ x y -> expTypes x ++ expTypes y
            UnOpExp _ x -> expTypes x
            ConvOpExp _ x -> expTypes x
            FunExp _ args _ -> concatMap expTypes args
       in t : subs
    errorTypes (ErrorMsg parts) =
      concatMap
        ( \p -> case p of
            ErrorString _ -> []
            ErrorVal pt e -> pt : expTypes e
        )
        parts

checkPrimTypes :: [PrimType] -> ()
checkPrimTypes =
  foldr (\pt rest -> checkPT pt `seq` rest) ()
  where
    checkPT (FloatType Float64) =
      compilerLimitationS
        "The Ascend backend does not support f64 inside device kernels."
    checkPT _ = ()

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
            planFailures = M.empty,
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
                     Ascend.ScalarKArg _ (FloatType Float16) ->
                       "(half)(" ++ wrapperParamName i arg ++ ")"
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
wrapperParamType (Ascend.ScalarKArg _ (FloatType Float16)) = "float"
wrapperParamType (Ascend.ScalarKArg _ pt) = cType pt
wrapperParamType (Ascend.MemKArg _ _) = "void*"

cType :: PrimType -> String
cType (IntType Int8) = "int8_t"
cType (IntType Int16) = "int16_t"
cType (IntType Int32) = "int32_t"
cType (IntType Int64) = "int64_t"
cType (FloatType Float16) = "half"
cType (FloatType Float32) = "float"
cType (FloatType Float64) = "double"
cType Bool = "uint8_t"
cType Unit = "uint8_t"

-- | Scalar fallback code generation.  This emitter supports arbitrary
-- imperative kernel code by executing it sequentially on one Vector
-- core, using direct scalar global-memory accesses.  It is used when
-- the vectorised planner cannot prove that a kernel fits its subset.
compileScalarKernel :: S.Set Name -> Ascend.Kernel -> KernelPlan
compileScalarKernel deviceFuns kernel =
  KernelPlan
    { planKernelName = Ascend.kernelName kernel,
      planUBBytesPerElem = 1,
      planTileAlign = 1,
      planNumInputQueues = 0,
      planNumOutputQueues = 0,
      planNumTempSlots = 0,
      planUsesUB = False,
      planSingleBlock = True,
      planFailures = M.fromList (zip [(0 :: Int) ..] (Ascend.kernelFailures kernel)),
      planSource = renderScalarSource deviceFuns kernel
    }

constDim :: SubExp -> Maybe Integer
constDim (Constant (IntValue v)) = Just $ case v of
  Int8Value k -> toInteger k
  Int16Value k -> toInteger k
  Int32Value k -> toInteger k
  Int64Value k -> toInteger k
constDim _ = Nothing

scalarName :: Ascend.Kernel -> VName -> String
scalarName kernel v
  | v == Ascend.kernelFlat kernel = "flat_i"
  | Just (i, _) <- M.lookup v (scalarArgMap kernel) = "arg" ++ show i
  | otherwise = localIdent v

memName :: Ascend.Kernel -> VName -> String
memName kernel v
  | Just (i, _) <- M.lookup v (memArgMap kernel) = "mem" ++ show i
  | otherwise = localIdent v

renderScalarSource :: S.Set Name -> Ascend.Kernel -> T.Text
renderScalarSource deviceFuns kernel =
  T.unlines $
    map T.pack $
      concat
        [ scalarHeader,
          scalarKernelFun deviceFuns kernel,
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
scalarPrelude = T.unpack backendsAscendPreludeH

scalarKernelFun :: S.Set Name -> Ascend.Kernel -> [String]
scalarKernelFun deviceFuns kernel =
  [ "extern \"C\" __global__ __aicore__ void "
      ++ T.unpack (zEncodeText $ prettyText (Ascend.kernelName kernel))
      ++ "("
      ++ intercalate ", " (scalarKernelParams kernel)
      ++ ") {",
    "  KERNEL_TASK_TYPE_DEFAULT(KERNEL_TYPE_AIV_ONLY);",
    "  if (GetBlockIdx() != 0) { return; }",
    "  TPipe futhark_math_pipe;",
    "  TBuf<TPosition::VECCALC> futhark_math_tbuf;",
    "  futhark_math_pipe.InitBuffer(futhark_math_tbuf, 1024);",
    "  LocalTensor<float> futhark_math_a = futhark_math_tbuf.Get<float>();",
    "  LocalTensor<float> futhark_math_b = futhark_math_a[8];",
    "  LocalTensor<float> futhark_math_c = futhark_math_a[16];"
  ]
    ++ scalarBodyLines deviceFuns kernel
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

scalarBodyLines :: S.Set Name -> Ascend.Kernel -> [String]
scalarBodyLines deviceFuns kernel =
  let body_lines = evalState (renderScalarCode deviceFuns kernel Nothing 0 (Ascend.kernelBody kernel)) 0
   in case Ascend.kernelKind kernel of
        Ascend.BatchKernel -> body_lines
        Ascend.ElementKernel ->
          [ "  for (int64_t flat_i = 0; flat_i < n; flat_i++) {"
          ]
            ++ map ("  " ++) body_lines
            ++ ["  }"]

renderScalarCode ::
  S.Set Name ->
  Ascend.Kernel ->
  Maybe PrimType ->
  Int ->
  Code op ->
  State Int [String]
renderScalarCode deviceFuns kernel mret depth = go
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
      body_lines <- renderScalarCode deviceFuns kernel mret (depth + 1) body
      let it = primExpType bound
          iv = scalarName kernel i
      pure $
        [ "  for (volatile "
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
      body_lines <- renderScalarCode deviceFuns kernel mret (depth + 1) body
      pure $
        ["  while (" ++ scalarExp kernel (untyped cond) ++ ") {"]
          ++ map ("  " ++) body_lines
          ++ ["  }"]
    go (If cond t f) = do
      t_lines <- renderScalarCode deviceFuns kernel mret (depth + 1) t
      f_lines <- renderScalarCode deviceFuns kernel mret (depth + 1) f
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
      | ScalarSpace dims pt <- space =
          case mapM constDim dims of
            Just ds ->
              let n = max 1 (product ds)
                  storage = localIdent v ++ "_storage"
               in pure
                    [ "  " ++ cType pt ++ " " ++ storage ++ "[" ++ show n ++ "];",
                      "  " ++ cType pt ++ "* " ++ localIdent v ++ " = " ++ storage ++ ";"
                    ]
            Nothing ->
              compilerLimitationS
                "Ascend scalar kernel does not yet support dynamically sized kernel-local arrays."
      | space == Space "device" =
          pure ["  GM_ADDR " ++ localIdent v ++ " = 0;"]
      | otherwise =
          compilerLimitationS $
            "Ascend scalar kernel has unsupported kernel-local memory space "
              ++ prettyString space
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
      pure $ renderScalarAssert kernel mret idx cond msg locs
    go (OnFailure body _) = go body
    go (DebugPrint _ _) = pure []
    go (TracePrint _) = pure []
    go (Call dests fname args)
      | fname `S.member` deviceFuns = do
          let argStrs = map (kernelCallArg kernel) args
              dstStrs = map (scalarName kernel) dests
              allArgs = argStrs ++ dstStrs ++ ["failure_flag", "failure_args"]
              call =
                "  " ++ deviceFunName fname ++ "(" ++ intercalate ", " allArgs
                  ++ ");"
          pure
            [ call,
              "  if (((__gm__ int32_t*)failure_flag)[0] >= 0) { "
                ++ failReturn mret
                ++ " }"
            ]
      | [dst] <- dests =
          case scalarCall kernel fname args of
            Just expr ->
              pure ["  " ++ scalarName kernel dst ++ " = " ++ expr ++ ";"]
            Nothing ->
              compilerLimitationS $
                "Ascend scalar kernel does not support device call "
                  ++ T.unpack (prettyText fname)
                  ++ " yet."
      | otherwise =
          compilerLimitationS $
            "Ascend scalar kernel does not support multi-result device call "
              ++ T.unpack (prettyText fname)
              ++ " yet."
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
  Maybe PrimType ->
  Int ->
  Exp ->
  ErrorMsg Exp ->
  (Loc, [Loc]) ->
  [String]
renderScalarAssert kernel mret idx cond (ErrorMsg parts) _locs =
  ["  if (!(" ++ scalarExp kernel cond ++ ")) {"]
    ++ concatMap onVal (zip [(0 :: Int) ..] [e | ErrorVal _ e <- parts])
    ++ [ "    ((__gm__ int32_t*)failure_flag)[0] = " ++ show idx ++ ";",
         "    " ++ failReturn mret,
         "  }"
       ]
  where
    onVal (i, e) =
      [ "    ((__gm__ int64_t*)failure_args)[" ++ show i ++ "] = (int64_t)("
          ++ scalarExp kernel e ++ ");"
      ]

codeFailures :: Code op -> [Ascend.KernelFailure]
codeFailures = go
  where
    go (Assert _ msg (loc, locs)) =
      [ Ascend.KernelFailure msg $
          T.unpack $ prettyStacktrace 0 $ map locText (loc : locs)
      ]
    go (x :>>: y) = go x ++ go y
    go (For _ _ c) = go c
    go (While _ c) = go c
    go (If _ x y) = go x ++ go y
    go (OnFailure x y) = go x ++ go y
    go _ = []

failReturn :: Maybe PrimType -> String
failReturn Nothing = "return;"
failReturn (Just pt) = "return " ++ zeroValue pt ++ ";"

zeroValue :: PrimType -> String
zeroValue (FloatType Float16) = "futhark_half_from_bits(0)"
zeroValue (FloatType Float32) = "0.0f"
zeroValue (FloatType Float64) = "0.0"
zeroValue (IntType Int8) = "((int8_t)0)"
zeroValue (IntType Int16) = "((int16_t)0)"
zeroValue (IntType Int32) = "((int32_t)0)"
zeroValue (IntType Int64) = "((int64_t)0)"
zeroValue Bool = "((uint8_t)0)"
zeroValue Unit = "((uint8_t)0)"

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
  FloatValue (Float16Value h) -> "((half)(" ++ renderFloat32Scalar (fromHalf h) ++ "))"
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
  FAdd Float16 -> "futhark_f2h(futhark_h2f(" ++ x ++ ") + futhark_h2f(" ++ y ++ "))"
  FSub Float16 -> "futhark_f2h(futhark_h2f(" ++ x ++ ") - futhark_h2f(" ++ y ++ "))"
  FMul Float16 -> "futhark_f2h(futhark_h2f(" ++ x ++ ") * futhark_h2f(" ++ y ++ "))"
  FDiv Float16 -> "futhark_f2h(futhark_h2f(" ++ x ++ ") / futhark_h2f(" ++ y ++ "))"
  FMod Float16 -> "futhark_f2h(futhark_fmodf32(futhark_math_a, futhark_math_b, futhark_math_c, futhark_h2f(" ++ x ++ "), futhark_h2f(" ++ y ++ ")))"
  FAdd _ -> "(" ++ x ++ " + " ++ y ++ ")"
  FSub _ -> "(" ++ x ++ " - " ++ y ++ ")"
  FMul _ -> "(" ++ x ++ " * " ++ y ++ ")"
  FDiv _ -> "(" ++ x ++ " / " ++ y ++ ")"
  FMod _ -> "futhark_fmodf32(futhark_math_a, futhark_math_b, futhark_math_c, " ++ x ++ ", " ++ y ++ ")"
  SDiv _ _ -> "futhark_sdiv(" ++ x ++ ", " ++ y ++ ")"
  SCeilDiv _ _ -> "futhark_sceildiv(" ++ x ++ ", " ++ y ++ ")"
  SQuot _ _ -> "(" ++ x ++ " / " ++ y ++ ")"
  SRem _ _ -> "(" ++ x ++ " % " ++ y ++ ")"
  SMod _ _ -> "futhark_smod(" ++ x ++ ", " ++ y ++ ")"
  UDiv it _ -> "((" ++ uType it ++ ")(" ++ x ++ ") / (" ++ uType it ++ ")(" ++ y ++ "))"
  UCeilDiv it _ -> "futhark_uceildiv((" ++ uType it ++ ")(" ++ x ++ "), (" ++ uType it ++ ")(" ++ y ++ "))"
  UMod it _ -> "((" ++ uType it ++ ")(" ++ x ++ ") % (" ++ uType it ++ ")(" ++ y ++ "))"
  FPow Float16 -> "futhark_f2h(futhark_pow32(futhark_math_a, futhark_math_b, futhark_math_c, futhark_h2f(" ++ x ++ "), futhark_h2f(" ++ y ++ ")))"
  FPow _ -> "futhark_pow32(futhark_math_a, futhark_math_b, futhark_math_c, " ++ x ++ ", " ++ y ++ ")"
  SPow _ -> "futhark_spow(" ++ x ++ ", " ++ y ++ ")"
  UPow it ->
    "((" ++ cType (IntType it) ++ ")futhark_upow((" ++ uType it ++ ")("
      ++ x ++ "), (" ++ uType it ++ ")(" ++ y ++ ")))"
  And _ -> "(" ++ x ++ " & " ++ y ++ ")"
  Or _ -> "(" ++ x ++ " | " ++ y ++ ")"
  Xor _ -> "(" ++ x ++ " ^ " ++ y ++ ")"
  Shl it -> "((" ++ cType (IntType it) ++ ")((" ++ uType it ++ ")(" ++ x ++ ") << ((" ++ y ++ ") & " ++ show (intWidth it - 1) ++ ")))"
  LShr it -> "((" ++ uType it ++ ")(" ++ x ++ ") >> ((" ++ y ++ ") & " ++ show (intWidth it - 1) ++ "))"
  AShr it -> "(" ++ x ++ " >> ((" ++ y ++ ") & " ++ show (intWidth it - 1) ++ "))"
  LogAnd -> "(" ++ x ++ " && " ++ y ++ ")"
  LogOr -> "(" ++ x ++ " || " ++ y ++ ")"
  SMin _ -> "futhark_smin(" ++ x ++ ", " ++ y ++ ")"
  SMax _ -> "futhark_smax(" ++ x ++ ", " ++ y ++ ")"
  UMin it -> "futhark_umin((" ++ uType it ++ ")(" ++ x ++ "), (" ++ uType it ++ ")(" ++ y ++ "))"
  UMax it -> "futhark_umax((" ++ uType it ++ ")(" ++ x ++ "), (" ++ uType it ++ ")(" ++ y ++ "))"
  FMin Float16 -> "futhark_f2h(futhark_fmin32(futhark_h2f(" ++ x ++ "), futhark_h2f(" ++ y ++ ")))"
  FMin _ -> "futhark_fmin32(" ++ x ++ ", " ++ y ++ ")"
  FMax Float16 -> "futhark_f2h(futhark_fmax32(futhark_h2f(" ++ x ++ "), futhark_h2f(" ++ y ++ ")))"
  FMax _ -> "futhark_fmax32(" ++ x ++ ", " ++ y ++ ")"

intBits :: IntType -> String
intBits Int8 = "8"
intBits Int16 = "16"
intBits Int32 = "32"
intBits Int64 = "64"

uType :: IntType -> String
uType it = "uint" ++ intBits it ++ "_t"

intWidth :: IntType -> Int
intWidth Int8 = 8
intWidth Int16 = 16
intWidth Int32 = 32
intWidth Int64 = 64

scalarCmpOp :: CmpOp -> String -> String -> String
scalarCmpOp op x y = case op of
  CmpEq (FloatType Float16) -> "(futhark_h2f(" ++ x ++ ") == futhark_h2f(" ++ y ++ "))"
  CmpEq _ -> "(" ++ x ++ " == " ++ y ++ ")"
  CmpUlt it -> "((" ++ uType it ++ ")(" ++ x ++ ") < (" ++ uType it ++ ")(" ++ y ++ "))"
  CmpUle it -> "((" ++ uType it ++ ")(" ++ x ++ ") <= (" ++ uType it ++ ")(" ++ y ++ "))"
  CmpSlt _ -> "(" ++ x ++ " < " ++ y ++ ")"
  CmpSle _ -> "(" ++ x ++ " <= " ++ y ++ ")"
  FCmpLt Float16 -> "(futhark_h2f(" ++ x ++ ") < futhark_h2f(" ++ y ++ "))"
  FCmpLt _ -> "(" ++ x ++ " < " ++ y ++ ")"
  FCmpLe Float16 -> "(futhark_h2f(" ++ x ++ ") <= futhark_h2f(" ++ y ++ "))"
  FCmpLe _ -> "(" ++ x ++ " <= " ++ y ++ ")"
  CmpLlt -> "(!(" ++ x ++ ") && (" ++ y ++ "))"
  CmpLle -> "(!(" ++ x ++ ") || (" ++ y ++ "))"

scalarUnOp :: UnOp -> String -> String
scalarUnOp op x = case op of
  Neg Bool -> "(!" ++ x ++ ")"
  Neg Unit -> "((uint8_t)0)"
  Neg (IntType it) ->
    "(" ++ cType (IntType it) ++ ")((0 - (" ++ uType it ++ ")(" ++ x ++ ")))"
  Neg (FloatType Float16) -> "futhark_f2h(-futhark_h2f(" ++ x ++ "))"
  Neg (FloatType _) -> "(-" ++ x ++ ")"
  Complement _ -> "(~" ++ x ++ ")"
  Abs it ->
    "((" ++ x ++ ") < 0 ? (" ++ cType (IntType it) ++ ")((0 - (" ++ uType it ++ ")(" ++ x ++ "))) : (" ++ x ++ "))"
  FAbs Float16 -> "futhark_f2h(futhark_fabs32(futhark_h2f(" ++ x ++ ")))"
  FAbs _ -> "futhark_fabs32(" ++ x ++ ")"
  SSignum _ -> "((" ++ x ++ " > 0 ? 1 : 0) - (" ++ x ++ " < 0 ? 1 : 0))"
  USignum _ -> "((" ++ x ++ " != 0) ? 1 : 0)"
  FSignum Float16 -> "futhark_f2h(futhark_sign32(futhark_math_a, futhark_math_b, futhark_h2f(" ++ x ++ ")))"
  FSignum _ -> "futhark_sign32(futhark_math_a, futhark_math_b, " ++ x ++ ")"

kernelCallArg :: Ascend.Kernel -> Arg -> String
kernelCallArg kernel (ExpArg e) = scalarExp kernel e
kernelCallArg kernel (MemArg v) = "(GM_ADDR)" ++ memName kernel v

scalarCall :: Ascend.Kernel -> Name -> [Arg] -> Maybe String
scalarCall kernel fname args =
  case mapM scalarArg args of
    Just as -> case mkName rawName as of
      Just r -> Just r
      Nothing ->
        if "16" `isSuffixOf` rawName
          then mkF16 rawName as
          else Nothing
    Nothing -> Nothing
  where
    scalarArg (ExpArg e) = Just (scalarExp kernel e)
    scalarArg (MemArg _) = Nothing
    rawName = T.unpack (prettyText fname)
    ucall api x = api ++ "(futhark_math_a, futhark_math_b, " ++ x ++ ")"
    unaryF32 = [("sin32", "futhark_sin32"), ("cos32", "futhark_cos32"), ("tan32", "futhark_tan32"),
      ("sinh32", "futhark_sinh32"), ("cosh32", "futhark_cosh32"), ("tanh32", "futhark_tanh32"),
      ("asin32", "futhark_asin32"), ("acos32", "futhark_acos32"), ("atan32", "futhark_atan32"),
      ("asinh32", "futhark_asinh32"), ("acosh32", "futhark_acosh32"), ("atanh32", "futhark_atanh32"),
      ("exp32", "futhark_exp32"), ("exp2_32", "futhark_exp2_32"),
      ("log32", "futhark_log32"), ("log2_32", "futhark_log2_32"), ("log10_32", "futhark_log10_32"),
      ("log1p_32", "futhark_log1p_32"), ("floor32", "futhark_floor32"), ("ceil32", "futhark_ceil32"),
      ("round32", "futhark_round32"), ("trunc32", "futhark_trunc32"),
      ("erf32", "futhark_erf32"), ("erfc32", "futhark_erfc32"), ("lgamma32", "futhark_lgamma32"),
      ("gamma32", "futhark_gamma32"), ("sinpi32", "futhark_sinpi32"), ("cospi32", "futhark_cospi32"),
      ("tanpi32", "futhark_tanpi32"), ("asinpi32", "futhark_asinpi32"), ("acospi32", "futhark_acospi32"),
      ("atanpi32", "futhark_atanpi32")]
    mkName name as = case (name, as) of
      ("popc8", [x]) -> Just ("futhark_popc32((uint32_t)((uint8_t)(" ++ x ++ ")))")
      ("popc16", [x]) -> Just ("futhark_popc32((uint32_t)((uint16_t)(" ++ x ++ ")))")
      ("popc32", [x]) -> Just ("futhark_popc32((uint32_t)(" ++ x ++ "))")
      ("popc64", [x]) -> Just ("futhark_popc64((uint64_t)(" ++ x ++ "))")
      ("clz8", [x]) -> Just ("futhark_clz32((uint32_t)((uint8_t)(" ++ x ++ ")), 8)")
      ("clz16", [x]) -> Just ("futhark_clz32((uint32_t)((uint16_t)(" ++ x ++ ")), 16)")
      ("clz32", [x]) -> Just ("futhark_clz32((uint32_t)(" ++ x ++ "), 32)")
      ("clz64", [x]) -> Just ("futhark_clz64((uint64_t)(" ++ x ++ "))")
      ("ctz8", [x]) -> Just ("futhark_ctz32((uint32_t)((uint8_t)(" ++ x ++ ")), 8)")
      ("ctz16", [x]) -> Just ("futhark_ctz32((uint32_t)((uint16_t)(" ++ x ++ ")), 16)")
      ("ctz32", [x]) -> Just ("futhark_ctz32((uint32_t)(" ++ x ++ "), 32)")
      ("ctz64", [x]) -> Just ("futhark_ctz64((uint64_t)(" ++ x ++ "))")
      ("umul_hi8", [x, y]) -> Just ("(int32_t)(((uint32_t)((uint8_t)(" ++ x ++ ")) * (uint32_t)((uint8_t)(" ++ y ++ "))) >> 8)")
      ("umul_hi16", [x, y]) -> Just ("(int32_t)(((uint32_t)((uint16_t)(" ++ x ++ ")) * (uint32_t)((uint16_t)(" ++ y ++ "))) >> 16)")
      ("umul_hi32", [x, y]) -> Just ("futhark_umul_hi32((uint32_t)(" ++ x ++ "), (uint32_t)(" ++ y ++ "))")
      ("umul_hi64", [x, y]) -> Just ("futhark_umul_hi64((uint64_t)(" ++ x ++ "), (uint64_t)(" ++ y ++ "))")
      ("smul_hi8", [x, y]) -> Just ("(int32_t)(((int32_t)(int8_t)(" ++ x ++ ") * (int32_t)(int8_t)(" ++ y ++ ")) >> 8)")
      ("smul_hi16", [x, y]) -> Just ("(int32_t)(((int32_t)(int16_t)(" ++ x ++ ") * (int32_t)(int16_t)(" ++ y ++ ")) >> 16)")
      ("smul_hi32", [x, y]) -> Just ("futhark_smul_hi32((int32_t)(" ++ x ++ "), (int32_t)(" ++ y ++ "))")
      ("smul_hi64", [x, y]) -> Just ("futhark_smul_hi64((int64_t)(" ++ x ++ "), (int64_t)(" ++ y ++ "))")
      ("umad_hi8", [x, y, z]) -> Just ("(int8_t)((uint8_t)(((uint32_t)((uint8_t)(" ++ x ++ ")) * (uint32_t)((uint8_t)(" ++ y ++ ")) >> 8) + (uint32_t)((uint8_t)(" ++ z ++ "))))")
      ("umad_hi16", [x, y, z]) -> Just ("(int16_t)((uint16_t)(((uint32_t)((uint16_t)(" ++ x ++ ")) * (uint32_t)((uint16_t)(" ++ y ++ ")) >> 16) + (uint32_t)((uint16_t)(" ++ z ++ "))))")
      ("umad_hi32", [x, y, z]) -> Just ("(int32_t)((uint32_t)(futhark_umul_hi32((uint32_t)(" ++ x ++ "), (uint32_t)(" ++ y ++ "))) + (uint32_t)(" ++ z ++ "))")
      ("umad_hi64", [x, y, z]) -> Just ("(int64_t)((uint64_t)(futhark_umul_hi64((uint64_t)(" ++ x ++ "), (uint64_t)(" ++ y ++ "))) + (uint64_t)(" ++ z ++ "))")
      ("smad_hi8", [x, y, z]) -> Just ("(int8_t)(((int32_t)(int8_t)(" ++ x ++ ") * (int32_t)(int8_t)(" ++ y ++ ") >> 8) + (int32_t)(int8_t)(" ++ z ++ "))")
      ("smad_hi16", [x, y, z]) -> Just ("(int16_t)(((int32_t)(int16_t)(" ++ x ++ ") * (int32_t)(int16_t)(" ++ y ++ ") >> 16) + (int32_t)(int16_t)(" ++ z ++ "))")
      ("smad_hi32", [x, y, z]) -> Just ("(int32_t)(futhark_smul_hi32((int32_t)(" ++ x ++ "), (int32_t)(" ++ y ++ ")) + (int32_t)(" ++ z ++ "))")
      ("smad_hi64", [x, y, z]) -> Just ("(int64_t)(futhark_smul_hi64((int64_t)(" ++ x ++ "), (int64_t)(" ++ y ++ ")) + (int64_t)(" ++ z ++ "))")
      ("sqrt32", [x]) -> Just ("futhark_sqrt32(" ++ x ++ ")")
      ("rsqrt32", [x]) -> Just ("futhark_rsqrt32(" ++ x ++ ")")
      ("fabs32", [x]) -> Just ("futhark_fabs32(" ++ x ++ ")")
      ("isinf32", [x]) -> Just ("futhark_isinf32(" ++ x ++ ")")
      ("isnan32", [x]) -> Just ("futhark_isnan32(" ++ x ++ ")")
      ("sign32", [x]) -> Just (ucall "futhark_sign32" x)
      ("cbrt32", [x]) -> Just ("futhark_cbrt32(futhark_math_a, futhark_math_b, futhark_math_c, " ++ x ++ ")")
      ("nextafter32", [x, y]) -> Just ("futhark_nextafter32(" ++ x ++ ", " ++ y ++ ")")
      ("copysign32", [x, y]) -> Just ("futhark_copysign32(" ++ x ++ ", " ++ y ++ ")")
      ("hypot32", [x, y]) -> Just ("futhark_hypot32(" ++ x ++ ", " ++ y ++ ")")
      ("ldexp32", [x, y]) -> Just ("futhark_ldexp32(" ++ x ++ ", (int32_t)(" ++ y ++ "))")
      ("atan2_32", [x, y]) -> Just (bpair "futhark_atan2_32" x y)
      ("atan2pi_32", [x, y]) -> Just (bpair "futhark_atan2pi_32" x y)
      ("lerp32", [x, y, z]) -> Just ("futhark_lerp32(" ++ x ++ ", " ++ y ++ ", " ++ z ++ ")")
      ("mad32", [x, y, z]) -> Just ("((" ++ x ++ ") * (" ++ y ++ ") + (" ++ z ++ "))")
      ("fma32", [x, y, z]) -> Just ("((" ++ x ++ ") * (" ++ y ++ ") + (" ++ z ++ "))")
      (_, [x]) -> case lookup name unaryF32 of
        Just api -> Just (ucall api x)
        Nothing -> Nothing
      (n, [c, x, y])
        | Just ty <- stripPrefix "cond_" n ->
            Just $ case ty of
              "f16" ->
                "futhark_f2h((" ++ c ++ ") ? futhark_h2f(" ++ x
                  ++ ") : futhark_h2f(" ++ y ++ "))"
              _ -> "((" ++ c ++ ") ? (" ++ x ++ ") : (" ++ y ++ "))"
      _ -> Nothing
    bpair api x y = api ++ "(futhark_math_a, futhark_math_b, " ++ x ++ ", " ++ y ++ ")"
    mkF16 name as = case (name, as) of
      ("nextafter16", [x, y]) -> Just ("futhark_nextafter16(" ++ x ++ ", " ++ y ++ ")")
      ("copysign16", [x, y]) -> Just ("futhark_copysign16(" ++ x ++ ", " ++ y ++ ")")
      ("isinf16", [x]) -> Just ("futhark_isinf16(" ++ x ++ ")")
      ("isnan16", [x]) -> Just ("futhark_isnan16(" ++ x ++ ")")
      ("ldexp16", [x, y]) -> Just ("futhark_f2h(futhark_ldexp32(futhark_h2f(" ++ x ++ "), (int32_t)(" ++ y ++ ")))")
      _ ->
        let name32 = take (length name - 2) name ++ "32"
         in if name32 == "" then Nothing else
              fmap
                (\e -> "futhark_f2h(" ++ e ++ ")")
                (mkName name32 (map (\x -> "futhark_h2f(" ++ x ++ ")") as))

deviceFunName :: Name -> String
deviceFunName name = "futhark_dev_" ++ zEncodeTextString (prettyText name)

renderDeviceFunction ::
  S.Set Name ->
  Int ->
  Name ->
  Ascend.FunctionT Ascend.HostOp ->
  (String, [String], [(Int, Ascend.KernelFailure)])
renderDeviceFunction deviceFuns base name fn =
  checkPrimTypes
    ( [ pt
        | Ascend.ScalarParam _ pt <- Ascend.functionInput fn
      ]
        ++ [ pt
             | Ascend.ScalarParam _ pt <- Ascend.functionOutput fn
           ]
        ++ codeTypes (Ascend.functionBody fn)
    )
    `seq` case functionOutputs of
    Just outs ->
      let inputs = Ascend.functionInput fn
          kargs = map paramToKArg inputs
          dummyFlat = VName (nameFromString "futhark_dev_unused") (-1)
          pseudoKernel =
            Ascend.Kernel
              { Ascend.kernelName = name,
                Ascend.kernelKind = Ascend.ElementKernel,
                Ascend.kernelElements = TPrimExp (ValueExp (IntValue (Int64Value 0))),
                Ascend.kernelFlat = dummyFlat,
                Ascend.kernelArgs = kargs,
                Ascend.kernelFailures = [],
                Ascend.kernelBody = Ascend.Skip
              }
          input_params =
            [ case arg of
                Ascend.ScalarKArg _ pt -> cType pt ++ " " ++ argParamName arg i
                Ascend.MemKArg {} -> "GM_ADDR " ++ argParamName arg i
              | (i, arg) <- zip [(0 :: Int) ..] kargs
            ]
          output_params =
            [ cType pt ++ " &out" ++ show i
              | (i, (_, pt)) <- zip [(0 :: Int) ..] outs
            ]
          params =
            input_params
              ++ output_params
              ++ ["GM_ADDR failure_flag", "GM_ADDR failure_args"]
          bodyLines =
            evalState
              ( renderScalarCode
                  deviceFuns
                  pseudoKernel
                  Nothing
                  0
                  (Ascend.functionBody fn)
              )
              base
          failures =
            [ (base + i, failure)
              | (i, failure) <-
                  zip [(0 :: Int) ..] $
                    codeFailures (Ascend.functionBody fn)
            ]
          decls =
            [ "  " ++ cType pt ++ " " ++ localIdent outv ++ ";"
              | (outv, pt) <- outs
            ]
          out_assigns =
            [ "  out" ++ show i ++ " = " ++ localIdent outv ++ ";"
              | (i, (outv, _)) <- zip [(0 :: Int) ..] outs
            ]
          proto =
            "__aicore__ inline void "
              ++ deviceFunName name
              ++ "("
              ++ intercalate ", " params
              ++ ");"
          math_setup =
            [ "  TPipe futhark_math_pipe;",
              "  TBuf<TPosition::VECCALC> futhark_math_tbuf;",
              "  futhark_math_pipe.InitBuffer(futhark_math_tbuf, 1024);",
              "  LocalTensor<float> futhark_math_a = futhark_math_tbuf.Get<float>();",
              "  LocalTensor<float> futhark_math_b = futhark_math_a[8];",
              "  LocalTensor<float> futhark_math_c = futhark_math_a[16];"
            ]
          def_lines =
            [ "__aicore__ inline void "
                ++ deviceFunName name
                ++ "("
                ++ intercalate ", " params
                ++ ") {"
            ]
              ++ math_setup
              ++ decls
              ++ bodyLines
              ++ out_assigns
              ++ ["}"]
       in (proto, def_lines, failures)
    Nothing ->
      compilerLimitationS
        "Ascend backend supports only scalar device function results."
  where
    functionOutputs =
      case Ascend.functionOutput fn of
        [] -> Just []
        outs
          | all isScalar outs ->
              Just
                [ (outv, pt)
                  | Ascend.ScalarParam outv pt <- outs
                ]
          | otherwise -> Nothing
    isScalar (Ascend.ScalarParam {}) = True
    isScalar (Ascend.MemParam {}) = False
    paramToKArg (Ascend.ScalarParam v pt) = Ascend.ScalarKArg v pt
    paramToKArg (Ascend.MemParam v sp) = Ascend.MemKArg v sp

scalarConvOp :: ConvOp -> String -> String
scalarConvOp op x = case op of
  ZExt t0 t1 -> "((" ++ cType (IntType t1) ++ ")((" ++ uType t0 ++ ")(" ++ x ++ ")))"
  SExt _ t1 -> "((" ++ cType (IntType t1) ++ ")(" ++ x ++ "))"
  FPConv Float16 Float16 -> x
  FPConv Float16 Float32 -> "((float)(" ++ x ++ "))"
  FPConv Float32 Float16 -> "((half)(" ++ x ++ "))"
  FPConv _ t1 -> "((" ++ cType (FloatType t1) ++ ")(" ++ x ++ "))"
  FPToUI Float16 t -> "futhark_fptoui" ++ intBits t ++ "(futhark_h2f(" ++ x ++ "))"
  FPToUI _ t -> "futhark_fptoui" ++ intBits t ++ "(" ++ x ++ ")"
  FPToSI Float16 t -> "((" ++ cType (IntType t) ++ ")futhark_fptosi64(futhark_h2f(" ++ x ++ ")))"
  FPToSI _ t -> "((" ++ cType (IntType t) ++ ")futhark_fptosi64(" ++ x ++ "))"
  UIToFP it Float16 -> "((half)futhark_uitofp" ++ intBits it ++ "(" ++ x ++ "))"
  UIToFP it _ -> "futhark_uitofp" ++ intBits it ++ "(" ++ x ++ ")"
  SIToFP _ Float16 -> "((half)((float)(" ++ x ++ ")))"
  SIToFP _ ft -> "((" ++ cFloatType ft ++ ")(" ++ x ++ "))"
  FPToBits Float16 -> "futhark_fptobits_f16_i16(" ++ x ++ ")"
  FPToBits _ -> "futhark_fptobits_f32_i32(" ++ x ++ ")"
  BitsToFP Float16 -> "futhark_bitstofp_i16_f16(" ++ x ++ ")"
  BitsToFP _ -> "futhark_bitstofp_i32_f32(" ++ x ++ ")"
  IToB _ -> "((" ++ x ++ ") != 0)"
  BToI t -> "((" ++ cType (IntType t) ++ ")((" ++ x ++ ") ? 1 : 0))"
  FToB Float16 -> "(futhark_h2f(" ++ x ++ ") != 0.0f)"
  FToB _ -> "((" ++ x ++ ") != 0)"
  BToF Float16 -> "((half)((" ++ x ++ ") ? 1.0f : 0.0f))"
  BToF _ -> "((" ++ x ++ ") ? 1.0f : 0.0f)"

cFloatType :: FloatType -> String
cFloatType Float16 = "half"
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
                 Ascend.ScalarKArg _ (FloatType Float16) ->
                   "(half)(" ++ wrapperParamName i arg ++ ")"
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
