-- | Validation and Ascend C code generation for logical kernels.
module Futhark.CodeGen.Backends.Ascend.Kernel
  ( KernelPlan (..),
    compileKernel,
    wrapperName,
    wrapperParamType,
    wrapperParamName,
  )
where

import Control.Monad
import Control.Monad.State.Strict
import Data.List (intercalate)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Futhark.Analysis.PrimExp (PrimExp (..), primExpType)
import Futhark.CodeGen.ImpCode
  ( Code (..),
    Exp,
    Space (..),
    TExp,
    TPrimExp (..),
    VName,
    baseTag,
    untyped,
  )
import Futhark.CodeGen.ImpCode.Ascend qualified as Ascend
import Futhark.Error
import Futhark.IR.GPU.Sizes
import Futhark.Util (zEncodeText)
import Futhark.Util.Pretty (prettyText)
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
    planSource :: T.Text
  }

compileKernel :: Ascend.Kernel -> KernelPlan
compileKernel kernel =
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
        "int64_t tile_len"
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
              "int64_t tile_len"
            ]
              ++ [ wrapperParamType arg ++ " " ++ wrapperParamName i arg
                   | (i, arg) <- kargs
                 ]
          call_args =
            [ "n",
              "tile_len"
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
