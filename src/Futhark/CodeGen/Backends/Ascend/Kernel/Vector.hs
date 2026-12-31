-- | Vectorised Ascend C kernels: eligibility analysis, execution
-- planning, and source generation.
module Futhark.CodeGen.Backends.Ascend.Kernel.Vector
  ( VectorPlan,
    vectorUBBytesPerElem,
    planVectorKernel,
    renderVectorKernel,
  )
where

import Control.Monad (unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, execStateT, gets, modify)
import Data.List (intercalate)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Futhark.Analysis.PrimExp (PrimExp (..), primExpType)
import Futhark.CodeGen.Backends.Ascend.Kernel.Common
import Futhark.CodeGen.ImpCode
  ( Code (..),
    Count (..),
    Exp,
    Space (..),
    TExp,
    VName,
    untyped,
  )
import Futhark.CodeGen.ImpCode.Ascend qualified as Ascend
import Futhark.Error (compilerBugS)
import Futhark.Util.Pretty (prettyText)
import Language.Futhark.Primitive

data VectorPlan = VectorPlan
  { vpKernelState :: PlanState,
    vpReads :: [ReadPlan],
    vpWrites :: [WritePlan],
    vpVecOps :: [VecOp],
    vpUBBytesPerElem :: Int
  }

vectorUBBytesPerElem :: VectorPlan -> Int
vectorUBBytesPerElem = vpUBBytesPerElem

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
    rpBase :: String
  }
  deriving (Show)

data WritePlan = WritePlan
  { wpQueue :: Int,
    wpMem :: VName,
    wpMemIndex :: Int,
    wpBase :: String,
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

type PlanM = StateT PlanState (Either String)

limitation :: String -> PlanM a
limitation = lift . Left

liftEither :: Either String a -> PlanM a
liftEither = either (lift . Left) pure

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

varIdent :: Ascend.Kernel -> VName -> String
varIdent kernel v
  | Just flat <- elementFlat kernel, v == flat = "flat_i"
  | Just (i, _) <- M.lookup v (scalarArgMap kernel) = "arg" ++ show i
  | Just (i, _) <- M.lookup v (memArgMap kernel) = "mem" ++ show i
  | otherwise = localIdent v

planVectorKernel :: Ascend.Kernel -> Either String VectorPlan
planVectorKernel kernel = case Ascend.kernelKind kernel of
  Ascend.BatchKernel ->
    Left "Ascend vectorisation supports only element kernels."
  Ascend.ElementKernel flat -> do
    st <- execStateT (processCode kernel flat (Ascend.kernelBody kernel)) (initialPlanState kernel)
    let rplans = reverse (psReads st)
        wplans = reverse (psWrites st)
        vecops = reverse (psVecOps st)
    checkNoAliasing rplans wplans
    pure
      VectorPlan
        { vpKernelState = st,
          vpReads = rplans,
          vpWrites = wplans,
          vpVecOps = vecops,
          vpUBBytesPerElem =
            (psNumInputQueues st + psNumOutputQueues st + psNumTemps st) * 4
        }

processCode :: Ascend.Kernel -> VName -> Code Ascend.KernelOp -> PlanM ()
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
      limitation "Ascend backend does not yet support kernel operations in vector kernels."
    go (DeclareMem {}) =
      limitation "Ascend backend does not yet support kernel-local memory declarations."
    go (DeclareArray {}) =
      limitation "Ascend backend does not yet support kernel-local arrays."
    go (Allocate {}) =
      limitation "Ascend backend does not yet support kernel-local allocation."
    go (Free {}) =
      limitation "Ascend backend does not yet support kernel-local free."
    go (Copy {}) =
      limitation "Ascend backend does not yet support Copy inside kernels."
    go (SetMem {}) =
      limitation "Ascend backend does not yet support SetMem inside kernels."
    go (Call {}) =
      limitation "Ascend backend does not yet support device function calls in vector kernels."
    go (Assert {}) =
      limitation "Ascend backend does not yet support assertions inside vector kernels."
    go (OnFailure {}) =
      limitation "Ascend backend does not yet support OnFailure inside kernels."
    go (DebugPrint {}) = pure ()
    go (TracePrint _) =
      limitation "Ascend backend does not yet support trace printing inside kernels."
    go (GetUserParam {}) =
      limitation "Ascend backend does not yet support user parameters inside kernels."
    go (For {}) =
      limitation "Ascend backend does not yet support loops inside kernels."
    go (While {}) =
      limitation "Ascend backend does not yet support while loops inside kernels."
    go (If {}) =
      limitation "Ascend backend does not yet support branches inside kernels."

data ExprKind = KUniform | KIndex | KTensor
  deriving (Eq, Ord, Show)

classifyExp :: VName -> M.Map VName Sym -> Exp -> Either String ExprKind
classifyExp flat sym = go
  where
    go (LeafExp v _)
      | v == flat = Right KIndex
      | otherwise =
          case M.lookup v sym of
            Just (SymUniform _) -> Right KUniform
            Just (SymAffine {}) -> Right KIndex
            Just (SymTensor _) -> Right KTensor
            Nothing ->
              Left $
                "Ascend backend encountered an unbound scalar variable: "
                  ++ T.unpack (prettyText v)
    go (ValueExp _) = Right KUniform
    go (BinOpExp _ x y) = max <$> go x <*> go y
    go (CmpOpExp _ x y) = max <$> go x <*> go y
    go (UnOpExp _ x) = go x
    go (ConvOpExp _ x) = go x
    go (FunExp _ args _) = foldr (\x y -> max <$> go x <*> y) (Right KUniform) args

processSet ::
  Ascend.Kernel ->
  VName ->
  VName ->
  Exp ->
  PlanM ()
processSet kernel flat dst e = do
  sym <- gets psSym
  kind <- liftEither (classifyExp flat sym e)
  case kind of
    KUniform -> setUniform kernel dst e
    KIndex -> do
      a <- liftEither (analyzeAffine flat sym e)
      if affCoeff a == 0
        then setUniform kernel dst (affBase a)
        else case primExpType e of
          IntType _ ->
            modify $ \s ->
              s {psSym = M.insert dst (SymAffine (primExpType e) a) (psSym s)}
          pt ->
            limitation $
              "Ascend backend does not yet support index-dependent values of type "
                ++ T.unpack (prettyText pt)
    KTensor -> do
      unless (primExpType e == FloatType Float32) $
        limitation $
          "Ascend backend initially supports only f32 arithmetic inside kernels, not "
            ++ T.unpack (prettyText (primExpType e))
      op <- translateTensorExp kernel flat e
      case op of
        TensorOperand ref ->
          modify $ \s ->
            s {psSym = M.insert dst (SymTensor ref) (psSym s)}
        ScalarOperand _ ->
          limitation
            "Ascend backend produced a scalar operand for a tensor expression."

setUniform :: Ascend.Kernel -> VName -> Exp -> PlanM ()
setUniform kernel dst e = do
  let pt = primExpType e
  checkScalarType pt
  expr' <- liftEither (renderExpWith (varIdent kernel) e)
  modify $ \s ->
    s
      { psSym = M.insert dst (SymUniform pt) (psSym s),
        psUniformAssigns = psUniformAssigns s ++ [(dst, expr')]
      }

processRead ::
  Ascend.Kernel ->
  VName ->
  VName ->
  VName ->
  TExp Int64 ->
  PrimType ->
  Space ->
  PlanM ()
processRead kernel flat dst mem off pt space = do
  unless (space == Space "device") $
    limitation $
      "Ascend backend does not support kernel reads from space "
        ++ T.unpack (prettyText space)
  unless (pt == FloatType Float32) $
    limitation $
      "Ascend backend initially supports only f32 array reads, not "
        ++ T.unpack (prettyText pt)
  mem_idx <- case M.lookup mem (memArgMap kernel) of
    Just (i, _) -> pure i
    Nothing ->
      limitation $
        "Ascend backend read from non-argument memory " ++ T.unpack (prettyText mem)
  sym <- gets psSym
  a <- liftEither (analyzeAffine flat sym (untyped off))
  unless (affCoeff a == 1) $
    limitation $
      "Ascend backend initially requires unit-stride contiguous reads, got stride "
        ++ show (affCoeff a)
  base <- liftEither (renderExpWith (varIdent kernel) (affBase a))
  q <- gets psNumInputQueues
  when (q >= 8) $
    limitation
      "Ascend kernel requires more than eight input queue buffers."
  modify $ \s ->
    s
      { psNumInputQueues = q + 1,
        psReads = ReadPlan q mem mem_idx base : psReads s,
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
  PlanM ()
processWrite kernel flat mem off pt space e = do
  unless (space == Space "device") $
    limitation $
      "Ascend backend does not support kernel writes to space "
        ++ T.unpack (prettyText space)
  unless (pt == FloatType Float32) $
    limitation $
      "Ascend backend initially supports only f32 array writes, not "
        ++ T.unpack (prettyText pt)
  mem_idx <- case M.lookup mem (memArgMap kernel) of
    Just (i, _) -> pure i
    Nothing ->
      limitation $
        "Ascend backend write to non-argument memory " ++ T.unpack (prettyText mem)
  sym <- gets psSym
  a <- liftEither (analyzeAffine flat sym (untyped off))
  unless (affCoeff a == 1) $
    limitation $
      "Ascend backend initially requires unit-stride contiguous writes, got stride "
        ++ show (affCoeff a)
  base <- liftEither (renderExpWith (varIdent kernel) (affBase a))
  kind <- liftEither (classifyExp flat sym e)
  value <- case kind of
    KUniform -> ScalarOperand <$> liftEither (renderExpWith (varIdent kernel) e)
    KTensor -> translateTensorExp kernel flat e
    KIndex ->
      limitation
        "Ascend backend does not yet support index-dependent values in writes."
  q <- gets psNumOutputQueues
  when (q >= 8) $
    limitation
      "Ascend kernel requires more than eight output queue buffers."
  modify $ \s ->
    s
      { psNumOutputQueues = q + 1,
        psWrites = WritePlan q mem mem_idx base value : psWrites s
      }

translateTensorExp ::
  Ascend.Kernel ->
  VName ->
  Exp ->
  PlanM Operand
translateTensorExp kernel flat e = do
  sym <- gets psSym
  kind <- liftEither (classifyExp flat sym e)
  case kind of
    KUniform ->
      ScalarOperand <$> liftEither (renderExpWith (varIdent kernel) e)
    KIndex ->
      limitation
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
        limitation $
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

freshTemp :: PlanM Int
freshTemp = do
  n <- gets psNumTemps
  modify $ \s -> s {psNumTemps = n + 1}
  pure n

zeroExp :: Exp
zeroExp = ValueExp (IntValue (Int64Value 0))

analyzeAffine :: VName -> M.Map VName Sym -> Exp -> Either String Affine
analyzeAffine flat sym = go
  where
    go (LeafExp v pt)
      | v == flat = Right $ Affine 1 zeroExp
      | otherwise = case M.lookup v sym of
          Just (SymAffine _ a) -> Right a
          Just (SymUniform _) -> Right $ Affine 0 (LeafExp v pt)
          Just (SymTensor _) ->
            Left "Ascend backend found a tensor in a memory address expression."
          Nothing ->
            Left $
              "Ascend backend found unbound variable in address: "
                ++ T.unpack (prettyText v)
    go (ValueExp pv) = Right $ Affine 0 (ValueExp pv)
    go (BinOpExp op x y) = do
      a <- go x
      b <- go y
      let ca = affCoeff a
          cb = affCoeff b
          ba = affBase a
          bb = affBase b
      case op of
        Add it _ -> pure $ addAffine it a b
        Sub it _ -> pure $ subAffine it a b
        Mul _ _
          | ca == 0,
            cb == 0 ->
              pure $ Affine 0 (BinOpExp op ba bb)
          | Just k <- constInt bb -> pure $ scaleAffine (ca * k) a
          | Just k <- constInt ba -> pure $ scaleAffine k b
          | otherwise ->
              Left "Ascend backend requires constant strides in memory addresses."
        _
          | ca == 0,
            cb == 0 ->
              pure $ Affine 0 (BinOpExp op ba bb)
          | otherwise ->
              Left $
                "Ascend backend does not support index-dependent operation "
                  ++ show op
    go (UnOpExp op x) = do
      a <- go x
      case op of
        Neg (IntType it)
          | affCoeff a /= 0 ->
              pure $ Affine (-affCoeff a) (negBase it (affBase a))
        _
          | affCoeff a == 0 ->
              pure $ Affine 0 (UnOpExp op (affBase a))
          | otherwise ->
              Left "Ascend backend does not support index-dependent unary operations."
    go (CmpOpExp op x y) = do
      a <- go x
      b <- go y
      if affCoeff a == 0 && affCoeff b == 0
        then pure $ Affine 0 (CmpOpExp op (affBase a) (affBase b))
        else Left "Ascend backend does not support index-dependent comparisons."
    go (ConvOpExp op x) = do
      a <- go x
      if affCoeff a == 0
        then pure $ Affine 0 (ConvOpExp op (affBase a))
        else Left "Ascend backend does not support index-dependent conversions."
    go (FunExp _ _ _) =
      Left "Ascend backend does not support function calls in memory addresses."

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

checkScalarType :: PrimType -> PlanM ()
checkScalarType pt =
  case pt of
    FloatType Float64 ->
      limitation "Ascend backend does not support f64 values inside kernels."
    FloatType Float16 ->
      limitation "Ascend backend does not yet support f16 values inside kernels."
    _ -> pure ()

renderExpWith :: (VName -> String) -> Exp -> Either String String
renderExpWith var = go
  where
    go (LeafExp v _) = Right $ var v
    go (ValueExp pv) = Right $ renderPrimValue pv
    go (BinOpExp op x y) = do
      x' <- go x
      y' <- go y
      binOp op x' y'
    go (CmpOpExp op x y) = do
      x' <- go x
      y' <- go y
      cmpOp op x' y'
    go (UnOpExp op x) = do
      x' <- go x
      unOp op x'
    go (ConvOpExp op x) = do
      x' <- go x
      convOp op x'
    go (FunExp f _ _) =
      Left $
        "Ascend backend does not support function " ++ T.unpack f ++ " in kernels."

    binOp op = case op of
      Add {} -> bin "+"
      Sub {} -> bin "-"
      Mul {} -> bin "*"
      FAdd {} -> bin "+"
      FSub {} -> bin "-"
      FMul {} -> bin "*"
      FDiv {} -> bin "/"
      SDiv {} -> bin "/"
      SQuot {} -> bin "/"
      UDiv {} -> \x y -> wire ("((unsigned)" ++ x ++ " / (unsigned)" ++ y ++ ")")
      UCeilDiv {} ->
        \x y -> wire ("((unsigned)(" ++ x ++ " + " ++ y ++ " - 1) / (unsigned)" ++ y ++ ")")
      SCeilDiv {} ->
        \x y -> wire ("((" ++ x ++ " + " ++ y ++ " - 1) / " ++ y ++ ")")
      SRem {} -> bin "%"
      SMod {} ->
        \x y -> wire ("(((" ++ x ++ " % " ++ y ++ ") + " ++ y ++ ") % " ++ y ++ ")")
      UMod {} -> \x y -> wire ("((unsigned)" ++ x ++ " % (unsigned)" ++ y ++ ")")
      And {} -> bin "&"
      Or {} -> bin "|"
      Xor {} -> bin "^"
      Shl {} -> bin "<<"
      LShr {} -> \x y -> wire ("((unsigned)" ++ x ++ " >> " ++ y ++ ")")
      AShr {} -> bin ">>"
      LogAnd -> \x y -> wire ("(" ++ x ++ " && " ++ y ++ ")")
      LogOr -> \x y -> wire ("(" ++ x ++ " || " ++ y ++ ")")
      SMin _ -> minmax "<"
      SMax _ -> minmax ">"
      UMin _ -> minmax "<"
      UMax _ -> minmax ">"
      FMin _ -> minmax "<"
      FMax _ -> minmax ">"
      op' ->
        \_ _ ->
          Left $
            "Ascend backend cannot render uniform operation " ++ show op'
      where
        bin tok x y = Right $ "(" ++ x ++ " " ++ tok ++ " " ++ y ++ ")"
        minmax cmp x y =
          Right $
            "(("
              ++ x
              ++ ") "
              ++ cmp
              ++ " ("
              ++ y
              ++ ") ? ("
              ++ x
              ++ ") : ("
              ++ y
              ++ "))"
        wire = Right

    cmpOp op x y = case op of
      CmpEq _ -> Right $ "(" ++ x ++ " == " ++ y ++ ")"
      CmpUlt {} -> Right $ "((unsigned)" ++ x ++ " < (unsigned)" ++ y ++ ")"
      CmpUle {} -> Right $ "((unsigned)" ++ x ++ " <= (unsigned)" ++ y ++ ")"
      CmpSlt {} -> Right $ "(" ++ x ++ " < " ++ y ++ ")"
      CmpSle {} -> Right $ "(" ++ x ++ " <= " ++ y ++ ")"
      FCmpLt {} -> Right $ "(" ++ x ++ " < " ++ y ++ ")"
      FCmpLe {} -> Right $ "(" ++ x ++ " <= " ++ y ++ ")"
      CmpLlt -> Right $ "(!(" ++ x ++ ") && (" ++ y ++ "))"
      CmpLle -> Right $ "(!(" ++ x ++ ") || (" ++ y ++ "))"

    unOp op x = case op of
      Neg Bool -> Right $ "(!" ++ x ++ ")"
      Neg _ -> Right $ "(-" ++ x ++ ")"
      Complement _ -> Right $ "(~" ++ x ++ ")"
      Abs _ -> Right $ "abs(" ++ x ++ ")"
      FAbs _ -> Right $ "fabsf(" ++ x ++ ")"
      SSignum _ ->
        Right $
          "((" ++ x ++ " > 0 ? 1 : 0) - (" ++ x ++ " < 0 ? 1 : 0))"
      USignum _ ->
        Right $
          "((" ++ x ++ " > 0 ? 1 : 0) - (" ++ x ++ " < 0 ? 1 : 0) != 0)"
      FSignum _ ->
        Right $
          "(("
            ++ x
            ++ " > 0.0f ? 1.0f : 0.0f) - ("
            ++ x
            ++ " < 0.0f ? 1.0f : 0.0f))"

    convOp op x = case op of
      ZExt _ _ -> Right $ "((uint64_t)(" ++ x ++ "))"
      SExt _ _ -> Right $ "((int64_t)(" ++ x ++ "))"
      FPConv _ _ -> Right $ "((" ++ x ++ "))"
      FPToUI {} -> Right $ "((uint64_t)(" ++ x ++ "))"
      FPToSI {} -> Right $ "((int64_t)(" ++ x ++ "))"
      UIToFP {} -> Right $ "((float)(" ++ x ++ "))"
      SIToFP {} -> Right $ "((float)(" ++ x ++ "))"
      IToB {} -> Right $ "((" ++ x ++ ") != 0)"
      BToI {} -> Right $ "((" ++ x ++ ") ? 1 : 0)"
      op' ->
        Left $
          "Ascend backend cannot render conversion " ++ show op'

checkNoAliasing :: [ReadPlan] -> [WritePlan] -> Either String ()
checkNoAliasing rplans wplans
  | any (`elem` read_mems) write_mems =
      Left
        "Ascend backend does not yet support maps that read and write the same memory block."
  | length (S.toList write_set) /= length write_mems =
      Left
        "Ascend backend does not yet support multiple writes to the same memory block."
  | otherwise = Right ()
  where
    read_mems = map rpMem rplans
    write_mems = map wpMem wplans
    write_set = S.fromList write_mems

renderVectorKernel :: Ascend.Kernel -> VectorPlan -> T.Text
renderVectorKernel kernel vp =
  T.unlines $ map T.pack $ kernel_fun ++ renderLaunchWrapper kernel
  where
    st = vpKernelState vp
    rplans = vpReads vp
    wplans = vpWrites vp
    vecops = vpVecOps vp
    kernel_name = kernelIdent (Ascend.kernelName kernel)

    kernel_fun =
      [ "extern \"C\" __global__ __aicore__ void "
          ++ kernel_name
          ++ "("
          ++ intercalate ", " (kernelParams kernel)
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
        | (i, Ascend.MemKArg {}) <- zip [(0 :: Int) ..] (Ascend.kernelArgs kernel)
      ]

    memTensorDecl i =
      [ "  GlobalTensor<float> gm_" ++ show i ++ ";",
        "  gm_"
          ++ show i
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
      let locals = M.toList (psLocalTypes s)
          keep (v, _) =
            maybe True (v /=) (elementFlat k)
              && case M.lookup v (psSym s) of
                Just (SymUniform _) -> True
                _ -> False
       in filter keep locals

    uniformDecl (v, pt) = "  " ++ cType pt ++ " " ++ localIdent v ++ ";"
    uniformAssign (v, e) = "  " ++ localIdent v ++ " = " ++ e ++ ";"

    readBase (i, r) =
      [ "  const int64_t base_r" ++ show i ++ " = (int64_t)("
          ++ rpBase r
          ++ ");"
      ]

    writeBase (i, w) =
      [ "  const int64_t base_w" ++ show i ++ " = (int64_t)("
          ++ wpBase w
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
        compilerBugS
          "Ascend backend could not lower a vector operation to scalar/vector instructions."
      where
        scalarOp fn d t s =
          [ "    " ++ fn ++ " (t_" ++ show d ++ ", " ++ tensorName t ++ ", "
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
