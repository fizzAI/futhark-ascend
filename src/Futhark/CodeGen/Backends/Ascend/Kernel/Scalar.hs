-- | Scalar Ascend C kernels and device helper functions.  This is the
-- complete fallback code generator for arbitrary imperative kernels.
module Futhark.CodeGen.Backends.Ascend.Kernel.Scalar
  ( renderScalarKernel,
    renderDeviceFunction,
  )
where

import Control.Monad.State.Strict
import Data.List (intercalate, isSuffixOf, stripPrefix)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Loc (Loc)
import Futhark.Analysis.PrimExp (PrimExp (..), primExpType)
import Futhark.CodeGen.Backends.Ascend.Kernel.Common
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
    VName,
    untyped,
  )
import Futhark.CodeGen.ImpCode.Ascend qualified as Ascend
import Futhark.Error (compilerLimitationS)
import Futhark.Util (zEncodeText)
import Futhark.Util.Pretty (prettyString, prettyText)
import Language.Futhark.Core (Name, locText, prettyStacktrace)
import Language.Futhark.Primitive

data ScalarContext = ScalarContext
  { scScalarArgs :: M.Map VName (Int, PrimType),
    scMemArgs :: M.Map VName (Int, Space),
    scFlat :: Maybe VName
  }

kernelContext :: Ascend.Kernel -> ScalarContext
kernelContext kernel =
  ScalarContext
    { scScalarArgs = scalarArgMap kernel,
      scMemArgs = memArgMap kernel,
      scFlat = elementFlat kernel
    }

functionContext :: Ascend.FunctionT Ascend.HostOp -> ScalarContext
functionContext fn =
  let inputs = Ascend.functionInput fn
   in ScalarContext
        { scScalarArgs =
            M.fromList
              [ (v, (i, pt))
                | (i, Ascend.ScalarParam v pt) <- zip [0 ..] inputs
              ],
          scMemArgs =
            M.fromList
              [ (v, (i, sp))
                | (i, Ascend.MemParam v sp) <- zip [0 ..] inputs
              ],
          scFlat = Nothing
        }

scalarName :: ScalarContext -> VName -> String
scalarName ctx v
  | Just flat <- scFlat ctx, v == flat = "flat_i"
  | Just (i, _) <- M.lookup v (scScalarArgs ctx) = "arg" ++ show i
  | otherwise = localIdent v

memName :: ScalarContext -> VName -> String
memName ctx v
  | Just (i, _) <- M.lookup v (scMemArgs ctx) = "mem" ++ show i
  | otherwise = localIdent v

data ScalarState = ScalarState
  { ssNextFailure :: Int,
    ssFailures :: [(Int, Ascend.KernelFailure)],
    ssNextLabel :: Int
  }

initialScalarState :: Int -> ScalarState
initialScalarState base = ScalarState base [] 0

type ScalarM = State ScalarState

recordFailure :: ErrorMsg Exp -> (Loc, [Loc]) -> ScalarM Int
recordFailure msg (loc, locs) = do
  idx <- gets ssNextFailure
  let failure =
        Ascend.KernelFailure msg $
          T.unpack $ prettyStacktrace 0 $ map locText (loc : locs)
  modify $ \s ->
    s
      { ssNextFailure = idx + 1,
        ssFailures = ssFailures s ++ [(idx, failure)]
      }
  pure idx

freshLabel :: String -> ScalarM String
freshLabel base = do
  n <- gets ssNextLabel
  modify $ \s -> s {ssNextLabel = n + 1}
  pure $ base ++ "_" ++ show n

renderScalarKernel ::
  S.Set Name ->
  Int ->
  Ascend.Kernel ->
  (T.Text, [(Int, Ascend.KernelFailure)])
renderScalarKernel deviceFuns base kernel =
  let ctx = kernelContext kernel
      (bodyLines, st) =
        runState
          (renderScalarCode deviceFuns ctx "return;" (Ascend.kernelBody kernel))
          (initialScalarState base)
      body = case Ascend.kernelKind kernel of
        Ascend.ElementKernel _ ->
          ["  for (int64_t flat_i = 0; flat_i < n; flat_i++) {"]
            ++ map ("  " ++) bodyLines
            ++ ["  }"]
        Ascend.BatchKernel -> bodyLines
      source =
        T.unlines $
          map T.pack $
            [ "extern \"C\" __global__ __aicore__ void "
                ++ kernelIdent (Ascend.kernelName kernel)
                ++ "("
                ++ intercalate ", " (kernelParams kernel)
                ++ ") {",
              "  KERNEL_TASK_TYPE_DEFAULT(KERNEL_TYPE_AIV_ONLY);"
            ]
              ++ mathScratchLines
              ++ body
              ++ ["}"]
              ++ renderLaunchWrapper kernel
   in (source, ssFailures st)

renderScalarCode ::
  S.Set Name ->
  ScalarContext ->
  String ->
  Code op ->
  ScalarM [String]
renderScalarCode deviceFuns ctx failAction = go
  where
    go Skip = pure []
    go (Meta _) = pure []
    go (x :>>: y) = do
      a <- go x
      b <- go y
      pure (a ++ b)
    go (DeclareScalar v _ pt)
      | Just flat <- scFlat ctx, v == flat = pure []
      | otherwise = pure ["  " ++ cType pt ++ " " ++ localIdent v ++ ";"]
    go (SetScalar v e) =
      pure ["  " ++ scalarName ctx v ++ " = " ++ scalarExp ctx e ++ ";"]
    go (Read dst mem (Count off) pt space _vol) =
      pure $ renderScalarRead ctx dst mem off pt space
    go (Write mem (Count off) pt space _vol e) =
      pure $ renderScalarWrite ctx mem off pt space e
    go (For i bound body) = do
      bodyLines <- go body
      let it = primExpType bound
          iv = scalarName ctx i
      pure $
        [ "  for (volatile "
            ++ cType it
            ++ " "
            ++ iv
            ++ " = 0; "
            ++ iv
            ++ " < ("
            ++ scalarExp ctx bound
            ++ "); "
            ++ iv
            ++ "++) {"
        ]
          ++ map ("  " ++) bodyLines
          ++ ["  }"]
    go (While cond body) = do
      bodyLines <- go body
      pure $
        ["  while (" ++ scalarExp ctx (untyped cond) ++ ") {"]
          ++ map ("  " ++) bodyLines
          ++ ["  }"]
    go (If cond t f) = do
      tLines <- go t
      fLines <- go f
      pure $
        ["  if (" ++ scalarExp ctx (untyped cond) ++ ") {"]
          ++ map ("  " ++) tLines
          ++ ["  } else {"]
          ++ map ("  " ++) fLines
          ++ ["  }"]
    go (SetMem dst src _) =
      pure ["  " ++ memName ctx dst ++ " = " ++ memName ctx src ++ ";"]
    go (DeclareMem v space)
      | Just _ <- M.lookup v (scMemArgs ctx) = pure []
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
    go (Allocate _ _ (ScalarSpace {})) = pure []
    go (Allocate _ _ space) =
      compilerLimitationS $
        "Ascend scalar kernel does not support allocation in space "
          ++ prettyString space
    go (Free _ _) = pure []
    go (Copy t shape (dst, dstspace) (dstoff, dststrides) (src, srcspace) (srcoff, srcstrides)) =
      pure $
        renderScalarCopy ctx t shape (dst, dstspace) (dstoff, dststrides) (src, srcspace) (srcoff, srcstrides)
    go (Assert cond msg locs) = do
      idx <- recordFailure msg locs
      pure $ renderScalarAssert ctx failAction idx cond msg
    go (OnFailure body handler) = do
      label <- freshLabel "futhark_fail"
      noLabel <- freshLabel "futhark_ok"
      bodyLines <- renderScalarCode deviceFuns ctx ("goto " ++ label ++ ";") body
      handlerLines <- renderScalarCode deviceFuns ctx failAction handler
      pure $
        ["  {", "    {"]
          ++ map ("  " ++) bodyLines
          ++ [ "    }",
               "    goto " ++ noLabel ++ ";",
               "  " ++ label ++ ":",
               "    {"
             ]
          ++ map ("  " ++) handlerLines
          ++ [ "    }",
               "    " ++ failAction,
               "  " ++ noLabel ++ ":;",
               "  }"
             ]
    go (DebugPrint _ _) = pure []
    go (TracePrint _) = pure []
    go (Call dests fname args)
      | fname `S.member` deviceFuns = do
          let argStrs = map (kernelCallArg ctx) args
              dstStrs = map (scalarName ctx) dests
              allArgs = argStrs ++ dstStrs ++ ["failure_flag", "failure_args"]
              call =
                "  " ++ deviceFunName fname ++ "(" ++ intercalate ", " allArgs
                  ++ ");"
          pure
            [ call,
              "  if (((__gm__ int32_t*)failure_flag)[0] >= 0) { "
                ++ failAction
                ++ " }"
            ]
      | [dst] <- dests =
          case scalarCall ctx fname args of
            Just expr ->
              pure ["  " ++ scalarName ctx dst ++ " = " ++ expr ++ ";"]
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
              ArrayValues vals -> map renderPrimValue vals
              ArrayZeros n -> replicate n "0"
       in pure
            [ "  " ++ cType pt ++ " " ++ localIdent v ++ "[] = {"
                ++ intercalate ", " elems
                ++ "};"
            ]
    go (Op _) =
      compilerLimitationS "Ascend scalar kernel does not support kernel operations."

renderScalarRead :: ScalarContext -> VName -> VName -> TExp Int64 -> PrimType -> Space -> [String]
renderScalarRead ctx dst mem off pt space
  | pt == Unit = ["  " ++ scalarName ctx dst ++ " = 0;"]
  | otherwise =
      let idx = scalarExp ctx (untyped off)
          src = memPointer ctx space pt mem
       in ["  " ++ scalarName ctx dst ++ " = " ++ src ++ "[" ++ idx ++ "];"]

renderScalarWrite :: ScalarContext -> VName -> TExp Int64 -> PrimType -> Space -> Exp -> [String]
renderScalarWrite ctx mem off pt space e
  | pt == Unit = []
  | otherwise =
      let idx = scalarExp ctx (untyped off)
          dst = memPointer ctx space pt mem
       in ["  " ++ dst ++ "[" ++ idx ++ "] = " ++ scalarExp ctx e ++ ";"]

memPointer :: ScalarContext -> Space -> PrimType -> VName -> String
memPointer ctx space pt mem =
  case space of
    Space "device" ->
      "((__gm__ " ++ cType pt ++ "*)(" ++ memName ctx mem ++ "))"
    _ ->
      "((" ++ cType pt ++ "*)(" ++ memName ctx mem ++ "))"

renderScalarCopy ::
  ScalarContext ->
  PrimType ->
  [Count Elements (TExp Int64)] ->
  (VName, Space) ->
  (Count Elements (TExp Int64), [Count Elements (TExp Int64)]) ->
  (VName, Space) ->
  (Count Elements (TExp Int64), [Count Elements (TExp Int64)]) ->
  [String]
renderScalarCopy ctx t shape (dst, dstspace) (Count dstoff, dststride) (src, srcspace) (Count srcoff, srcstride)
  | t == Unit = []
  | otherwise =
      let r = length shape
          shapes = [scalarExp ctx (untyped (unCount s)) | s <- shape]
          dstterms =
            [ "cp_i" ++ show k ++ " * (" ++ scalarExp ctx (untyped (unCount s)) ++ ")"
              | (k, s) <- zip [(0 :: Int) ..] dststride
            ]
          srcterms =
            [ "cp_i" ++ show k ++ " * (" ++ scalarExp ctx (untyped (unCount s)) ++ ")"
              | (k, s) <- zip [(0 :: Int) ..] srcstride
            ]
          doff = addTerms (scalarExp ctx (untyped dstoff)) dstterms
          soff = addTerms (scalarExp ctx (untyped srcoff)) srcterms
          dstp = memPointer ctx dstspace t dst
          srcp = memPointer ctx srcspace t src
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
  ScalarContext ->
  String ->
  Int ->
  Exp ->
  ErrorMsg Exp ->
  [String]
renderScalarAssert ctx failAction idx cond (ErrorMsg parts) =
  ["  if (!(" ++ scalarExp ctx cond ++ ")) {"]
    ++ concatMap onVal (zip [(0 :: Int) ..] [e | ErrorVal _ e <- parts])
    ++ [ "    ((__gm__ int32_t*)failure_flag)[0] = " ++ show idx ++ ";",
         "    " ++ failAction,
         "  }"
       ]
  where
    onVal (i, e) =
      [ "    ((__gm__ int64_t*)failure_args)[" ++ show i ++ "] = (int64_t)("
          ++ scalarExp ctx e ++ ");"
      ]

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

constDim :: SubExp -> Maybe Integer
constDim (Constant (IntValue v)) = Just $ case v of
  Int8Value k -> toInteger k
  Int16Value k -> toInteger k
  Int32Value k -> toInteger k
  Int64Value k -> toInteger k
constDim _ = Nothing

scalarExp :: ScalarContext -> Exp -> String
scalarExp ctx = go
  where
    go (LeafExp v _) = scalarName ctx v
    go (ValueExp pv) = renderPrimValue pv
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

kernelCallArg :: ScalarContext -> Arg -> String
kernelCallArg ctx (ExpArg e) = scalarExp ctx e
kernelCallArg ctx (MemArg v) = "(GM_ADDR)" ++ memName ctx v

scalarCall :: ScalarContext -> Name -> [Arg] -> Maybe String
scalarCall ctx fname args =
  case mapM scalarArg args of
    Just as -> case mkName rawName as of
      Just r -> Just r
      Nothing ->
        if "16" `isSuffixOf` rawName
          then mkF16 rawName as
          else Nothing
    Nothing -> Nothing
  where
    scalarArg (ExpArg e) = Just (scalarExp ctx e)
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

renderDeviceFunction ::
  S.Set Name ->
  Int ->
  Name ->
  Ascend.FunctionT Ascend.HostOp ->
  (String, [String], [(Int, Ascend.KernelFailure)])
renderDeviceFunction deviceFuns base name fn =
  checkPrimTypes
    ( [pt | Ascend.ScalarParam _ pt <- Ascend.functionInput fn]
        ++ [pt | Ascend.ScalarParam _ pt <- Ascend.functionOutput fn]
        ++ codeTypes (Ascend.functionBody fn)
    )
    `seq` case functionOutputs of
    Just outs ->
      let inputs = Ascend.functionInput fn
          kargs = map paramToKArg inputs
          ctx = functionContext fn
          inputParams =
            [argParamDecl arg i | (i, arg) <- zip [(0 :: Int) ..] kargs]
          outputParams =
            [ cType pt ++ " &out" ++ show i
              | (i, (_, pt)) <- zip [(0 :: Int) ..] outs
            ]
          params = inputParams ++ outputParams ++ failureParams
          (bodyLines, st) =
            runState
              (renderScalarCode deviceFuns ctx "return;" (Ascend.functionBody fn))
              (initialScalarState base)
          failures = ssFailures st
          decls =
            [ "  " ++ cType pt ++ " " ++ localIdent outv ++ ";"
              | (outv, pt) <- outs
            ]
          outAssigns =
            [ "  out" ++ show i ++ " = " ++ localIdent outv ++ ";"
              | (i, (outv, _)) <- zip [(0 :: Int) ..] outs
            ]
          funName = deviceFunName name
          proto =
            "__aicore__ inline void "
              ++ funName
              ++ "("
              ++ intercalate ", " params
              ++ ");"
          defLines =
            [ "__aicore__ inline void "
                ++ funName
                ++ "("
                ++ intercalate ", " params
                ++ ") {"
            ]
              ++ mathScratchLines
              ++ decls
              ++ bodyLines
              ++ outAssigns
              ++ ["}"]
       in (proto, defLines, failures)
    Nothing ->
      compilerLimitationS
        "Ascend backend supports only scalar device function results."
  where
    functionOutputs =
      case Ascend.functionOutput fn of
        [] -> Just []
        outs
          | all isScalar outs ->
              Just [(outv, pt) | Ascend.ScalarParam outv pt <- outs]
          | otherwise -> Nothing
    isScalar (Ascend.ScalarParam {}) = True
    isScalar (Ascend.MemParam {}) = False
    paramToKArg (Ascend.ScalarParam v pt) = Ascend.ScalarKArg v pt
    paramToKArg (Ascend.MemParam v sp) = Ascend.MemKArg v sp

