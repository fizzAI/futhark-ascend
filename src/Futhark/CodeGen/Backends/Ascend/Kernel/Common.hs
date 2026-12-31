-- | Shared definitions for Ascend kernel code generation: parameter
-- declarations, launch wrappers, primitive formatting, and type
-- validation.
module Futhark.CodeGen.Backends.Ascend.Kernel.Common
  ( cType,
    argParamName,
    argParamDecl,
    wrapperName,
    kernelIdent,
    kernelParams,
    failureParams,
    wrapperParams,
    wrapperCallArgs,
    launchWrapperPrototype,
    renderLaunchWrapper,
    deviceFunName,
    localIdent,
    scalarArgMap,
    memArgMap,
    elementFlat,
    mathScratchLines,
    renderFloat32,
    renderPrimValue,
    kernelTypes,
    codeTypes,
    checkKernelTypes,
    checkPrimTypes,
  )
where

import Data.List (intercalate)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Futhark.Analysis.PrimExp (PrimExp (..), primExpType)
import Futhark.CodeGen.ImpCode
  ( Arg (..),
    Code (..),
    ErrorMsg (..),
    ErrorMsgPart (..),
    Space (..),
    VName,
    baseTag,
    untyped,
  )
import Futhark.CodeGen.ImpCode.Ascend qualified as Ascend
import Futhark.Error (compilerLimitationS)
import Futhark.Util (zEncodeText)
import Futhark.Util.Pretty (prettyText)
import Language.Futhark.Core (Name)
import Language.Futhark.Primitive
import Numeric.Half (fromHalf)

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

argParamName :: Ascend.KernelArg -> Int -> String
argParamName (Ascend.ScalarKArg {}) i = "arg" ++ show i
argParamName (Ascend.MemKArg {}) i = "mem" ++ show i

wrapperParamType :: Ascend.KernelArg -> String
wrapperParamType (Ascend.ScalarKArg _ (FloatType Float16)) = "float"
wrapperParamType (Ascend.ScalarKArg _ pt) = cType pt
wrapperParamType (Ascend.MemKArg _ _) = "void*"

zEncodeTextString :: T.Text -> String
zEncodeTextString = T.unpack . zEncodeText

wrapperName :: Name -> T.Text
wrapperName name =
  "futhark_ascend_launch_" <> zEncodeText (prettyText name)

kernelIdent :: Name -> String
kernelIdent = zEncodeTextString . prettyText

deviceFunName :: Name -> String
deviceFunName name = "futhark_dev_" ++ zEncodeTextString (prettyText name)

localIdent :: VName -> String
localIdent v = "local_" ++ show (baseTag v)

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

elementFlat :: Ascend.Kernel -> Maybe VName
elementFlat kernel = case Ascend.kernelKind kernel of
  Ascend.ElementKernel flat -> Just flat
  Ascend.BatchKernel -> Nothing

argParamDecl :: Ascend.KernelArg -> Int -> String
argParamDecl arg i = case arg of
  Ascend.ScalarKArg _ pt -> cType pt ++ " " ++ argParamName arg i
  Ascend.MemKArg {} -> "GM_ADDR " ++ argParamName arg i

wrapperParamDecl :: Ascend.KernelArg -> Int -> String
wrapperParamDecl arg i =
  wrapperParamType arg ++ " " ++ argParamName arg i

failureParams :: [String]
failureParams = ["GM_ADDR failure_flag", "GM_ADDR failure_args"]

kernelFixedParams :: [String]
kernelFixedParams = ["int64_t n", "int64_t tile_len"] ++ failureParams

wrapperFixedParams :: [String]
wrapperFixedParams =
  [ "void* stream",
    "uint32_t blocks",
    "int64_t n",
    "int64_t tile_len",
    "void* failure_flag",
    "void* failure_args"
  ]

kernelParams :: Ascend.Kernel -> [String]
kernelParams kernel =
  kernelFixedParams
    ++ [argParamDecl arg i | (i, arg) <- zip [0 ..] (Ascend.kernelArgs kernel)]

wrapperParams :: Ascend.Kernel -> [String]
wrapperParams kernel =
  wrapperFixedParams
    ++ [wrapperParamDecl arg i | (i, arg) <- zip [0 ..] (Ascend.kernelArgs kernel)]

wrapperCallArgs :: Ascend.Kernel -> [String]
wrapperCallArgs kernel =
  ["n", "tile_len", "(GM_ADDR)failure_flag", "(GM_ADDR)failure_args"]
    ++ [ case arg of
           Ascend.MemKArg {} -> "(GM_ADDR)" ++ argParamName arg i
           Ascend.ScalarKArg _ (FloatType Float16) ->
             "(half)(" ++ argParamName arg i ++ ")"
           Ascend.ScalarKArg {} -> argParamName arg i
         | (i, arg) <- zip [0 ..] (Ascend.kernelArgs kernel)
       ]

launchWrapperPrototype :: Name -> Ascend.Kernel -> String
launchWrapperPrototype name kernel =
  "extern int "
    ++ T.unpack (wrapperName name)
    ++ "("
    ++ intercalate ", " (wrapperParams kernel)
    ++ ");"

renderLaunchWrapper :: Ascend.Kernel -> [String]
renderLaunchWrapper kernel =
  [ "extern \"C\" int "
      ++ T.unpack (wrapperName (Ascend.kernelName kernel))
      ++ "("
      ++ intercalate ", " (wrapperParams kernel)
      ++ ") {",
    "  "
      ++ kernelIdent (Ascend.kernelName kernel)
      ++ "<<<blocks, nullptr, stream>>>("
      ++ intercalate ", " (wrapperCallArgs kernel)
      ++ ");",
    "  return 0;",
    "}"
  ]

mathScratchLines :: [String]
mathScratchLines =
  [ "  TPipe futhark_math_pipe;",
    "  TBuf<TPosition::VECCALC> futhark_math_tbuf;",
    "  futhark_math_pipe.InitBuffer(futhark_math_tbuf, 1024);",
    "  LocalTensor<float> futhark_math_a = futhark_math_tbuf.Get<float>();",
    "  LocalTensor<float> futhark_math_b = futhark_math_a[8];",
    "  LocalTensor<float> futhark_math_c = futhark_math_a[16];"
  ]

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

renderPrimValue :: PrimValue -> String
renderPrimValue pv = case pv of
  IntValue (Int8Value k) -> "((int8_t)" ++ show k ++ ")"
  IntValue (Int16Value k) -> "((int16_t)" ++ show k ++ ")"
  IntValue (Int32Value k) -> "((int32_t)" ++ show k ++ ")"
  IntValue (Int64Value k) ->
    if k == minBound
      then "((int64_t)(-9223372036854775807LL - 1LL))"
      else "((int64_t)" ++ show k ++ "LL)"
  FloatValue (Float32Value k) -> renderFloat32 k
  FloatValue (Float64Value k) -> show k
  FloatValue (Float16Value h) -> "((half)(" ++ renderFloat32 (fromHalf h) ++ "))"
  BoolValue True -> "((uint8_t)1)"
  BoolValue False -> "((uint8_t)0)"
  UnitValue -> "((uint8_t)0)"

kernelTypes :: Ascend.Kernel -> [PrimType]
kernelTypes kernel =
  [pt | Ascend.ScalarKArg _ pt <- Ascend.kernelArgs kernel]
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

checkKernelTypes :: Ascend.Kernel -> ()
checkKernelTypes kernel = checkPrimTypes (kernelTypes kernel)

checkPrimTypes :: [PrimType] -> ()
checkPrimTypes =
  foldr (\pt rest -> checkPT pt `seq` rest) ()
  where
    checkPT (FloatType Float64) =
      compilerLimitationS
        "The Ascend backend does not support f64 inside device kernels."
    checkPT _ = ()
