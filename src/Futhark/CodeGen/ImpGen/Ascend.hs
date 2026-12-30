-- | Compile a 'GPUMem' program to imperative host code with Ascend
-- kernel launches.
module Futhark.CodeGen.ImpGen.Ascend
  ( compileProg,
    Warnings,
  )
where

import Control.Monad
import Data.Map.Strict qualified as M
import Futhark.CodeGen.ImpCode qualified as Imp
import Futhark.CodeGen.ImpCode.Ascend qualified as Ascend
import Futhark.CodeGen.ImpGen hiding (compileProg)
import Futhark.CodeGen.ImpGen qualified
import Futhark.CodeGen.ImpGen.GPU.Base (keyWithEntryPoint)
import Futhark.Error
import Futhark.IR.GPUMem
import Futhark.MonadFreshNames
import Futhark.Util (nubOrd)
import Futhark.Util.IntegralExp (ceilDiv)
import Prelude hiding (quot, rem)

-- | Compile a GPUMem program to host code with Ascend kernel
-- descriptions.
compileProg ::
  (MonadFreshNames m) =>
  Prog GPUMem ->
  m (Warnings, Ascend.Program)
compileProg prog = do
  (ws, defs) <- Futhark.CodeGen.ImpGen.compileProg () callKernelOperations (Space "device") prog
  let kernels =
        M.fromListWith
          (\_ old -> old)
          [ (Ascend.kernelName k, k)
            | k <- kernelsInDefinitions defs
          ]
  pure
    ( ws,
      Ascend.Program
        { Ascend.ascendKernels = M.toList kernels,
          Ascend.ascendHost = defs
        }
    )

callKernelOperations ::
  Operations GPUMem () Ascend.HostOp
callKernelOperations =
  Operations
    { opsExpCompiler = expCompiler,
      opsCopyCompiler = lmadCopy,
      opsOpCompiler = opCompiler,
      opsStmsCompiler = defCompileStms,
      opsAllocCompilers = mempty
    }

expCompiler :: ExpCompiler GPUMem () Ascend.HostOp
expCompiler dest@(Pat [pe]) e@(BasicOp (Iota {})) = do
  space <- lookupArraySpace $ patElemName pe
  if space == Space "device"
    then
      compilerLimitationS
        "The Ascend backend does not yet support device Iota."
    else defCompileExp dest e
expCompiler dest@(Pat [pe]) e@(BasicOp (Replicate shape _))
  | shapeRank shape == 0 = defCompileExp dest e
  | otherwise = do
      space <- lookupArraySpace $ patElemName pe
      if space == Space "device"
        then
          compilerLimitationS
            "The Ascend backend does not yet support device Replicate."
        else defCompileExp dest e
expCompiler dest e = defCompileExp dest e

opCompiler ::
  Pat LetDecMem ->
  Op GPUMem ->
  ImpM GPUMem () Ascend.HostOp ()
opCompiler dest (Alloc e space) =
  compileAlloc dest e space
opCompiler dest (EnsureDirect v) =
  compileEnsureDirect dest v
opCompiler (Pat [pe]) (Inner (SizeOp (GetSize key size_class))) = do
  fname <- askFunction
  let key' = keyWithEntryPoint fname key
  addTuningParam key' $ Just size_class
  sOp $
    Ascend.GetSize
      (patElemName pe)
      key'
      (sizeClassWithEntryPoint fname size_class)
opCompiler (Pat [pe]) (Inner (SizeOp (CmpSizeLe key size_class x))) = do
  fname <- askFunction
  let key' = keyWithEntryPoint fname key
      size_class' = sizeClassWithEntryPoint fname size_class
  addTuningParam key' $ Just size_class'
  sOp . Ascend.CmpSizeLe (patElemName pe) key' size_class' =<< toExp x
opCompiler (Pat [pe]) (Inner (SizeOp (GetSizeMax size_class))) =
  sOp $ Ascend.GetSizeMax (patElemName pe) size_class
opCompiler (Pat [pe]) (Inner (SizeOp (CalcNumBlocks w64 max_num_tblocks_key tblock_size))) = do
  fname <- askFunction
  max_num_tblocks :: TV Int64 <- dPrim "max_num_tblocks"
  let key = keyWithEntryPoint fname max_num_tblocks_key
      class_ = sizeClassWithEntryPoint fname SizeGrid
  addTuningParam key $ Just class_
  sOp $ Ascend.GetSize (tvVar max_num_tblocks) key class_

  let num_tblocks_maybe_zero =
        sMin64 (Imp.pe64 w64 `ceilDiv` Imp.pe64 tblock_size) $
          sExt64 (tvExp max_num_tblocks)
      num_tblocks = sMax64 1 num_tblocks_maybe_zero
  mkTV (patElemName pe) <-- sExt32 num_tblocks
opCompiler dest (Inner (SegOp (SegMap lvl space _ kbody))) =
  compileSegMap dest lvl space kbody
opCompiler _ (Inner (SegOp _)) =
  compilerLimitationS
    "The Ascend backend does not yet support reductions, scans, or histograms."
opCompiler _ (Inner (GPUBody _ _)) =
  compilerLimitationS
    "The Ascend backend does not yet support GPUBody."
opCompiler _ (Inner (OtherOp _)) =
  compilerLimitationS
    "The Ascend backend does not yet support this host operation."
opCompiler pat e =
  compilerBugS $
    "Ascend opCompiler: invalid pattern\n  "
      ++ prettyString pat
      ++ "\nfor expression\n  "
      ++ prettyString e

sizeClassWithEntryPoint :: Maybe Name -> Imp.SizeClass -> Imp.SizeClass
sizeClassWithEntryPoint fname (Imp.SizeThreshold path def) =
  Imp.SizeThreshold (map f path) def
  where
    f (name, x) = (keyWithEntryPoint fname name, x)
sizeClassWithEntryPoint _ size_class = size_class

compileSegMap ::
  Pat LetDecMem ->
  SegLevel ->
  SegSpace ->
  KernelBody GPUMem ->
  ImpM GPUMem () Ascend.HostOp ()
compileSegMap pat lvl space _kbody
  | not (threadLevel lvl) =
      compilerLimitationS
        "The Ascend backend initially supports only thread-level maps."
  | length (unSegSpace space) /= 1 =
      compilerLimitationS
        "The Ascend backend initially supports only one-dimensional maps."
  | otherwise = compile
  where
    threadLevel (SegThread _ _) = True
    threadLevel _ = False

    compile = do
      let flat = segFlat space
          [(idx, _n)] = unSegSpace space
          dims = map snd (unSegSpace space)
      kernel_name <-
        nameForFun $
          nameFromString ("ascend_segmap_" <> show (baseTag flat))
      body <-
        subImpM_ () threadOperations $ do
          dPrim_ flat int64
          dPrimV_ idx (Imp.le64 flat)
          compileStms mempty (bodyStms _kbody) $
            zipWithM_
              (compileResult space)
              (patElems pat)
              (bodyResult _kbody)
      args <- kernelArgsFor body flat
      let elements = product (map Imp.pe64 dims)
      emit . Imp.Op . Ascend.LaunchKernel $
        Ascend.Kernel
          { Ascend.kernelName = kernel_name,
            Ascend.kernelElements = elements,
            Ascend.kernelFlat = flat,
            Ascend.kernelArgs = args,
            Ascend.kernelBody = body
          }

compileResult ::
  SegSpace ->
  PatElem LetDecMem ->
  KernelResult ->
  ImpM GPUMem () Ascend.KernelOp ()
compileResult space pe (Returns _ _ what) = do
  t <- subExpType what
  case t of
    Prim _ -> do
      let is = map (Imp.le64 . fst) $ unSegSpace space
      copyDWIMFix (patElemName pe) is what []
    _ ->
      compilerLimitationS
        "The Ascend backend initially supports only scalar map results."
compileResult _ _ _ =
  compilerLimitationS
    "The Ascend backend initially supports only simple map returns."

kernelArgsFor ::
  Imp.Code Ascend.KernelOp ->
  VName ->
  ImpM GPUMem () Ascend.HostOp [Ascend.KernelArg]
kernelArgsFor body flat = do
  let free =
        freeIn body `namesSubtract` namesFromList [flat]
  nubOrd <$> mapM mkArg (namesToList free)
  where
    mkArg v = do
      entry <- lookupVar v
      case entry of
        ScalarVar _ (ScalarEntry pt) ->
          pure $ Ascend.ScalarKArg v pt
        MemVar _ (MemEntry space)
          | space == Space "device" ->
              pure $ Ascend.MemKArg v space
          | otherwise ->
              compilerLimitationS $
                "Ascend kernel uses memory in unsupported space "
                  ++ prettyString space
        _ ->
          compilerLimitationS $
            "Ascend kernel captures unsupported variable "
              ++ prettyString v

threadOperations ::
  Operations GPUMem () Ascend.KernelOp
threadOperations =
  (defaultOperations compileThreadOp)
    { opsCopyCompiler = lmadCopy,
      opsStmsCompiler = \_ -> defCompileStms mempty
    }

compileThreadOp ::
  Pat LetDecMem ->
  Op GPUMem ->
  ImpM GPUMem () Ascend.KernelOp ()
compileThreadOp _ (Alloc _ (ScalarSpace {})) =
  -- Declarations are already emitted, just as for GPU thread
  -- operations.
  pure ()
compileThreadOp _ (Alloc _ space) =
  compilerLimitationS $
    "The Ascend backend does not yet support kernel allocation in space "
      ++ prettyString space
compileThreadOp _ (EnsureDirect _) =
  compilerLimitationS "The Ascend backend does not yet support EnsureDirect in kernels."
compileThreadOp _ (Inner op) =
  compilerLimitationS $
    "The Ascend backend does not yet support operation in kernel: "
      ++ prettyString op

kernelsInDefinitions :: Imp.Definitions Ascend.HostOp -> [Ascend.Kernel]
kernelsInDefinitions (Imp.Definitions _ _ consts (Imp.Functions funs)) =
  kernelsInCode (Imp.constsInit consts)
    ++ concatMap (kernelsInCode . Imp.functionBody . snd) funs

kernelsInCode :: Imp.Code Ascend.HostOp -> [Ascend.Kernel]
kernelsInCode (Imp.Op (Ascend.LaunchKernel k)) = [k]
kernelsInCode (Imp.Op _) = []
kernelsInCode (x Imp.:>>: y) = kernelsInCode x ++ kernelsInCode y
kernelsInCode (Imp.For _ _ c) = kernelsInCode c
kernelsInCode (Imp.While _ c) = kernelsInCode c
kernelsInCode (Imp.If _ x y) = kernelsInCode x ++ kernelsInCode y
kernelsInCode (Imp.OnFailure x y) = kernelsInCode x ++ kernelsInCode y
kernelsInCode _ = []
