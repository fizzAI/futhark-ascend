-- | Compile a 'GPUMem' program to imperative host code with Ascend
-- kernel launches.
module Futhark.CodeGen.ImpGen.Ascend
  ( compileProg,
    Warnings,
  )
where

import Control.Monad
import Data.Map.Strict qualified as M
import Data.Text qualified as T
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
expCompiler dest@(Pat [pe]) (BasicOp (Iota n x s et)) = do
  space <- lookupArraySpace $ patElemName pe
  if space == Space "device"
    then do
      x' <- toExp x
      s' <- toExp s
      emitElementKernel "iota" [n] $ \flat -> do
        let f = Imp.var flat (IntType Int64)
            fe = Imp.TPrimExp f
            i' = TPrimExp $ Imp.ConvOpExp (Imp.SExt Int64 et) (untyped fe)
            v' = TPrimExp $
              Imp.BinOpExp
                (Imp.Add et Imp.OverflowWrap)
                x'
                ( Imp.BinOpExp
                    (Imp.Mul et Imp.OverflowWrap)
                    (untyped i')
                    s'
                )
        v <- dPrimS "iota_val" (IntType et)
        emit $ Imp.SetScalar v (untyped v')
        copyDWIMFix (patElemName pe) [Imp.le64 flat] (Var v) []
    else defCompileExp dest (BasicOp (Iota n x s et))
expCompiler dest@(Pat [pe]) (BasicOp (Replicate shape se))
  | shapeRank shape == 0 = defCompileExp dest (BasicOp (Replicate shape se))
  | otherwise = do
      space <- lookupArraySpace $ patElemName pe
      se_t <- subExpType se
      case (space == Space "device", se_t) of
        (True, Prim _) -> do
          dest_t <- lookupType $ patElemName pe
          let dims = arrayDims dest_t
          emitElementKernel "replicate" dims $ \flat -> do
            is' <- dIndexSpace' "rep_i" (map Imp.pe64 dims) (Imp.le64 flat)
            copyDWIMFix (patElemName pe) is' se []
        _ -> defCompileExp dest (BasicOp (Replicate shape se))
expCompiler dest e = defCompileExp dest e

emitElementKernel ::
  String ->
  [SubExp] ->
  (VName -> ImpM GPUMem () Ascend.KernelOp ()) ->
  ImpM GPUMem () Ascend.HostOp ()
emitElementKernel prefix dims action = do
  flat <- newVName "flat"
  kernel_name <-
    nameForFun $
      nameFromString (prefix ++ "_" ++ show (baseTag flat))
  body <-
    subImpM_ () threadOperations $ do
      dPrim_ flat int64
      action flat
  args <- kernelArgsFor body flat
  let elements = product (map Imp.pe64 dims)
  emit . Imp.Op . Ascend.LaunchKernel $
    Ascend.Kernel
      { Ascend.kernelName = kernel_name,
        Ascend.kernelKind = Ascend.ElementKernel,
        Ascend.kernelElements = elements,
        Ascend.kernelFlat = flat,
        Ascend.kernelArgs = args,
        Ascend.kernelFailures = collectKernelFailures body,
        Ascend.kernelBody = body
      }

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
opCompiler dest (Inner (SegOp (SegRed lvl space _ kbody reds))) =
  compileSegRed dest lvl space reds kbody
opCompiler dest (Inner (SegOp (SegScan lvl space _ kbody scans post_op))) =
  compileSegScan dest lvl space scans kbody post_op
opCompiler dest (Inner (SegOp (SegHist lvl space _ kbody ops))) =
  compileSegHist dest lvl space ops kbody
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


emitBatchKernel ::
  String ->
  (VName -> ImpM GPUMem () Ascend.KernelOp ()) ->
  ImpM GPUMem () Ascend.HostOp ()
emitBatchKernel prefix action = do
  flat <- newVName "flat"
  kernel_name <-
    nameForFun $
      nameFromString (prefix ++ "_" ++ show (baseTag flat))
  body <- subImpM_ () threadOperations $ action flat
  args <- kernelArgsFor body flat
  emit . Imp.Op . Ascend.LaunchKernel $
    Ascend.Kernel
      { Ascend.kernelName = kernel_name,
        Ascend.kernelKind = Ascend.BatchKernel,
        Ascend.kernelElements = Imp.TPrimExp (Imp.ValueExp (Imp.IntValue (Imp.Int64Value 1))),
        Ascend.kernelFlat = flat,
        Ascend.kernelArgs = args,
        Ascend.kernelFailures = collectKernelFailures body,
        Ascend.kernelBody = body
      }

withLoop ::
  VName ->
  SubExp ->
  ImpM GPUMem () Ascend.KernelOp () ->
  ImpM GPUMem () Ascend.KernelOp ()
withLoop i bound m = do
  body <- collect m
  emit $ Imp.For i (untyped (Imp.pe64 bound)) body

withLoops ::
  [(VName, SubExp)] ->
  ImpM GPUMem () Ascend.KernelOp () ->
  ImpM GPUMem () Ascend.KernelOp ()
withLoops [] m = m
withLoops ((i, bound) : rest) m = withLoop i bound (withLoops rest m)

threadLevel :: SegLevel -> Bool
threadLevel (SegThread _ _) = True
threadLevel _ = False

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
  | otherwise = compile
  where
    compile = do
      let flat = segFlat space
          dims = map snd (unSegSpace space)
          index_vars = map fst (unSegSpace space)
      kernel_name <-
        nameForFun $
          nameFromString ("ascend_segmap_" <> show (baseTag flat))
      body <-
        subImpM_ () threadOperations $ do
          dPrim_ flat int64
          case zip index_vars dims of
            [(idx, _n)] -> dPrimV_ idx (Imp.le64 flat)
            _ ->
              dIndexSpace
                (zip index_vars (map (Imp.pe64 . snd) $ unSegSpace space))
                (Imp.le64 flat)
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
            Ascend.kernelKind = Ascend.ElementKernel,
            Ascend.kernelElements = elements,
            Ascend.kernelFlat = flat,
            Ascend.kernelArgs = args,
            Ascend.kernelFailures = collectKernelFailures body,
            Ascend.kernelBody = body
          }

compileResult ::
  SegSpace ->
  PatElem LetDecMem ->
  KernelResult ->
  ImpM GPUMem () Ascend.KernelOp ()
compileResult space pe (Returns _ _ what) = do
  let is = map (Imp.le64 . fst) $ unSegSpace space
  copyDWIMFix (patElemName pe) is what []
compileResult _ _ _ =
  compilerLimitationS
    "The Ascend backend initially supports only simple map returns."


compileSegRed ::
  Pat LetDecMem ->
  SegLevel ->
  SegSpace ->
  [SegBinOp GPUMem] ->
  KernelBody GPUMem ->
  ImpM GPUMem () Ascend.HostOp ()
compileSegRed pat lvl space reds kbody
  | not (threadLevel lvl) =
      compilerLimitationS "The Ascend backend supports only thread-level reductions."
  | null (unSegSpace space) =
      compilerLimitationS "The Ascend backend encountered an empty reduction space."
  | any nonPrimOp reds || any ((> 0) . shapeRank . segBinOpShape) reds =
      compileSegRedArray pat space reds kbody
  | otherwise = emitBatchKernel "segred" $ \_ -> do
      dScope Nothing (scopeOfSegSpace space)
      emit $ Imp.SetScalar (segFlat space) zeroI64
      op_accs <- forM reds $ \op ->
        forM (zip (segBinOpNeutral op) (lambdaReturnType (segBinOpLambda op))) $ \(ne, ty) ->
          case ty of
            Prim pt -> do
              v <- dPrimS "red_acc" pt
              pure (v, ne)
            _ ->
              compilerLimitationS "The Ascend backend supports only primitive reduction results."
      let all_accs = concat op_accs
          dims = unSegSpace space
          outer_dims = init dims
          (red_idx, red_bound) = last dims
          nreds = segBinOpResults reds
          dest_pes = take nreds (patElems pat)
          mapout_pes = drop nreds (patElems pat)
          full_is = map (Imp.le64 . fst) (unSegSpace space)
          outer_is = map (Imp.le64 . fst) outer_dims
      withLoops outer_dims $ do
        forM_ all_accs $ \(v, ne) -> copyDWIM v [] ne []
        withLoop red_idx red_bound $ do
          compileStms mempty (bodyStms kbody) $ do
            let all_res = map kernelResultSubExp (bodyResult kbody)
                (red_res, map_res) = splitAt nreds all_res
                res_chunks = segBinOpChunks reds red_res
            forM_ (zip mapout_pes map_res) $ \(pe, se) ->
              copyDWIMFix (patElemName pe) full_is se []
            forM_ (zip3 reds op_accs res_chunks) $ \(op, accs, res_se) -> do
              let lam = segBinOpLambda op
                  params = lambdaParams lam
                  n = length accs
                  x_params = take n params
                  y_params = drop n params
              dLParams params
              forM_ (zip x_params accs) $ \(p, (acc, _)) ->
                copyDWIM (paramName p) [] (Var acc) []
              forM_ (zip y_params res_se) $ \(p, se) ->
                copyDWIM (paramName p) [] se []
              compileStms mempty (bodyStms (lambdaBody lam)) $
                forM_ (zip accs (bodyResult (lambdaBody lam))) $ \((acc, _), SubExpRes _ se) ->
                  copyDWIM acc [] se []
        forM_ (zip dest_pes all_accs) $ \(pe, (acc, _)) ->
          copyDWIMFix (patElemName pe) outer_is (Var acc) []
      pure ()

zeroI64 :: Imp.Exp
zeroI64 = Imp.ValueExp (Imp.IntValue (Imp.Int64Value 0))

nonPrimOp :: SegBinOp GPUMem -> Bool
nonPrimOp op = not $ all primType $ lambdaReturnType $ segBinOpLambda op

compileSegRedArray ::
  Pat LetDecMem ->
  SegSpace ->
  [SegBinOp GPUMem] ->
  KernelBody GPUMem ->
  ImpM GPUMem () Ascend.HostOp ()
compileSegRedArray pat space reds kbody =
  emitBatchKernel "segred" $ \_ -> do
    dScope Nothing (scopeOfSegSpace space)
    emit $ Imp.SetScalar (segFlat space) zeroI64
    forM_ reds $ \op ->
      dLParams (lambdaParams (segBinOpLambda op))
    let dims = unSegSpace space
        outer_dims = init dims
        (red_idx, red_bound) = last dims
        nreds = segBinOpResults reds
        dest_pes = take nreds (patElems pat)
        mapout_pes = drop nreds (patElems pat)
        dest_chunks = segBinOpChunks reds dest_pes
        full_is = map (Imp.le64 . fst) dims
        outer_is = map (Imp.le64 . fst) outer_dims
    withLoops outer_dims $ do
      forM_ reds $ \op -> do
        let lam = segBinOpLambda op
            ncomp = length (segBinOpNeutral op)
            x_params = take ncomp (lambdaParams lam)
        forM_ (zip x_params (segBinOpNeutral op)) $ \(p, ne) ->
          copyDWIM (paramName p) [] ne []
      withLoop red_idx red_bound $ do
        compileStms mempty (bodyStms kbody) $ do
          let all_res = map kernelResultSubExp (bodyResult kbody)
              (red_res, map_res) = splitAt nreds all_res
              res_chunks = segBinOpChunks reds red_res
          forM_ (zip mapout_pes map_res) $ \(pe, se) ->
            copyDWIMFix (patElemName pe) full_is se []
          forM_ (zip reds res_chunks) $ \(op, res_se) -> do
            let lam = segBinOpLambda op
                params = lambdaParams lam
                ncomp = length (lambdaReturnType lam)
                x_params = take ncomp params
                y_params = drop ncomp params
            forM_ (zip y_params res_se) $ \(p, se) ->
              copyDWIM (paramName p) [] se []
            compileStms mempty (bodyStms (lambdaBody lam)) $
              forM_ (zip x_params (bodyResult (lambdaBody lam))) $
                \(p, SubExpRes _ se) ->
                  copyDWIM (paramName p) [] se []
      forM_ (zip reds dest_chunks) $ \(op, pes) -> do
        let lam = segBinOpLambda op
            x_params = take (length pes) (lambdaParams lam)
        forM_ (zip pes x_params) $ \(pe, p) ->
          copyDWIMFix (patElemName pe) outer_is (Var (paramName p)) []

compileSegScan ::
  Pat LetDecMem ->
  SegLevel ->
  SegSpace ->
  [SegBinOp GPUMem] ->
  KernelBody GPUMem ->
  SegPostOp GPUMem ->
  ImpM GPUMem () Ascend.HostOp ()
compileSegScan pat lvl space scans kbody post_op
  | not (threadLevel lvl) =
      compilerLimitationS "The Ascend backend supports only thread-level scans."
  | null (unSegSpace space) =
      compilerLimitationS "The Ascend backend encountered an empty scan space."
  | any nonPrimOp scans || any ((> 0) . shapeRank . segBinOpShape) scans =
      compileSegScanArray pat space scans kbody post_op
  | otherwise = emitBatchKernel "segscan" $ \_ -> do
      dScope Nothing (scopeOfSegSpace space)
      emit $ Imp.SetScalar (segFlat space) zeroI64
      op_accs <- forM scans $ \op ->
        forM (zip (segBinOpNeutral op) (lambdaReturnType (segBinOpLambda op))) $ \(ne, ty) ->
          case ty of
            Prim pt -> do
              v <- dPrimS "scan_acc" pt
              pure (v, ne)
            _ ->
              compilerLimitationS "The Ascend backend supports only primitive scan results."
      let all_accs = concat op_accs
          dims = unSegSpace space
          outer_dims = init dims
          (inner_idx, inner_bound) = last dims
          nscanres = segBinOpResults scans
          identity_post = isIdentityPostOp post_op
          dest_pes = patElems pat
          scan_dest_pes = take nscanres dest_pes
          map_dest_pes = drop nscanres dest_pes
          full_is = map (Imp.le64 . fst) (unSegSpace space)
      withLoops outer_dims $ do
        forM_ all_accs $ \(v, ne) -> copyDWIM v [] ne []
        withLoop inner_idx inner_bound $ do
          compileStms mempty (bodyStms kbody) $ do
            let all_res = map kernelResultSubExp (bodyResult kbody)
                (scan_res, map_res) = splitAt nscanres all_res
                res_chunks = segBinOpChunks scans scan_res
            forM_ (zip3 scans op_accs res_chunks) $ \(op, accs, res_se) -> do
              let lam = segBinOpLambda op
                  params = lambdaParams lam
                  n = length accs
                  x_params = take n params
                  y_params = drop n params
              dLParams params
              forM_ (zip x_params accs) $ \(p, (acc, _)) ->
                copyDWIM (paramName p) [] (Var acc) []
              forM_ (zip y_params res_se) $ \(p, se) ->
                copyDWIM (paramName p) [] se []
              compileStms mempty (bodyStms (lambdaBody lam)) $
                forM_ (zip accs (bodyResult (lambdaBody lam))) $ \((acc, _), SubExpRes _ se) ->
                  copyDWIM acc [] se []
            if identity_post
              then do
                forM_ (zip scan_dest_pes all_accs) $ \(pe, (acc, _)) ->
                  copyDWIMFix (patElemName pe) full_is (Var acc) []
                forM_ (zip map_dest_pes map_res) $ \(pe, se) ->
                  copyDWIMFix (patElemName pe) full_is se []
              else applyPostOp post_op all_accs map_res full_is dest_pes
      pure ()

compileSegScanArray ::
  Pat LetDecMem ->
  SegSpace ->
  [SegBinOp GPUMem] ->
  KernelBody GPUMem ->
  SegPostOp GPUMem ->
  ImpM GPUMem () Ascend.HostOp ()
compileSegScanArray pat space scans kbody post_op =
  emitBatchKernel "segscan" $ \_ -> do
    dScope Nothing (scopeOfSegSpace space)
    emit $ Imp.SetScalar (segFlat space) zeroI64
    forM_ scans $ \op ->
      dLParams (lambdaParams (segBinOpLambda op))
    let dims = unSegSpace space
        outer_dims = init dims
        (inner_idx, inner_bound) = last dims
        nscanres = segBinOpResults scans
        identity_post = isIdentityPostOp post_op
        dest_pes = patElems pat
        scan_dest_pes = take nscanres dest_pes
        map_dest_pes = drop nscanres dest_pes
        full_is = map (Imp.le64 . fst) dims
        scan_acc_vars =
          concatMap
            ( \op ->
                let lam = segBinOpLambda op
                 in take
                      (length (lambdaReturnType lam))
                      (lambdaParams lam)
            )
            scans
    withLoops outer_dims $ do
      forM_ scans $ \op -> do
        let lam = segBinOpLambda op
            ncomp = length (lambdaReturnType lam)
            x_params = take ncomp (lambdaParams lam)
        forM_ (zip x_params (segBinOpNeutral op)) $ \(p, ne) ->
          copyDWIM (paramName p) [] ne []
      withLoop inner_idx inner_bound $ do
        compileStms mempty (bodyStms kbody) $ do
          let all_res = map kernelResultSubExp (bodyResult kbody)
              (scan_res, map_res) = splitAt nscanres all_res
              res_chunks = segBinOpChunks scans scan_res
          forM_ (zip scans res_chunks) $ \(op, res_se) -> do
            let lam = segBinOpLambda op
                params = lambdaParams lam
                ncomp = length (lambdaReturnType lam)
                x_params = take ncomp params
                y_params = drop ncomp params
            forM_ (zip y_params res_se) $ \(p, se) ->
              copyDWIM (paramName p) [] se []
            compileStms mempty (bodyStms (lambdaBody lam)) $
              forM_ (zip x_params (bodyResult (lambdaBody lam))) $
                \(p, SubExpRes _ se) ->
                  copyDWIM (paramName p) [] se []
          if identity_post
            then do
              let dest_chunks = segBinOpChunks scans scan_dest_pes
              forM_ (zip scans dest_chunks) $ \(op, pes) -> do
                let lam = segBinOpLambda op
                    x_params = take (length pes) (lambdaParams lam)
                forM_ (zip pes x_params) $ \(pe, p) ->
                  copyDWIMFix (patElemName pe) full_is (Var (paramName p)) []
              forM_ (zip map_dest_pes map_res) $ \(pe, se) ->
                copyDWIMFix (patElemName pe) full_is se []
            else
              applyPostOpArray
                post_op
                (map paramName scan_acc_vars)
                map_res
                full_is
                dest_pes

applyPostOpArray ::
  SegPostOp GPUMem ->
  [VName] ->
  [SubExp] ->
  [Imp.TExp Int64] ->
  [PatElem LetDecMem] ->
  ImpM GPUMem () Ascend.KernelOp ()
applyPostOpArray post_op acc_vars map_res is dest_pes = do
  let lam = segPostOpLambda post_op
      params = lambdaParams lam
      nacc = length acc_vars
      acc_params = take nacc params
      map_params = drop nacc params
  dLParams params
  forM_ (zip acc_params acc_vars) $ \(p, acc) ->
    copyDWIM (paramName p) [] (Var acc) []
  forM_ (zip map_params map_res) $ \(p, se) ->
    copyDWIM (paramName p) [] se []
  compileStms mempty (bodyStms (lambdaBody lam)) $
    forM_ (zip dest_pes (bodyResult (lambdaBody lam))) $ \(pe, SubExpRes _ se) ->
      copyDWIMFix (patElemName pe) is se []

applyPostOp ::
  SegPostOp GPUMem ->
  [(VName, SubExp)] ->
  [SubExp] ->
  [Imp.TExp Int64] ->
  [PatElem LetDecMem] ->
  ImpM GPUMem () Ascend.KernelOp ()
applyPostOp post_op accs map_res is dest_pes = do
  let lam = segPostOpLambda post_op
      params = lambdaParams lam
      nacc = length accs
      acc_params = take nacc params
      map_params = drop nacc params
  dLParams params
  forM_ (zip acc_params accs) $ \(p, (acc, _)) ->
    copyDWIM (paramName p) [] (Var acc) []
  forM_ (zip map_params map_res) $ \(p, se) ->
    copyDWIM (paramName p) [] se []
  compileStms mempty (bodyStms (lambdaBody lam)) $
    forM_ (zip dest_pes (bodyResult (lambdaBody lam))) $ \(pe, SubExpRes _ se) ->
      copyDWIMFix (patElemName pe) is se []

isIdentityPostOp :: SegPostOp GPUMem -> Bool
isIdentityPostOp post_op =
  map resSubExp (bodyResult (lambdaBody lam)) == map (Var . paramName) (lambdaParams lam)
  where
    lam = segPostOpLambda post_op

compileSegHist ::
  Pat LetDecMem ->
  SegLevel ->
  SegSpace ->
  [HistOp GPUMem] ->
  KernelBody GPUMem ->
  ImpM GPUMem () Ascend.HostOp ()
compileSegHist _pat lvl space ops kbody
  | not (threadLevel lvl) =
      compilerLimitationS "The Ascend backend supports only thread-level histograms."
  | null (unSegSpace space) =
      compilerLimitationS "The Ascend backend encountered an empty histogram space."
  | otherwise = emitBatchKernel "seghist" $ \_ -> do
      dScope Nothing (scopeOfSegSpace space)
      emit $ Imp.SetScalar (segFlat space) zeroI64
      let dims = unSegSpace space
          segment_dims = init dims
          segment_is = map (Imp.le64 . fst) segment_dims
      withLoops dims $ do
        compileStms mempty (bodyStms kbody) $ do
          let res = map kernelResultSubExp (bodyResult kbody)
              split = splitHistResults ops res
          forM_ (zip ops split) $ \(hop, (bucket_res, val_res)) -> do
            let lam = histOp hop
                params = lambdaParams lam
                dests = histDest hop
                ncomp = length dests
                x_params = take ncomp params
                y_params = drop ncomp params
                bucket_is = map Imp.pe64 bucket_res
                bucket_dims = map Imp.pe64 (shapeDims (histShape hop))
                op_shape = histOpShape hop
                dest_is = segment_is ++ bucket_is
            let update = sLoopNest op_shape $ \op_is -> do
                  let full_is = dest_is ++ op_is
                  cur_vars <- forM (zip dests (lambdaReturnType lam)) $ \(dest, ty) ->
                    case ty of
                      Prim pt -> do
                        v <- dPrimS "hist_cur" pt
                        copyDWIM v [] (Var dest) (map DimFix full_is)
                        pure (v, pt)
                      _ ->
                        compilerLimitationS
                          "The Ascend backend supports only primitive histogram values."
                  out_vars <- forM cur_vars $ \(_, pt) -> dPrimS "hist_out" pt
                  dLParams params
                  forM_ (zip x_params cur_vars) $ \(p, (cur, _)) ->
                    copyDWIM (paramName p) [] (Var cur) []
                  forM_ (zip y_params val_res) $ \(p, se) ->
                    copyDWIM (paramName p) [] se (map DimFix op_is)
                  compileStms mempty (bodyStms (lambdaBody lam)) $
                    forM_ (zip out_vars (bodyResult (lambdaBody lam))) $ \(v, SubExpRes _ se) ->
                      copyDWIM v [] se []
                  forM_ (zip dests out_vars) $ \(dest, v) ->
                    copyDWIMFix dest full_is (Var v) []
            case bucket_dims of
              [] -> update
              _ -> sWhen (inBounds (Slice (map DimFix bucket_is)) bucket_dims) update
      pure ()

collectKernelFailures :: Imp.Code Ascend.KernelOp -> [Ascend.KernelFailure]
collectKernelFailures = go
  where
    go (Imp.Assert _ msg (loc, locs)) =
      [ Ascend.KernelFailure msg $
          T.unpack $ prettyStacktrace 0 $ map locText (loc : locs)
      ]
    go (x Imp.:>>: y) = go x ++ go y
    go (Imp.For _ _ c) = go c
    go (Imp.While _ c) = go c
    go (Imp.If _ x y) = go x ++ go y
    go (Imp.OnFailure x y) = go x ++ go y
    go _ = []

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
