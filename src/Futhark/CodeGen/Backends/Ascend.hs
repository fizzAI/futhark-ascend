{-# LANGUAGE QuasiQuotes #-}

-- | C and Ascend C code generation for the Ascend backend.
module Futhark.CodeGen.Backends.Ascend
  ( compileProg,
    GC.CParts (..),
    GC.asLibrary,
    GC.asExecutable,
    GC.asServer,
  )
where

import Control.Monad
import Data.List (intercalate)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Futhark.CodeGen.Backends.Ascend.Kernel
import Futhark.CodeGen.Backends.GenericC qualified as GC
import Futhark.CodeGen.Backends.GenericC.Options
import Futhark.CodeGen.ImpCode.Ascend qualified as Imp
import Futhark.CodeGen.ImpGen.Ascend qualified as ImpGen
import Futhark.CodeGen.RTS.C (backendsAscendH)
import Futhark.Error
import Futhark.IR.GPUMem
import Futhark.MonadFreshNames
import Language.C.Quote.OpenCL qualified as C
import Language.C.Syntax qualified as C

cliOptions :: [Option]
cliOptions =
  [ Option
      { optionLongName = "device",
        optionShortName = Just 'd',
        optionArgument = RequiredArgument "NAME",
        optionDescription = "Use the first Ascend device whose name contains the given string, or #N for a device index.",
        optionAction = [C.cstm|futhark_context_config_set_device(cfg, optarg);|]
      }
  ]

deviceMemoryType :: GC.MemoryType Imp.HostOp ()
deviceMemoryType "device" = pure [C.cty|void*|]
deviceMemoryType space =
  error $ "Ascend backend does not support '" ++ space ++ "' memory space."

-- | Compile a GPUMem program to C host code and Ascend C kernel code.
compileProg ::
  (MonadFreshNames m) =>
  T.Text ->
  Prog GPUMem ->
  m (ImpGen.Warnings, GC.CParts, T.Text)
compileProg version prog = do
  (ws, Imp.Program kernels host_defs) <- ImpGen.compileProg prog
  let mk_info (name, kernel) = (name, (kernel, compileKernel kernel))
      infos = M.fromList $ map mk_info kernels
      asc_source =
        T.unlines $
          ["#include \"kernel_operator.h\"", ""]
            ++ map (planSource . snd) (M.elems infos)
  cparts <-
    GC.compileProg
      "ascend"
      version
      (operations infos)
      (mkBoilerplate infos)
      ""
      (Space "device", [Space "device", DefaultSpace])
      cliOptions
      host_defs
  pure (ws, cparts, asc_source)
  where
    operations :: M.Map Name KernelInfo -> GC.Operations Imp.HostOp ()
    operations kernel_infos =
      GC.defaultOperations
        { GC.opsCompiler = callKernel kernel_infos,
          GC.opsMemoryType = deviceMemoryType,
          GC.opsWriteScalar = writeScalarAscend,
          GC.opsReadScalar = readScalarAscend,
          GC.opsAllocate = allocateAscend,
          GC.opsDeallocate = deallocateAscend,
          GC.opsCopy = copyAscend,
          GC.opsCopies =
            M.fromList
              [ ((Space "device", Space "device"), copyDeviceBulk),
                ((Space "device", DefaultSpace), copyDeviceToHostBulk),
                ((DefaultSpace, Space "device"), copyHostToDeviceBulk)
              ]
              <> GC.opsCopies GC.defaultOperations,
          GC.opsFatMemory = True
        }

type KernelInfo = (Imp.Kernel, KernelPlan)

mkBoilerplate ::
  M.Map Name KernelInfo ->
  GC.CompilerM Imp.HostOp () ()
mkBoilerplate infos = do
  let protos =
        unlines
          [ "extern int "
              ++ T.unpack (wrapperName name)
              ++ "("
              ++ params
              ++ ");"
            | (name, (kernel, _)) <- M.toList infos,
              let kargs = zip [0 ..] (Imp.kernelArgs kernel),
              let params =
                    intercalate
                      ", "
                      ( [ "void* stream",
                          "uint32_t blocks",
                          "int64_t n",
                          "int64_t tile_len"
                        ]
                          ++ [ wrapperParamType arg
                                 ++ " "
                                 ++ wrapperParamName i arg
                               | (i, arg) <- kargs
                             ]
                      )
          ]
      prototype_text = protos
      runtime_text = T.unpack backendsAscendH
  mapM_ GC.earlyDecl [C.cunit|$esc:runtime_text
                                $esc:prototype_text|]
  GC.generateProgramStruct
  GC.headerDecl
    GC.InitDecl
    [C.cedecl|void futhark_context_config_set_device(struct futhark_context_config *cfg, const char* s);|]

callKernel :: M.Map Name KernelInfo -> GC.OpCompiler Imp.HostOp ()
callKernel infos (Imp.LaunchKernel kernel) = do
  let name = Imp.kernelName kernel
  (_, plan) <- case M.lookup name infos of
    Just x -> pure x
    Nothing ->
      compilerBugS $
        "Ascend launch of unknown kernel " ++ prettyString name
  extent <- GC.compileExp $ untyped (Imp.kernelElements kernel)
  arg_exps <-
    forM (Imp.kernelArgs kernel) $ \arg -> case arg of
      Imp.ScalarKArg v pt -> GC.compileExp $ Imp.var v pt
      Imp.MemKArg v space -> GC.rawMem v space
  n_id <- newVName "ascend_n"
  tile_id <- newVName "ascend_tile_len"
  blocks_id <- newVName "ascend_blocks"
  let n = C.toIdent n_id noLoc
      tile = C.toIdent tile_id noLoc
      blocks = C.toIdent blocks_id noLoc
      wname = C.toIdent (T.unpack (wrapperName name)) noLoc
      bytes_per_elem = max 1 (planUBBytesPerElem plan)
      align = planTileAlign plan
      call_args =
        [[C.cexp|ctx->stream|], [C.cexp|$id:blocks|], [C.cexp|$id:n|], [C.cexp|$id:tile|]]
          ++ arg_exps
  failure_label <- GC.failureJump
  GC.stm
    [C.cstm|
      {
        typename int64_t $id:n = $exp:extent;
        if ($id:n > 0) {
          typename int64_t $id:tile = (typename int64_t)(ctx->max_ub_bytes / $int:bytes_per_elem);
          $id:tile = ($id:tile / $int:align) * $int:align;
          if ($id:tile < $int:align) {
            set_error(ctx, strdup("Ascend kernel has insufficient UB space for a single tile.\n"));
            err = 1;
            $stm:failure_label;
          }
          typename int64_t num_tiles = ($id:n + $id:tile - 1) / $id:tile;
          typename uint32_t $id:blocks = (typename uint32_t)(num_tiles < (typename int64_t)ctx->max_vector_cores
                                             ? num_tiles
                                             : (typename int64_t)ctx->max_vector_cores);
          err = $id:wname($args:call_args);
          if (err != 0) {
            $stm:failure_label;
          }
          if (ascend_sync(ctx) != FUTHARK_SUCCESS) {
            err = 1;
            $stm:failure_label;
          }
        }
      }
    |]
callKernel _ (Imp.GetSize v key _) =
  GC.stm
    [C.cstm|$id:v = ctx->cfg->tuning_params[tuning_param_indexes.$id:key].val;|]
callKernel _ (Imp.CmpSizeLe v key _ x) = do
  x' <- GC.compileExp x
  GC.stm [C.cstm|$id:v = ctx->cfg->tuning_params[tuning_param_indexes.$id:key].val <= $exp:x';|]
callKernel _ (Imp.GetSizeMax v size_class) =
  GC.stm [C.cstm|$id:v = $exp:(maxSizeExpression size_class);|]
callKernel _ (Imp.GetBookkeeping _ _) =
  compilerLimitationS
    "Ascend backend does not yet support bookkeeping buffers."

maxSizeExpression :: SizeClass -> C.Exp
maxSizeExpression size_class = case size_class of
  SizeGrid -> [C.cexp|ctx->max_grid_size|]
  SizeThreadBlock -> [C.cexp|ctx->max_thread_block_size|]
  SizeSharedMemory -> [C.cexp|ctx->max_shared_memory|]
  SizeTile -> [C.cexp|ctx->max_tile_size|]
  SizeRegTile -> [C.cexp|0|]
  SizeThreshold {} -> [C.cexp|0|]
  SizeRegisters -> [C.cexp|ctx->max_registers|]
  SizeCache -> [C.cexp|ctx->max_cache|]

writeScalarAscend :: GC.WriteScalar Imp.HostOp ()
writeScalarAscend mem i t "device" _ val = do
  val' <- newVName "write_tmp"
  GC.item [C.citem|$ty:t $id:val' = $exp:val;|]
  p <- GC.provenanceExp
  GC.stm
    [C.cstm|if ((err = ascend_scalar_to_device(ctx, $exp:p, $exp:mem,
                                               $exp:i * sizeof($ty:t), sizeof($ty:t), &$id:val')) != 0)
            { goto cleanup; }|]
writeScalarAscend _ _ _ space _ _ =
  error $ "Cannot write to '" ++ space ++ "' memory space."

readScalarAscend :: GC.ReadScalar Imp.HostOp ()
readScalarAscend mem i t "device" _ = do
  val <- newVName "read_res"
  GC.decl [C.cdecl|$ty:t $id:val;|]
  p <- GC.provenanceExp
  GC.stm
    [C.cstm|if ((err = ascend_scalar_from_device(ctx, $exp:p, &$id:val, $exp:mem,
                                                 $exp:i * sizeof($ty:t), sizeof($ty:t))) != 0)
            { goto cleanup; }|]
  pure [C.cexp|$id:val|]
readScalarAscend _ _ _ space _ =
  error $ "Cannot read from '" ++ space ++ "' memory space."

allocateAscend :: GC.Allocate Imp.HostOp ()
allocateAscend mem size tag "device" =
  pure
    [C.cexp|ascend_alloc(ctx, ctx->log, (size_t)$exp:size, $exp:tag,
                          &$exp:mem, (size_t*)&$exp:size)|]
allocateAscend _ _ _ space =
  error $ "Cannot allocate in '" ++ space ++ "' memory space."

deallocateAscend :: GC.Deallocate Imp.HostOp ()
deallocateAscend mem size tag "device" =
  GC.stm [C.cstm|ascend_free(ctx, $exp:mem, $exp:size, $exp:tag);|]
deallocateAscend _ _ _ space =
  error $ "Cannot deallocate in '" ++ space ++ "' space."

copyAscend :: GC.Copy Imp.HostOp ()
copyAscend _ dstmem dstidx (Space "device") srcmem srcidx (Space "device") nbytes = do
  p <- GC.provenanceExp
  GC.stm
    [C.cstm|err = ascend_memcpy_d2d(ctx, $exp:p, $exp:dstmem, $exp:dstidx,
                                    $exp:srcmem, $exp:srcidx, $exp:nbytes);|]
copyAscend _ dstmem dstidx DefaultSpace srcmem srcidx (Space "device") nbytes = do
  p <- GC.provenanceExp
  GC.stm
    [C.cstm|err = ascend_memcpy_d2h(ctx, $exp:p, $exp:dstmem, $exp:dstidx,
                                    $exp:srcmem, $exp:srcidx, $exp:nbytes);|]
copyAscend _ dstmem dstidx (Space "device") srcmem srcidx DefaultSpace nbytes = do
  p <- GC.provenanceExp
  GC.stm
    [C.cstm|err = ascend_memcpy_h2d(ctx, $exp:p, $exp:dstmem, $exp:dstidx,
                                    $exp:srcmem, $exp:srcidx, $exp:nbytes);|]
copyAscend _ dstmem dstidx DefaultSpace srcmem srcidx DefaultSpace nbytes =
  GC.copyMemoryDefaultSpace dstmem dstidx srcmem srcidx nbytes
copyAscend _ _ _ destspace _ _ srcspace _ =
  error $ "Cannot copy to " ++ show destspace ++ " from " ++ show srcspace

copyDeviceBulk :: GC.DoCopy Imp.HostOp ()
copyDeviceBulk = copyBulk "device-to-device" "ascend_memcpy_d2d"
copyDeviceToHostBulk :: GC.DoCopy Imp.HostOp ()
copyDeviceToHostBulk = copyBulk "device-to-host" "ascend_memcpy_d2h"
copyHostToDeviceBulk :: GC.DoCopy Imp.HostOp ()
copyHostToDeviceBulk = copyBulk "host-to-device" "ascend_memcpy_h2d"

copyBulk ::
  String ->
  String ->
  GC.DoCopy Imp.HostOp ()
copyBulk desc fun _sync t shape dst (Count dstoff, dststrides) src (Count srcoff, srcstrides) = do
  let r = length shape
      pbytes = primByteSize t :: Int
      shape_exps = [e | Count e <- shape]
      dststr_exps = [e | Count e <- dststrides]
      srcstr_exps = [e | Count e <- srcstrides]
      total =
        foldl
          (\a e -> [C.cexp|$exp:a * $exp:e|])
          [C.cexp|1|]
          shape_exps
      dstoff' = [C.cexp|$exp:dstoff * $int:pbytes|]
      srcoff' = [C.cexp|$exp:srcoff * $int:pbytes|]
      nbytes = [C.cexp|$exp:total * $int:pbytes|]
      fun_id = C.toIdent fun noLoc
  failure <- GC.failureJump
  let call =
        [C.cstm|
          { err = $id:fun_id(ctx, NULL, $exp:dst, $exp:dstoff',
                             $exp:src, $exp:srcoff', $exp:nbytes);
            if (err != 0) { $stm:failure } }
        |]
  if r == 0
    then GC.stm call
    else do
      let shape_inits = [[C.cinit|$exp:e|] | e <- shape_exps]
          dst_inits = [[C.cinit|$exp:e|] | e <- dststr_exps]
          src_inits = [[C.cinit|$exp:e|] | e <- srcstr_exps]
      GC.stm
        [C.cstm|
          {
            typename int64_t copy_shape[$int:r] = { $inits:shape_inits };
            typename int64_t copy_dst_strides[$int:r] = { $inits:dst_inits };
            typename int64_t copy_src_strides[$int:r] = { $inits:src_inits };
            if (!lmad_memcpyable($int:r, copy_dst_strides, copy_src_strides, copy_shape)) {
              set_error(ctx, msgprintf("Ascend backend does not yet support strided %s copies.\n", $string:desc));
              err = 1;
              $stm:failure;
            }
            $stm:call
          }
        |]
