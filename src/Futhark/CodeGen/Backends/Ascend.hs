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
import Data.Set qualified as S
import Data.Text qualified as T
import Futhark.CodeGen.Backends.Ascend.Kernel
import Futhark.CodeGen.Backends.GenericC qualified as GC
import Futhark.CodeGen.Backends.GenericC.Options
import Futhark.CodeGen.ImpCode.Ascend qualified as Imp
import Futhark.CodeGen.ImpGen.Ascend qualified as ImpGen
import Futhark.CodeGen.RTS.C (backendsAscendH, backendsAscendPreludeH)
import Futhark.Error
import Futhark.Util (zEncodeText)
import Futhark.Util.Pretty (prettyString, prettyText)
import Futhark.IR.GPUMem
import Futhark.MonadFreshNames
import Language.C.Quote.OpenCL qualified as C
import Language.C.Syntax qualified as C


copyKernelSource :: String
copyKernelSource =
  unlines
    [ "using namespace AscendC;",
      "template<typename T>",
      "__aicore__ inline void futhark_copy_lmad_body(GM_ADDR dst, GM_ADDR src, int64_t doff, int64_t soff, int32_t rank,",
      "  int64_t s0, int64_t s1, int64_t s2, int64_t s3, int64_t s4, int64_t s5, int64_t s6, int64_t s7,",
      "  int64_t d0, int64_t d1, int64_t d2, int64_t d3, int64_t d4, int64_t d5, int64_t d6, int64_t d7,",
      "  int64_t r0, int64_t r1, int64_t r2, int64_t r3, int64_t r4, int64_t r5, int64_t r6, int64_t r7) {",
      "  int64_t sh[8] = {s0,s1,s2,s3,s4,s5,s6,s7};",
      "  int64_t ds[8] = {d0,d1,d2,d3,d4,d5,d6,d7};",
      "  int64_t ss[8] = {r0,r1,r2,r3,r4,r5,r6,r7};",
      "  int64_t total = 1;",
      "  for (int32_t i = 0; i < rank; i++) total *= sh[i];",
      "  for (int64_t idx = 0; idx < total; idx++) {",
      "    int64_t rem = idx;",
      "    int64_t di = doff;",
      "    int64_t si = soff;",
      "    for (int32_t k = rank - 1; k >= 0; k--) {",
      "      int64_t c = rem % sh[k];",
      "      rem /= sh[k];",
      "      di += c * ds[k];",
      "      si += c * ss[k];",
      "    }",
      "    ((__gm__ T*)dst)[di] = ((__gm__ T*)src)[si];",
      "  }",
      "}",
      "extern \"C\" __global__ __aicore__ void futhark_copy_lmad_kernel(GM_ADDR dst, GM_ADDR src, int64_t doff, int64_t soff, int32_t rank, int32_t elem_size,",
      "  int64_t s0, int64_t s1, int64_t s2, int64_t s3, int64_t s4, int64_t s5, int64_t s6, int64_t s7,",
      "  int64_t d0, int64_t d1, int64_t d2, int64_t d3, int64_t d4, int64_t d5, int64_t d6, int64_t d7,",
      "  int64_t r0, int64_t r1, int64_t r2, int64_t r3, int64_t r4, int64_t r5, int64_t r6, int64_t r7) {",
      "  KERNEL_TASK_TYPE_DEFAULT(KERNEL_TYPE_AIV_ONLY);",
      "  if (GetBlockIdx() != 0) return;",
      "  if (elem_size == 1) futhark_copy_lmad_body<uint8_t>(dst, src, doff, soff, rank, s0,s1,s2,s3,s4,s5,s6,s7, d0,d1,d2,d3,d4,d5,d6,d7, r0,r1,r2,r3,r4,r5,r6,r7);",
      "  else if (elem_size == 2) futhark_copy_lmad_body<uint16_t>(dst, src, doff, soff, rank, s0,s1,s2,s3,s4,s5,s6,s7, d0,d1,d2,d3,d4,d5,d6,d7, r0,r1,r2,r3,r4,r5,r6,r7);",
      "  else if (elem_size == 4) futhark_copy_lmad_body<uint32_t>(dst, src, doff, soff, rank, s0,s1,s2,s3,s4,s5,s6,s7, d0,d1,d2,d3,d4,d5,d6,d7, r0,r1,r2,r3,r4,r5,r6,r7);",
      "  else if (elem_size == 8) futhark_copy_lmad_body<uint64_t>(dst, src, doff, soff, rank, s0,s1,s2,s3,s4,s5,s6,s7, d0,d1,d2,d3,d4,d5,d6,d7, r0,r1,r2,r3,r4,r5,r6,r7);",
      "}",
      "extern \"C\" int futhark_ascend_copy_lmad(void* stream, int32_t elem_size, void* dst, int64_t doff, void* src, int64_t soff, int32_t rank, const int64_t* shape, const int64_t* dststrides, const int64_t* srcstrides) {",
      "  int64_t s[8] = {0}, d[8] = {0}, r[8] = {0};",
      "  for (int32_t i = 0; i < rank && i < 8; i++) { s[i] = shape[i]; d[i] = dststrides[i]; r[i] = srcstrides[i]; }",
      "  futhark_copy_lmad_kernel<<<1, nullptr, stream>>>((GM_ADDR)dst, (GM_ADDR)src, doff, soff, rank, elem_size,",
      "    s[0],s[1],s[2],s[3],s[4],s[5],s[6],s[7], d[0],d[1],d[2],d[3],d[4],d[5],d[6],d[7], r[0],r[1],r[2],r[3],r[4],r[5],r[6],r[7]);",
      "  return 0;",
      "}",
      ""
    ]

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
  let funs = case host_defs of
        Imp.Definitions _ _ _ (Imp.Functions fs) -> M.fromList fs
      fun_names = M.keysSet funs
      called code = Imp.calledFuncs (const mempty) code `S.intersection` fun_names
      initial = S.unions [called (Imp.kernelBody k) | (_, k) <- kernels]
      device_funs = close_calls initial
        where
          close_calls seen =
            let next =
                  seen
                    <> S.unions
                      [ called (Imp.functionBody fn)
                        | n <- S.toList seen,
                          Just fn <- [M.lookup n funs]
                      ]
             in if next == seen then seen else close_calls next
      helper_results = render_helpers 1000000 (M.toList funs)
        where
          render_helpers _ [] = []
          render_helpers base ((n, fn) : rest)
            | n `S.member` device_funs =
                let (proto, lines, failures) =
                      renderDeviceFunction device_funs base n fn
                 in (proto, lines, failures)
                      : render_helpers (base + length failures + 1) rest
            | otherwise = render_helpers base rest
      device_src =
        map (\(proto, _, _) -> proto) helper_results
          ++ concatMap (\(_, lines, _) -> lines) helper_results
      helper_failures =
        M.fromList (concatMap (\(_, _, failures) -> failures) helper_results)
      mk_info (name, kernel) =
        let plan = compileKernel device_funs kernel
         in ( name,
              ( kernel,
                plan {planFailures = planFailures plan <> helper_failures}
              )
            )
      infos = M.fromList $ map mk_info kernels
      asc_source =
        T.unlines $
          [ "#include \"kernel_operator.h\"",
            "",
            "using namespace AscendC;"
          ]
            ++ [backendsAscendPreludeH]
            ++ [T.pack copyKernelSource]
            ++ map T.pack device_src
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
                ((Space "device", DefaultSpace), copyHostToDeviceBulk),
                ((DefaultSpace, Space "device"), copyDeviceToHostBulk)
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
                          "int64_t tile_len",
                          "void* failure_flag",
                          "void* failure_args"
                        ]
                          ++ [ wrapperParamType arg
                                 ++ " "
                                 ++ wrapperParamName i arg
                               | (i, arg) <- kargs
                             ]
                      )
          ]
      prototype_text = protos ++ T.unpack (failureFunctions infos)
      runtime_text = T.unpack backendsAscendH
  mapM_ GC.earlyDecl [C.cunit|$esc:runtime_text
                                $esc:prototype_text|]
  GC.generateProgramStruct
  GC.headerDecl
    GC.InitDecl
    [C.cedecl|void futhark_context_config_set_device(struct futhark_context_config *cfg, const char* s);|]

failureFunctions :: M.Map Name KernelInfo -> T.Text
failureFunctions infos =
  T.unlines $
    map (T.pack . failureDef) $
      [ (name, failures)
        | (name, (_, plan)) <- M.toList infos,
          let failures = M.toList (planFailures plan),
          not (null failures)
      ]

failureFunName :: Name -> String
failureFunName name =
  "futhark_ascend_failure_" ++ T.unpack (zEncodeText $ prettyText name)

failureDef :: (Name, [(Int, Imp.KernelFailure)]) -> String
failureDef (name, failures) =
  unlines $
    [ "static char* " ++ failureFunName name ++ "(int failure_idx, int64_t args[]) {",
      "  (void)args;",
      "  switch (failure_idx) {"
    ]
      ++ concatMap failureCase failures
      ++ [ "    default: return strdup(\"Unknown Ascend kernel failure.\\n\");",
           "  }",
           "}"
         ]
  where
    failureCase (i, Imp.KernelFailure (ErrorMsg parts) backtrace) =
      let (fmt, args) = renderErrorParts parts
          fmt' = fmt ++ "\n" ++ escapePercent backtrace
          arg_str = if null args then "" else ", " ++ intercalate ", " args
       in [ "    case " ++ show i ++ ": return msgprintf(\""
              ++ escapeCString fmt'
              ++ "\""
              ++ arg_str
              ++ ");"
          ]
    renderErrorParts = go (0 :: Int)
      where
        go _ [] = ("", [])
        go i (ErrorString s : rest) =
          let (f, a) = go i rest
           in (escapePercent (T.unpack s) ++ f, a)
        go i (ErrorVal _ _ : rest) =
          let (f, a) = go (i + 1) rest
           in ("%lld" ++ f, ("(long long)args[" ++ show i ++ "]") : a)
    escapePercent = concatMap (\c -> if c == '%' then "%%" else [c])
    escapeCString = concatMap esc
      where
        esc '"' = "\\\""
        esc '\\' = "\\\\"
        esc '\n' = "\\n"
        esc '\r' = "\\r"
        esc '\t' = "\\t"
        esc c = [c]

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
        [ [C.cexp|ctx->stream|],
          [C.cexp|$id:blocks|],
          [C.cexp|$id:n|],
          [C.cexp|$id:tile|],
          [C.cexp|ctx->failure_flag_dev|],
          [C.cexp|ctx->failure_args_dev|]
        ]
          ++ arg_exps
  failure_label <- GC.failureJump
  let failure_check =
        if M.null (planFailures plan)
          then [C.cstm|;|]
          else
            let failfun = C.toIdent (failureFunName name) noLoc
             in [C.cstm|
                  {
                    typename int32_t ascend_fail_idx = -1;
                    typename int64_t ascend_fail_args[256];
                    if (ascend_failure_read(ctx, &ascend_fail_idx, ascend_fail_args) != 0) {
                      err = 1;
                      $stm:failure_label;
                    }
                    if (ascend_fail_idx >= 0) {
                      set_error(ctx, $id:failfun(ascend_fail_idx, ascend_fail_args));
                      err = FUTHARK_PROGRAM_ERROR;
                      $stm:failure_label;
                    }
                  }
                |]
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
          $stm:failure_check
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
copyDeviceBulk = copyBulk True "device-to-device" "ascend_memcpy_d2d"
copyDeviceToHostBulk :: GC.DoCopy Imp.HostOp ()
copyDeviceToHostBulk = copyBulk False "device-to-host" "ascend_memcpy_d2h"
copyHostToDeviceBulk :: GC.DoCopy Imp.HostOp ()
copyHostToDeviceBulk = copyBulk False "host-to-device" "ascend_memcpy_h2d"

copyBulk ::
  Bool ->
  String ->
  String ->
  GC.DoCopy Imp.HostOp ()
copyBulk is_device desc fun _sync t shape dst (Count dstoff, dststrides) src (Count srcoff, srcstrides) = do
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
      pad n xs = xs ++ replicate (n - length xs) [C.cexp|0|]
      to_device = fun == "ascend_memcpy_h2d"
      to_device_int :: Int
      to_device_int = if to_device then 1 else 0
      (host_ptr, host_off, host_strides) =
        if to_device
          then (src, srcoff, [C.cexp|copy_src_strides|])
          else (dst, dstoff, [C.cexp|copy_dst_strides|])
      (dev_ptr, dev_off, dev_strides) =
        if to_device
          then (dst, dstoff, [C.cexp|copy_dst_strides|])
          else (src, srcoff, [C.cexp|copy_src_strides|])
  if r == 0
    then GC.stm call
    else do
      let shape_inits = [[C.cinit|$exp:e|] | e <- shape_exps]
          dst_inits = [[C.cinit|$exp:e|] | e <- dststr_exps]
          src_inits = [[C.cinit|$exp:e|] | e <- srcstr_exps]
          shape8 = pad 8 shape_exps
          dst8 = pad 8 dststr_exps
          src8 = pad 8 srcstr_exps
          shape8_inits = [[C.cinit|$exp:e|] | e <- shape8]
          dst8_inits = [[C.cinit|$exp:e|] | e <- dst8]
          src8_inits = [[C.cinit|$exp:e|] | e <- src8]
      if is_device
        then
          GC.stm
            [C.cstm|
              {
                typename int64_t copy_shape[8] = { $inits:shape8_inits };
                typename int64_t copy_dst_strides[8] = { $inits:dst8_inits };
                typename int64_t copy_src_strides[8] = { $inits:src8_inits };
                if (lmad_memcpyable($int:r, copy_dst_strides, copy_src_strides, copy_shape)) {
                  $stm:call
                } else if ($int:r <= 8) {
                  err = futhark_ascend_copy_lmad(ctx->stream, $int:pbytes, $exp:dst, $exp:dstoff,
                                                 $exp:src, $exp:srcoff, $int:r,
                                                 copy_shape, copy_dst_strides, copy_src_strides);
                  if (err != 0) { $stm:failure }
                } else {
                  set_error(ctx, msgprintf("Ascend backend does not support device copy rank > 8.\n"));
                  err = 1;
                  $stm:failure;
                }
              }
            |]
        else
          GC.stm
            [C.cstm|
              {
                typename int64_t copy_shape[$int:r] = { $inits:shape_inits };
                typename int64_t copy_dst_strides[$int:r] = { $inits:dst_inits };
                typename int64_t copy_src_strides[$int:r] = { $inits:src_inits };
                if (lmad_memcpyable($int:r, copy_dst_strides, copy_src_strides, copy_shape)) {
                  $stm:call
                } else if ($int:r <= 8) {
                  err = ascend_copy_lmad_host(
                    ctx, $int:to_device_int, $int:pbytes,
                    $exp:host_ptr, $exp:host_off,
                    $exp:dev_ptr, $exp:dev_off,
                    $int:r, copy_shape,
                    $exp:dev_strides, $exp:host_strides);
                  if (err != 0) { $stm:failure }
                } else {
                  set_error(ctx, msgprintf("Ascend backend does not support %s copy rank > 8.\n", $string:desc));
                  err = 1;
                  $stm:failure
                }
              }
            |]
