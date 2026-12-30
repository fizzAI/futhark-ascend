# Plan: compile Futhark to Ascend C

Add `futhark ascend` as an experimental, ahead-of-time backend. Generate C99 for the host and Ascend C for the NPU. Keep the existing Futhark C API, executable interface, and server protocol. Building Futhark and generating library sources must not require CANN, BiSheng, or a device.

Start with the separated Vector (AIV) and Cube (AIC) architecture `dav-2201` on Atlas A2/A3, using CANN 8.5 as the initial toolchain to validate. Check the actual SoC before claiming support. This excludes the `3002` Atlas 200I/500 A2 devices. The first release uses only Vector cores and one device per context.

**First acceptance test:** compile `tests/saxpy.fut` without changing the program. Its two maps should become one generated vector kernel with a scalar argument, two array inputs, and one output. Confirm the generated code performs multiply and add on the NPU, with no intermediate array in global memory. Check the existing three-element test as well as empty, full-tile, and multi-core inputs. This is a test of general map lowering, not a special case for SAXPY.

## Where to add the backend

Branch at `GPUMem`, before `Futhark.CodeGen.ImpGen.GPU`. At this point `IR/SegOp.hs` still describes the iteration space, kernel body, reduction operators, and results. Memory blocks and array layouts are explicit. Later, `CodeGen/ImpCode/GPU.hs` describes individual threads, barriers, warp operations, and shared allocations. Translating those instructions to Ascend C would require reconstructing which operations can act on whole vectors. Neither a new target in `CodeGen/ImpGen/GPU/ToOpenCL.hs` nor a replacement for just `rts/c/backends/hip.h` solves that problem.

Proposed flow (Haskell paths below are relative to `src/Futhark/`):

```text
SOACS -> standardPipeline -> Ascend-specific selection of GPU passes -> GPUMem
      -> CodeGen/ImpGen/Ascend.hs
          -> ordinary host ImpCode with Ascend launches -> GenericC -> program.c
          -> checked, tiled kernel descriptions -> Ascend C emitter -> program.asc
```

Use the existing typed representations and pass validation. Do not add a new family of core IRs, a GPU thread emulator, or a second implementation of the C API.

## 1. Establish the toolchain and runtime boundary

Before implementing general kernels, validate a minimal two-file program on the intended CANN installation. Confirm the following details and record the working compile and link options in the backend documentation:

- Compile the host as C99 with `CC`/`CFLAGS`. Compile `.asc` with `bisheng --npu-arch=dav-2201` and link the host object, generated device code, AscendCL, and required runtime libraries. Check both executable and position-independent library builds. Keep C99 constructs out of the Ascend C++ compilation unit.
- Put the `__global__ __aicore__` kernels and their host launch wrappers in `.asc`. Export wrappers with `extern "C"`. Use direct kernel launches on the supplied stream, not framework operator registration or runtime source compilation. Verify scalar argument widths, pointer passing, launch error reporting, and how to query the Vector core count and usable unified buffer (UB) size.
- Generate both sides of each wrapper declaration from one ordered list of arguments. Use fixed-width scalars, device pointers, and explicit lengths and offsets. Keep C++ objects out of the C interface. Add workspace or an aligned tiling record only when a kernel requires it.

**Done when:** C code can launch a Vector-only copy, retrieve the correct unaligned-length result, and report a failed launch or synchronization through a return code. Resolve toolchain uncertainties here, before encoding assumptions in the generator.

## 2. Produce and validate the input to code generation

In `Passes.hs`, add `ascendMemPipeline :: Pipeline SOACS GPUMem`. Reuse `standardPipeline` for inlining, fusion, and differentiation. Use `flattenSOACs ["only_full"]` initially to avoid generating alternative GPU block schedules. Retain simplification, dead-function removal, `addGlobalParams`, `unstreamGPU`, and `addGrid`. Omit GPU loop tiling, GPU layout reordering, and moving scalar host work into `GPUBody` initially. Extract the common `GPU.explicitAllocations` through `expandAllocations` sequence from `gpumemPipeline` without changing existing backends' pass order.

Two constraints matter here:

- `Pass/ExplicitAllocations/GPU.hs` and `Pass/ExpandAllocations.hs` require grid information. Do not use `noGrid` or equate a GPU block size with Ascend `blockDim`. Initially support only maps whose memory accesses and results are independent of the physical worker ID (`segFlat`). For this subset, use a logical `SizeThreadBlock` of one and cap `CalcNumBlocks` by the available Vector cores, retaining the positive minimum for bookkeeping. Reject unhandled `SizeOp`s. Choose the actual Vector launch from the logical `SegSpace`. Before accepting expanded per-worker scratch, define how each live tile element maps to a distinct allocated slot and test that allocation and indexing agree.
- Flattening attributes in source can override pass defaults. Inspect the actual `GPUMem` program, including constants, called functions and all remaining branches. Initially accept top-level `SegThread` maps with scalar `Returns`, contiguous unit-stride accesses, and supported arithmetic. Reject `SegBlock`, `SegThreadInBlock`, tile results, unsupported `GPUBody`s, and unimplemented effects with `compilerLimitation` and the operation, type/layout, and source location when available. Never silently remove checks, downcast values, or run unsupported parallel work on the CPU.

Add `--ascend-mem` to `CLI/Dev.hs` using the existing `GPUMem` representation. As the backend becomes available, add `--backend=ascend` and a `--compile-imp-ascend` dump via `GPUMemAction` so developers can inspect lowered kernels without invoking BiSheng.

**Done when:** the first map yields a supported representation, known unsupported programs produce specific diagnostics, and the existing GPU pipelines are unchanged.

## 3. Lower host operations and generate the C runtime

- Define `CodeGen/ImpCode/Ascend.hs` with a launch operation and a compact kernel description: typed inputs and outputs, logical extents, memory access expressions, ordered computation, and local storage requirements. Include all captured buffers and shape variables in `FreeIn` so memory remains live through each launch. Keep source provenance for errors and profiling.
- In `CodeGen/ImpGen/Ascend.hs`, use `ImpGen.compileProg` with `Space "device"` and backend `Operations`. Reuse host control flow, calls, `compileAlloc`, `compileEnsureDirect`, and `lmadCopy`. Intercept device operations, including bulk `Iota` and `Replicate`, before generic lowering produces host loops with one device transfer per element. Implement or reject each explicitly.
- In `CodeGen/Backends/Ascend.hs`, use `GenericC.compileProg` with backend name `ascend`, device arrays, and both device and default memory spaces. Extend `GenericC.defaultOperations` for launches, device memory types, allocation, release, scalar access, and copies. Return `CParts` plus the `.asc` source. Retain GenericC's reference counting, manifest, error paths, and CLI/server generation.
- Add `rts/c/backends/ascend.h`, embedded via `CodeGen/RTS/C.hs`. Implement the configuration, context, and synchronization functions expected by `rts/c/context.h`. Route AscendCL errors through `set_error` and Futhark return codes, including delayed errors from `aclrtSynchronizeStream` in `futhark_context_sync`. Manage AscendCL initialization separately from each context's device, current context, and stream. Support multiple contexts and partial initialization failure. Do not reset a device or finalize a runtime another context or caller still uses.
- Start with synchronous `aclrtMemcpy` and checked stream completion after launches. Use `aclrtMalloc`/`aclrtFree` for global memory (GM). Respect byte counts versus element offsets, zero-size arrays, allocation failures, and all three device transfer directions. Only use a bulk copy for compatible contiguous layouts. Preserve `Imp.Copy` shape, offsets, and strides for other layouts; add a strided copy kernel before accepting them. Never dereference device memory on the host.

**Done when:** a library caller can create two contexts, round-trip arrays, query errors, and release resources independently. No GPU runtime compilation, GPU tuning defaults, or GPU-specific helper kernels are required.

## 4. Generate tiled Ascend C maps

Implement the emitter in `CodeGen/Backends/Ascend/Kernel.hs`. Start with contiguous `f32` loads, scalar broadcasts, addition, subtraction, multiplication, and stores. Keep shape and address arithmetic 64-bit and check narrower Ascend API arguments. In `ImpGen/Ascend.hs`, classify each value as uniform across the tile or varying by element. Lower uniform expressions once and select a vector or vector-scalar instruction for each varying expression. Preserve evaluation order and reject operations without a verified equivalent. Keep these decisions out of the source printer. Use the array layout descriptors (LMADs) for both input and destination addresses. Require disjoint writes and prove any in-place reuse safe before vectorizing.

1. Generate host code to compute a tile length from usable UB bytes, all simultaneously live input/output and temporary buffers, alignment, and API count limits. Start with single buffering. Round each allocation to 32 bytes and enforce the limit of eight queue buffers per position. Pass the chosen length to the kernel. Reduce the tile size for byte limits; reuse buffers or reject the kernel if it exceeds the queue count.
2. Skip an empty map. Otherwise launch `min(available AIVs, number of tiles)` blocks. Start each block at tile `GetBlockIdx()` and advance by `GetBlockNum()` to assign nonoverlapping tiles. Recover logical indices from `SegSpace` when needed. Keep tile count, physical core count, and element count distinct.
3. Emit `KERNEL_TYPE_AIV_ONLY`, a kernel-local `TPipe`, `GlobalTensor` views, `TQue` transfers, and `TBuf` temporaries. Copy inputs to UB, perform the vector operations on `LocalTensor`s, then copy outputs to GM. Pair queue allocation, enqueue, dequeue, and release. Reuse temporaries only after their last use.
4. Use aligned `DataCopy` where legal. For partial tiles use supported `DataCopyPad` transfers and valid compute counts or masks. Never read past an input or overwrite a neighboring slice. Avoid scalar GM writes across cores; if later needed, handle cache-line ownership and explicit cache maintenance.

**Done when:** the first acceptance test passes, every valid index is written once, and a chain of kernels keeps intermediate arrays on the device.

## 5. Expose the command and test the first release

Register `CLI/Ascend.hs` via `compilerMain` and `CLI/Main.hs`. Add `compileAscendAction` to `Actions.hs`, following the existing warning and output handling. Register modules and embedded sources in `futhark.cabal`. Respect `-o`, `--safe`, and entry-point selection.

| Mode | Output |
| --- | --- |
| `--library` | `.h`, `.c`, `.asc`, and `.json` with backend `ascend`. No external tools invoked. |
| `--executable` (default) | Generate both sources, compile and link the normal executable. |
| `--server` | Same build with `GenericC.asServer`. Required by `futhark test` and `futhark bench`. |

Preserve tool stderr and identify the failed compile or link step. Document the validated CANN environment, architecture, device selection, library build, and supported subset in `docs/man/futhark-ascend.rst`. Register it in `docs/index.rst`, `docs/conf.py`, and `docs/man/futhark.rst`.

Plan three independent levels of testing:

- **Without CANN:** add unit tests under `src-testing/` for eligibility, captured arguments, tile coverage, UB bounds, offset arithmetic, and diagnostics. Inspect generated library sources for matching wrapper signatures, fusion, and tail handling. Check the JSON manifest. Include a regression check for existing GPU pass order and output.
- **With the toolkit:** compile and link representative source pairs, including a C library client in `tests_lib/c/`. Check missing-tool diagnostics separately. Keep toolkit-dependent tests opt-in.
- **On hardware:** add a focused `test-ascend` Makefile target using `futhark test --backend=ascend` on supported fixtures. Compare with `futhark c` using exact integer results and the project's floating-point tolerances. Test lengths 0, 1, around 32-byte and tile boundaries, and beyond one round of tiles per core. Include mismatched shapes, repeated server calls, and context cleanup. Use msSanitizer for bounds, initialization, and synchronization checks. Confirm via profiling that the expected kernels ran.

## 6. Extend coverage in dependency order

1. **More maps and layouts.** Add multidimensional indexing, strided copies, slices, transposes, `Iota`, `Replicate`, and multiple results. Maintain a tested operation/type table for `i32`, `f16`, comparisons, conversions, and math functions. Check overflow, rounding, NaNs, and signed zero against Futhark semantics. Reject unsupported `f64` operations rather than narrowing them.
2. **Control flow and failures.** Add per-element branches, loops, device calls and assertions. Use a separate failure record per block, stop unsafe accesses, then check records before dependent work. Reconstruct Futhark's error and backtrace on the host. Test `--safe`, bounds failures, and recovery between server calls.
3. **Reductions and scans.** Start with `SegRed` sums, then handle segmented and fused results. Write per-tile partials to GM and combine in subsequent launches on the same stream. Preserve neutral elements for empty segments and operand order for noncommutative operations. For `SegScan`, scan tiles, scan their totals, then apply carries and the post-operation. Check `tests/segredomap/` and non-power-of-two sizes.
4. **Irregular updates.** Implement `SegHist` and `WithAcc` only with verified atomic semantics or a private-partials-and-merge algorithm. Test collisions and out-of-range indices using `tests/hist/`, `tests/accs/`, and `tests/scatter/`. Expand the supported test set explicitly as coverage grows.
5. **Performance and Cube support.** Measure launch, transfer, and compute time with `futhark bench` and `msprof` before adding asynchronous copies, buffer reuse, or double buffering. For matrix multiplication, recognize eligible contractions before lowering destroys their structure. Check layouts, accumulation precision, and workspace requirements before selecting the Ascend C Matmul API. On `2201`, exchange AIV and AIC results through GM, not a direct UB-to-L1 copy. Retain the general implementation for unmatched cases and recheck correctness after each optimization.

This is a design based on static inspection. All compilation, hardware checks, and tests above are proposed implementation work, not reported results.
