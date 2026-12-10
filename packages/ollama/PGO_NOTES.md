# PGO rewrite: end-to-end verification record

All numbers below are measured on this machine with the real toolchain
(clang 23.1.7, llama.cpp b12973, Q4_K_M models), not estimated.

## 1. Root cause of the empty profile, demonstrated on live processes

Fake ollama that behaves like `ollama serve` (spawns a runner, and on SIGTERM
does `Process.Kill()` on its direct child), with a wrapper that *forks*
llama-server:

    fake_ollama -> wrap.sh (bash) -> llama-server

| shutdown strategy | pid found | exe of that pid | profile written |
|---|---|---|---|
| `pgrep -P <ollama>` (old) | 20047 | **bash** | **0 files, 0 bytes** |
| descendant walk + `/proc/<pid>/exe` (new) | 20099 | **llama-server** | **1 file, 3 961 736 B** |

Signalling the wrapper kills a shell, orphans llama-server, and its counters
are never flushed. This is the bug the rewrite removes.

## 2. Counter flush depends on a clean exit

| case | result |
|---|---|
| `llama-server --version` | 1 file, 142 526 counts |
| inference + SIGTERM | 1 file, 12 799 561 counts, exit 0 |
| inference + SIGKILL | **0 files** |

## 3. Coverage saturates at one request

| workload | counts | functions |
|---|---|---|
| 1 request | 11.9M | 18 544 |
| 5 requests | 37.4M | 18 544 |
| 20 requests | 130.8M | 18 544 |

## 4. Trainer model must be quantized

| trainer | vec_dot executed | dequantize_row executed |
|---|---|---|
| F32 | **0** | 0 |
| Q4_K_M | **52 of 56** | 27 of 27 |

## 5. Trainer should be MoE (the real model is gemma4 26B.A4B)

| trainer | mul_mat_id |
|---|---|
| dense Q4_K | 23 present, only 62 counts (incidental) |
| **MoE Q4_K** | 23 present, exercised throughout, expert Q4_K/Q6_K kernels counted |

MoE tensor layout that loads (llama.cpp `src/models/llama.cpp`):
`ffn_gate_inp [n_embd,n_expert]`, `ffn_down_exps [n_ff,n_embd,n_expert]`,
`ffn_up_exps [n_embd,n_ff,n_expert]`, and the expert tensors **replace** the
dense ffn_{gate,down,up} tensors rather than being added to them.

## 6. Final validation of the shipped workload + trainer

`make_pgo_model.py --layers 6 --width 256 --vocab 1024 --experts 16 --experts-used 4`
then `llama-quantize ... Q4_K_M`, then all 23 workload requests:

    18 327 functions
    vec_dot          56 present,  52 executed
    mul_mat_id       23 present,  23 executed
    dequantize_row   27 present,  27 executed
    MoE/expert                  131 executed
    profile                   2 434 251 640 counts

## 7. Performance, interleaved, 7 runs per measurement

| configuration | median tok/s |
|---|---|
| no PGO, static | 148.5 – 152.4 |
| PGO only, static | 182.2 – 190.4 |
| shared, PGO, no LTO | 154.3 – 158.2 |
| shared, PGO, LTO | 172.1 – 178.9 |
| shared, PGO, LTO, makepkg.conf flags (-march=native, -Bsymbolic-functions) | 179.4 – 193.4 |
| PGO trained on a **mismatched** (-O2 generic) profile | 147.98 / 158.80 / 170.41 |
| PGO trained on a **matched** profile | 162.02 / 174.55 / 170.16 |

The last two rows are why the instrumented build now compiles under the same
optimisation flags as the optimised build.

## 8. LTO engagement

GGML_LTO degrades to a warning when its IPO probe fails. Two real failures
were found and are now prevented:

* GNU ld has no LLVM plugin -> probe dies on a missing `LLVMgold.so`.
  Fix: `-fuse-ld=lld`.
* `check_ipo_supported()` archives its probe in a sub-project that does not
  inherit `CMAKE_<LANG>_COMPILER_AR`, so it falls back to `llvm-ranlib` by
  name and fails with `CMAKE_CXX_COMPILER_AR-NOTFOUND`.
  Fix: require `llvm-ar` and `llvm-ranlib` on PATH.

Verified afterwards: 279 `-flto=thin` occurrences across every CPU variant,
including `ggml-cpu-haswell`/`zen4`.

## 9. GGML_NATIVE

`GGML_NATIVE=ON` + `GGML_BACKEND_DL=ON` + `GGML_CPU_ALL_VARIANTS=OFF` is a
**hard cmake error** (ggml-cpu/CMakeLists.txt:415). With
`GGML_CPU_ALL_VARIANTS=ON` it configures but ggml then ignores it: measured
**0 occurrences of `-march=native`** in build.ninja. `GGML_CPU_ALL_VARIANTS`
is the supported equivalent and dispatches at runtime (verified: on this
AVX-512 host the process maps `libggml-cpu-icelake.so`).
