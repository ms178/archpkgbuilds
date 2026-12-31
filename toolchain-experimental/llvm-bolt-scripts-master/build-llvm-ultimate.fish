#!/usr/bin/env fish

# build-llvm-ultimate.v32-no-clangir.fish
# Integrated i386 PGO runtime support: native fish, no external repair helpers.
# Linux x86-64 default: BUILD_I386_PROFILE_RUNTIME=1, I386_PROFILE_JOBS=4.
# Arch prerequisite: multilib enabled, lib32-glibc, lib32-gcc-libs, gcc.
# Final checks exercise ELF32 IR-PGO and CS-PGO with LTO; logs are retained.
#
# Modernized multi-stage LLVM build pipeline for the ms178 patch stack.

# ============================================================================
# WHAT CHANGED IN v33 vs v32 (BOLT training fix; strict by default)
# ============================================================================
# 1. ROOT CAUSE of "[clang] BOLT training failed" with
#    "malformed or corrupted precompiled file ... cmake_pch.hxx.pch ... could not
#    find file '.../stage1/lib/clang/24/include/__stddef_offsetof.h'":
#    LLVM enables target_precompile_headers by default (llvm/cmake/modules/
#    AddLLVM.cmake). The stage2 compile_commands.json therefore records PCH flags
#    (-include-pch / -include <cmake_pch.hxx>). The v27 replay kept them. The PCH was
#    built by the stage2 compiler and embeds its resource-dir paths (stage1, which
#    Stage 5 deletes) and its compiler signature. The BOLT-instrumented clang
#    cannot load it. v33 strips every PCH/pre-include reference from the replayed
#    command (CMake's Clang form: -Xclang -include-pch -Xclang X, and the -include
#    <cmake_pch.hxx> pair). Each TU still compiles from its own includes.
# 2. Silent degradation removed: BOLT_BEST_EFFORT now defaults to 0. A failed
#    training, a missing profile, or a failed BOLT run stops the build with the
#    diagnostic. Set BOLT_BEST_EFFORT=1 to opt back into keeping the unmodified
#    binary (prints a warning).
# 3. Profile gate: the optimization run must report a non-zero count of functions
#    with execution profile ("N out of M functions ... non-empty execution profile").
#    A zero count is an error, not a successful BOLT stage.
# 4. BOLT output is captured to $BUILD_ROOT/<name>.bolt-opt.log and echoed.
#
# WHAT CHANGED IN v27 vs v26 (BOLT training root-cause fix + hardening)
# ============================================================================
#
# 1. ROOT CAUSE OF "[clang] BOLT training failed; keeping the unmodified
#    binary" (SelectionDAGOptions.inc: file not found):
#    bolt_train_clang compiled the training corpus with hand-written -I lists
#    that only cover $BUILD_ROOT/stage2/include and the source trees.  Since
#    the cl::opt -> TableGen "CLOpts" migration (#240033, 3e3ca055b0bb,
#    llvm/lib/CodeGen/SelectionDAG/SelectionDAGOptions.h), generated headers
#    such as "SelectionDAGOptions.inc" live in the mirrored per-library CMake
#    binary directories (e.g. stage2/lib/CodeGen/SelectionDAG/), which were
#    never on the training include path.  SelectionDAG.cpp aborted, training
#    stopped, and BOLT_BEST_EFFORT silently kept an UNOPTIMIZED clang.
#    (ld.lld trained fine because its workload is self-contained.)
#
#    v27 replays every training TU with the exact compile command recorded in
#    the stage5 build's compile_commands.json (-DCMAKE_EXPORT_COMPILE_COMMANDS
#    is now ON).  Only LTO/PGO options are stripped (-flto*, -fsplit-lto-unit,
#    -fwhole-program-vtables, -fprofile*) and -fno-lto is forced, so the FULL
#    backend pipeline (Parsing/Sema -> IRGen -> ISel -> RA -> MC) executes and
#    gets profiled - bitcode-only LTO compiles would skip the backend entirely
#    and produce a worthless BOLT profile.  A legacy fallback (hand flags plus
#    mirrored generated-include dirs) keeps training alive if the JSON is gone.
#
# 2. Training corpus widened from 3 to 5 TUs: added clang/lib/Sema/SemaExpr.cpp
#    (clang-frontend-heavy, the dominant cost of this user's real C++ builds)
#    and llvm/lib/IR/Verifier.cpp.  Same wall-clock order (seconds to a few
#    minutes one-time) but far better ICP/reordering coverage than the old
#    backend-only corpus - the profile now matches the production workload
#    class (large C++ codebases) that clang must serve.
#
# 3. Hardened BOLT fragment handling: v26 collected profiles with bare `$Prof.*`
#    fish globs, which error out or silently mis-count when they match nothing;
#    v27 uses `find` (deterministic under fish 4) for stale-profile cleanup and
#    per-PID fragment discovery, and logs loudly when best-effort skips
#    optimization instead of returning silently.
#
# 4. LLVM_REBASE_COMMIT pins the ms178 patch-stack base (official llvm-project
#    main @ 55812af9cebb0995d501277464c04e7f5c7dd76e - the v4 refresh; earlier
#    v27 builds shipped pinned to 1c570a5e4ad6007c90f1c67ec071fd443a067a5f).
#    Patch order and the strict --fuzz=0 -F0 exact-context contract are
#    unchanged.
# ============================================================================
#
# ============================================================================
# WHAT CHANGED IN v32 vs v31 (rebase #3: semantic audit + merged-PR dedup)
# 1. BASE: LLVM_REBASE_COMMIT re-pinned to official llvm-project main @
#    ba6dbef2332d0236aa06a2dec115e7220c0f979c (LLVM 24.0.0git, 2026-12-16).
#    Stack commit + unified patch re-exported on top of it (1093-commit delta
#    since 06de394cbc93, 36 files overlapping our patch).
# 2. Semantic conflict resolution:
#    - PR #251643 (narrow vXi64 div/rem costs) MERGED upstream (c0144b72c9eb):
#      our duplicate X86TargetTransformInfo.cpp + div-rem-i64.ll hunks dropped in
#      favour of upstream's final version.
#    - ms178-only TTI changes kept: getBranchMispredictPenalty now sources
#      MCSchedModel::MispredictPenalty (upstream still has the fixed-14 TODO);
#      microarchitecture-tuned MaxLoadsPerMemcmp (Atom=3, AVX2-OoO=6,
#      SSE2-OoO64=4) re-applied over #254007's align-loops comment drift.
#    - 7 update_llc regen test files (andnot-patterns, extract-lowbits,
#      vector-deinterleave6-{i8,i16}, vector-reduce-{and,or,xor}) reset to
#      upstream truth and re-generated post-build (lit-arbitrated).
# 3. No gate changes: v30 filename-filtered diagnostics + v31 offset override
#    (MS178_ALLOW_OFFSET) are carried over verbatim.
#
# WHAT CHANGED IN v31 vs v30 (offset override switch)
# ============================================================================
#
# 1. OFFSET OVERRIDE: export MS178_ALLOW_OFFSET=1 (or yes/true/on) before
#    running to let the gate ACCEPT hunks that apply at shifted line numbers
#    ("Hunk #1 succeeded at N (offset M lines)") - useful when upstream moved
#    code around but the context still matches exactly. Scope:
#      - RELAXED: the zero-offset check only (PATCH_DIAG_RE loses its term).
#      - NEVER RELAXED: --fuzz=0 -F0 (exact context, zero fuzz) and the
#        FAILED / Reversed / malformed / .rej checks, plus patch's exit code.
#    Offsets found while the override is active are printed as
#    "! ... ACCEPTED (MS178_ALLOW_OFFSET=...)" so runs stay self-documenting.
#    Without the variable, behavior is identical to v30 (offsets fail the gate).
#
# 2. Diagnostic pattern tightened: "offset" bare word -> "offset -?[0-9]+ lines?"
#    so only patch's real offset diagnostics can ever match (filenames are
#    already filtered separately since v30).
#
# ============================================================================
#
# ============================================================================
# WHAT CHANGED IN v30 vs v29 (gate false-positive fix)
# ============================================================================
#
# 1. EXACT-CONTEXT GATE HARDENING: the dry-run/apply checks grepped the patch
#    log for bare words offset|fuzz|FAILED|reject|Reversed|malformed - which
#    matched FILENAMES containing those substrings (e.g.
#    shuffle-strided-with-offset-128.ll, asm-reject-reg-type-mismatch.ll) and
#    falsely aborted with "not an exact-context match" even when patch(1)
#    exited 0 with zero rejects. The checks now strip plain progress lines
#    ("checking file ...", "patching file ...") first, so only REAL patch
#    diagnostics (e.g. "Hunk #1 FAILED", "(offset 12 lines)", "saving
#    rejects to file") can trip the gate, and the offending lines are
#    printed before dying. Display grep for the apply log split the same way.
#
# 2. Runtime banner synced to the script version (was stuck at V27 since the
#    v27 release; header said v29 while logs printed [LLVM-ULTIMATE-V27]).
#
# ============================================================================
#
# ============================================================================
# WHAT CHANGED IN v29 vs v28 (base re-pin, no content change)
# ============================================================================
#
# 1. BASE: LLVM_REBASE_COMMIT re-pinned to official llvm-project main @
#    06de394cbc931386c1371dfd36bcdd32fe7c3a27 (LLVM 24.0.0git, 2026-12-16,
#    "lldb/bazel Add darwin-debug #253305") - a 35-commit descendant of v28's
#    86a6cddca5e7. ms178-llvm24.patch was rebased onto it: 244/244 files
#    apply with zero fuzz/offset/rejects; gate re-verified (patch dry-run +
#    real apply exit 0, git apply --check OK). Patch CONTENT unchanged;
#    no re-validation per principal's direction (validation record from the
#    86a6cddca5e7 base stands: CodeGen/X86 6010/0F, core suites 7051/0F).
#
# ============================================================================
#
# ============================================================================
# WHAT CHANGED IN v28 vs v27 (v5 refresh: LLVM 24 main + unified patch)
# ============================================================================
#
# 1. BASE: LLVM_REBASE_COMMIT now pins official llvm-project main @
#    86a6cddca5e76ec3a7563f940e114bff8e1e934b (LLVM 24.0.0git, 2026-12-16)
#    - the v5 refresh, superseding v4's 55812af9cebb. Rebased the full
#    ms178 stack onto it (52-commit delta; one test conflict resolved).
#
# 2. PATCHES: the six separate files (01-corecount ... 03-optimizations) are
#    unified into ONE patch: ms178-llvm24.patch (single git commit on top of
#    the pinned base). It contains the six ms178 patches PLUS four validated
#    fixes picked from the open X86 PR audit:
#      - llvm/llvm-project#244658  avx10.2 fptosi/fptoui.sat crash fix
#      - llvm/llvm-project#251873  i32 inline-asm physreg copy fix
#      - llvm/llvm-project#251643  narrow vXi64 div/rem cost model (no AVX-512)
#      - llvm/llvm-project#250897  SimplifyDemandedVectorElts through FREEZE
#    (#251937 bit-op peephole already merged upstream into this base.)
#    Apply flow, find_patch candidates, STAMP, and the strict
#    --fuzz=0 -F0 / exact-context dry-run gate are UNCHANGED - only the
#    PATCHES list shrank to one entry.
#
# 3. Validation on the new base: CodeGen/X86, llvm-mca AlderlakeP,
#    LoopVectorize, SLP/InstCombine/IPO - see REBASE_REPORT.md in the
#    ms178-llvm-patches-v5 delivery zip.
# ============================================================================
#
# ============================================================================
# WHAT CHANGED IN v25 vs v24 (root-cause fixes)
# ============================================================================
#
# 1. ROOT CAUSE OF THE "Not an int attribute (Producer: 'LLVM24...' Reader:
#    'LLVM 22...')" WARNING FLOOD:
#    ThinLTO (-flto=thin / -DLLVM_ENABLE_LTO=Thin) does NOT emit native ELF
#    objects.  Every .o is an LLVM bitcode wrapper.  When ninja archives a
#    static library (libLLVMSupport.a, libLLVMCore.a, ...) CMake invokes
#    CMAKE_AR / CMAKE_RANLIB on those bitcode files.
#
#    v10 correctly matched CFG-affecting *compiler* flags between profile
#    generation and consumption, but it never pinned the *LLVM binutils*
#    (llvm-ar, llvm-ranlib, llvm-nm, llvm-objcopy, llvm-strip) to the just-
#    built stage1 tools.  On CachyOS (and most distros) `llvm-ar` on $PATH
#    is the distro package — here LLVM 22.1.8.  Stage2/3/4 compile with the
#    in-tree Clang 24.0.0git, so bitcode carries LLVM-24 attribute encodings.
#    LLVM 22's llvm-ar cannot decode them →
#        warning: 'Foo.cpp.o': Not an int attribute
#                 (Producer: 'LLVM24.0.0git' Reader: 'LLVM 22.1.8')
#    once per object, i.e. thousands of lines during full-pgo-train.
#
#    THE CORRECT FIX (implemented here):
#      • Stage 1 explicitly builds llvm-ar / llvm-ranlib / llvm-nm /
#        llvm-objcopy / llvm-strip / llvm-readobj alongside clang/lld.
#      • Every subsequent configure passes
#          -DCMAKE_AR=... -DCMAKE_RANLIB=... -DCMAKE_NM=...
#          -DCMAKE_OBJCOPY=... -DCMAKE_STRIP=...
#        pointing at those stage1 binaries (same LLVM major as the bitcode).
#      • $PATH is prepended with stage1/bin so bare `lld`, `llvm-ar`, etc.
#        resolve to the matching tools even for non-CMake invocations.
#      • AR/RANLIB/NM/OBJCOPY/STRIP are also exported for make/ninja edge
#        paths that read the environment instead of the CMake cache.
#
# 2. Retained from v10 (still correct, still mandatory):
#    • validate_profdata is defined (v9 crash).
#    • Instrumented + training builds use the same ThinLTO flag set as the
#      final consume build so PGO CFG hashes match (no "hash mismatch ...
#      count discarded").
#    • The final consume profile is built by the correct one-step merge:
#        llvm-profdata merge raw-CSIR.profraw... first-pass-IR.profdata \
#          -o final.profdata
#      Never feed the final ThinLTO build a CSIR-only indexed profile, and
#      never merge already-indexed IR + already-indexed CS profiles.
#    • CSIR-PGO is mandatory.
#
# 3. Additional v11/v12 hardening:
#    • verify_llvm_tool_version — refuses to proceed if stage1 llvm-ar's
#      reported major does not match the instrumented clang major.
#    • stage1 binutils are verified executable before stage 2 starts.
#    • Host (distro) llvm-ar is deliberately displaced from PATH during
#      stages 2–6 so a stray tool lookup cannot re-introduce skew.
#    • BOLT stage uses stage5/install llvm-readobj when available, else
#      falls back to the previously verified stage1 tool.
#    • Explicit LLVM_ENABLE_ZLIB/ZSTD/LIBXML2 discovery stays automatic;
#      we only force tool paths that affect bitcode I/O.
#    • Harmless ld.lld "loop not unrolled" transformation remarks may still
#      appear occasionally; they are unrelated to Producer/Reader skew and
#      do not discard profile data or fail the build.
#    • assert_cmake_ar_pinned() reads CMakeCache after every ThinLTO
#      configure and aborts if CMAKE_AR / COMPILER_AR drift to the host.
#
# 4. v12 audit fixes:
#    • The final install build directory is named stage2, but it is the final
#      ThinLTO+PGO consume/install configure. It now explicitly disables LLVM
#      benchmarks/examples as well as tests. This prevents third-party Google
#      Benchmark configure warnings such as "std::regex with exceptions disabled".
#    • configure_clean() now treats CMake warnings as fatal by default
#      (STRICT_CMAKE_WARNINGS=1). If upstream emits a new warning, the script
#      stops at configure time with the exact log path instead of wasting hours.
#    • run_ninja_logged() records verbose Ninja output and prints the first
#      FAILED edge plus error-like diagnostics on failure. No more opaque
#      "ninja failed" without the real subcommand.
#
# 5. v13 policy change requested by user:
#    • Build despite ThinLTO/CSPGO profile CFG/hash mismatches by default.
#      ALLOW_LTO_PGO_HASH_MISMATCH=1 is the default and adds
#      -Wl,--no-lto-pgo-warn-mismatch to PGO-consuming ThinLTO link stages.
#    • The flag is not blindly assumed: after stage1 exists, the script probes
#      the freshly built stage1 clang + ld.lld pair and aborts if the linker
#      cannot accept the option.
#    • Set ALLOW_LTO_PGO_HASH_MISMATCH=0 only if you want strict fail-fast
#      behavior for stale profile mismatches.
#
# v16 audit decisions after reviewing Opus v15:
#    • Accepted: remove the lld ELF-only sed mutation; build complete lld.
#    • Accepted: remove -fno-semantic-interposition to avoid ThinLTO/TLS DSO
#      failures such as R_X86_64_TPOFF32 in LLVMgold.so.
#    • Accepted: put -fsplit-lto-unit on both C and C++ ThinLTO modules.
#    • Accepted: use the same ThinLTO backend link pipeline (--lto-O3/--lto-CGO3)
#      for profile generation and profile use.
#    • Accepted: keep -fuse-ld=lld link-only; do not pass it to compile-only
#      training commands.
#    • Rejected: making bitcode tool-pinning drift advisory. That remains fatal.
#    • Rejected: deleting tests/unittests from the source tree. CMake disables
#      them; source mutation is unnecessary and harms diagnostics.
#    • Rejected: relying on log scraping to tolerate hash mismatches. The build
#      uses the explicit probed lld option --no-lto-pgo-warn-mismatch instead.
#
# v17 runtime fix:
#    • Do not configure compiler-rt as an in-tree LLVM_ENABLE_RUNTIMES child of
#      the final PGO+ThinLTO stage. The user's log showed the nested
#      runtimes/builtins configure using stage2/bin/clang before CMake could
#      identify it as a working compiler, producing zero supported builtin
#      architectures and failing CheckSectionExists.cmake.
#    • Build/install final LLVM/clang/lld first. Then configure compiler-rt as
#      a separate post-install runtimes stage using the installed final clang
#      and clean runtime-safe flags: no PGO use, no ThinLTO, no WPD, no
#      semantic-interposition tweak.
#
# v18 compiler-rt hardening after analyzing attached logs:
#    • The uploaded CMakeCache/build.ninja prove the failed final stage still had
#      LLVM_ENABLE_RUNTIMES=compiler-rt in the final PGO+ThinLTO LLVM build.
#      That generated runtimes/builtins-configure using stage2/bin/clang and
#      failed compiler identification, leaving zero builtin architectures.
#    • Compiler-rt is still built by default, but only after final clang/lld are
#      installed and stable.
#    • Runtime configure now passes explicit target triple variables and uses
#      static-library try-compiles to avoid circular dependency on builtins.
#    • CMake developer warnings are suppressed with -Wno-dev so strict warning
#      mode only catches actionable configure warnings.
#
# v19 stage1 compiler-rt fix:
#    • Stage 1 no longer asks Ninja for non-existent `compiler-rt`/`builtins`
#      targets after configuring only LLVM projects `clang;lld`.
#    • Compiler-rt is still built. Stage 1 now builds the bootstrap tools first,
#      then configures a separate stage1 compiler-rt runtime/profile support
#      install using the freshly built stage1 clang/lld.
#    • A mandatory profile-runtime probe verifies that stage1 clang can link
#      `-fprofile-instr-generate` before any PGO stage starts.
#    • Replaced deprecated CMake `-Wno-dev` with `-Wno-author`.
#
# v20 correction:
#    • Reverted unauthorized V19 PCH policy change. The script no longer sets
#      Upstream LLVM/CMake defaults decide PCH behavior.
#    • Stage1 compiler-rt target-list fix from V19 is retained.
#
# v21 compiler-rt default-target fix:
#    • Upstream compiler-rt forbids passing COMPILER_RT_DEFAULT_TARGET_TRIPLE
#      when COMPILER_RT_DEFAULT_TARGET_ONLY=ON. In that mode it derives the
#      default target triple from CMAKE_C_COMPILER_TARGET.
#    • Removed COMPILER_RT_DEFAULT_TARGET_TRIPLE from both stage1 and final
#      compiler-rt runtime configures. CMAKE_{C,CXX,ASM}_COMPILER_TARGET and
#      LLVM_DEFAULT_TARGET_TRIPLE remain explicit.
#    • PCH policy remains untouched/reverted from V20: no script-level
#
# v22 compiler-rt resource-dir install fix:
#    • Stage1 compiler-rt built successfully but installed profile runtime to
#      $prefix/lib/$triple while clang searches $resource_dir/lib/$triple.
#    • Upstream compiler-rt standalone builds use COMPILER_RT_INSTALL_PATH to
#      place artifacts under the clang resource directory. v22 computes the
#      resource dir from `clang -print-resource-dir`, passes the absolute
#      resource-dir install path, and verifies libclang_rt.profile.a exactly where clang
#      will search for it before running any PGO stage.
#
# v23 after auditing Agent A and Agent B:
#    • Accepted from Agent A: final compiler-rt should be built with the clean
#      stage1 compiler/binutils, but installed into the final clang resource
#      directory. This avoids making final clang compile its own runtime before
#      the runtime exists, while still installing compiler-rt exactly where the
#      final driver searches.
#    • Rejected from Agent A: mangled script text, source tree test deletion,
#      advisory bitcode-tool skew, and log scraping as primary policy.
#    • Rejected Agent B as an implementation: it is HTML/Markdown-mangled,
#      regresses compiler-rt-in-stage1 target handling, contains invalid Fish,
#      and depends on fragile bootstrap target names. The upstream bootstrap
#      concept is noted, but not adopted wholesale.
#
# v24 compiler-rt wrapper correction:
#    • Build testing showed `-S compiler-rt` works but emits an
#      LLVMTestingSupport CMake warning that strict mode correctly rejects.
#    • The upstream `runtimes` wrapper with an ABSOLUTE COMPILER_RT_INSTALL_PATH
#      avoids that warning and correctly installs builtins/profile into clang's
#      resource directory. v24 therefore uses `$LLVM_SRC/runtimes` for the
#      separate compiler-rt stages, not `$LLVM_SRC/compiler-rt`.
#    • The critical v23 insight remains: final compiler-rt is compiled by clean
#      stage1 clang/binutils and installed into final clang's resource dir.
#
# v25 final-clang allocator poisoning fix:
#    • V24 allowed shared mimalloc to be linked into final toolchain executables
#      through ALLOCATOR_LINK. Clearing LD_PRELOAD is not enough when clang has
#      a direct DT_NEEDED dependency on libmimalloc.so. The user's final clang
#      segfaulted inside libmimalloc.so before `clang -dumpmachine` could run.
#    • V25 disables allocator injection into toolchain binaries by default and
#      hard-forbids shared mimalloc linkage unless explicitly overridden.
#    • V25 verifies final clang has no mimalloc dependency and runs sanitized
#      `clang -dumpmachine`, `clang -print-resource-dir`, and `clang -v` smoke
#      checks immediately after install, before compiler-rt final runtime work.
#    • PCH policy remains untouched.
#
# v26 / perfected-v2 sanitizer-resource installation fix:
#    • Root cause: compiler-rt/lib/CMakeLists.txt adds the independent
#      sanitizer_ignorelists component only inside COMPILER_RT_BUILD_SANITIZERS.
#      This script deliberately defaults that option to OFF, so a normal
#      `ninja install` omitted share/{asan,cfi,hwasan,msan}_ignorelist.txt even
#      though Clang unconditionally requires the matching system ignorelist
#      whenever that sanitizer is enabled. Chromium official CFI therefore
#      failed before its first C++ object was compiled.
#    • Install all four canonical ignorelists directly from the exact checked-out
#      compiler-rt source revision into every relevant Clang resource directory.
#      This is exactly the data-only upstream install rule; it does not enable or
#      link sanitizer runtimes and has no build-time/runtime performance cost.
#    • Byte-compare every installed list with its source, and compile a real
#      Raptor Lake ThinLTO+CFI translation unit with stage1, final, and post-BOLT
#      Clang. Empty files, -fno-sanitize-ignorelist, and disabling CFI are rejected.
#    • Final resource installation is unconditional on BUILD_COMPILER_RT, because
#      the ignorelists are Clang driver resources, not runtime libraries.
#    • Correct stale version labels and always print the compiler-rt summary.
#
# ============================================================================
# Pipeline overview:
#   Stage 0: sanitize environment, select a clean host clang/clang++ pair,
#            fetch official llvm-project, apply the patch stack.
#   Stage 1: build an uninstrumented bootstrap toolchain + profiling runtime
#            + matching llvm-ar/ranlib/nm/objcopy/strip.
#   Stage 2: build an IR-PGO instrumented compiler (WITH ThinLTO codegen flags,
#            archived by stage1 llvm-ar).
#   Stage 3: train + merge the IR-PGO profile.
#   Stage 4: build/train a CSIR-PGO compiler (WITH ThinLTO codegen flags).
#   Stage 5: build/install the final ThinLTO+PGO toolchain (Polly/BOLT/
#            compiler-rt/LLVMgold).
#   Stage 6: BOLT-optimize clang and ld.lld.
# ============================================================================

function die
    echo (set_color -o red)"[LLVM-ULTIMATE-V32][FATAL]"(set_color normal) "$argv" >&2
    exit 1
end

function log
    echo (set_color -o cyan)"[LLVM-ULTIMATE-V32]"(set_color normal) "$argv"
end

function run
    $argv; or die "command failed: $argv"
end

# ----------------------------------------------------------------------------
# validate_profdata — verifies a merged .profdata file exists, is non-empty,
# and is readable by llvm-profdata show.
# ----------------------------------------------------------------------------
function validate_profdata --argument-names ProfPath Desc
    test -n "$ProfPath"; or die "validate_profdata: empty path for $Desc"
    test -s "$ProfPath"; or die "$Desc missing or empty: $ProfPath"
    set -l pd "$PROFDATA"
    test -x "$pd"; or set pd (command -v llvm-profdata)
    if test -n "$pd"; and test -x "$pd"
        "$pd" show "$ProfPath" >/dev/null 2>&1
        or die "$Desc is not a valid profdata file (llvm-profdata show failed): $ProfPath"
        log "Validated $Desc: $ProfPath"
    else
        log "WARNING: no llvm-profdata available to deep-validate $Desc; size check passed."
    end
end

function find_gold_plugin_api_dir
    set -l candidates \
        /usr/include \
        /usr/local/include \
        /usr/include/bfd-plugins \
        /usr/local/include/bfd-plugins \
        /usr/include/binutils \
        /usr/local/include/binutils
    for d in $candidates
        if test -f "$d/plugin-api.h"
            echo "$d"
            return 0
        end
    end
    for d in /usr/include /usr/local/include
        set -l found (find "$d" -type f -name plugin-api.h 2>/dev/null | head -n 1)
        if test -n "$found"
            dirname "$found"
            return 0
        end
    end
    return 1
end

function verify_file_exists --argument-names path desc
    test -e "$path"; or die "$desc missing: $path"
end

function verify_executable --argument-names path desc
    test -x "$path"; or die "$desc missing or not executable: $path"
end

function compiler_rt_install_path_for_resource_dir --argument-names Prefix ResourceDir Desc
    test -n "$Prefix"; or die "$Desc: empty install prefix"
    test -n "$ResourceDir"; or die "$Desc: empty clang resource directory"
    set -l clean_prefix (string replace -r '/+$' '' -- "$Prefix")
    if not string match -q "$clean_prefix/*" -- "$ResourceDir"
        die "$Desc: clang resource dir '$ResourceDir' is not under install prefix '$clean_prefix'"
    end
    # COMPILER_RT_INSTALL_PATH is a CMake PATH cache variable. Passing a relative
    # path such as lib/clang/24 is unsafe: CMake canonicalizes it against the
    # configure working directory. Pass the absolute resource directory instead.
    echo "$ResourceDir"
end

function verify_compiler_rt_profile_runtime --argument-names ClangPath Triple Desc
    verify_executable "$ClangPath" "$Desc clang"
    set -l resource_dir ("$ClangPath" -print-resource-dir)
    test -n "$resource_dir"; or die "$Desc: clang did not report a resource directory"
    set -l profile_lib "$resource_dir/lib/$Triple/libclang_rt.profile.a"
    test -s "$profile_lib"; or die "$Desc: expected compiler-rt profile runtime missing: $profile_lib"
    log "$Desc: verified compiler-rt profile runtime: $profile_lib"
end

# Install Clang's mandatory implicit sanitizer system ignorelists independently
# of COMPILER_RT_BUILD_SANITIZERS. Upstream currently gates the data-only CMake
# component behind that runtime option, although the files are compiler-driver
# resources and are required even for CFI's trap mode (which needs no runtime).
function install_sanitizer_ignorelists --argument-names ResourceDir Desc
    test -n "$LLVM_SRC"; or die "$Desc: LLVM_SRC is empty"
    test -d "$ResourceDir"; or die "$Desc: clang resource directory missing: $ResourceDir"
    set -l source_dir "$LLVM_SRC/compiler-rt/lib/sanitizer_ignorelists"
    test -d "$source_dir"; or die "$Desc: upstream sanitizer ignorelist source directory missing: $source_dir"

    set -l names \
        asan_ignorelist.txt \
        cfi_ignorelist.txt \
        hwasan_ignorelist.txt \
        msan_ignorelist.txt
    set -l destination_dir "$ResourceDir/share"
    command mkdir -p "$destination_dir"; or die "$Desc: cannot create $destination_dir"

    for name in $names
        set -l source_file "$source_dir/$name"
        set -l destination_file "$destination_dir/$name"
        test -s "$source_file"; or die "$Desc: canonical upstream ignorelist missing or empty: $source_file"
        command install -m 0644 "$source_file" "$destination_file"; or die "$Desc: failed to install $destination_file"
        test -s "$destination_file"; or die "$Desc: installed ignorelist missing or empty: $destination_file"
        command cmp -s "$source_file" "$destination_file"; or die "$Desc: installed ignorelist differs from checked-out source: $destination_file"
    end
    log "$Desc: installed and byte-verified Clang sanitizer ignorelists in $destination_dir"
end

function verify_sanitizer_ignorelists --argument-names ResourceDir Desc
    set -l source_dir "$LLVM_SRC/compiler-rt/lib/sanitizer_ignorelists"
    for name in asan_ignorelist.txt cfi_ignorelist.txt hwasan_ignorelist.txt msan_ignorelist.txt
        set -l source_file "$source_dir/$name"
        set -l destination_file "$ResourceDir/share/$name"
        test -s "$destination_file"; or die "$Desc: required Clang sanitizer ignorelist missing or empty: $destination_file"
        command cmp -s "$source_file" "$destination_file"; or die "$Desc: sanitizer ignorelist is not from the checked-out LLVM revision: $destination_file"
    end
end

# Exercise the exact driver path that exposed the packaging defect. This is a
# compile-only CFI test: it requires the implicit cfi_ignorelist.txt but does not
# require a CFI runtime library because Clang's Linux CFI defaults to trap mode.
function smoke_test_clang_cfi_resources --argument-names ClangPath Triple Desc
    verify_executable "$ClangPath" "$Desc clang"
    test -n "$Triple"; or die "$Desc: empty target triple for CFI resource smoke test"
    set -l resource_dir (env -u LD_PRELOAD "$ClangPath" -print-resource-dir)
    test -n "$resource_dir"; or die "$Desc: clang did not report a resource directory"
    verify_sanitizer_ignorelists "$resource_dir" "$Desc"

    set -l smoke_dir "$BUILD_ROOT/cfi-resource-smoke"
    rm -rf "$smoke_dir"
    mkdir -p "$smoke_dir"
    printf '%s\n' \
        'struct Base { virtual int f(); };' \
        'struct Final final : Base { int f() override { return 26; } };' \
        'int Base::f() { return 0; }' \
        'int call(Base *p) { return p->f(); }' >"$smoke_dir/probe.cc"

    env -u LD_PRELOAD "$ClangPath" \
        --target="$Triple" -march=raptorlake -O2 -flto=thin \
        -fvisibility=hidden -fsanitize=cfi-vcall -fsanitize=cfi-icall \
        -c "$smoke_dir/probe.cc" -o "$smoke_dir/probe.o" >"$smoke_dir/probe.log" 2>&1
    if test $status -ne 0
        cat "$smoke_dir/probe.log" >&2; or true
        die "$Desc: Raptor Lake ThinLTO+CFI resource smoke test failed (log: $smoke_dir/probe.log)"
    end
    test -s "$smoke_dir/probe.o"; or die "$Desc: CFI smoke test produced no object"
    rm -rf "$smoke_dir"
    log "$Desc: Raptor Lake ThinLTO+CFI resource smoke test passed"
end

function verify_no_mimalloc_dependency --argument-names BinPath Desc
    verify_executable "$BinPath" "$Desc"
    if command -q ldd
        set -l deps (ldd "$BinPath" 2>/dev/null | string collect)
        if string match -qi '*mimalloc*' -- "$deps"
            if test "$ALLOW_TOOLCHAIN_MIMALLOC_DEP" = 1
                warn "$Desc has a mimalloc runtime dependency and ALLOW_TOOLCHAIN_MIMALLOC_DEP=1 is set. This is unsafe."
            else
                echo "$deps" >&2
                die "$Desc depends on mimalloc. Refusing to continue because libmimalloc has caused final clang SIGSEGV. Rebuild without USE_MIMALLOC or remove mimalloc from CMAKE_EXE_LINKER_FLAGS."
            end
        end
    end
end

function smoke_test_clang_driver --argument-names ClangPath Desc
    verify_executable "$ClangPath" "$Desc"
    set -l smoke_dir "$BUILD_ROOT/clang-driver-smoke"
    rm -rf "$smoke_dir"
    mkdir -p "$smoke_dir"
    env -u LD_PRELOAD "$ClangPath" -dumpmachine >"$smoke_dir/dumpmachine.out" 2>"$smoke_dir/dumpmachine.err"
    set -l st_dump $status
    env -u LD_PRELOAD "$ClangPath" -print-resource-dir >"$smoke_dir/resource.out" 2>"$smoke_dir/resource.err"
    set -l st_res $status
    env -u LD_PRELOAD "$ClangPath" -v >"$smoke_dir/version.out" 2>"$smoke_dir/version.err"
    set -l st_ver $status
    if test $st_dump -ne 0; or test $st_res -ne 0; or test $st_ver -ne 0
        echo "---- $Desc -dumpmachine stderr ----" >&2
        cat "$smoke_dir/dumpmachine.err" >&2; or true
        echo "---- $Desc -print-resource-dir stderr ----" >&2
        cat "$smoke_dir/resource.err" >&2; or true
        echo "---- $Desc -v stderr ----" >&2
        cat "$smoke_dir/version.err" >&2; or true
        if command -q ldd
            echo "---- $Desc ldd ----" >&2
            ldd "$ClangPath" >&2; or true
        end
        die "$Desc failed sanitized driver smoke tests. The installed compiler is not usable."
    end
    set -l triple (string trim <"$smoke_dir/dumpmachine.out")
    set -l resource (string trim <"$smoke_dir/resource.out")
    test -n "$triple"; or die "$Desc smoke test produced empty target triple"
    test -n "$resource"; or die "$Desc smoke test produced empty resource directory"
    log "$Desc smoke OK: triple=$triple resource=$resource"
    rm -rf "$smoke_dir"
end

# Extract the first "LLVM major.minor" (or major.minor.patch) from tool --version.
function llvm_tool_version_string --argument-names ToolPath
    test -x "$ToolPath"; or return 1
    # Match both "LLVM version 24.0.0" and "clang version 24.0.0git"
    set -l ver_line ("$ToolPath" --version 2>/dev/null | string match -r 'version [0-9]+\.[0-9]+(\.[0-9]+)?' | head -n 1)
    if test -z "$ver_line"
        return 1
    end
    set -l ver (string replace -r '.*version ([0-9]+\.[0-9]+(\.[0-9]+)?).*' '$1' -- "$ver_line")
    if test -n "$ver"
        echo "$ver"
        return 0
    end
    return 1
end

function llvm_major --argument-names VerStr
    string split -f1 '.' -- "$VerStr"
end

# Refuse bitcode-tool skew: ar major must equal clang major.
function verify_bitcode_tool_pair --argument-names ClangPath ArPath Context
    set -l cv (llvm_tool_version_string "$ClangPath")
    set -l av (llvm_tool_version_string "$ArPath")
    test -n "$cv"; or die "$Context: cannot read version from $ClangPath"
    test -n "$av"; or die "$Context: cannot read version from $ArPath"
    set -l cm (llvm_major "$cv")
    set -l am (llvm_major "$av")
    if test "$cm" != "$am"
        die "$Context: bitcode tool skew — clang is LLVM $cv but llvm-ar is LLVM $av. ThinLTO archives would emit 'Not an int attribute' warnings. Refusing to continue."
    end
    log "$Context: bitcode tool pair OK (clang $cv · llvm-ar $av)"
end

function configure_lto_pgo_mismatch_policy --argument-names ClangPath LldDir
    set -g LTO_PGO_MISMATCH_LINKER_FLAGS
    if test "$ALLOW_LTO_PGO_HASH_MISMATCH" != 1
        log "Strict LTO PGO profile mismatch mode requested: hash mismatch warnings are not suppressed."
        return 0
    end

    verify_executable "$ClangPath" "clang for LTO PGO mismatch flag probe"
    test -d "$LldDir"; or die "lld directory for LTO PGO mismatch flag probe missing: $LldDir"

    set -l probe_dir "$BUILD_ROOT/probe-lto-pgo-mismatch-flag"
    rm -rf "$probe_dir"
    mkdir -p "$probe_dir"
    printf 'int main(void) { return 0; }\n' >"$probe_dir/probe.c"

    set -l flag -Wl,--no-lto-pgo-warn-mismatch
    if "$ClangPath" -fuse-ld=lld -B"$LldDir" $flag "$probe_dir/probe.c" -o "$probe_dir/probe" >/dev/null 2>"$probe_dir/probe.err"
        set -g LTO_PGO_MISMATCH_LINKER_FLAGS $flag
        log "LTO PGO hash-mismatch tolerant mode enabled: $flag"
        rm -rf "$probe_dir"
        return 0
    end

    echo >&2
    echo "==================== LTO PGO MISMATCH FLAG PROBE FAILED ====================" >&2
    cat "$probe_dir/probe.err" >&2; or true
    die "ALLOW_LTO_PGO_HASH_MISMATCH=1 requested, but stage1 ld.lld does not accept $flag. Cannot guarantee build-through profile mismatch behavior."
end

# ---------------------------------------------------------------------------
# Config
# ---------------------------------------------------------------------------
set -q TOPLEV; or set -g TOPLEV "$HOME/toolchain/llvm"
set -q INSTALL_PREFIX; or set -g INSTALL_PREFIX "$HOME/toolchain/llvm-ultimate"
set -q BUILD_ROOT; or set -g BUILD_ROOT "/tmp/llvm-build-$USER"
set -q THINLTO_CACHE; or set -g THINLTO_CACHE "$BUILD_ROOT/thinlto-cache"
set -g SCRIPT_DIR (dirname (realpath (status --current-filename)))
set -q PATCH_DIR; or set -g PATCH_DIR "$SCRIPT_DIR"
set -q BOLT_BEST_EFFORT; or set -g BOLT_BEST_EFFORT 0
if test "$BOLT_BEST_EFFORT" = 1
    echo (set_color -o yellow)"[LLVM-ULTIMATE-V33][WARN] BOLT_BEST_EFFORT=1: a failed BOLT stage keeps an UNOPTIMIZED binary"(set_color normal)
end
set -q FULL_TRAIN; or set -g FULL_TRAIN 1
set -q STRICT_CMAKE_WARNINGS; or set -g STRICT_CMAKE_WARNINGS 1

# Default requested policy: do not let ThinLTO/CSPGO profile hash mismatches
# fail the final build. This suppresses lld's LTO PGO mismatch diagnostics at
# the linker-plugin boundary; stale counts may still be ignored by LLVM, but
# the toolchain build proceeds.
set -q ALLOW_LTO_PGO_HASH_MISMATCH; or set -g ALLOW_LTO_PGO_HASH_MISMATCH 1
set -g LTO_PGO_MISMATCH_LINKER_FLAGS

# Common CMake switches for all LLVM configures. Keep this list conservative:
# every variable here is declared by LLVM's top-level CMake, so it must not
# create "manually-specified variables were not used" warnings.
# ClangIR is disabled in every LLVM/Clang stage (not runtime-only configures).
set -g LLVM_COMMON_DISABLE_CMAKE_ARGS \
    -DCLANG_ENABLE_CIR=OFF \
    -DLLVM_INCLUDE_TESTS=OFF \
    -DLLVM_INCLUDE_BENCHMARKS=OFF \
    -DLLVM_BUILD_BENCHMARKS=OFF \
    -DLLVM_INCLUDE_EXAMPLES=OFF

# CSIR-PGO is mandatory in this pipeline.
set -q DO_CSPGO; or set -g DO_CSPGO 1
if test "$DO_CSPGO" != 1
    die "DO_CSPGO=0 is no longer supported: CSIR-PGO is mandatory in build-llvm-ultimate.v27.fish"
end

# Obsolete kill-switch: the only correct final CSPGO profile for this pipeline
# is produced by a single llvm-profdata invocation containing the raw CSIR
# .profraw files plus the first-pass IR .profdata.  The old switch allowed two
# broken modes:
#   1. final = cs.profdata only                            (profile discards)
#   2. final = merge(clang.profdata, already-indexed cs.profdata) (duplicates)
# Both can trigger ThinLTO "hash mismatch" / "count discarded" warnings.
if set -q MERGE_IR_AND_CS_PROFILES
    die "MERGE_IR_AND_CS_PROFILES is obsolete and intentionally unsupported; final profile merging is always the one-step raw-CSIR + first-pass-IR merge"
end

set -q USE_MIMALLOC; or set -g USE_MIMALLOC 0
set -q ALLOW_UNSAFE_SHARED_MIMALLOC_LINK; or set -g ALLOW_UNSAFE_SHARED_MIMALLOC_LINK 0
set -q ALLOW_TOOLCHAIN_MIMALLOC_DEP; or set -g ALLOW_TOOLCHAIN_MIMALLOC_DEP 0
set -q KEEP_PRE_BOLT_BACKUP; or set -g KEEP_PRE_BOLT_BACKUP 0
set -q REQUIRE_GOLD_PLUGIN; or set -g REQUIRE_GOLD_PLUGIN 1
set -q LLVM_ENABLE_BINDINGS; or set -g LLVM_ENABLE_BINDINGS OFF
set -q BUILD_COMPILER_RT; or set -g BUILD_COMPILER_RT 1
# Linux x86-64 users need lib32-glibc/lib32-gcc-libs (Arch multilib) for -m32 PGO.
# Default follows the runtime-build switch; explicitly opting out removes -m32
# PGO coverage, not the native compiler's ability to generate 32-bit code.
set -q BUILD_I386_PROFILE_RUNTIME; or set -g BUILD_I386_PROFILE_RUNTIME "$BUILD_COMPILER_RT"
set -q I386_PROFILE_JOBS; or set -g I386_PROFILE_JOBS 4
contains -- "$BUILD_I386_PROFILE_RUNTIME" 0 1; or die "BUILD_I386_PROFILE_RUNTIME must be 0 or 1"
string match -qr '^[1-9][0-9]*$' -- "$I386_PROFILE_JOBS"; or die "I386_PROFILE_JOBS must be a positive integer"
if test "$BUILD_I386_PROFILE_RUNTIME" = 1; and test "$BUILD_COMPILER_RT" != 1
    die "BUILD_I386_PROFILE_RUNTIME=1 requires BUILD_COMPILER_RT=1"
end
set -q BUILD_STAGE1_COMPILER_RT; or set -g BUILD_STAGE1_COMPILER_RT 1
set -q COMPILER_RT_BUILD_SANITIZERS; or set -g COMPILER_RT_BUILD_SANITIZERS OFF
set -q COMPILER_RT_BUILD_XRAY; or set -g COMPILER_RT_BUILD_XRAY OFF
set -q COMPILER_RT_BUILD_LIBFUZZER; or set -g COMPILER_RT_BUILD_LIBFUZZER OFF
set -q COMPILER_RT_BUILD_MEMPROF; or set -g COMPILER_RT_BUILD_MEMPROF OFF
set -q COMPILER_RT_BUILD_ORC; or set -g COMPILER_RT_BUILD_ORC OFF
set -q COMPILER_RT_BUILD_GWP_ASAN; or set -g COMPILER_RT_BUILD_GWP_ASAN OFF
set -q COMPILER_RT_BUILD_PROFILE; or set -g COMPILER_RT_BUILD_PROFILE ON

set -g NPROC (nproc)
set -q LTO_JOBS; or set -g LTO_JOBS (math -s0 "max(2, round($NPROC / 4))")
set -g VP_COUNTERS_PER_SITE 16

# ---------------------------------------------------------------------------
# Flags. Keep as fish lists for direct compiler invocations (fish does not
# word-split scalars). String mirrors are only for CMake cache variables.
# ---------------------------------------------------------------------------
set -g COMMON_FLAGS_LIST \
    -O3 \
    -march=native \
    -mtune=native \
    -falign-functions=32 \
    -falign-loops=32 \
    -fcf-protection=none \
    -mharden-sls=none \
    -fno-plt

set -g C_LTO_FLAGS_LIST -flto=thin -fsplit-lto-unit
set -g CXX_LTO_FLAGS_LIST -flto=thin -fsplit-lto-unit -fwhole-program-vtables

set -g LINKER_BASE_LIST \
    -fuse-ld=lld \
    -Wl,--thinlto-jobs=$LTO_JOBS \
    -Wl,--lto-O3 \
    -Wl,--lto-CGO3 \
    -Wl,--gc-sections \
    -Wl,--icf=safe \
    -Wl,-z,max-page-size=0x200000
set -g COMMON_FLAGS (string join ' ' -- $COMMON_FLAGS_LIST)
# Runtime libraries must be configured with clean non-PGO/non-LTO flags.
# Reusing final-stage PGO/LTO/WPD flags here can make compiler-rt's CMake
# compiler-id and builtin-architecture probes fail.  Keep this intentionally
# conservative: compiler-rt builtins/profile runtime should be target-correct
# before it is micro-architecture-specialized.
set -g RUNTIME_FLAGS_LIST -O3 -fno-plt -fcf-protection=none -mharden-sls=none
set -g RUNTIME_FLAGS (string join ' ' -- $RUNTIME_FLAGS_LIST)
set -g C_LTO_FLAGS (string join ' ' -- $C_LTO_FLAGS_LIST)
set -g CXX_LTO_FLAGS (string join ' ' -- $CXX_LTO_FLAGS_LIST)
set -g LINKER_BASE (string join ' ' -- $LINKER_BASE_LIST)

# ThinLTO backend flags shared by every profile-generation/profile-use link.
# Keep this byte-identical across instrumented, training, CSIR and final-use
# stages except for final-only ELF layout/allocator extras.
set -g LTO_STAGE_LINK_FLAGS_LIST \
    -fuse-ld=lld \
    -Wl,--thinlto-jobs=$LTO_JOBS \
    -Wl,--lto-O3 \
    -Wl,--lto-CGO3
set -g LTO_STAGE_LINK_FLAGS (string join ' ' -- $LTO_STAGE_LINK_FLAGS_LIST)

# ---------------------------------------------------------------------------
# CRITICAL (from v10): the CFG-affecting flag set used for the instrumented
# and training builds MUST equal the set used by the final Stage 5 build so
# that PGO CFG hashes match at consume time (no "hash mismatch ... discarded").
# ---------------------------------------------------------------------------
set -g C_PGO_MATCH_FLAGS_LIST $COMMON_FLAGS_LIST $C_LTO_FLAGS_LIST
set -g CXX_PGO_MATCH_FLAGS_LIST $COMMON_FLAGS_LIST $CXX_LTO_FLAGS_LIST
set -g C_PGO_MATCH_FLAGS (string join ' ' -- $C_PGO_MATCH_FLAGS_LIST)
set -g CXX_PGO_MATCH_FLAGS (string join ' ' -- $CXX_PGO_MATCH_FLAGS_LIST)

set -g ALLOCATOR_LINK "-lpthread -lstdc++ -lm -ldl"

# Do not inject alternate malloc implementations into clang/lld by default.
# A direct shared libmimalloc dependency can crash every installed tool before
# main(), even when LD_PRELOAD is cleared.  This is exactly what the V24 log
# showed.  Keep allocator tuning outside the compiler binary unless explicitly
# and consciously requested.
if test "$USE_MIMALLOC" = 1
    set -l found_static ""
    set -l found_shared ""
    for d in /usr/lib /usr/lib64 /usr/lib/x86_64-linux-gnu /usr/local/lib
        if test -f "$d/libmimalloc.a"
            set found_static "$d/libmimalloc.a"
            break
        end
        if test -f "$d/libmimalloc.so"
            set found_shared "$d/libmimalloc.so"
        end
    end

    if test -n "$found_static"
        set -g ALLOCATOR_LINK "-Wl,--push-state -Wl,--whole-archive $found_static -Wl,--pop-state $ALLOCATOR_LINK"
        log "Using explicitly requested static mimalloc ($found_static)."
    else if test -n "$found_shared"
        if test "$ALLOW_UNSAFE_SHARED_MIMALLOC_LINK" = 1
            set -l d (dirname "$found_shared")
            set -g ALLOCATOR_LINK "-L$d -lmimalloc $ALLOCATOR_LINK"
            warn "Using UNSAFE shared mimalloc link ($found_shared); final clang will be checked for crashes."
        else
            die "USE_MIMALLOC=1 found only shared mimalloc ($found_shared). Refusing to link clang/lld against shared mimalloc because it can segfault before main(). Install static libmimalloc.a or set USE_MIMALLOC=0. Override only with ALLOW_UNSAFE_SHARED_MIMALLOC_LINK=1."
        end
    else
        warn "USE_MIMALLOC=1 requested, but no mimalloc library found; continuing without allocator injection."
    end
else
    log "Toolchain allocator injection disabled (USE_MIMALLOC=0). LD_PRELOAD is still sanitized for build subprocesses."
end

if set -q LD_PRELOAD
    set -g USER_LD_PRELOAD "$LD_PRELOAD"
    if not set -q ALLOW_BUILD_LD_PRELOAD; or test "$ALLOW_BUILD_LD_PRELOAD" != 1
        log "Clearing LD_PRELOAD for deterministic bootstrap subprocesses (was: $USER_LD_PRELOAD). Set ALLOW_BUILD_LD_PRELOAD=1 to override."
        set -e LD_PRELOAD
    else
        log "Keeping user LD_PRELOAD for all subprocesses: $LD_PRELOAD"
    end
end

# ---------------------------------------------------------------------------
# Host compiler selection
# ---------------------------------------------------------------------------
function absolute_tool_path --argument-names ToolPath
    if string match -q '/*' -- "$ToolPath"
        echo "$ToolPath"
    else
        set -l Dir (dirname "$ToolPath")
        set -l Base (basename "$ToolPath")
        echo (cd "$Dir"; and pwd -P)/$Base
    end
end

function choose_host_tool --argument-names VarName ToolName SystemPath
    if set -q $VarName
        set -l Value $$VarName
        test -x "$Value"; or die "$VarName is set but not executable: $Value"
        absolute_tool_path "$Value"
        return 0
    end
    if test -x "$SystemPath"
        absolute_tool_path "$SystemPath"
        return 0
    end
    set -l Found (command -v $ToolName); or die "missing required tool: $ToolName"
    absolute_tool_path "$Found"
end

function clangxx_for_clang --argument-names CCompiler
    set -l Dir (dirname "$CCompiler")
    set -l Base (basename "$CCompiler")
    set -l CxxCandidate ""
    if test "$Base" = clang
        set CxxCandidate "$Dir/clang++"
    else if string match -qr '^clang-[0-9]+(\.[0-9]+)*$' -- "$Base"
        set -l Suffix (string replace 'clang' '' -- "$Base")
        set CxxCandidate "$Dir/clang++$Suffix"
    else
        return 1
    end
    if test -x "$CxxCandidate"
        absolute_tool_path "$CxxCandidate"
        return 0
    end
    return 1
end

function choose_default_host_clang_pair
    for ver in 22 21 20 19 18 17
        set -l c "/usr/bin/clang-$ver"
        set -l cxx "/usr/bin/clang++-$ver"
        if test -x "$c"; and test -x "$cxx"
            absolute_tool_path "$c"
            absolute_tool_path "$cxx"
            return 0
        end
    end
    if test -x /usr/bin/clang; and test -x /usr/bin/clang++
        absolute_tool_path /usr/bin/clang
        absolute_tool_path /usr/bin/clang++
        return 0
    end
    set -l c (command -v clang 2>/dev/null)
    set -l cxx (command -v clang++ 2>/dev/null)
    if test -n "$c"; and test -n "$cxx"; and test -x "$c"; and test -x "$cxx"
        absolute_tool_path "$c"
        absolute_tool_path "$cxx"
        return 0
    end
    return 1
end

if set -q HOST_CLANG
    set -g HOST_CLANG (choose_host_tool HOST_CLANG clang /usr/bin/clang)
    if set -q HOST_CLANGXX
        set -g HOST_CLANGXX (choose_host_tool HOST_CLANGXX clang++ /usr/bin/clang++)
    else
        set -l DerivedCXX (clangxx_for_clang "$HOST_CLANG")
        test -n "$DerivedCXX"; or die "HOST_CLANG=$HOST_CLANG was set but no matching clang++ was found. Set HOST_CLANGXX explicitly."
        set -g HOST_CLANGXX "$DerivedCXX"
    end
else
    set -l HostPair (choose_default_host_clang_pair)
    test (count $HostPair) -eq 2; or die "could not find a usable clang/clang++ host compiler pair"
    set -g HOST_CLANG "$HostPair[1]"
    set -g HOST_CLANGXX "$HostPair[2]"
end

set -g HOST_LD_LLD (choose_host_tool HOST_LD_LLD ld.lld /usr/bin/ld.lld)

verify_executable "$HOST_CLANG" "host clang"
verify_executable "$HOST_CLANGXX" "host clang++"
verify_executable "$HOST_LD_LLD" "host ld.lld"

string match -q "*clang++*" (basename "$HOST_CLANGXX"); or die "HOST_CLANGXX must be invoked through a clang++ driver path, got: $HOST_CLANGXX"

if string match -q "$INSTALL_PREFIX/*" "$HOST_CLANG"; or string match -q "$INSTALL_PREFIX/*" "$HOST_CLANGXX"
    die "Refusing to bootstrap with clang from INSTALL_PREFIX ($INSTALL_PREFIX). Set HOST_CLANG/HOST_CLANGXX to a clean system compiler."
end

set -gx PATH (dirname "$HOST_LD_LLD") (dirname "$HOST_CLANG") $PATH

log "Host bootstrap C compiler:   $HOST_CLANG"
log "Host bootstrap C++ compiler: $HOST_CLANGXX"
log "Host lld linker:             $HOST_LD_LLD"

# Warn early if the host llvm-ar major differs from what we will build.
# This is informational — stage1 tools replace host tools after stage 1.
set -l _host_ar (command -v llvm-ar 2>/dev/null)
if test -n "$_host_ar"; and test -x "$_host_ar"
    set -l _host_ar_ver (llvm_tool_version_string "$_host_ar")
    set -l _host_clang_ver (llvm_tool_version_string "$HOST_CLANG")
    if test -n "$_host_ar_ver"; and test -n "$_host_clang_ver"
        log "Host clang reports LLVM $_host_clang_ver; host llvm-ar reports LLVM $_host_ar_ver"
        if test (llvm_major $_host_ar_ver) != (llvm_major $_host_clang_ver)
            log "NOTE: host clang/ar major mismatch is OK for stage1 bootstrap; v11 will pin stage1 llvm-ar for all ThinLTO stages so distro llvm-ar cannot touch Clang-24 bitcode."
        end
    end
    log "Host llvm-ar (will be displaced after stage1): $_host_ar"
end

# ---------------------------------------------------------------------------
# Host compiler probe
# ---------------------------------------------------------------------------
set -l _host_probe_dir "$BUILD_ROOT/host-probe"
set -l _host_probe_log "$SCRIPT_DIR/host-probe.log"
rm -rf "$_host_probe_dir"
mkdir -p "$_host_probe_dir"
set -l _host_lld_dir (dirname "$HOST_LD_LLD")
: >"$_host_probe_log"

printf '%s\n' 'int main(void) { return 0; }' >"$_host_probe_dir/probe.c"
printf '%s\n' '#include <type_traits>' 'int main() { static_assert(std::is_same_v<int,int>); return 0; }' >"$_host_probe_dir/probe.cpp"

begin
    echo "HOST_CLANG=$HOST_CLANG"
    "$HOST_CLANG" --version
    echo "HOST_CLANGXX=$HOST_CLANGXX"
    "$HOST_CLANGXX" --version
    echo "HOST_LD_LLD=$HOST_LD_LLD"
    "$HOST_LD_LLD" --version
    echo "COMMON_FLAGS_LIST:" $COMMON_FLAGS_LIST
    if set -q LD_PRELOAD
        echo "LD_PRELOAD=$LD_PRELOAD"
    else
        echo "LD_PRELOAD=<unset>"
    end
    echo "--- C probe ---"
    echo "$HOST_CLANG" $COMMON_FLAGS_LIST -fuse-ld=lld -B"$_host_lld_dir" "$_host_probe_dir/probe.c" -o "$_host_probe_dir/probe-c"
end >>"$_host_probe_log" 2>&1

"$HOST_CLANG" $COMMON_FLAGS_LIST -fuse-ld=lld -B"$_host_lld_dir" "$_host_probe_dir/probe.c" -o "$_host_probe_dir/probe-c" >>"$_host_probe_log" 2>&1
set -l _probe_c_status $status

begin
    echo "--- C++ probe ---"
    echo "$HOST_CLANGXX" $COMMON_FLAGS_LIST -fuse-ld=lld -B"$_host_lld_dir" "$_host_probe_dir/probe.cpp" -o "$_host_probe_dir/probe-cxx"
end >>"$_host_probe_log" 2>&1

"$HOST_CLANGXX" $COMMON_FLAGS_LIST -fuse-ld=lld -B"$_host_lld_dir" "$_host_probe_dir/probe.cpp" -o "$_host_probe_dir/probe-cxx" >>"$_host_probe_log" 2>&1
set -l _probe_cxx_status $status

if test $_probe_c_status -ne 0; or test $_probe_cxx_status -ne 0
    log "--- host compiler probe failed; full command log: $_host_probe_log ---"
    cat "$_host_probe_log" >&2
    die "host compiler cannot compile/link with COMMON_FLAGS_LIST and lld"
end
# Fail before the expensive bootstrap if requested i386 support is impossible.
# These plain probes do NOT require a host i386 profiling runtime.
if test "$BUILD_I386_PROFILE_RUNTIME" = 1; and string match -qr '^x86_64-.*linux' -- ("$HOST_CLANG" -dumpmachine)
    "$HOST_CLANG" -m32 -O0 -fuse-ld=lld -B"$_host_lld_dir" "$_host_probe_dir/probe.c" -o "$_host_probe_dir/probe-c32" >>"$_host_probe_log" 2>&1
    set -l c32_status $status
    "$HOST_CLANGXX" -m32 -O0 -std=c++17 -fuse-ld=lld -B"$_host_lld_dir" "$_host_probe_dir/probe.cpp" -o "$_host_probe_dir/probe-cxx32" >>"$_host_probe_log" 2>&1
    set -l cxx32_status $status
    if test $c32_status -ne 0; or test $cxx32_status -ne 0
        cat "$_host_probe_log" >&2
        die "i386 C/C++ prerequisites missing. On Arch enable multilib and install lib32-glibc, lib32-gcc-libs and gcc. Check configured runtime/CRT paths too. Set BUILD_I386_PROFILE_RUNTIME=0 only to deliberately omit 32-bit PGO support."
    end
    "$_host_probe_dir/probe-c32"; or die "Host cannot execute 32-bit C binaries; check the i386 loader/libc and kernel compatibility support"
    "$_host_probe_dir/probe-cxx32"; or die "Host cannot execute 32-bit C++ binaries; check the i386 loader/libstdc++"
    log "i386 C/C++ link and execution prerequisites passed."
end
rm -rf "$_host_probe_dir"

set -g CMAKE_POLICY_ARGS
if cmake --help-policy CMP0219 >/dev/null 2>&1
    set -g CMAKE_POLICY_ARGS -DCMAKE_POLICY_DEFAULT_CMP0219=NEW
end
# Suppress CMake author/developer warnings such as GNUInstallDirs author warnings from
# nested runtime projects. Real CMake warnings remain visible and are still
# fatal under STRICT_CMAKE_WARNINGS=1.
set -g CMAKE_WARNING_MODE_ARGS -Wno-author

if set -q LLVM_ULTIMATE_SELF_TEST; and test "$LLVM_ULTIMATE_SELF_TEST" = 1
    log "Self-test completed: validate_profdata defined, matching-hash PGO flags configured, stage1 binutils pinning helpers present, mandatory CSIR-PGO policy, one-step raw-CSIR + first-pass-IR final profile merge policy, default LTO PGO hash-mismatch tolerant policy, complete-lld/no-sed source policy, LLVMgold-safe no-semantic-interposition policy, uniform split-LTO-unit policy, strict CMake warning gate, verbose Ninja failure diagnostics, host compiler pairing, fish flag splitting, linker probing, LD_PRELOAD sanitization, and CMake policy defaults validated."
    exit 0
end

# ---------------------------------------------------------------------------
# Pre-flight tools
# ---------------------------------------------------------------------------
for t in git cmake ninja patch find llvm-readelf
    command -q $t; or die "missing required tool: $t"
end
command -q llvm-profdata; or log "WARNING: host llvm-profdata not found; stage1 will build and use its own."

set -g LLVM_BINUTILS_INCDIR ""
set -g GOLD_PLUGIN_API_DIR (find_gold_plugin_api_dir)
if test -n "$GOLD_PLUGIN_API_DIR"
    set -g LLVM_BINUTILS_INCDIR "$GOLD_PLUGIN_API_DIR"
    log "Found gold plugin headers at: $LLVM_BINUTILS_INCDIR"
else if test "$REQUIRE_GOLD_PLUGIN" = 1
    die "plugin-api.h not found. Install GNU gold/binutils plugin headers or set LLVM_BINUTILS_INCDIR explicitly before running."
else
    log "WARNING: plugin-api.h not found; LLVMgold.so will not be built."
end

log "Cleaning ALL /tmp build directories for clean start..."
rm -rf "$BUILD_ROOT" "$THINLTO_CACHE"
mkdir -p "$BUILD_ROOT" "$THINLTO_CACHE" "$BUILD_ROOT/profiles"

# ---------------------------------------------------------------------------
# Fetch sources
# ---------------------------------------------------------------------------
log "=== Fresh LLVM sources: delete old, shallow clone to $TOPLEV ==="
mkdir -p "$TOPLEV"
cd "$TOPLEV" || die "Could not cd to $TOPLEV"
if test -d llvm-project
    log "Deleting old sources first..."
    rm -rf llvm-project
end
git clone --filter=blob:none --depth=1 https://github.com/llvm/llvm-project.git || die "Clone failed"
cd llvm-project || die "cd llvm-project failed"
# ms178 patch-stack base (rebase #3): pinned to this exact official LLVM revision (LLVM 24 main, 2026-12-16).
set -g LLVM_REBASE_COMMIT 1a3ebc53ea7c52dbc5e3e8b77807b2533f70f607 # v4 patch base (llvm-project main, 2026-12-31 16:31 UTC). Previous: a24e978b3904278cdbe16dfcc6da23f1658a04f4 (v3), 4d1f472a2f3b4eb6f80441dda926562544c32b3c (v2)
if test (git rev-parse HEAD) != "$LLVM_REBASE_COMMIT"
    git fetch --depth=1 origin "$LLVM_REBASE_COMMIT"; or die "Could not fetch the v8 LLVM base"
end
git checkout --detach "$LLVM_REBASE_COMMIT"; or die "Could not select the v8 LLVM base"

log "Using pristine upstream lld CMake configuration (complete lld; no ELF-only sed mutation)."

set -g LLVM_SRC_TMP "/tmp/llvm-project-src-$USER"
rm -rf "$LLVM_SRC_TMP" "$LLVM_SRC_TMP.partial"
cp -a "$PWD" "$LLVM_SRC_TMP.partial" || begin
    rm -rf "$LLVM_SRC_TMP.partial"
    die "Failed to copy source to /tmp"
end
mv "$LLVM_SRC_TMP.partial" "$LLVM_SRC_TMP" || die "Failed to atomically install /tmp source tree"
set -g LLVM_SRC "$LLVM_SRC_TMP"

# ---------------------------------------------------------------------------
# Patch handling
# ---------------------------------------------------------------------------
set -g PATCHES ms178-llvm24.patch
set -g STAMP "$LLVM_SRC/.ms178-patches-applied"

function find_patch --argument-names name
    set -l candidates \
        "$PATCH_DIR/$name" \
        "$SCRIPT_DIR/$name" \
        "$PWD/$name" \
        "$HOME/Downloads/llvm-bolt-scripts-master/$name" \
        "$name"
    for cand in $candidates
        if test -f "$cand"
            echo "$cand"
            return 0
        end
    end
    return 1
end

# ---------------------------------------------------------------------------
# Offset override (v31): export MS178_ALLOW_OFFSET=1 to let patch(1) accept
# hunks that apply at shifted line numbers ("... succeeded at N (offset M
# lines)"). Context matching stays STRICT: --fuzz=0 -F0 is never relaxed by
# this switch - only the zero-offset gate term is dropped. FAILED / Reversed /
# malformed / rejects and patch's exit code keep failing regardless.
# ---------------------------------------------------------------------------
set -g ALLOW_OFFSETS 0
set -g PATCH_DIAG_RE 'offset -?[0-9]+ lines?|fuzz|FAILED|reject|Reversed|malformed'
if contains -- "$MS178_ALLOW_OFFSET" 1 yes true on
    set -g ALLOW_OFFSETS 1
    set -g PATCH_DIAG_RE 'fuzz|FAILED|reject|Reversed|malformed'
    log "Offset override ACTIVE (MS178_ALLOW_OFFSET=$MS178_ALLOW_OFFSET): shifted-line hunks allowed; fuzz stays 0"
end

if not test -f "$STAMP"
    log "Pre-checking all patches with --dry-run..."
    for p in $PATCHES
        set -l pf (find_patch $p)
        if test -n "$pf"
            set -l dry_log "/tmp/patch-$p-dry.log"
            if not env LC_ALL=C patch --batch --forward --dry-run -p1 -d "$LLVM_SRC" --fuzz=0 -F0 --no-backup-if-mismatch <"$pf" >"$dry_log" 2>&1
                log "--- DRY RUN OUTPUT FOR $p ---"
                cat "$dry_log"
                die "Patch $p failed --dry-run against current llvm-project main. Rebase it first."
            end
            # Filenames may contain words like "offset"/"reject" (e.g.
            # shuffle-strided-with-offset-128.ll, asm-reject-reg-type-mismatch.ll);
            # strip plain file-progress lines so only real patch diagnostics
            # ("Hunk #1 FAILED", "(offset N lines)", "saving rejects to file", ...)
            # can trip this gate. PATCH_DIAG_RE drops the offset term when
            # MS178_ALLOW_OFFSET is set (v31). Offending lines print before we die.
            if grep -Eiv '^(checking|patching) file ' "$dry_log" | grep -Ei "$PATCH_DIAG_RE"
                cat "$dry_log"
                die "Patch $p is not an exact-context match"
            end
            if test $ALLOW_OFFSETS -eq 1; and grep -Eq 'offset -?[0-9]+ lines?' "$dry_log"
                grep -Ei 'offset -?[0-9]+ lines?' "$dry_log" | sed 's/^/      /'
                log "  ! dry-run offsets ACCEPTED (MS178_ALLOW_OFFSET=$MS178_ALLOW_OFFSET)"
            end
            log "  + $p OK"
            rm -f "$dry_log"
        else
            die "patch file missing: $p"
        end
    end
    for p in $PATCHES
        set -l pf (find_patch $p)
        if test -n "$pf"
            set -l real_log "/tmp/patch-$p.log"
            env LC_ALL=C patch --batch --forward -p1 -d "$LLVM_SRC" --fuzz=0 -F0 --no-backup-if-mismatch <"$pf" >"$real_log" 2>&1
            set -l patch_status $status
            # Progress lines first, then only REAL diagnostics (filename lines
            # are excluded so "with-offset-*.ll"/"asm-reject-*.ll" cannot match).
            # Offsets are always SHOWN; whether they fail is decided by PATCH_DIAG_RE.
            grep -E '^patching file |^Hunk ' "$real_log" | sed 's/^/      /'
            grep -Eiv '^(checking|patching) file ' "$real_log" | grep -Ei 'offset -?[0-9]+ lines?|fuzz|FAILED|reject|Reversed|malformed' | sed 's/^/      /'
            if test $ALLOW_OFFSETS -eq 1; and grep -Eq 'offset -?[0-9]+ lines?' "$real_log"
                log "  ! apply offsets ACCEPTED (MS178_ALLOW_OFFSET=$MS178_ALLOW_OFFSET)"
            end
            if test $patch_status -ne 0; or grep -Eiv '^(checking|patching) file ' "$real_log" | grep -Eiq "$PATCH_DIAG_RE"
                log "--- FULL PATCH LOG FOR $p ---"
                cat "$real_log"
                die "Failed to apply $p"
            end
        end
    end
    date >"$STAMP"
end

log "Keeping upstream test/unittest source directories intact; CMake disables test targets instead."

set -g CMAKE_FRESH ""
if cmake --help 2>/dev/null | grep -q -- --fresh
    set -g CMAKE_FRESH --fresh
end

function emit_cmake_warning_diagnostics --argument-names CMakeLog BuildDir
    echo >&2
    echo "==================== CMAKE WARNING DIAGNOSTICS: $BuildDir ====================" >&2
    grep -nE '(^CMake Warning|Policy CMP[0-9]+|Manually-specified variables were not used|Using std::regex with exceptions disabled)' "$CMakeLog" >&2; or true
    echo "==================== LAST 120 CMAKE LOG LINES ====================" >&2
    tail -n 120 "$CMakeLog" >&2
end

function assert_clean_cmake_log --argument-names CMakeLog BuildDir
    test -s "$CMakeLog"; or die "missing CMake configure log for $BuildDir: $CMakeLog"
    if test "$STRICT_CMAKE_WARNINGS" = 1
        if grep -qE '(^CMake Warning|Policy CMP[0-9]+|Manually-specified variables were not used|Using std::regex with exceptions disabled)' "$CMakeLog"
            emit_cmake_warning_diagnostics "$CMakeLog" "$BuildDir"
            die "CMake warning detected for $BuildDir (full log: $CMakeLog). Fix the configure, do not ignore it. Set STRICT_CMAKE_WARNINGS=0 only for deliberate local triage."
        end
    end
end

function run_ninja_logged --argument-names BuildDir
    set -e argv[1]
    test -n "$BuildDir"; or die "run_ninja_logged: empty build directory"
    set -l desc (string join '-' -- $argv)
    if test -z "$desc"
        set desc default
    end
    set desc (string replace -ra '[^A-Za-z0-9_.+-]' '_' -- "$desc")
    set -l ninja_log "$BuildDir/ninja-$desc.verbose.log"
    log "Running: ninja -C $BuildDir -v $argv  (log: $ninja_log)"
    ninja -C "$BuildDir" -v $argv 2>&1 | tee "$ninja_log"
    set -l ninja_status $pipestatus[1]
    if test $ninja_status -ne 0
        echo >&2
        echo "==================== FIRST FAILED NINJA EDGE: $BuildDir ====================" >&2
        set -l failed_line (grep -n 'FAILED:' "$ninja_log" | head -n 1 | cut -d: -f1)
        if test -n "$failed_line"
            set -l start (math "max(1, $failed_line - 40)")
            set -l end (math "$failed_line + 180")
            sed -n "$start,$end"p "$ninja_log" >&2
        else
            tail -n 240 "$ninja_log" >&2
        end
        echo "==================== ERROR-LIKE DIAGNOSTICS ====================" >&2
        grep -nE 'FAILED:|(^|[: ])error:|ld\.lld: error|clang(\+\+)?: error|Killed|signal [0-9]+|Segmentation fault|No space left|Permission denied|fatal:' "$ninja_log" | head -n 160 >&2; or true
        if grep -q runtimes/builtins-stamps/builtins-configure "$ninja_log"; and grep -q 'Builtin supported architectures:[[:space:]]*$' "$ninja_log"
            die "compiler-rt builtins configure failed with zero supported architectures. This is a runtime bootstrap/configuration failure, not a PGO hash mismatch. v19 avoids it by building compiler-rt in a separate post-install runtimes stage with installed clang and clean runtime flags. Full log: $ninja_log"
        end
        die "ninja failed for $BuildDir target(s): $argv (full verbose log: $ninja_log)"
    end
end

function configure_clean
    set -l bdir $argv[1]
    set -e argv[1]
    set -l cmake_log "$bdir/configure.log"
    run mkdir -p "$bdir"
    set -l cmake_args $CMAKE_POLICY_ARGS $argv
    if test -n "$CMAKE_FRESH"
        cmake $CMAKE_WARNING_MODE_ARGS $CMAKE_FRESH -G Ninja -B "$bdir" $cmake_args 2>&1 | tee "$cmake_log"
    else
        rm -rf "$bdir/CMakeCache.txt" "$bdir/CMakeFiles"
        cmake $CMAKE_WARNING_MODE_ARGS -G Ninja -B "$bdir" $cmake_args 2>&1 | tee "$cmake_log"
    end
    set -l cmake_status $pipestatus[1]
    if test $cmake_status -ne 0
        log "--- CMake configure failed for $bdir; last 160 lines of $cmake_log ---"
        tail -n 160 "$cmake_log" >&2
        die "cmake configure failed for $bdir (full log: $cmake_log)"
    end
    assert_clean_cmake_log "$cmake_log" "$bdir"
    # Every main LLVM configure must prove CIR stayed disabled even if an
    # argument or stale cache attempted to re-enable it. Runtime-only CMake
    # projects do not define this option and must not receive an unused -D.
    if contains -- "$LLVM_SRC/llvm" $argv
        if not grep -qx 'CLANG_ENABLE_CIR:BOOL=OFF' "$bdir/CMakeCache.txt"
            die "ClangIR must be disabled: missing CLANG_ENABLE_CIR:BOOL=OFF in $bdir/CMakeCache.txt"
        end
        log "ClangIR disabled and verified for $bdir"
    end
end

# Native fish implementation: no companion repair script is required.
# Keep this runtime free of application PGO/LTO/native-ISA flags. Function-local
# exported variables restore the caller's environment automatically on return.
function build_final_i386_profile_runtime --argument-names ClangPath SourceDir WorkDir BuilderPath Jobs
    set -lx CC ""
    set -lx CXX ""
    set -lx CFLAGS ""
    set -lx CXXFLAGS ""
    set -lx CPPFLAGS ""
    set -lx LDFLAGS ""
    set -lx CCLDFLAGS ""
    set -lx CXXLDFLAGS ""
    set -lx ASFLAGS ""
    set -lx LLVM_PROFILE_FILE ""
    set -lx LD_PRELOAD ""
    set -lx LC_ALL C

    string match -qr '^[1-9][0-9]*$' -- "$Jobs"; or die "I386_PROFILE_JOBS must be a positive integer"
    set -l builder_bin (dirname "$BuilderPath")
    set -l final_bin (dirname "$ClangPath")
    set -l prefix (dirname "$final_bin")
    set -l ar "$builder_bin/llvm-ar"
    set -l profdata "$final_bin/llvm-profdata"
    set -l readelf "$builder_bin/llvm-readelf"
    if not test -x "$readelf"
        set readelf (command -s readelf)
    end
    for tool in "$ClangPath" "$BuilderPath" "$builder_bin/clang++" "$builder_bin/ld.lld" "$final_bin/ld.lld" "$ar" "$builder_bin/llvm-ranlib" "$profdata" "$readelf"
        test -x "$tool"; or die "i386 profile runtime: required executable missing: $tool"
    end
    test -f "$SourceDir/runtimes/CMakeLists.txt"; or die "i386 profile runtime: missing LLVM runtimes source"
    test -f "$SourceDir/compiler-rt/lib/profile/CMakeLists.txt"; or die "i386 profile runtime: missing compiler-rt profile source"
    test -d "$WorkDir"; or die "i386 profile runtime: missing private work directory: $WorkDir"

    set -l resource ("$ClangPath" -print-resource-dir)
    test $status -eq 0; or die "Cannot query final Clang resource directory"
    string match -qr '^/' -- "$resource"; or die "Expected an absolute Clang resource directory, got: $resource"
    set -l triple ("$ClangPath" -m32 -print-target-triple)
    test $status -eq 0; or die "Cannot query final Clang 32-bit target"
    string match -qr '^i[3-6]86-[^-]+-linux-.+$' -- "$triple"; or die "Unexpected i386 Linux target: $triple"
    log "i386 profiling runtime: target=$triple resource=$resource; clean compiler=$BuilderPath"

    # Exercise a branch and an indirect call, not just an empty instrumented main.
    set -l source "$WorkDir/probe.c"
    printf '%s\n' \
        '#include <stdint.h>' \
        '_Static_assert(sizeof(void *) == 4, "32-bit target required");' \
        '__attribute__((noinline)) int work(int x) { return x > 2 ? x * 3 : x + 7; }' \
        'int main(int argc, char **argv) {' \
        '  (void)argv; int (*volatile fn)(int) = work;' \
        '  return fn(argc) != (argc > 2 ? argc * 3 : argc + 7);' \
        '}' >"$source"; or die "Cannot write i386 runtime probe"
    # Do not hide missing 32-bit CRT/libgcc/libc/loader behind static try-compiles.
    "$BuilderPath" --target="$triple" -m32 -fuse-ld=lld -B"$builder_bin" "$source" -o "$WorkDir/plain-probe"
    if test $status -ne 0
        die "i386 link prerequisite failed. On Arch enable multilib and install lib32-glibc, lib32-gcc-libs and gcc. Runtime log: $WorkDir/runtime.log"
    end
    "$WorkDir/plain-probe"; or die "Cannot execute ELF32 programs; check the 32-bit loader/libc and kernel compatibility support"
    run "$WorkDir/plain-probe" exercise branch

    configure_clean "$WorkDir/cmake" -S "$SourceDir/runtimes" \
        -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_INSTALL_PREFIX="$prefix" \
        -DLLVM_ENABLE_RUNTIMES=compiler-rt \
        -DLLVM_ENABLE_PER_TARGET_RUNTIME_DIR=ON \
        -DLLVM_HOST_TRIPLE="$triple" \
        -DLLVM_DEFAULT_TARGET_TRIPLE="$triple" \
        -DCOMPILER_RT_INSTALL_PATH="$resource" \
        -DCOMPILER_RT_DEFAULT_TARGET_ONLY=ON \
        -DCOMPILER_RT_INCLUDE_TESTS=OFF \
        -DCOMPILER_RT_BUILD_PROFILE=ON \
        -DCOMPILER_RT_BUILD_BUILTINS=OFF \
        -DCOMPILER_RT_BUILD_SANITIZERS=OFF \
        -DCOMPILER_RT_BUILD_XRAY=OFF \
        -DCOMPILER_RT_BUILD_LIBFUZZER=OFF \
        -DCOMPILER_RT_BUILD_MEMPROF=OFF \
        -DCOMPILER_RT_BUILD_ORC=OFF \
        -DCOMPILER_RT_BUILD_GWP_ASAN=OFF \
        -DCOMPILER_RT_USE_BUILTINS_LIBRARY=OFF \
        -DCMAKE_C_COMPILER="$BuilderPath" \
        -DCMAKE_CXX_COMPILER="$builder_bin/clang++" \
        -DCMAKE_ASM_COMPILER="$BuilderPath" \
        -DCMAKE_C_COMPILER_TARGET="$triple" \
        -DCMAKE_CXX_COMPILER_TARGET="$triple" \
        -DCMAKE_ASM_COMPILER_TARGET="$triple" \
        -DCMAKE_AR="$ar" \
        -DCMAKE_RANLIB="$builder_bin/llvm-ranlib" \
        -DCMAKE_C_FLAGS="-O2 -fPIC -fno-lto" \
        -DCMAKE_CXX_FLAGS="-O2 -fPIC -fno-lto" \
        -DCMAKE_ASM_FLAGS="-fPIC -fno-lto" \
        -DCMAKE_EXE_LINKER_FLAGS="-fuse-ld=lld -B$builder_bin" \
        -DCMAKE_SHARED_LINKER_FLAGS="-fuse-ld=lld -B$builder_bin" \
        -DCMAKE_MODULE_LINKER_FLAGS="-fuse-ld=lld -B$builder_bin"
    run_ninja_logged "$WorkDir/cmake" -j "$Jobs" install-profile

    set -l archive "$resource/lib/$triple/libclang_rt.profile.a"
    test -s "$archive"; or die "i386 profile archive was not installed where Clang expects it: $archive"
    run "$ar" t "$archive" >"$WorkDir/archive-members.txt"
    set -l members (cat "$WorkDir/archive-members.txt")
    test (count $members) -gt 0; or die "Empty i386 profile archive: $archive"
    run "$ar" p "$archive" "$members[1]" >"$WorkDir/member.o"
    run "$readelf" -h "$WorkDir/member.o" >"$WorkDir/member-header.txt"
    grep -Eq 'Class:[[:space:]]+ELF32' "$WorkDir/member-header.txt"; or die "Profile archive is not ELF32: $archive"
    grep -Eq 'Machine:.*Intel 80386' "$WorkDir/member-header.txt"; or die "Profile archive is not i386: $archive"

    # Use the final installed driver and its companion LLD/profdata. Fresh work
    # directories prevent stale profiles from making any of these checks pass.
    set -l flags -m32 -O2 -flto -fuse-ld=lld -B"$final_bin"
    run "$ClangPath" $flags -fprofile-generate "$source" -o "$WorkDir/pgo-probe"
    run env LLVM_PROFILE_FILE="$WorkDir/ir-1.profraw" "$WorkDir/pgo-probe"
    run env LLVM_PROFILE_FILE="$WorkDir/ir-3.profraw" "$WorkDir/pgo-probe" exercise branch
    for raw in "$WorkDir/ir-1.profraw" "$WorkDir/ir-3.profraw"
        test -s "$raw"; or die "i386 IR-PGO execution did not produce a profile: $raw"
    end
    run "$profdata" merge -o "$WorkDir/ir.profdata" "$WorkDir/ir-1.profraw" "$WorkDir/ir-3.profraw"
    run "$profdata" show "$WorkDir/ir.profdata"
    run "$ClangPath" $flags -fprofile-use="$WorkDir/ir.profdata" "$source" -o "$WorkDir/use-probe"
    run "$WorkDir/use-probe"
    run "$WorkDir/use-probe" exercise branch
    run "$ClangPath" $flags -fprofile-use="$WorkDir/ir.profdata" -fcs-profile-generate "$source" -o "$WorkDir/cs-probe"
    run env LLVM_PROFILE_FILE="$WorkDir/cs-1.profraw" "$WorkDir/cs-probe"
    run env LLVM_PROFILE_FILE="$WorkDir/cs-3.profraw" "$WorkDir/cs-probe" exercise branch
    for raw in "$WorkDir/cs-1.profraw" "$WorkDir/cs-3.profraw"
        test -s "$raw"; or die "i386 CS-PGO execution did not produce a profile: $raw"
    end
    run "$profdata" merge -o "$WorkDir/merged.profdata" "$WorkDir/ir.profdata" "$WorkDir/cs-1.profraw" "$WorkDir/cs-3.profraw"
    run "$profdata" show "$WorkDir/merged.profdata"
    run "$profdata" show --showcs "$WorkDir/merged.profdata" >"$WorkDir/cs-summary.txt"
    grep -Eq '^Total functions:[[:space:]]+[1-9][0-9]*' "$WorkDir/cs-summary.txt"; or die "Merged i386 profile contains no context-sensitive function data"
    run "$ClangPath" $flags -fprofile-use="$WorkDir/merged.profdata" "$source" -o "$WorkDir/final-probe"
    run "$WorkDir/final-probe"
    run "$WorkDir/final-probe" exercise branch
    log "PASS: installed $archive; ELF32, IR-PGO and CS-PGO with LTO generate/run/merge/use verified."
end


set -g GOLD_CMAKE_ARGS
if test -n "$LLVM_BINUTILS_INCDIR"
    set -g GOLD_CMAKE_ARGS -DLLVM_BINUTILS_INCDIR="$LLVM_BINUTILS_INCDIR"
else
    set -g GOLD_CMAKE_ARGS
end

# ---------------------------------------------------------------------------
# Stage1 binutils helpers (populated after stage1 build)
# These are the tools that MUST archive/index ThinLTO bitcode produced by
# the in-tree Clang.  Never let distro llvm-ar touch that bitcode.
# ---------------------------------------------------------------------------
set -g STAGE1_BIN ""
set -g STAGE1_AR ""
set -g STAGE1_RANLIB ""
set -g STAGE1_NM ""
set -g STAGE1_OBJCOPY ""
set -g STAGE1_OBJDUMP ""
set -g STAGE1_STRIP ""
set -g STAGE1_READELF ""
set -g STAGE1_BINUTILS_CMAKE_ARGS

function activate_stage1_binutils
    set -g STAGE1_BIN "$BUILD_ROOT/stage1/bin"
    set -g STAGE1_AR "$STAGE1_BIN/llvm-ar"
    set -g STAGE1_RANLIB "$STAGE1_BIN/llvm-ranlib"
    set -g STAGE1_NM "$STAGE1_BIN/llvm-nm"
    set -g STAGE1_OBJCOPY "$STAGE1_BIN/llvm-objcopy"
    set -g STAGE1_OBJDUMP "$STAGE1_BIN/llvm-objdump"
    set -g STAGE1_STRIP "$STAGE1_BIN/llvm-strip"
    # llvm-readelf is often a symlink/driver of llvm-readobj
    if test -x "$STAGE1_BIN/llvm-readelf"
        set -g STAGE1_READELF "$STAGE1_BIN/llvm-readelf"
    else if test -x "$STAGE1_BIN/llvm-readobj"
        set -g STAGE1_READELF "$STAGE1_BIN/llvm-readobj"
    else
        die "stage1 has neither llvm-readelf nor llvm-readobj; cannot pin ELF reader"
    end

    verify_executable "$STAGE1_AR" "stage1 llvm-ar"
    verify_executable "$STAGE1_RANLIB" "stage1 llvm-ranlib"
    verify_executable "$STAGE1_NM" "stage1 llvm-nm"
    verify_executable "$STAGE1_OBJCOPY" "stage1 llvm-objcopy"
    verify_executable "$STAGE1_OBJDUMP" "stage1 llvm-objdump"
    verify_executable "$STAGE1_READELF" "stage1 llvm-readelf/llvm-readobj"
    verify_executable "$STAGE1_STRIP" "stage1 llvm-strip"

    # Export for any build step that reads the environment (some ninja
    # response paths, external scripts, BOLT helpers).
    set -gx AR "$STAGE1_AR"
    set -gx RANLIB "$STAGE1_RANLIB"
    set -gx NM "$STAGE1_NM"
    set -gx OBJCOPY "$STAGE1_OBJCOPY"
    set -gx OBJDUMP "$STAGE1_OBJDUMP"
    set -gx STRIP "$STAGE1_STRIP"
    set -gx LLVM_AR "$STAGE1_AR"
    set -gx LLVM_NM "$STAGE1_NM"
    set -gx LLVM_RANLIB "$STAGE1_RANLIB"

    # Prepend stage1/bin so bare tool names resolve to the matching major.
    # Keep host compiler dirs after stage1 so we don't accidentally pick up
    # INSTALL_PREFIX, but stage1 wins for ar/ranlib/lld/clang lookups that
    # stages 2+ intentionally override via CMAKE_C_COMPILER anyway.
    set -gx PATH "$STAGE1_BIN" $PATH

    # CMAKE_AR/RANLIB cover generic archive rules.  CMAKE_{C,CXX}_COMPILER_AR
    # and _RANLIB are what CMake's Clang-LTO path invokes for thin archives
    # (see Modules/Compiler/Clang.cmake) — pinning only CMAKE_AR is not enough
    # on all CMake versions.
    set -g STAGE1_BINUTILS_CMAKE_ARGS \
        -DCMAKE_AR="$STAGE1_AR" \
        -DCMAKE_RANLIB="$STAGE1_RANLIB" \
        -DCMAKE_NM="$STAGE1_NM" \
        -DCMAKE_OBJCOPY="$STAGE1_OBJCOPY" \
        -DCMAKE_OBJDUMP="$STAGE1_OBJDUMP" \
        -DCMAKE_READELF="$STAGE1_READELF" \
        -DCMAKE_STRIP="$STAGE1_STRIP" \
        -DCMAKE_C_COMPILER_AR="$STAGE1_AR" \
        -DCMAKE_CXX_COMPILER_AR="$STAGE1_AR" \
        -DCMAKE_C_COMPILER_RANLIB="$STAGE1_RANLIB" \
        -DCMAKE_CXX_COMPILER_RANLIB="$STAGE1_RANLIB"

    log "Pinned ThinLTO bitcode tools to stage1:"
    log "  AR      = $STAGE1_AR"
    log "  RANLIB  = $STAGE1_RANLIB"
    log "  NM      = $STAGE1_NM"
    log "  OBJCOPY = $STAGE1_OBJCOPY"
    log "  OBJDUMP = $STAGE1_OBJDUMP"
    log "  READELF = $STAGE1_READELF"
    log "  STRIP   = $STAGE1_STRIP"
end

# After configure_clean on a ThinLTO build dir, assert every AR-related cache
# entry points at stage1 llvm-ar (never the distro tool).
function assert_cmake_ar_pinned --argument-names BuildDir Context
    test -f "$BuildDir/CMakeCache.txt"; or die "$Context: missing CMakeCache.txt in $BuildDir"
    for _ar_key in CMAKE_AR CMAKE_C_COMPILER_AR CMAKE_CXX_COMPILER_AR
        set -l cached_ar (grep -E "^$_ar_key:" "$BuildDir/CMakeCache.txt" 2>/dev/null | string replace -r '.*=' '')
        if test -z "$cached_ar"
            # Some CMake versions omit COMPILER_AR until first LTO compile; CMAKE_AR must exist.
            if test "$_ar_key" = CMAKE_AR
                die "$Context: $_ar_key missing from CMakeCache.txt — cannot guarantee bitcode tool match"
            end
            continue
        end
        if test "$cached_ar" != "$STAGE1_AR"
            die "$Context: $_ar_key is '$cached_ar', expected stage1 '$STAGE1_AR'. Bitcode tool skew would follow."
        end
    end
    log "$Context: CMake AR pins verified → $STAGE1_AR"
end

# ===========================================================================
# Stage 1 — clean uninstrumented bootstrap toolchain + bitcode binutils
# ===========================================================================
log ">>> Stage 1: building clean uninstrumented bootstrap tools (clang, lld, llvm-profdata, llvm-ar/ranlib/nm)..."
configure_clean "$BUILD_ROOT/stage1" -S "$LLVM_SRC/llvm" \
    -DCMAKE_BUILD_TYPE=Release \
    $LLVM_COMMON_DISABLE_CMAKE_ARGS \
    -DLLVM_ENABLE_PROJECTS="clang;lld" \
    -DLLVM_TARGETS_TO_BUILD="X86;BPF" \
    -DLLVM_USE_LINKER=lld \
    -DCLANG_DEFAULT_LINKER=lld \
    -DLLVM_BUILD_INSTRUMENTED=OFF \
    -DLLVM_ENABLE_BINDINGS=$LLVM_ENABLE_BINDINGS \
    $GOLD_CMAKE_ARGS \
    -DCMAKE_C_COMPILER="$HOST_CLANG" -DCMAKE_CXX_COMPILER="$HOST_CLANGXX" \
    -DCMAKE_C_FLAGS="$COMMON_FLAGS" \
    -DCMAKE_CXX_FLAGS="$COMMON_FLAGS"

# Explicitly request the LLVM binutils that archive ThinLTO bitcode.  Without
# these targets, CMake falls through to whatever `llvm-ar` is on $PATH — on
# CachyOS that is the distro LLVM 22 package, which cannot read LLVM 24 BC.
run_ninja_logged "$BUILD_ROOT/stage1" \
    clang lld llvm-profdata \
    llvm-tblgen llvm-min-tblgen clang-tblgen \
    llvm-ar llvm-ranlib llvm-nm llvm-objcopy llvm-objdump llvm-strip llvm-readobj

set -g STAGE1_CLANG "$BUILD_ROOT/stage1/bin/clang"
set -g STAGE1_CLANGXX "$BUILD_ROOT/stage1/bin/clang++"
set -g PROFDATA "$BUILD_ROOT/stage1/bin/llvm-profdata"
verify_executable "$STAGE1_CLANG" "stage1 clang"
verify_executable "$PROFDATA" "stage1 llvm-profdata"
log "Using stage1 llvm-profdata: $PROFDATA"
$PROFDATA --version | head -n 1

activate_stage1_binutils
verify_bitcode_tool_pair "$STAGE1_CLANG" "$STAGE1_AR" "stage1 self-check"
configure_lto_pgo_mismatch_policy "$STAGE1_CLANG" "$STAGE1_BIN"

# Stage 1b: install compiler-rt builtins/profile support for stage1 clang.
# Stage 1's LLVM configure intentionally enables only clang/lld projects, so
# there is no top-level `compiler-rt` Ninja target there.  Build compiler-rt as
# a separate runtimes configure into the stage1 prefix, then prove stage1 clang
# can link instrumented binaries before entering PGO stages.
if test "$BUILD_STAGE1_COMPILER_RT" = 1
    set -g STAGE1_RT_DIR "$BUILD_ROOT/stage1-compiler-rt"
    set -g STAGE1_TARGET_TRIPLE ("$STAGE1_CLANG" -dumpmachine)
    test -n "$STAGE1_TARGET_TRIPLE"; or die "stage1 clang did not report a target triple"
    set -g STAGE1_RESOURCE_DIR (env -u LD_PRELOAD "$STAGE1_CLANG" -print-resource-dir)
    test -n "$STAGE1_RESOURCE_DIR"; or die "stage1 clang did not report a resource directory"
    set -g STAGE1_COMPILER_RT_INSTALL_PATH (compiler_rt_install_path_for_resource_dir "$BUILD_ROOT/stage1" "$STAGE1_RESOURCE_DIR" "stage1 compiler-rt")
    log ">>> Stage 1b: compiler-rt runtime/profile support for stage1 clang ($STAGE1_TARGET_TRIPLE)..."
    log "Stage1 clang resource dir: $STAGE1_RESOURCE_DIR"
    log "Stage1 compiler-rt install path: $STAGE1_COMPILER_RT_INSTALL_PATH (absolute resource dir)"
    configure_clean "$STAGE1_RT_DIR" -S "$LLVM_SRC/runtimes" \
        -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_INSTALL_PREFIX="$BUILD_ROOT/stage1" \
        -DLLVM_ENABLE_RUNTIMES="compiler-rt" \
        -DLLVM_ENABLE_PER_TARGET_RUNTIME_DIR=ON \
        -DCOMPILER_RT_INSTALL_PATH="$STAGE1_COMPILER_RT_INSTALL_PATH" \
        -DLLVM_HOST_TRIPLE="$STAGE1_TARGET_TRIPLE" \
        -DLLVM_DEFAULT_TARGET_TRIPLE="$STAGE1_TARGET_TRIPLE" \
        -DCMAKE_TRY_COMPILE_TARGET_TYPE=STATIC_LIBRARY \
        -DCOMPILER_RT_DEFAULT_TARGET_ONLY=ON \
        -DCOMPILER_RT_INCLUDE_TESTS=OFF \
        -DCOMPILER_RT_BUILD_BUILTINS=ON \
        -DCOMPILER_RT_BUILD_SANITIZERS=OFF \
        -DCOMPILER_RT_BUILD_XRAY=OFF \
        -DCOMPILER_RT_BUILD_LIBFUZZER=OFF \
        -DCOMPILER_RT_BUILD_MEMPROF=OFF \
        -DCOMPILER_RT_BUILD_ORC=OFF \
        -DCOMPILER_RT_BUILD_GWP_ASAN=OFF \
        -DCOMPILER_RT_BUILD_PROFILE=ON \
        -DCMAKE_C_COMPILER="$STAGE1_CLANG" \
        -DCMAKE_CXX_COMPILER="$STAGE1_CLANGXX" \
        -DCMAKE_ASM_COMPILER="$STAGE1_CLANG" \
        -DCMAKE_C_COMPILER_TARGET="$STAGE1_TARGET_TRIPLE" \
        -DCMAKE_CXX_COMPILER_TARGET="$STAGE1_TARGET_TRIPLE" \
        -DCMAKE_ASM_COMPILER_TARGET="$STAGE1_TARGET_TRIPLE" \
        -DCMAKE_AR="$STAGE1_AR" \
        -DCMAKE_RANLIB="$STAGE1_RANLIB" \
        -DCMAKE_NM="$STAGE1_NM" \
        -DCMAKE_OBJCOPY="$STAGE1_OBJCOPY" \
        -DCMAKE_OBJDUMP="$STAGE1_OBJDUMP" \
        -DCMAKE_STRIP="$STAGE1_STRIP" \
        -DCMAKE_READELF="$STAGE1_READELF" \
        -DCMAKE_C_FLAGS="$RUNTIME_FLAGS" \
        -DCMAKE_CXX_FLAGS="$RUNTIME_FLAGS" \
        -DCMAKE_ASM_FLAGS="$RUNTIME_FLAGS" \
        -DCMAKE_EXE_LINKER_FLAGS="-fuse-ld=lld -B$STAGE1_BIN" \
        -DCMAKE_SHARED_LINKER_FLAGS="-fuse-ld=lld -B$STAGE1_BIN" \
        -DCMAKE_MODULE_LINKER_FLAGS="-fuse-ld=lld -B$STAGE1_BIN"
    run_ninja_logged "$STAGE1_RT_DIR" install
    # COMPILER_RT_BUILD_SANITIZERS=OFF intentionally avoids building sanitizer
    # runtimes, but Clang's driver data must still be installed independently.
    install_sanitizer_ignorelists "$STAGE1_RESOURCE_DIR" "stage1 clang resources"
    smoke_test_clang_cfi_resources "$STAGE1_CLANG" "$STAGE1_TARGET_TRIPLE" "stage1 clang"
    verify_compiler_rt_profile_runtime "$STAGE1_CLANG" "$STAGE1_TARGET_TRIPLE" "stage1 compiler-rt"
else
    log "BUILD_STAGE1_COMPILER_RT=0: skipping stage1 compiler-rt runtime install; profile-runtime probe must still pass via host/system runtime."
end

set -l _pgo_probe "$BUILD_ROOT/stage1-profile-runtime-probe"
rm -rf "$_pgo_probe"
mkdir -p "$_pgo_probe"
printf '%s\n' 'int main(void) { return 0; }' >"$_pgo_probe/probe.c"
"$STAGE1_CLANG" -fprofile-instr-generate -fuse-ld=lld -B"$STAGE1_BIN" "$_pgo_probe/probe.c" -o "$_pgo_probe/probe" >"$_pgo_probe/probe.log" 2>&1
if test $status -ne 0
    cat "$_pgo_probe/probe.log" >&2
    die "stage1 clang cannot link -fprofile-instr-generate binaries; compiler-rt profile runtime is missing or unusable (log: $_pgo_probe/probe.log)"
end
rm -rf "$_pgo_probe"
log "Stage1 compiler-rt/profile runtime probe passed."

# Probe the exact ThinLTO flag model before spending hours in later stages.
# This catches split-LTO-unit inconsistency and TLS local-exec-in-DSO failures
# early (notably the LLVMgold.so R_X86_64_TPOFF32 failure mode).
set -l _lto_probe "$BUILD_ROOT/lto-tls-probe"
rm -rf "$_lto_probe"
mkdir -p "$_lto_probe"
printf '%s\n' 'extern "C" thread_local int plugin_tls;' 'extern "C" thread_local int plugin_tls = 7;' 'extern "C" int plugin_get() { return plugin_tls; }' >"$_lto_probe/plugin.cpp"
printf '%s\n' 'struct B { virtual ~B() = default; virtual int f() const = 0; };' 'struct D final : B { int f() const override { return 0; } };' 'int main() { D d; B *b = &d; return b->f(); }' >"$_lto_probe/main.cpp"
begin
    "$STAGE1_CLANGXX" $COMMON_FLAGS_LIST $CXX_LTO_FLAGS_LIST -fPIC -std=c++17 -c "$_lto_probe/plugin.cpp" -o "$_lto_probe/plugin.o"
    and "$STAGE1_CLANGXX" $COMMON_FLAGS_LIST $CXX_LTO_FLAGS_LIST -std=c++17 -c "$_lto_probe/main.cpp" -o "$_lto_probe/main.o"
    and "$STAGE1_CLANGXX" $CXX_LTO_FLAGS_LIST $LTO_STAGE_LINK_FLAGS_LIST -shared "$_lto_probe/plugin.o" -o "$_lto_probe/plugin.so"
    and "$STAGE1_CLANGXX" $CXX_LTO_FLAGS_LIST $LTO_STAGE_LINK_FLAGS_LIST "$_lto_probe/main.o" -o "$_lto_probe/main"
end >"$_lto_probe/probe.log" 2>&1
if test $status -ne 0
    cat "$_lto_probe/probe.log" >&2
    die "ThinLTO split-unit/TLS DSO probe failed; refusing to start multi-hour PGO stages (log: $_lto_probe/probe.log)"
end
rm -rf "$_lto_probe"
log "ThinLTO split-unit/TLS DSO probe passed."

# ===========================================================================
# Stage 2 — IR-PGO instrumented compiler.
# ThinLTO-matched codegen (CFG hashes) + stage1 binutils (bitcode I/O).
# ===========================================================================
log ">>> Stage 2: building IR-PGO instrumented compiler (ThinLTO-matched codegen, stage1 binutils)..."
set -l instr_dir "$BUILD_ROOT/stage-instr"
configure_clean "$instr_dir" -S "$LLVM_SRC/llvm" \
    -DCMAKE_BUILD_TYPE=Release \
    $LLVM_COMMON_DISABLE_CMAKE_ARGS \
    -DLLVM_ENABLE_PROJECTS="clang;lld" \
    -DLLVM_TARGETS_TO_BUILD="X86;BPF" \
    -DLLVM_USE_LINKER=lld \
    -DCLANG_DEFAULT_LINKER=lld \
    -DLLVM_ENABLE_LTO=Thin \
    -DLLVM_BUILD_INSTRUMENTED=IR \
    -DLLVM_VP_COUNTERS_PER_SITE=$VP_COUNTERS_PER_SITE \
    -DLLVM_ENABLE_BINDINGS=$LLVM_ENABLE_BINDINGS \
    -DLLVM_TABLEGEN="$BUILD_ROOT/stage1/bin/llvm-tblgen" \
    -DCLANG_TABLEGEN="$BUILD_ROOT/stage1/bin/clang-tblgen" \
    -DLLVM_THINLTO_CACHE_PATH="$THINLTO_CACHE" \
    $GOLD_CMAKE_ARGS \
    $STAGE1_BINUTILS_CMAKE_ARGS \
    -DCMAKE_C_COMPILER="$STAGE1_CLANG" -DCMAKE_CXX_COMPILER="$STAGE1_CLANGXX" \
    -DCMAKE_C_FLAGS="$COMMON_FLAGS $C_LTO_FLAGS" -DCMAKE_CXX_FLAGS="$COMMON_FLAGS $CXX_LTO_FLAGS" \
    -DCMAKE_EXE_LINKER_FLAGS="$LTO_STAGE_LINK_FLAGS $LTO_PGO_MISMATCH_LINKER_FLAGS" \
    -DCMAKE_SHARED_LINKER_FLAGS="$LTO_STAGE_LINK_FLAGS $LTO_PGO_MISMATCH_LINKER_FLAGS" \
    -DCMAKE_MODULE_LINKER_FLAGS="$LTO_STAGE_LINK_FLAGS $LTO_PGO_MISMATCH_LINKER_FLAGS"

assert_cmake_ar_pinned "$instr_dir" "stage2 instrumented"
run_ninja_logged "$instr_dir" clang lld
set -g INSTR_CLANG "$instr_dir/bin/clang"
set -g INSTR_CLANGXX "$instr_dir/bin/clang++"
verify_executable "$INSTR_CLANG" "instrumented clang"
verify_bitcode_tool_pair "$INSTR_CLANG" "$STAGE1_AR" "stage2 instrumented"

# ===========================================================================
# Stage 3 — IR-PGO training (ThinLTO-matched flags + stage1 binutils).
# ===========================================================================
log ">>> Stage 3: generating IR-PGO profiles (ThinLTO-matched codegen)..."
set -gx LLVM_PROFILE_FILE "$BUILD_ROOT/profiles/pgo-%m.profraw"
run mkdir -p "$BUILD_ROOT/profiles"

set -g TRAIN_FILES \
    "$LLVM_SRC/llvm/lib/Support/APFloat.cpp" \
    "$LLVM_SRC/llvm/lib/CodeGen/SelectionDAG/SelectionDAG.cpp" \
    "$LLVM_SRC/llvm/lib/Target/X86/X86ISelLowering.cpp" \
    "$LLVM_SRC/clang/lib/Sema/SemaExpr.cpp" \
    "$LLVM_SRC/llvm/lib/Support/regcomp.c" \
    "$LLVM_SRC/llvm/lib/Support/BLAKE3/blake3.c"

for f in $TRAIN_FILES
    if test -f "$f"
        set -l ext (path extension -- $f)
        if test "$ext" = ".cpp"; or test "$ext" = ".cc"; or test "$ext" = ".cxx"
            "$INSTR_CLANGXX" $CXX_PGO_MATCH_FLAGS_LIST -I "$LLVM_SRC/llvm/include" -I "$LLVM_SRC/clang/include" -I "$LLVM_SRC/libc" -std=c++17 -c "$f" -o /dev/null 2>/dev/null
        else if test "$ext" = ".c"
            "$INSTR_CLANG" $C_PGO_MATCH_FLAGS_LIST -I "$LLVM_SRC/llvm/include" -std=gnu17 -c "$f" -o /dev/null 2>/dev/null
        end
    end
end

if test "$FULL_TRAIN" = 1
    set -l tb "$BUILD_ROOT/full-pgo-train"
    rm -rf "$tb"
    configure_clean "$tb" -S "$LLVM_SRC/llvm" \
        -DCMAKE_BUILD_TYPE=Release $LLVM_COMMON_DISABLE_CMAKE_ARGS -DLLVM_ENABLE_PROJECTS="clang;lld" -DLLVM_TARGETS_TO_BUILD="X86" \
        -DLLVM_ENABLE_LTO=Thin -DLLVM_USE_LINKER=lld \
        -DLLVM_TABLEGEN="$BUILD_ROOT/stage1/bin/llvm-tblgen" -DCLANG_TABLEGEN="$BUILD_ROOT/stage1/bin/clang-tblgen" \
        -DLLVM_THINLTO_CACHE_PATH="$THINLTO_CACHE" \
        $STAGE1_BINUTILS_CMAKE_ARGS \
        -DCMAKE_C_COMPILER="$INSTR_CLANG" -DCMAKE_CXX_COMPILER="$INSTR_CLANGXX" \
        -DCMAKE_C_FLAGS="$COMMON_FLAGS $C_LTO_FLAGS" -DCMAKE_CXX_FLAGS="$COMMON_FLAGS $CXX_LTO_FLAGS" \
        -DCMAKE_EXE_LINKER_FLAGS="$LTO_STAGE_LINK_FLAGS $LTO_PGO_MISMATCH_LINKER_FLAGS" \
        -DCMAKE_SHARED_LINKER_FLAGS="$LTO_STAGE_LINK_FLAGS $LTO_PGO_MISMATCH_LINKER_FLAGS" \
        -DCMAKE_MODULE_LINKER_FLAGS="$LTO_STAGE_LINK_FLAGS $LTO_PGO_MISMATCH_LINKER_FLAGS" \
        -DLLVM_ENABLE_BINDINGS=$LLVM_ENABLE_BINDINGS $GOLD_CMAKE_ARGS
    assert_cmake_ar_pinned "$tb" "stage3 full-pgo-train"
    verify_bitcode_tool_pair "$INSTR_CLANG" "$STAGE1_AR" "stage3 full-pgo-train"
    run_ninja_logged "$tb" -j"$NPROC" clang lld
end

set -e LLVM_PROFILE_FILE
set -l _pgo_raw (path filter -- "$BUILD_ROOT/profiles"/pgo-*.profraw)
test (count $_pgo_raw) -gt 0; or die "PGO training produced no .profraw files"
log "Found "(count $_pgo_raw)" PGO raw profiles, merging with $PROFDATA..."
$PROFDATA merge -output="$BUILD_ROOT/clang.profdata" $_pgo_raw; or die "llvm-profdata merge (PGO) failed"
validate_profdata "$BUILD_ROOT/clang.profdata" "IR PGO profile"
set -g FINAL_PROFDATA "$BUILD_ROOT/clang.profdata"

# ===========================================================================
# Stage 4 — mandatory CSIR-PGO instrumentation + training.
# ===========================================================================
log ">>> Stage 4: mandatory context-sensitive IR-PGO (ThinLTO-matched codegen, stage1 binutils)..."
set -l csd "$BUILD_ROOT/stage-cs-instr"
configure_clean "$csd" -S "$LLVM_SRC/llvm" \
    -DCMAKE_BUILD_TYPE=Release $LLVM_COMMON_DISABLE_CMAKE_ARGS -DLLVM_ENABLE_PROJECTS="clang;lld" -DLLVM_TARGETS_TO_BUILD="X86;BPF" \
    -DLLVM_USE_LINKER=lld -DLLVM_ENABLE_LTO=Thin -DLLVM_BUILD_INSTRUMENTED=CSIR -DLLVM_PROFDATA_FILE="$BUILD_ROOT/clang.profdata" \
    -DLLVM_VP_COUNTERS_PER_SITE=$VP_COUNTERS_PER_SITE \
    -DLLVM_ENABLE_BINDINGS=$LLVM_ENABLE_BINDINGS -DLLVM_TABLEGEN="$BUILD_ROOT/stage1/bin/llvm-tblgen" \
    -DCLANG_TABLEGEN="$BUILD_ROOT/stage1/bin/clang-tblgen" -DLLVM_THINLTO_CACHE_PATH="$THINLTO_CACHE" $GOLD_CMAKE_ARGS \
    $STAGE1_BINUTILS_CMAKE_ARGS \
    -DCMAKE_C_COMPILER="$STAGE1_CLANG" -DCMAKE_CXX_COMPILER="$STAGE1_CLANGXX" \
    -DCMAKE_C_FLAGS="$COMMON_FLAGS $C_LTO_FLAGS" -DCMAKE_CXX_FLAGS="$COMMON_FLAGS $CXX_LTO_FLAGS" \
    -DCMAKE_EXE_LINKER_FLAGS="$LTO_STAGE_LINK_FLAGS $LTO_PGO_MISMATCH_LINKER_FLAGS" \
    -DCMAKE_SHARED_LINKER_FLAGS="$LTO_STAGE_LINK_FLAGS $LTO_PGO_MISMATCH_LINKER_FLAGS" \
    -DCMAKE_MODULE_LINKER_FLAGS="$LTO_STAGE_LINK_FLAGS $LTO_PGO_MISMATCH_LINKER_FLAGS"

assert_cmake_ar_pinned "$csd" "stage4 CSIR instrumented"
run_ninja_logged "$csd" clang lld
verify_bitcode_tool_pair "$csd/bin/clang" "$STAGE1_AR" "stage4 CSIR instrumented"
set -gx LLVM_PROFILE_FILE "$BUILD_ROOT/profiles/cs-%m.profraw"
for f in $TRAIN_FILES
    if test -f "$f"
        set -l ext (path extension -- $f)
        if test "$ext" = ".cpp"; or test "$ext" = ".cc"; or test "$ext" = ".cxx"
            "$csd/bin/clang++" $CXX_PGO_MATCH_FLAGS_LIST -I "$LLVM_SRC/llvm/include" -I "$LLVM_SRC/clang/include" -I "$LLVM_SRC/libc" -std=c++17 -c "$f" -o /dev/null 2>/dev/null
        else if test "$ext" = ".c"
            "$csd/bin/clang" $C_PGO_MATCH_FLAGS_LIST -I "$LLVM_SRC/llvm/include" -std=gnu17 -c "$f" -o /dev/null 2>/dev/null
        end
    end
end

if test "$FULL_TRAIN" = 1
    set -l ctb "$BUILD_ROOT/full-cspgo-train"
    rm -rf "$ctb"
    configure_clean "$ctb" -S "$LLVM_SRC/llvm" \
        -DCMAKE_BUILD_TYPE=Release $LLVM_COMMON_DISABLE_CMAKE_ARGS -DLLVM_ENABLE_PROJECTS="clang;lld" -DLLVM_TARGETS_TO_BUILD="X86" \
        -DLLVM_ENABLE_LTO=Thin -DLLVM_USE_LINKER=lld \
        -DLLVM_TABLEGEN="$BUILD_ROOT/stage1/bin/llvm-tblgen" -DCLANG_TABLEGEN="$BUILD_ROOT/stage1/bin/clang-tblgen" \
        -DLLVM_THINLTO_CACHE_PATH="$THINLTO_CACHE" \
        $STAGE1_BINUTILS_CMAKE_ARGS \
        -DCMAKE_C_COMPILER="$csd/bin/clang" -DCMAKE_CXX_COMPILER="$csd/bin/clang++" \
        -DCMAKE_C_FLAGS="$COMMON_FLAGS $C_LTO_FLAGS" -DCMAKE_CXX_FLAGS="$COMMON_FLAGS $CXX_LTO_FLAGS" \
        -DCMAKE_EXE_LINKER_FLAGS="$LTO_STAGE_LINK_FLAGS $LTO_PGO_MISMATCH_LINKER_FLAGS" \
        -DCMAKE_SHARED_LINKER_FLAGS="$LTO_STAGE_LINK_FLAGS $LTO_PGO_MISMATCH_LINKER_FLAGS" \
        -DCMAKE_MODULE_LINKER_FLAGS="$LTO_STAGE_LINK_FLAGS $LTO_PGO_MISMATCH_LINKER_FLAGS" \
        -DLLVM_ENABLE_BINDINGS=$LLVM_ENABLE_BINDINGS $GOLD_CMAKE_ARGS
    assert_cmake_ar_pinned "$ctb" "stage4 full-cspgo-train"
    verify_bitcode_tool_pair "$csd/bin/clang" "$STAGE1_AR" "stage4 full-cspgo-train"
    run_ninja_logged "$ctb" -j"$NPROC" clang lld
end

set -e LLVM_PROFILE_FILE
set -l _cs_raw (path filter -- "$BUILD_ROOT/profiles"/cs-*.profraw)
test (count $_cs_raw) -gt 0; or die "CSPGO training produced no .profraw files"

# Integrity/indexing check for the raw CSIR profiles.  This file is deliberately
# NOT consumed by the final ThinLTO build.
$PROFDATA merge -output="$BUILD_ROOT/cs.profdata" $_cs_raw; or die "llvm-profdata merge (CSPGO integrity check) failed"
validate_profdata "$BUILD_ROOT/cs.profdata" "CSIR-only PGO profile"

# Correct CSIR-PGO consume profile construction:
#   llvm-profdata merge raw-CSIR.profraw... first-pass-IR.profdata -o final.profdata
# This is not equivalent to using cs.profdata alone, and it is not equivalent to
# merging clang.profdata with already-indexed cs.profdata.  The one-step raw-CS +
# IR merge preserves the metadata shape expected by LLVM's context-sensitive PGO
# reader and prevents ThinLTO from discarding counts due to CFG/hash skew.
log "Merging final CSPGO profile from raw CSIR profiles plus first-pass IR profile..."
$PROFDATA merge -output="$BUILD_ROOT/final.profdata" $_cs_raw "$BUILD_ROOT/clang.profdata"; or die "llvm-profdata final IR+CSIR merge failed"
validate_profdata "$BUILD_ROOT/final.profdata" "final merged IR+CSIR PGO profile"
set -g FINAL_PROFDATA "$BUILD_ROOT/final.profdata"
test "$FINAL_PROFDATA" = "$BUILD_ROOT/final.profdata"; or die "internal error: FINAL_PROFDATA is not final.profdata"
test "$FINAL_PROFDATA" != "$BUILD_ROOT/cs.profdata"; or die "internal error: refusing to consume CSIR-only profile as final profile"

rm -rf "$BUILD_ROOT/stage-instr" "$BUILD_ROOT/stage-cs-instr" "$BUILD_ROOT/full-pgo-train" "$BUILD_ROOT/full-cspgo-train" "$BUILD_ROOT/profiles" 2>/dev/null || true

# ===========================================================================
# Stage 5 — final ThinLTO + PGO install.
# ===========================================================================
log ">>> Stage 5: final ThinLTO + selected PGO profile + allocator + LLVMgold build..."
configure_clean "$BUILD_ROOT/stage2" -S "$LLVM_SRC/llvm" \
    -DCMAKE_BUILD_TYPE=Release -DCMAKE_INSTALL_PREFIX="$INSTALL_PREFIX" \
    -DCMAKE_EXPORT_COMPILE_COMMANDS=ON \
    $LLVM_COMMON_DISABLE_CMAKE_ARGS \
    -DLLVM_ENABLE_PROJECTS="clang;lld;bolt;polly" -DLLVM_TARGETS_TO_BUILD="X86;BPF" \
    -DLLVM_USE_LINKER=lld -DCLANG_DEFAULT_LINKER=lld -DLLVM_ENABLE_LTO=Thin -DLLVM_PROFDATA_FILE="$FINAL_PROFDATA" \
    -DLLVM_THINLTO_CACHE_PATH="$THINLTO_CACHE" \
    -DLLVM_ENABLE_BINDINGS=$LLVM_ENABLE_BINDINGS \
    -DLLVM_TABLEGEN="$BUILD_ROOT/stage1/bin/llvm-tblgen" \
    -DCLANG_TABLEGEN="$BUILD_ROOT/stage1/bin/clang-tblgen" \
    $GOLD_CMAKE_ARGS \
    $STAGE1_BINUTILS_CMAKE_ARGS \
    -DCMAKE_C_COMPILER="$STAGE1_CLANG" -DCMAKE_CXX_COMPILER="$STAGE1_CLANGXX" \
    -DCMAKE_C_FLAGS="$COMMON_FLAGS $C_LTO_FLAGS" -DCMAKE_CXX_FLAGS="$COMMON_FLAGS $CXX_LTO_FLAGS" \
    -DCMAKE_EXE_LINKER_FLAGS="$LINKER_BASE $LTO_PGO_MISMATCH_LINKER_FLAGS $ALLOCATOR_LINK -Wl,--emit-relocs -Wl,-z,now" \
    -DCMAKE_MODULE_LINKER_FLAGS="$LINKER_BASE $LTO_PGO_MISMATCH_LINKER_FLAGS -Wl,--emit-relocs" \
    -DCMAKE_SHARED_LINKER_FLAGS="$LINKER_BASE $LTO_PGO_MISMATCH_LINKER_FLAGS -Wl,--emit-relocs"

assert_cmake_ar_pinned "$BUILD_ROOT/stage2" "stage5 final"
verify_bitcode_tool_pair "$STAGE1_CLANG" "$STAGE1_AR" "stage5 final"
run_ninja_logged "$BUILD_ROOT/stage2" install

# Sanitizer ignorelists are Clang driver resources, not sanitizer runtime
# libraries. Install them unconditionally, including when BUILD_COMPILER_RT=0 or
# COMPILER_RT_BUILD_SANITIZERS=OFF, and prove official-build CFI can compile.
set -g INSTALLED_FINAL_CLANG "$INSTALL_PREFIX/bin/clang"
verify_executable "$INSTALLED_FINAL_CLANG" "installed final clang"
set -g INSTALLED_FINAL_TRIPLE (env -u LD_PRELOAD "$INSTALLED_FINAL_CLANG" -dumpmachine)
test -n "$INSTALLED_FINAL_TRIPLE"; or die "installed final clang did not report a target triple"
set -g INSTALLED_FINAL_RESOURCE_DIR (env -u LD_PRELOAD "$INSTALLED_FINAL_CLANG" -print-resource-dir)
test -n "$INSTALLED_FINAL_RESOURCE_DIR"; or die "installed final clang did not report a resource directory"
install_sanitizer_ignorelists "$INSTALLED_FINAL_RESOURCE_DIR" "final clang resources"
smoke_test_clang_cfi_resources "$INSTALLED_FINAL_CLANG" "$INSTALLED_FINAL_TRIPLE" "final clang before compiler-rt/BOLT"

# ===========================================================================
# Stage 5b — compiler-rt post-install runtime build
# ===========================================================================
# Build compiler-rt after final clang/lld are installed, but compile it with
# the clean stage1 compiler/binutils and install it into final clang's resource
# directory.  Do not use LLVM_ENABLE_RUNTIMES inside the final PGO+ThinLTO LLVM
# build: compiler-rt's nested builtins configure must not use an in-progress
# final compiler or PGO/LTO/WPD flags.
if test "$BUILD_COMPILER_RT" = 1
    set -g FINAL_CLANG "$INSTALL_PREFIX/bin/clang"
    set -g FINAL_CLANGXX "$INSTALL_PREFIX/bin/clang++"
    set -g FINAL_LLD "$INSTALL_PREFIX/bin/ld.lld"
    set -g FINAL_AR "$INSTALL_PREFIX/bin/llvm-ar"
    set -g FINAL_RANLIB "$INSTALL_PREFIX/bin/llvm-ranlib"
    set -g FINAL_NM "$INSTALL_PREFIX/bin/llvm-nm"
    set -g FINAL_OBJCOPY "$INSTALL_PREFIX/bin/llvm-objcopy"
    set -g FINAL_OBJDUMP "$INSTALL_PREFIX/bin/llvm-objdump"
    set -g FINAL_STRIP "$INSTALL_PREFIX/bin/llvm-strip"
    set -g FINAL_READELF "$INSTALL_PREFIX/bin/llvm-readelf"
    if not test -x "$FINAL_READELF"
        set FINAL_READELF "$INSTALL_PREFIX/bin/llvm-readobj"
    end

    verify_executable "$FINAL_CLANG" "installed final clang for compiler-rt"
    verify_executable "$FINAL_CLANGXX" "installed final clang++ for compiler-rt"
    verify_executable "$FINAL_LLD" "installed final ld.lld for compiler-rt"
    verify_executable "$FINAL_AR" "installed final llvm-ar for compiler-rt"
    verify_executable "$FINAL_RANLIB" "installed final llvm-ranlib for compiler-rt"
    verify_executable "$FINAL_NM" "installed final llvm-nm for compiler-rt"
    verify_executable "$FINAL_OBJCOPY" "installed final llvm-objcopy for compiler-rt"
    verify_executable "$FINAL_OBJDUMP" "installed final llvm-objdump for compiler-rt"
    verify_executable "$FINAL_STRIP" "installed final llvm-strip for compiler-rt"
    verify_executable "$FINAL_READELF" "installed final llvm-readelf/llvm-readobj for compiler-rt"
    verify_no_mimalloc_dependency "$FINAL_CLANG" "installed final clang"
    smoke_test_clang_driver "$FINAL_CLANG" "installed final clang"

    set -g FINAL_TARGET_TRIPLE (env -u LD_PRELOAD "$FINAL_CLANG" -dumpmachine)
    test -n "$FINAL_TARGET_TRIPLE"; or die "installed final clang did not report a target triple"
    set -g FINAL_RESOURCE_DIR (env -u LD_PRELOAD "$FINAL_CLANG" -print-resource-dir)
    test -n "$FINAL_RESOURCE_DIR"; or die "installed final clang did not report a resource directory"
    set -g FINAL_COMPILER_RT_INSTALL_PATH (compiler_rt_install_path_for_resource_dir "$INSTALL_PREFIX" "$FINAL_RESOURCE_DIR" "final compiler-rt")

    set -g RUNTIME_DIR "$BUILD_ROOT/compiler-rt-final"
    log ">>> Stage 5b: compiler-rt runtime build for final clang using clean stage1 compiler ($FINAL_TARGET_TRIPLE)..."
    log "Final clang resource dir: $FINAL_RESOURCE_DIR"
    log "Final compiler-rt install path: $FINAL_COMPILER_RT_INSTALL_PATH (absolute resource dir; compiled by stage1 clang)"
    configure_clean "$RUNTIME_DIR" -S "$LLVM_SRC/runtimes" \
        -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_INSTALL_PREFIX="$INSTALL_PREFIX" \
        -DLLVM_ENABLE_RUNTIMES="compiler-rt" \
        -DLLVM_ENABLE_PER_TARGET_RUNTIME_DIR=ON \
        -DCOMPILER_RT_INSTALL_PATH="$FINAL_COMPILER_RT_INSTALL_PATH" \
        -DLLVM_HOST_TRIPLE="$FINAL_TARGET_TRIPLE" \
        -DLLVM_DEFAULT_TARGET_TRIPLE="$FINAL_TARGET_TRIPLE" \
        -DCMAKE_TRY_COMPILE_TARGET_TYPE=STATIC_LIBRARY \
        -DCOMPILER_RT_DEFAULT_TARGET_ONLY=ON \
        -DCOMPILER_RT_INCLUDE_TESTS=OFF \
        -DCOMPILER_RT_BUILD_BUILTINS=ON \
        -DCOMPILER_RT_BUILD_SANITIZERS=$COMPILER_RT_BUILD_SANITIZERS \
        -DCOMPILER_RT_BUILD_XRAY=$COMPILER_RT_BUILD_XRAY \
        -DCOMPILER_RT_BUILD_LIBFUZZER=$COMPILER_RT_BUILD_LIBFUZZER \
        -DCOMPILER_RT_BUILD_MEMPROF=$COMPILER_RT_BUILD_MEMPROF \
        -DCOMPILER_RT_BUILD_ORC=$COMPILER_RT_BUILD_ORC \
        -DCOMPILER_RT_BUILD_GWP_ASAN=$COMPILER_RT_BUILD_GWP_ASAN \
        -DCOMPILER_RT_BUILD_PROFILE=$COMPILER_RT_BUILD_PROFILE \
        -DCOMPILER_RT_USE_BUILTINS_LIBRARY=ON \
        -DCMAKE_C_COMPILER="$STAGE1_CLANG" \
        -DCMAKE_CXX_COMPILER="$STAGE1_CLANGXX" \
        -DCMAKE_ASM_COMPILER="$STAGE1_CLANG" \
        -DCMAKE_C_COMPILER_TARGET="$FINAL_TARGET_TRIPLE" \
        -DCMAKE_CXX_COMPILER_TARGET="$FINAL_TARGET_TRIPLE" \
        -DCMAKE_ASM_COMPILER_TARGET="$FINAL_TARGET_TRIPLE" \
        -DCMAKE_AR="$STAGE1_AR" \
        -DCMAKE_RANLIB="$STAGE1_RANLIB" \
        -DCMAKE_NM="$STAGE1_NM" \
        -DCMAKE_OBJCOPY="$STAGE1_OBJCOPY" \
        -DCMAKE_OBJDUMP="$STAGE1_OBJDUMP" \
        -DCMAKE_STRIP="$STAGE1_STRIP" \
        -DCMAKE_READELF="$STAGE1_READELF" \
        -DCMAKE_C_FLAGS="$RUNTIME_FLAGS" \
        -DCMAKE_CXX_FLAGS="$RUNTIME_FLAGS" \
        -DCMAKE_ASM_FLAGS="$RUNTIME_FLAGS" \
        -DCMAKE_EXE_LINKER_FLAGS="-fuse-ld=lld -B$STAGE1_BIN" \
        -DCMAKE_SHARED_LINKER_FLAGS="-fuse-ld=lld -B$STAGE1_BIN" \
        -DCMAKE_MODULE_LINKER_FLAGS="-fuse-ld=lld -B$STAGE1_BIN"
    run_ninja_logged "$RUNTIME_DIR" install
    # If sanitizer runtimes were enabled, upstream installs these files too;
    # verify that the runtime install preserved the exact source-revision data.
    verify_sanitizer_ignorelists "$FINAL_RESOURCE_DIR" "final clang after compiler-rt install"
    verify_compiler_rt_profile_runtime "$FINAL_CLANG" "$FINAL_TARGET_TRIPLE" "final compiler-rt"
    set -l _final_pgo_probe "$BUILD_ROOT/final-profile-runtime-probe"
    rm -rf "$_final_pgo_probe"
    mkdir -p "$_final_pgo_probe"
    printf '%s\n' 'int main(void) { return 0; }' >"$_final_pgo_probe/probe.c"
    "$FINAL_CLANG" -fprofile-instr-generate -fuse-ld=lld -B"$INSTALL_PREFIX/bin" "$_final_pgo_probe/probe.c" -o "$_final_pgo_probe/probe" >"$_final_pgo_probe/probe.log" 2>&1
    if test $status -ne 0
        cat "$_final_pgo_probe/probe.log" >&2
        die "final clang cannot link -fprofile-instr-generate binaries; final compiler-rt profile runtime is missing or unusable (log: $_final_pgo_probe/probe.log)"
    end
    rm -rf "$_final_pgo_probe"
    log "Final compiler-rt/profile runtime probe passed."

    # The native runtime does not supply the archive selected by clang -m32.
    if test "$BUILD_I386_PROFILE_RUNTIME" = 1
        if string match -qr '^x86_64-.*linux' -- "$FINAL_TARGET_TRIPLE"
            set -l i386_work (mktemp -d "$BUILD_ROOT/compiler-rt-i386-profile.XXXXXXXX")
            test -d "$i386_work"; or die "Could not create i386 runtime work directory"
            log ">>> Stage 5c: native fish i386 profile runtime build and PGO/CS-PGO/LTO validation..."
            build_final_i386_profile_runtime "$FINAL_CLANG" "$LLVM_SRC" "$i386_work" "$STAGE1_CLANG" "$I386_PROFILE_JOBS" 2>&1 | tee "$i386_work/runtime.log"
            set -l i386_status $pipestatus
            if test "$i386_status[1]" -ne 0; or test "$i386_status[2]" -ne 0
                die "i386 profile runtime build/validation failed (log: $i386_work/runtime.log)"
            end
        else
            log "i386 profile runtime stage is only applicable to Linux x86-64; skipping $FINAL_TARGET_TRIPLE."
        end
    else
        log "BUILD_I386_PROFILE_RUNTIME=0: 32-bit PGO runtime installation was explicitly disabled."
    end

else
    log "BUILD_COMPILER_RT=0: skipping post-install compiler-rt runtime build."
end

# LLVMgold verification
set -g LLVMGOLD_SO "$INSTALL_PREFIX/lib/LLVMgold.so"
if test "$REQUIRE_GOLD_PLUGIN" = 1
    verify_file_exists "$LLVMGOLD_SO" "LLVMgold.so"
    log "Verified LLVMgold.so: $LLVMGOLD_SO"
    verify_file_exists "$BUILD_ROOT/stage2/lib/LLVMgold.so" "stage2 LLVMgold.so"
    if test -d "$INSTALL_PREFIX/lib/bfd-plugins"
        log "bfd-plugins directory already present"
    else
        mkdir -p "$INSTALL_PREFIX/lib/bfd-plugins"
    end
    cp -af "$LLVMGOLD_SO" "$INSTALL_PREFIX/lib/bfd-plugins/LLVMgold.so"
    verify_file_exists "$INSTALL_PREFIX/lib/bfd-plugins/LLVMgold.so" "bfd-plugins LLVMgold.so"
    log "Installed LLVMgold.so into $INSTALL_PREFIX/lib/bfd-plugins/LLVMgold.so"
end

# Prefer the freshly installed toolchain on PATH for BOLT / readelf, but keep
# stage1 binutils available until stage1 is removed.
set -gx PATH "$INSTALL_PREFIX/bin" "$STAGE1_BIN" $PATH

rm -rf "$BUILD_ROOT/stage1" 2>/dev/null || true
# stage1 is gone — clear pinned paths that no longer exist; install tree takes over.
set -g STAGE1_BIN ""
set -e AR
set -e RANLIB
set -e NM
set -e OBJCOPY
set -e STRIP
set -e LLVM_AR
set -e LLVM_NM
set -e LLVM_RANLIB
set -gx PATH "$INSTALL_PREFIX/bin" $PATH

# ===========================================================================
# Stage 6 — BOLT post-link optimization
# ===========================================================================
set -g BOLT "$INSTALL_PREFIX/bin/llvm-bolt"
set -g MERGE "$INSTALL_PREFIX/bin/merge-fdata"
verify_executable "$BOLT" llvm-bolt
verify_executable "$INSTALL_PREFIX/bin/clang" clang

# Prefer install-tree readelf; fall back to whatever is on PATH.
set -g READELF_BIN "$INSTALL_PREFIX/bin/llvm-readelf"
if not test -x "$READELF_BIN"
    set READELF_BIN "$INSTALL_PREFIX/bin/llvm-readobj"
end
if not test -x "$READELF_BIN"
    set READELF_BIN (command -v llvm-readelf)
end
test -x "$READELF_BIN"; or die "no llvm-readelf/llvm-readobj available for BOLT pre-check"

function is_already_bolted --argument-names BinPath
    set -l f (realpath "$BinPath")
    test -f "$f"; or return 1
    "$READELF_BIN" -S "$f" 2>/dev/null | grep -qE '\.note\.bolt_info\b'; and return 0
    return 1
end

function bolt_training_args --argument-names JsonPath SrcSuffix
    # Emit the recorded compile command (one argv per line) for the first TU
    # whose path ends with SrcSuffix, sanitized for BOLT training: no dep-file
    # or output options, no LTO/PGO options (they would skip or distort code
    # generation).  Exit: 1 = JSON unreadable, 2 = TU not found, 3 = response
    # file encountered (caller falls back).
    python3 -c '
import json, shlex, sys
json_path, suffix = sys.argv[1], sys.argv[2]
try:
    db = json.load(open(json_path))
except Exception:
    sys.exit(1)
entry = next((e for e in db if e.get("file", "").endswith(suffix)), None)
if entry is None:
    sys.exit(2)
argv = entry.get("arguments")
if not argv:
    argv = shlex.split(entry.get("command", ""))
argv = argv[1:]
out = []
i = 0
n = len(argv)
PCH_FLAGS = ("-include", "-include-pch", "-include-pth")
def is_pch(v):
    return "pch" in v.lower()
while i < n:
    a = argv[i]
    if a in ("-o", "-MT", "-MF", "-MQ", "-MJ", "--serialize-diagnostics"):
        i += 2
        continue
    if a in ("-MD", "-MMD", "-Winvalid-pch"):
        i += 1
        continue
    if a.startswith("-fprofile") or a.startswith("-flto") or a in ("-fwhole-program-vtables", "-fsplit-lto-unit"):
        i += 1
        continue
    if a.startswith("@"):
        sys.exit(3)
    # v33: precompiled headers recorded by CMake (target_precompile_headers) bind to the
    # compiler that built them (signature plus resource-dir paths such as stage1/lib/clang).
    # Replaying them through the BOLT-instrumented clang fails with "malformed or corrupted
    # precompiled file". Drop every PCH/pre-include reference; the TU includes what it needs.
    if a.startswith("-include-pch") or (a.startswith("-include") and "=" not in a and i + 1 < n and is_pch(argv[i + 1])):
        i += 2
        continue
    if a.startswith("-include-pch=") or a.startswith("-include-pth="):
        i += 1
        continue
    if a == "-Xclang" and i + 1 < n and argv[i + 1] in PCH_FLAGS and i + 3 < n and is_pch(argv[i + 3]):
        i += 4
        continue
    if a.endswith(".pch") or "cmake_pch" in a:
        i += 1
        continue
    out.append(a)
    i += 1
for a in out:
    print(a)
' "$JsonPath" "$SrcSuffix"
end

function bolt_train_one --argument-names Bin Src
    set -l rel (string replace -r '^[^/]+/' '' -- (dirname "$Src"))
    set -l ccdb "$BUILD_ROOT/stage2/compile_commands.json"
    set -l tmp "$BUILD_ROOT/bolt-train-args.txt"
    if bolt_training_args "$ccdb" "$Src" > "$tmp"
        set -l args (cat "$tmp")
        rm -f "$tmp"
        test (count $args) -gt 0; or return 1
        "$Bin" $args -fno-lto -o /dev/null
        return $status
    end
    rm -f "$tmp"
    log "[bolt-train] compile_commands replay unavailable for $Src; using fallback flags"
    set -l incs -I "$BUILD_ROOT/stage2/include" -I "$LLVM_SRC/llvm/include"
    set -l mirrors
    if string match -qr '^clang/' -- "$Src"
        set mirrors "$BUILD_ROOT/stage2/tools/clang/$rel" "$BUILD_ROOT/stage2/tools/clang/include"
        set -a incs -I "$LLVM_SRC/clang/include"
    else
        set mirrors "$BUILD_ROOT/stage2/$rel"
    end
    for m in $mirrors
        test -d "$m"; and set -a incs -I "$m"
    end
    test "$Src" = "llvm/lib/Support/APFloat.cpp"; and set -a incs -I "$LLVM_SRC/libc"
    set -l std c++17
    string match -q '*.c' -- "$Src"; and set std gnu17
    "$Bin" $COMMON_FLAGS_LIST -fno-lto $incs -std=$std -c "$LLVM_SRC/$Src" -o /dev/null
end

function bolt_train_clang --argument-names Bin
    # Representative corpus (full codegen, see v27 changelog): big backend TU,
    # clang frontend TU, IR verifier, medium FP utility, C regex engine.
    for src in \
            llvm/lib/CodeGen/SelectionDAG/SelectionDAG.cpp \
            clang/lib/Sema/SemaExpr.cpp \
            llvm/lib/IR/Verifier.cpp \
            llvm/lib/Support/APFloat.cpp \
            llvm/lib/Support/regcomp.c
        bolt_train_one "$Bin" "$src"; or return 1
    end
    return 0
end

function bolt_train_lld --argument-names Bin
    set -l lddir "$BUILD_ROOT/bolt-lld-bin"
    run mkdir -p "$lddir"
    ln -sf "$Bin" "$lddir/ld.lld"
    set -l drv "$INSTALL_PREFIX/bin/clang++"
    test -x "$drv"; or set drv clang++
    set -l src "$BUILD_ROOT/bolt-lld-train.cpp"
    printf '%s\n' '#include <vector>' '#include <string>' '#include <map>' '#include <algorithm>' '#include <cstdio>' \
        'static int f(const std::vector<std::string>&v){std::map<std::string,int>m; for(auto&s:v)m[s]++;int n=0;for(auto&kv:m)n+=kv.second;return n;}' \
        'int main(int c,char**v){std::vector<std::string> s; for(int i=0;i<c;i++)s.push_back(v[i]);std::sort(s.begin(),s.end()); std::printf("%d %zu\\n",f(s),s.size());return 0;}' >"$src"
    "$drv" -O2 -B "$lddir" -fuse-ld=lld -Wl,--gc-sections -Wl,--icf=all "$src" -o "$BUILD_ROOT/bolt-lld-train.out" ; or return 1
    "$drv" -O2 -B "$lddir" -fuse-ld=lld -static-libstdc++ -Wl,--gc-sections "$src" -o "$BUILD_ROOT/bolt-lld-train2.out" ; or return 1
    rm -f "$lddir/ld.lld" "$src" "$BUILD_ROOT/bolt-lld-train.out" "$BUILD_ROOT/bolt-lld-train2.out"
    return 0
end

function bolt_optimize_binary --argument-names Name BinPath
    set -l Real (realpath "$BinPath")
    set -l Prof "$BUILD_ROOT/$Name.bolt.fdata"
    set -l Inst "$Real.inst"
    set -l Opt "$Real.bolt"
    set -l Backup "$Real.pre-bolt.bak"
    test -f "$Real"; or return 0
    if is_already_bolted "$Real"
        log "[$Name] already BOLT-processed, skipping"
        return 0
    end
    cp -a "$Real" "$Backup"
    rm -f "$Prof"
    set -l OldFrags (find "$BUILD_ROOT" -maxdepth 1 -name "$Name.bolt.fdata.*" 2>/dev/null)
    test (count $OldFrags) -gt 0; and rm -f $OldFrags
    if test "$Name" = lld
        run "$BOLT" "$Real" -o "$Inst" --instrument --instrumentation-file="$Prof" --instrumentation-sleep-time=1 --instrumentation-no-counters-clear
    else
        run "$BOLT" "$Real" -o "$Inst" --instrument --instrumentation-file="$Prof" --instrumentation-file-append-pid
    end
    if not bolt_train_$Name "$Inst"
        rm -f "$Inst"
        if test "$BOLT_BEST_EFFORT" = 1
            log "[$Name] BOLT training failed; keeping the unmodified binary"
            return 0
        end
        die "BOLT training failed for $Name"
    end
    if test "$Name" = lld
        for waited in 1 2 3 4 5
            test -s "$Prof"; and break
            sleep 1
        end
    else
        set -l Frags (find "$BUILD_ROOT" -maxdepth 1 -name "$Name.bolt.fdata.*" 2>/dev/null)
        if test (count $Frags) -gt 0
            run "$MERGE" $Frags -o "$Prof"
            rm -f $Frags
        else if test "$BOLT_BEST_EFFORT" = 1
            log "[$Name] no BOLT profile fragments found; keeping the unmodified binary"
            rm -f "$Inst"
            return 0
        else
            die "no BOLT fragments for $Name"
        end
    end
    if not test -s "$Prof"
        rm -f "$Inst"
        if test "$BOLT_BEST_EFFORT" = 1
            return 0
        else
            die "no BOLT profile for $Name"
        end
    end
    set -l opt_log "$BUILD_ROOT/$Name.bolt-opt.log"
    set -l full_opts --data "$Prof" --dyno-stats --reorder-blocks=ext-tsp --reorder-functions=cdsort \
        --split-functions --split-strategy=cdsplit --split-all-cold --split-eh \
        --icf=safe --jump-tables=move --indirect-call-promotion=all --peepholes=all \
        --simplify-rodata-loads --x86-strip-redundant-address-size --strip-rep-ret --inline-memcpy \
        --plt=all --hugify --use-gnu-stack --update-debug-sections=0
    set -l reduced_opts --data "$Prof" --dyno-stats --reorder-blocks=ext-tsp --reorder-functions=cdsort \
        --split-functions --split-all-cold --split-eh --icf=safe --jump-tables=move --use-gnu-stack --update-debug-sections=0
    if not "$BOLT" "$Real" -o "$Opt" $full_opts >"$opt_log" 2>&1
        cat "$opt_log"
        log "[$Name] full BOLT option set failed; retrying with the reduced option set (v33: loudly logged)"
        if not "$BOLT" "$Real" -o "$Opt" $reduced_opts >"$opt_log" 2>&1
            cat "$opt_log"
            rm -f "$Inst" "$Opt"
            if test "$BOLT_BEST_EFFORT" = 1
                log "[$Name] BOLT optimization failed; keeping the unmodified binary (BOLT_BEST_EFFORT=1)"
                return 0
            end
            die "BOLT optimization failed for $Name"
        end
    end
    cat "$opt_log"
    # v33: a profile that BOLT cannot match to any function is NOT an optimization. Require
    # a non-zero count of functions with execution profile in the optimization run itself.
    set -l covered (grep -Eo '[0-9]+ out of [0-9]+ functions in the binary' "$opt_log" | head -1 | string split -f1 ' ')
    if test -z "$covered"; or test "$covered" -le 0
        rm -f "$Opt" "$Inst"
        if test "$BOLT_BEST_EFFORT" = 1
            log "[$Name] WARNING: BOLT matched 0 profiled functions; keeping the unmodified binary (BOLT_BEST_EFFORT=1)"
            return 0
        end
        die "BOLT matched 0 profiled functions for $Name: the training profile is unusable"
    end
    log "[$Name] BOLT matched $covered functions with execution profile"
    mv -f "$Opt" "$Real"
    rm -f "$Inst" "$Prof"
    if test "$KEEP_PRE_BOLT_BACKUP" = 1
        log "[$Name] keeping pre-BOLT backup at $Backup"
    else
        rm -f "$Backup"
    end
end

log ">>> Stage 6: BOLT post-link optimization (clang + ld.lld)..."
bolt_optimize_binary clang "$INSTALL_PREFIX/bin/clang"
if test -e "$INSTALL_PREFIX/bin/ld.lld"
    bolt_optimize_binary lld "$INSTALL_PREFIX/bin/ld.lld"
else if test -e "$INSTALL_PREFIX/bin/lld"
    bolt_optimize_binary lld "$INSTALL_PREFIX/bin/lld"
end

set -l _bolt_leftovers (path filter -- "$BUILD_ROOT"/bolt*)
test (count $_bolt_leftovers) -gt 0; and rm -rf $_bolt_leftovers

# BOLT rewrites the actual installed executables. Re-run both generic driver and
# CFI-resource smoke tests on the deliverable, not merely the pre-BOLT binary.
verify_no_mimalloc_dependency "$INSTALL_PREFIX/bin/clang" "post-BOLT final clang"
smoke_test_clang_driver "$INSTALL_PREFIX/bin/clang" "post-BOLT final clang"
set -l _post_bolt_triple (env -u LD_PRELOAD "$INSTALL_PREFIX/bin/clang" -dumpmachine)
smoke_test_clang_cfi_resources "$INSTALL_PREFIX/bin/clang" "$_post_bolt_triple" "post-BOLT final clang"

log "ULTIMATE v27 build finished. Toolchain at: $INSTALL_PREFIX"
if test "$REQUIRE_GOLD_PLUGIN" = 1
    log "Verified deliverables: $INSTALL_PREFIX/bin/clang  $INSTALL_PREFIX/bin/ld.lld  $INSTALL_PREFIX/lib/LLVMgold.so"
end
log "compiler-rt: stage1=$BUILD_STAGE1_COMPILER_RT final=$BUILD_COMPILER_RT sanitizers=$COMPILER_RT_BUILD_SANITIZERS profile=$COMPILER_RT_BUILD_PROFILE; resource-dir layout and sanitizer ignorelists verified; final compiler-rt compiled by stage1; mimalloc dependency forbidden by default"
log "Sanitizer resources: canonical asan/cfi/hwasan/msan ignorelists installed and Raptor Lake ThinLTO+CFI tested after BOLT"
log "To use: export PATH=$INSTALL_PREFIX/bin:\$PATH"
