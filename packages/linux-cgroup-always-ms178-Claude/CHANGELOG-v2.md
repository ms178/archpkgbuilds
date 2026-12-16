# v2 -- all 28 threads in the terminal, bulk work yields, lavd honours cgroup weights

## 1. Terminal: every core, used intelligently

| What | v1 | v2 |
|------|----|----|
| Default shell affinity | P-cores only (16 threads) | **all online CPUs** (`nproc` = 28, so `make -j$(nproc)` and cargo use everything) |
| Where terminals live | `app.slice` | `app-terminals.slice` (child of `app.slice`): one group for "everything I run from a terminal" |
| Weights | app 200, session 100, background 50 | **nothing boosted**: app 100, session 100, app-terminals 50, background 25 |
| Hybrid CPUs | profile only | user generator: `background.slice` gets `StartupAllowedCPUs=<E-cores>` while the session starts, no permanent pin |
| One command, own profile | -- | `cgterm_run [-g|-b|-a] CMD`: `-g` P-cores + weight 300, `-b` E-cores + weight 25 |
| OOM safety | implicit | `OOMPolicy=continue` on shell scopes (also the default for `Delegate=yes`), `oom_kill` count in `cgterm_info`/`cgterm_doctor` |

Why "never boost": games, compositor and browser keep the default weight, so their scheduling is unchanged;
only builds and background work yield under contention. On an idle machine all weights are work-conserving,
so a build still gets all 28 threads. `CGTERM_DEFAULT_CPUS=performance` restores the v1 behaviour.

## 2. systemd 258-262: what I checked and what I used

Read from the v262 NEWS and man pages (not from memory). Honest summary: few of the new items fit a desktop terminal.

Used
* `StartupAllowedCPUs=` (generator, login phase only).
* `OOMKills` / `ManagedOOMKills` unit properties (v259) in `cgterm_doctor`.
* `OOMPolicy=continue` on scopes (documented in systemd.scope(5)).
* user generators (`/usr/lib/systemd/user-generators/`) so CPU lists are computed per machine, not hard-coded.

Evaluated and rejected
* `CPUSchedulingPolicy=ext` (v260): services only; lavd already runs in full-switch mode.
* `CPUPressureWatch=`/`IOPressureWatch=` (v261): only deliver notifications to processes systemd *starts*; a scope's processes are not started by systemd.
* `OOMRules=` / `.oomrule` (v261): setting it adds a dependency that starts `systemd-oomd`; I cannot test oomd here, so it is not enabled behind your back. The ManagedOOM* keys stay (inert until you enable `systemd-oomd`).
* `CPUSetPartition=` (v261): exclusive partitions would take CPUs away from the rest of the system.
* `MemoryTHP=` (v260): exec-context setting, services only.
* `CPUWeight=idle`: maps to `cpu.idle`, and sched_ext in 6.18 has no `ops.cgroup_set_idle` (still a TODO in the kernel).

## 3. scx_lavd: ms178-1.patch rebased and extended

* Rebased onto upstream `9bf450e7` (2026-12-11). Only `Cargo.toml`/`Cargo.lock` conflicted (upstream pruned `bitvec`); every source hunk applied. `git apply --check --whitespace=error` and `patch -Np1` (as the PKGBUILD does) succeed on pristine upstream; the patched tree builds from scratch with `cargo build --locked`.
* **Fixed a verifier rejection** in your fork-inheritance code (`lavd_init_task_reset_transient`): clang <= 20 merges adjacent `taskc->a = 0; taskc->b = 0;` stores into a memset-style store emitted through the *uncast* arena pointer ("R7 invalid mem access 'scalar'"). The zero stores now use `WRITE_ONCE`, which cannot be merged. Neutral on newer clang.
* **New: `ops.cgroup_set_weight`** (missing in lavd; present in kernel 6.18). Per-cgroup weight lives in cgroup-local storage (captured in `cgroup_init`, updated in `cgroup_set_weight`); a generation counter invalidates a per-task cached scale (one 8-byte word in the `task_ctx` tail padding, size unchanged), which is re-resolved lazily after creation, cgroup move or weight change. The effective weight (nice weight x product of `cpu.weight/100` along the cgroup path, clamped to 1/32..32 and 1..88761) feeds `lat_cri`, the perf-criticality weight, the weighted service accounting and the greedy-penalty lag cache. **All weights at 100 => scale 1.0 => bit-identical decisions.** `--no-cgroup-weight` turns it off.
* The two helpers are *global* BPF functions on purpose: as `__hidden` (static) subprograms they were re-verified at every call site and pushed `lavd_select_cpu` to exactly 1,000,001 processed instructions (verifier limit).
* `cgroup_set_idle` is not implemented: kernel 6.18 does not have that op.

## 4. Validation (what actually ran)

Harness: QEMU/TCG (no KVM here) booting the real **Ubuntu 6.17.0-42** kernel (`CONFIG_SCHED_CLASS_EXT`, BTF) with `scx_lavd` built by clang-20 / Rust 1.91.

| Check | Result |
|-------|--------|
| Pristine upstream lavd loads (rig sanity) | enabled |
| Your rebased patch, unmodified | **rejected by the real verifier** (see section 3) |
| After the fix, without the new feature | enabled |
| Final patch loads, runs, unloads cleanly | enabled / disabled |
| cgroup weights 400:100, 4 hogs each, feature OFF (control) | CPU time ratio 1.05 / 0.95 / 1.03 (weights ignored) |
| same, feature ON | 1.41 (A:B), live weight flip 1.13, nested 1.21 |
| Kernel EEVDF reference (lavd not loaded) | 4.03 / 3.99 / 1.99 |
| Slice scaling by weight (tried) | no gain (1.39 / 1.31 / 1.09), **removed** |
| Game-frame / build-throughput proxy (ON vs OFF) | not significant: the OFF control varies as much as ON (TCG on a shared host) |
| Terminal package: 135 shell checks | pass |

## 5. Limits you should know

* **lavd turns cpu.weight into a nice-like priority bias, not a proportional share**: 4:1 gives about 1.4:1 under saturation (EEVDF gives 4:1). That is by design of lavd's per-task, latency-criticality model; a true group scheduler would be a different scheduler.
* **No gaming-FPS or compile-time numbers are claimed.** TCG timing is too noisy to resolve them. What is established: it loads on a real kernel, behaves as designed, and with default weights is identical to before.
* Not verified: clang 21/22 (yours), kernel 6.18 itself, the verifier's processed-instruction headroom (I only know it is below 1M), real hardware, systemd 262 on a live user manager (no systemd here; unit syntax was checked against the v262 man pages and generator/installer logic against scratch trees).
* The scx PKGBUILD in your repo carried a stale checksum for the patch (`3c9894...` was the October patch); it is updated to `78d4c2bd...`.
