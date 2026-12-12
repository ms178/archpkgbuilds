# Red-team audit – linux-cgroup-always-ms178 v0.2 → v3.0

Evidence: three live boots (2026-12-12 16:19/16:53/19:04) with journals,
runtime warnings the box printed itself, the systemd v262 NEWS, and
systemd.resource-control(5) as of 262.  Every fix below is covered by a
named test in `harness.py`.

## Critical (v0.2)

1. **Missing installer binary (C-tested).** The `.install` ran
   `/usr/bin/linux-cgroup-always-install` behind `[[ -x … ]] || true`,
   but no PKGBUILD ever shipped it. Every "applied automatically" claim
   was a silent no-op. v2 ships it (hookable roots, tested).
2. **Self-destruction (C1).** `_cleanup_legacy_dropins` removed
   `/etc/systemd/user/app.slice.d/*linux-cgroup-always*.conf` — which
   matched the package's OWN `60-linux-cgroup-always-app-slice.conf`.
   Installing the package deleted its config. v2's `_rm_legacy` keeps
   every `60-linux-cgroup-always-*` file; C1 is a regression test.
3. **Broken set-owner units (D1).** Hand-made `/etc` copies had
   `StartLimitIntervalSec` in `[Service]` (systemd logs
   `Unknown key … ignoring`), ran at boot before `user-N.slice` existed
   (the `chown … ENOENT` at 19:17:34) and hit `start-limit-hit` loops.
   v2 units: key in `[Unit]`, `WantedBy/After/PartOf=user-N.slice`,
   `RemainAfterExit=no` so delegation is re-applied after every
   logout/login cycle.
4. **Fish load-order inversion + dead autoload (F1/F2).** The init file
   was installed as `31-…` (after the `30-…` caller) and all functions
   hid behind one autoloadable name. v2: `20-…` numbering + `32-…load`.
5. **`exec systemd-run` could kill the shell (F7).** v2 probes each
   property ladder rung with a throwaway `-- true` scope and only execs
   a rung that verifiably works; total failure keeps the current shell.

## Major (v0.2)

6. Terminal detection gaps (`wezterm-gui`, xterm, urxvt, st, kgx,
   yakuake, rio, mosh-server) — F7 covers the filter.
7. Pools not creatable on demand; orphaned
   `linux-cgroup-always-fish.install` (its seeding never ran); the
   `.install`'s `systemctl --user daemon-reload` lacked
   `XDG_RUNTIME_DIR`/bus address (silent no-op).
8. **v1 inherited #2 and #3's cleanup semantics blindly** — v1's audit
   listed the cleanup as "verified good". It was not. The harness now
   proves it either way (C1/C2, H2).

## v2 systemd 262.2 modernisation (validated against NEWS + man page)

- `ActivatingConcurrencyMax=` on all three slices (262): background=8
  absorbs login storms; app/session `infinity` (E2).
- `CPUSetPartition=root` on pinned scopes + `cgterm_partition`
  (262; man page: requires `AllowedCPUs=` — the ladder honours that
  coupling, F7). Pools 1/2 get partition roots written directly
  (A1), with `CGTERM_POOL_PARTITION=member` opt-out (A7).
- `Delegate=cpuset cpu io memory pids` explicit lists (F7 asserts).
- `ManagedOOMMemoryPressureDurationSec=` semantics confirmed via man
  page (sustained-pressure duration ≥1s, v257) — v1's comments were
  right; values kept (E2).
- `ManagedOOMPreference=avoid` on session.slice (E2).
- `DisableControllers=rdma hugetlb` on `user-.slice` via the
  dash-truncation lookup (E2).
- Unit hardening with explicit guardrails against `ProtectKernelTunables`
  / `ProtectControlGroups=` (262 grew `private`/`strict` values that
  would break the delegation) — D1 asserts their absence.

## Bugs the harness itself surfaced (v2 validation run)

9. **fish has no `[0-9]` bracket globs** (F9): `cpu[0-9]*` matched
   literally nothing, so `cgterm_autoprofile_by_capacity` could NEVER
   detect a hybrid CPU – in v0.2, v1 and v2 alike. Rewritten as
   `cpu*` + numeric-id gate.
10. **fish 4.x `string join` exits 1 when joining a single element** (F9):
    the helper printed the right range but leaked status 1 through
    `set VAR (…)`, failing every autoprofile run. Forced `return 0`.
11. **Pool writes gated on `[[ -w file ]]`** (A1/A5): skipped silently
    when the target file did not pre-exist. Writes are now unconditional
    with `2>/dev/null || true` (real cgroupfs always has the files).
12. Harness fixtures fixed in the same loop: mock tree nesting, mock
    units with `Description` in `[Slice]`, `fish -c` argv misuse, and a
    ladder fixture that started *inside* a shell scope (defeating the
    re-entry guard it was meant to sit beside).

## The makepkg staging bug (found by the user's build log, v3)

13. **`source=('tests/harness.py')` + `check() { python3 tests/harness.py; }`
    can never work under makepkg**: local sources are resolved and staged
    into `$srcdir` **by basename**, so the fetch looks for
    `$startdir/harness.py` (missing → "harness.py wurde nicht im build
    Verzeichnis gefunden") or stages it flat (→ `check()` fails with
    `$srcdir/tests/harness.py: No such file`), regardless of where the
    build tree lives (e.g. `BUILDDIR=/tmp/makepkg/...`). v3: harness at
    the package root as `harness.py`, `check()` runs
    `"$srcdir/harness.py"` with `LCA_SRC_DIR=$srcdir` and
    `LCA_PKGBUILD=$startdir/PKGBUILD`, `checkdepends=('python')`, and G1
    rejects any source entry containing `/`. **G2 stages all sources by
    basename into a fake `$srcdir` with no PKGBUILD and re-runs the full
    matrix from there** – the exact failure mode, locked out forever.

## The hermeticity bugs (user's makepkg run on Arch, v3.1)

14. **D2 was not hermetic**: `systemd-analyze verify` without `--root=`
    loads the LIVE host's `/etc/systemd/system/*.d/` drop-ins. On the
    build machine it found a leftover manual
    `set-owner-cgroup-procs-0.service.d/override.conf` (the Step-4
    debris: `StartLimitIntervalSec` in `[Service]`) and failed on HOST
    state, not package state. D2 now verifies under `--root=` with a
    fake root holding only the package's files + an ExecStart stub
    (the pattern E3 already used). Note: the package's `post_install`
    / `post_upgrade` `_cleanup_legacy_dropins` scrubs exactly that
    override.conf on install.
15. **`fish -i -c` is NOT interactive without a tty, on some fish
    versions** (F7): `status --is-interactive` returned false on the
    build machine's fish (every guard early-returned, zero probe calls)
    while a sandbox fish honored `-i`. Interactive flows now run on a
    REAL pty (own session + controlling terminal), and the explicit
    `CGTERM_TEST_MODE=1` hook covers pty-less environments. F7 tests
    BOTH paths.

Root-cause class, in both cases: a test that reads host state (live
/etc, flag-dependent tty semantics) reproduces the HOST, not the
package. Every matrix entry now runs against package-owned state only.

## Considered and rejected (data-driven)

- **`StartupAllowedCPUs=`**: man page scopes it to *system startup and
  shutdown phases*; our units run per-login. Wrong tool.
- **`RestartRandomizedDelaySec=`**: oneshots with no Restart=.
- **`ManagedOOMMemoryPressureDurationLimit=`**: named in the 262 NEWS
  blurb but absent from the 262 man page — not verifiable, not used.
- **`LUOSession=`, embedded fallback units, static PID 1**: unrelated.

## Harness coverage (harness.py)

A installer behaviour (hybrid/flat pools, partitions, idempotence,
  arg validation, full-mode unit enablement via shim) ·
B bash pure functions (compact, hybrid-split) ·
C .install cleanup incl. the self-destruction regression ·
D unit contract + `systemd-analyze verify` ·
E drop-in key registry (with min-versions) + semantics + verify ·
F fish syntax, bash↔fish cross-checks, tuners, attach pools, the
  3-rung ladder, game/build/info, autoprofile ·
G PKGBUILD integrity (b2sums round-trip, flat-source rules, baseline) +
  makepkg staging simulation (basename staging, /tmp build dirs) ·
H cross-file references + keep-filter coverage of packaged /etc files.

## Residual

- ananicy-cpp's `Failed to parse mounts` is an ananicy-side parser bug;
  this package fixes its `Cgroups are not available` half.
- `cpuset.cpus.partition` needs kernel ≥5.17 and non-overlapping
  partitions; a second game shell on the same CPUs gets EBUSY by design
  and degrades to member (documented in `cgterm_game`).
- Harness `systemd-analyze` runs validate against the analyzer's own
  version; 262-only keys are allowlisted by name and still checked
  against the E1 registry.
