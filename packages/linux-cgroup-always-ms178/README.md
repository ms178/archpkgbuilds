# linux-cgroup-always-ms178 v3.0

Production-grade cgroup slice & context boundaries for CachyOS on
**systemd ≥ 262.2**: user-slice weights, activation-storm control,
full cgroup delegation for the logged-in user, per-terminal
`shell-N.scope` cgroups with cpuset **partition roots**, and static
terminal pools. Ships with a data-driven test harness.

## What it installs

| Path | Purpose |
|---|---|
| `/etc/systemd/user/{app,background,session}.slice.d/60-*.conf` | CPU/IO weights, oomd policy, `ActivatingConcurrencyMax=` (backup=) |
| `/etc/systemd/system/user-.slice.d/60-linux-cgroup-always-user-slice.conf` | `DisableControllers=rdma hugetlb` for every user slice (backup=) |
| `/usr/bin/linux-cgroup-always-install` | delegation & pool engine (root) |
| `/usr/lib/systemd/system/set-owner-cgroup-procs-{0,1000}.service` | per-login re-delegation, pulled in by `user-N.slice` |
| `/usr/share/fish/vendor_functions.d/attach_shell_to_unique_cgroup.fish` | shell scopes + `cgterm_*` commands |
| `/usr/share/fish/vendor_conf.d/{20,30,32}-*.fish` | autoprofile defs, first-login seeding, function loader |
| `/usr/share/doc/linux-cgroup-always-ms178/` | README + AUDIT |

## systemd 262.2 features used

- **`ActivatingConcurrencyMax=`** (new in 262, slices): bounds how many
  units in a slice hierarchy may activate simultaneously.
  `background.slice=8` absorbs login storms; `app`/`session` are
  `infinity` (interactive work must never queue).
- **`CPUSetPartition=root`** on pinned shell scopes: each shell is a
  cpuset partition root (own load-balancing domain) — BORE gaming
  never fights build jobs. Requires `AllowedCPUs=` (per man page);
  the probe ladder degrades gracefully on kernels/systemds without it.
- Explicit **`Delegate=cpuset cpu io memory pids`** controller lists.
- **`ManagedOOMMemoryPressureDurationSec=`** (≥257) + per-slice
  `ManagedOOMPreference=avoid` on the desktop core.
- **`DisableControllers=rdma hugetlb`** via the `user-.slice`
  dash-truncation drop-in.
- Units hardened (`ProtectSystem=strict`, cap bounding) with explicit
  warnings against 262's new `ProtectControlGroups=private/strict`,
  which would break cgroup delegation.

## How the delegation works

1. `set-owner-cgroup-procs-<uid>.service` fires **on every login**
   (`WantedBy=user-<uid>.slice`, `After=` the slice exists) and runs
   `linux-cgroup-always-install --uid <uid>`.
2. The script enables `cpu io memory pids cpuset` down the chain, then
   delegates the slice: directory + `cgroup.procs` +
   `cgroup.subtree_control` + `cgroup.threads` are chowned to the user.
   Owning the **common-ancestor** `cgroup.procs` lets `cgterm_attach`,
   ananicy and the boosters migrate processes between cgroups without
   privilege.
3. Pools `term-0` (all, member), `term-1` (P-cores, partition root),
   `term-2` (E-cores, partition root). `cgterm_attach N` jumps your
   shell in (creating `term-N` on demand for N ≥ 3).

## Usage

Add to `~/.config/fish/config.fish`:

```fish
attach_shell_to_unique_cgroup
```

    cgterm_build     all cores, member partition, weight 100/100
    cgterm_game      P-cores, partition root, weight 300/300
    cgterm_default   restore attach defaults
    cgterm_info      cgroup, weights, cpus, partition, memory
    cgterm_attach N  jump into pool term-N (old cgroup kept alive)
    cgterm_detach    jump back
    cgterm_cpus / cgterm_weight / cgterm_ioweight / cgterm_memnodes
    cgterm_partition [member|root|isolated]

## Testing

    python3 harness.py          # full data-driven matrix (A–H)
    python3 harness.py -k fish  # subset by id

Current state: **31/31 passing** (installer mocks, cleanup regression,
unit contract + `systemd-analyze verify`, drop-in registry, real fish
behaviour, PKGBUILD integrity, cross-file consistency).

The harness ships at the package root as `harness.py` on purpose:
makepkg stages local sources into `$srcdir` **by basename** (a
`tests/harness.py` entry would land as `$srcdir/harness.py` while
`check()` still looked for `tests/`), and it runs with build dirs
anywhere (`BUILDDIR=/tmp/makepkg/...` is fine). It needs no root:
mock cgroupfs/cpu trees, PATH-shims for `systemctl`/`systemd-run`, and
real `fish` + `systemd-analyze` when present (tests SKIP cleanly
otherwise). `makepkg` runs it in `check()` against `$srcdir`. Every
test is hermetic: `systemd-analyze` runs under `--root=` (never the
live `/etc`), interactive fish flows run on a real pty or via the
explicit `CGTERM_TEST_MODE=1` hook — the matrix must pass identically
on every machine.

Install with `makepkg -si`, then log out and back in. See `AUDIT.md`
for the v0.2 → v2.0 findings.
