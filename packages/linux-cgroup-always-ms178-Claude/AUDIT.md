> **This is the v1 audit (historical).** Items about slice weights 200/100/50 and "shells pinned to the P-cores by default" are superseded by v2, see `CHANGELOG-v2.md`.

# linux-cgroup-always-ms178 — red-team audit and v1 changelog

Scope: `packages/linux-cgroup-always-ms178` (v0.2) in ms178/archpkgbuilds, against
systemd 262.2 / kernel 6.18 on CachyOS, plus the journal in `issues.txt`.
Upstream reference: marioroy/linux-cgroup-always (HEAD of 2026-12), systemd v262 sources,
Linux v6.18 sources, sched-ext/scx main.

## 1. Root causes of what you saw

| # | Symptom | Root cause | Evidence |
|---|---------|-----------|----------|
| A | `set-owner-cgroup-procs-0.service` fails at every boot, `start-limit-hit`; the `systemctl edit` override changes nothing | Leftovers of upstream's *pool* feature (cgconfig `term-N` groups plus one `set-owner-cgroup-procs-<UID>.service` per UID). Upstream deleted that feature on 2026-11-12 and no pacman package owns the files, so nothing removes them. The unit for **UID 0** can never work: `user-0.slice` does not exist at boot (root has no session), so `chown` hits a missing path. The unit for UID 1000 only succeeds because `cgconfig.service` pre-creates `user-1000.slice/term-N`. The override also put `StartLimitIntervalSec=` into `[Service]`; it belongs in `[Unit]` (journal: "Unknown key"). | journal lines 1222-1495; upstream `archive/cgconfig.uninstall` |
| B | No per-terminal cgroups in the journal at all | `systemd-run` gives every scope the description `[systemd-run] <command>` (run.c), so the user manager normally logs `Started [systemd-run] /usr/bin/fish.`. **Zero** such lines exist although three terminals ran `sudo` (pts/0-2). So no shell scope was created in that boot. See C, D, E; which one applied on your machine can only be told by `cgterm_doctor` / `CGTERM_DEBUG=1`. | journal |
| C | `app.slice` weights (200/200) never applied | **`.install` deleted the package's own file.** `_cleanup_legacy_dropins` runs after extraction and does `rm -f /etc/systemd/user/app.slice.d/*linux-cgroup-always*.conf`; the package installs `60-linux-cgroup-always-app-slice.conf` exactly there. Reproduced in a scratch root. It also wiped every `*.control` override you ever set with `systemctl set-property`. | reproduced |
| D | P/E-core profile never created, shells never pinned | Three independent bugs, each sufficient: (1) **conf.d order**: PKGBUILD installed the consumer as `30-…profile.fish` and the helper as `31-…init.fish`, so the consumer ran first and found no function (the file's own header says `20-`); (2) **fish has no `[0-9]` globs**: `for d in …/cpu[0-9]*` errors and never iterates, so the function returns 1 on every machine; (3) **`cpu_capacity` does not exist on x86** (`GENERIC_ARCH_TOPOLOGY` is selected by arm/arm64/riscv, not x86, in 6.18). The reliable x86 source is `/sys/devices/cpu_core/cpus` + `cpu_atom/cpus`. | all three reproduced / checked in source |
| E | Shell attach skipped when the terminal is itself a systemd unit | Guard `test -n "$INVOCATION_ID"`. systemd-run injects `INVOCATION_ID` into the scoped shell (run.c), so it served as a re-entry guard. If Plasma starts the terminal as a service unit, every shell it spawns inherits an `INVOCATION_ID` and is skipped. Replaced by an exact guard: skip only if the cgroup is `shell-<own PID>.scope`. | systemd run.c; your journal shows `Started Konsole - Terminal.` (a unit description); whether that unit is a service on your setup is unverified |
| F | (latent) Delegation of `cpuset`/`io` | systemd's `user@.service` delegates only `pids memory cpu` (v255-v262). v0.2 removed the old delegate drop-ins and shipped none, so `AllowedCPUs=`/`IOWeight=` worked only because `cachyos-settings` happens to ship the list. The package now ships it itself (lists accumulate, no conflict). | systemd `units/user@.service.in`; CachyOS-Settings `delegate.conf` |

## 2. Everything else found and fixed

| File | Finding | Fix |
|------|---------|-----|
| PKGBUILD | `sha256sums=('SKIP'…)` for local files | real checksums |
| PKGBUILD | drop-ins in `/etc` + `backup=()` | moved to `/usr/lib/systemd/user/*.slice.d/` (admin overrides in `/etc` or `~/.config` with the same file name still win; the scriptlet reloads all user managers itself) |
| PKGBUILD | `license=('GPL3')`, stale optdepends (BORE kernel, a `systemd-oomd` package that is part of systemd), `procps-ng` dep | `GPL-3.0-or-later`; removed (no more `ps` call; `systemd-oomd` is, as far as I know, part of the systemd package, not a separate one) |
| PKGBUILD | `linux-cgroup-always-fish.install` was never referenced (dead) | deleted; profile seeding happens on first interactive start |
| .install | `_run_main_installer` called `/usr/bin/linux-cgroup-always-install` (the retired pool installer, which also is how a UID-0 unit gets created when `$SUDO_UID` is unset) | removed |
| .install | `systemctl --user daemon-reload` via `runuser` without `XDG_RUNTIME_DIR`, only for `$SUDO_USER`; failures hidden | iterates `/run/user/*` with the right environment |
| .install | banner claimed a "cgroup config installer" and listed behaviour that did not exist | accurate banner; notes when systemd-oomd is not enabled |
| fish module | dead pool code (`cgterm_attach`, `cgterm_detach`, `__cgterm_is_base_cgroup`, `OLDCGROUP*`, fish_exit hook) | removed |
| fish module | `CPUAccounting=yes` (deprecated in systemd, upstream dropped it) | removed; `CPUWeight=100` and `IOAccounting=yes` stay because they are what makes the cpu and io controllers appear in the scope |
| fish module | `exec systemd-run` kills the terminal tab if the user bus is missing | pre-flight check for the user bus; `CGTERM_DISABLE`, `CGTERM_DEBUG` |
| fish module | login-shell flag lost across the exec | `--login` forwarded |
| fish module | `ghostty` whitelisted although ghostty isolates surfaces itself (upstream: no-op); `wezterm` never matched (process is `wezterm-gui`); `SCREEN` missing | fixed; `CGTERM_EXTRA_TERMINALS` for the rest |
| fish module | tmux panes / nested terminals could not get their own scope (blanket `INVOCATION_ID` guard) | now get their own (guard is PID-exact) |
| fish module | `ps -o ppid=` fork on every shell start | reads `/proc/<pid>/status` |
| fish module | `cgterm_info` printed `117.737…` MiB | integer MiB; added `cgterm_doctor` |
| slice drop-ins | `session.slice` had `ManagedOOMMemoryPressure=kill`: in the user manager this slice holds kwin/plasmashell/pipewire, so oomd could kill the compositor | removed (judgement call, see §3) |
| slice drop-ins | comments mis-described the slices | corrected |

## 3. Behaviour changes you will notice

* **Shells are now pinned to the P-cores by default** (`0-15` on a 14700KF). That is what v0.2's code was written to do, but it never ran (bug D). `make -j28` in a plain terminal therefore uses 16 threads until you run `cgterm_build`. To get the old effective behaviour: `set -gx CGTERM_DEFAULT_CPUS all` before the `attach_shell_to_unique_cgroup` line in `config.fish`.
* `session.slice` no longer has an oomd kill policy. Re-add `ManagedOOM*` in `/etc/systemd/user/session.slice.d/` if you disagree.
* The first install/upgrade removes the stale pool units and the `term-N` blocks of `/etc/cgconfig.conf` (backup: `/etc/cgconfig.conf.linux-cgroup-always.bak`). Only units whose description matches the pool unit are touched. It does not disable `cgconfig.service`; it tells you the command.

## 4. Things I found but deliberately did not change

* **`cpu.weight` is inert under scx_lavd.** The kernel forwards cgroup weights to a sched_ext scheduler only through `ops.cgroup_set_weight` (kernel/sched/ext.c); upstream scx_lavd does not implement it (it has `cgroup_set_bandwidth` only). All `CPUWeight=` values here, and `cgterm_weight`/`cgterm_game`'s CPU part, take effect only under EEVDF/BORE or if your patched lavd adds the op. `AllowedCPUs` (kernel affinity) and `io.weight` are unaffected. The module now prints a one-time note when sched_ext is active.
* `ManagedOOM*` needs `systemd-oomd.service`; your journal shows none running.
* `io.weight` is honoured only on devices using BFQ or blk-iocost.
* `cgterm_*` write cgroup files directly (as upstream does). systemd re-applies configured properties (`AllowedCPUs`, `CPUWeight`) on `systemctl --user daemon-reload`, which a package upgrade triggers; runtime changes are then reverted.
* Outside this package, seen in the same journal: `ananicy-cpp` logs "Failed to parse mounts … Cgroups are not available" (its cgroup rules are inert); `plasma-foreground-booster` fails once with "Failed to create wl_display" and succeeds on restart (starts before the compositor socket exists). systemd 262 has no `dmem` controller handling, so `dmem` cannot be added to `Delegate=`.

## 5. Not verified (no Arch / systemd / your hardware in my sandbox)

Real `makepkg`/pacman run; real `systemd-run` against your user manager; how your Plasma launches terminals; whether your `config.fish` calls `attach_shell_to_unique_cgroup`; whether your lavd build adds `cgroup_set_weight`. What *was* run: fish 3.7 and bash tests against fake sysfs/cgroupfs/roots (`tests/run_all.sh`, 107 checks), shellcheck on the scriptlet, a dry run of `package()`, and byte-level checks of all checksums.

## 6. Upgrade checklist

1. In the repo: replace the directory with this one; delete `linux-cgroup-always-fish.install` and `cgterm-autoprofile-init.fish` (both gone from v1).
2. `makepkg -si`, then log out and back in.
3. `systemctl --failed` should no longer list `set-owner-cgroup-procs-0`.
4. In a new Konsole: `cgterm_doctor`. Expected: cgroup ends in `shell-<pid>.scope`, `user manager` lists `cpuset … io`, slices show 200/100/50, P-cores `0-15`. If the verdict says `skip: …`, the reason is printed (`CGTERM_DEBUG=1` shows it at startup).
5. `journalctl --user -b | grep systemd-run` should now show one `Started [systemd-run] /usr/bin/fish.` per terminal.
