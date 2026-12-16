#!/bin/bash
P=${P:-$(cd "$(dirname "$0")/.." && pwd)}
T=/tmp/t2; rm -rf $T; mkdir -p $T/bin
pass=0; fail=0
ok(){ if [ "$2" = "$3" ]; then echo "PASS  $1"; pass=$((pass+1)); else echo "FAIL  $1"; echo "      got : [$2]"; echo "      want: [$3]"; fail=$((fail+1)); fi; }
has(){ case "$2" in *"$3"*) echo "PASS  $1"; pass=$((pass+1));; *) echo "FAIL  $1"; echo "      got : [$2]"; echo "      want to contain: [$3]"; fail=$((fail+1));; esac; }

# fake sysfs/cgroupfs (test seam: path rewrite in a COPY of the module)
F=$T/fake
CG=$F/sys/fs/cgroup/user.slice/user-1000.slice/user@1000.service/app.slice/shell-4242.scope
mkdir -p $CG $F/sys/devices/system/cpu $F/sys/kernel
echo 0-27 > $F/sys/devices/system/cpu/online
mkdir -p $F/sys/devices/system/node; echo 0 > $F/sys/devices/system/node/online
echo 100 > $CG/cpu.weight; echo "default 100" > $CG/io.weight
echo 0-15 > $CG/cpuset.cpus; echo 0-15 > $CG/cpuset.cpus.effective; echo 0 > $CG/cpuset.mems; echo 0 > $CG/cpuset.mems.effective
echo "cpuset cpu io memory pids" > $CG/cgroup.controllers; echo 123456789 > $CG/memory.current; echo 7 > $CG/pids.current
MGR=$F/sys/fs/cgroup/user.slice/user-1000.slice/user@1000.service
printf "low 0\nhigh 0\nmax 0\noom 0\noom_kill 3\n" > $CG/memory.events
echo "cpuset cpu io memory pids" > $MGR/cgroup.controllers
for s in app:100 session:100 background:25; do n=${s%%:*}; w=${s##*:}; mkdir -p $MGR/$n.slice; echo $w > $MGR/$n.slice/cpu.weight; echo "default $w" > $MGR/$n.slice/io.weight; done
mkdir -p $MGR/app.slice/app-terminals.slice; echo 50 > $MGR/app.slice/app-terminals.slice/cpu.weight; echo "default 50" > $MGR/app.slice/app-terminals.slice/io.weight
sed -e "s#/sys/fs/cgroup#$F/sys/fs/cgroup#g" -e "s#/sys/devices#$F/sys/devices#g" -e "s#/sys/kernel#$F/sys/kernel#g" $P/attach_shell_to_unique_cgroup.fish > $T/main.fish
STUBPATH='function __cgterm_cgroup_path; echo user.slice/user-1000.slice/user@1000.service/app.slice/shell-4242.scope; end'
ifish(){ bash -c 'fish -i -c "$1" 2>&1' _ "$1"; }          # interactive fish
fn(){ bash -c 'fish -c "$1" 2>&1' _ "$1"; }             # non-interactive fish

echo "== attach decision tree =="
ok  "non-interactive -> skip"          "$(fn "source $T/main.fish; __cgterm_attach_verdict")" "skip: not an interactive shell"
ok  "CGTERM_DISABLE=1 -> skip"         "$(CGTERM_DISABLE=1 ifish "source $T/main.fish; __cgterm_attach_verdict")" "skip: CGTERM_DISABLE=1"
has "no user bus -> skip"              "$(env -u DBUS_SESSION_BUS_ADDRESS XDG_RUNTIME_DIR=/nonexistent bash -c 'fish -i -c "$1" 2>&1' _ "source $T/main.fish; __cgterm_attach_verdict")" "skip: no systemd user bus"
export DBUS_SESSION_BUS_ADDRESS=unix:path=/nonexistent/bus
has "already in own scope -> skip"     "$(ifish "source $T/main.fish; function __cgterm_cgroup_path; echo a/b/app.slice/shell-\$fish_pid.scope; end; __cgterm_attach_verdict")" "already running in its own scope"
has "unknown parent (bash) -> skip + hint" "$(ifish "source $T/main.fish; $STUBPATH; __cgterm_attach_verdict")" "parent 'bash' is not a known terminal"
ok  "EXTRA_TERMINALS=bash -> attach"   "$(CGTERM_EXTRA_TERMINALS=foo,bash ifish "source $T/main.fish; $STUBPATH; __cgterm_attach_verdict")" "attach"
ok  "inherited OTHER shell scope (tmux pane) -> attach" "$(CGTERM_EXTRA_TERMINALS=bash ifish "source $T/main.fish; function __cgterm_cgroup_path; echo a/app.slice/shell-1.scope; end; __cgterm_attach_verdict")" "attach"
ok  "INVOCATION_ID set (terminal started as service) -> attach" "$(INVOCATION_ID=abc CGTERM_EXTRA_TERMINALS=bash ifish "source $T/main.fish; $STUBPATH; __cgterm_attach_verdict")" "attach"
ok  "scope-name lookalike not matched (notshell-PID)" "$(CGTERM_EXTRA_TERMINALS=bash ifish "source $T/main.fish; function __cgterm_cgroup_path; echo a/notshell-\$fish_pid.scope; end; __cgterm_attach_verdict")" "attach"
ok  "scope-name prefix of longer pid not matched" "$(CGTERM_EXTRA_TERMINALS=bash ifish "source $T/main.fish; function __cgterm_cgroup_path; echo a/shell-\$fish_pid"0".scope; end; __cgterm_attach_verdict")" "attach"
ok  "ghostty NOT whitelisted by default" "$(fn "source $T/main.fish; __cgterm_is_terminal ghostty; echo rc=\$status")" "rc=1"
ok  "wezterm-gui whitelisted"           "$(fn "source $T/main.fish; __cgterm_is_terminal wezterm-gui; echo rc=\$status")" "rc=0"
ok  "SCREEN whitelisted"                "$(fn "source $T/main.fish; __cgterm_is_terminal SCREEN; echo rc=\$status")" "rc=0"

echo; echo "== exact systemd-run command line (shim) =="
cat > $T/bin/systemd-run <<'EOF'
#!/bin/sh
echo "ARGS: $*"
EOF
chmod +x $T/bin/systemd-run
run_attach(){ env "$@" PATH=$T/bin:$PATH bash -c 'fish -i -c "$1" 2>&1' _ "source $T/main.fish; $STUBPATH; attach_shell_to_unique_cgroup"; }
OUT=$(run_attach CGTERM_EXTRA_TERMINALS=bash CGTERM_PERFORMANCE_CPUS=0-15 CGTERM_POWERSAVE_CPUS=16-27)
has "uses --scope --collect --user"     "$OUT" "-q --user --scope --collect --unit=shell-"
has "v2 default: ALL online CPUs (not P-cores only)" "$OUT" "-p AllowedCPUs=0-27"
has "terminals live in app-terminals.slice" "$OUT" "--slice=app-terminals.slice"
has "OOMPolicy=continue explicit" "$OUT" "-p OOMPolicy=continue"
OUT2=$(run_attach CGTERM_EXTRA_TERMINALS=bash CGTERM_DEFAULT_CPUS=performance CGTERM_PERFORMANCE_CPUS=0-15 CGTERM_POWERSAVE_CPUS=16-27)
has "CGTERM_DEFAULT_CPUS=performance opt-in -> P-cores" "$OUT2" "-p AllowedCPUs=0-15"
has "CPUWeight forces cpu controller"   "$OUT" "-p CPUWeight=100"
has "IOAccounting forces io controller" "$OUT" "-p IOAccounting=yes"
has "no deprecated CPUAccounting"       "$(case "$OUT" in *CPUAccounting*) echo BAD;; *) echo clean;; esac)" "clean"
has "Delegate=yes kept"                 "$OUT" "-p Delegate=yes"
has "runs the fish binary after --"     "$OUT" "-- "
has "non-login: no --login"             "$(case "$OUT" in *--login*) echo BAD;; *) echo clean;; esac)" "clean"
OUT=$(run_attach CGTERM_EXTRA_TERMINALS=bash CGTERM_DEFAULT_CPUS=all CGTERM_PERFORMANCE_CPUS=0-15 CGTERM_POWERSAVE_CPUS=16-27)
has "CGTERM_DEFAULT_CPUS=all -> all online (0-27)" "$OUT" "-p AllowedCPUs=0-27"
OUT=$(run_attach CGTERM_EXTRA_TERMINALS=bash CGTERM_DEFAULT_CPUS=2-3)
has "CGTERM_DEFAULT_CPUS=<list>"        "$OUT" "-p AllowedCPUs=2-3"
OUT=$(run_attach CGTERM_EXTRA_TERMINALS=bash)
has "no profile -> all online CPUs"     "$OUT" "-p AllowedCPUs=0-27"
OUT=$(env CGTERM_EXTRA_TERMINALS=bash PATH=$T/bin:$PATH bash -c 'fish -l -i -c "$1" 2>&1' _ "source $T/main.fish; $STUBPATH; attach_shell_to_unique_cgroup")
has "login shell keeps --login"         "$OUT" "--login"
OUT=$(run_attach CGTERM_EXTRA_TERMINALS=bash CGTERM_DEBUG=1 CGTERM_PERFORMANCE_CPUS=0-15)
has "CGTERM_DEBUG explains"             "$OUT" "cgterm: attaching shell-"
OUT=$(run_attach CGTERM_DEBUG=1)
has "CGTERM_DEBUG explains skip"        "$OUT" "cgterm: skip: parent"

echo; echo "== cgterm_* against a fake cgroup tree =="
H="source $T/main.fish; $STUBPATH;"
ok  "cgterm_cpus (read)"                "$(fn "$H cgterm_cpus")" "0-15"
ok  "cgterm_cpus all"                   "$(fn "$H cgterm_cpus all; cgterm_cpus")" "0-27"
ok  "cgterm_cpus <list>"                "$(fn "$H cgterm_cpus 4-7,20; cgterm_cpus")" "4-7,20"
ok  "cgterm_cpus performance"           "$(CGTERM_PERFORMANCE_CPUS=0-15 fn "$H cgterm_cpus performance; cgterm_cpus")" "0-15"
has "cgterm_cpus performance w/o profile errors" "$(env -u CGTERM_PERFORMANCE_CPUS bash -c 'fish -c "$1" 2>&1' _ "$H cgterm_cpus performance")" "CGTERM_PERFORMANCE_CPUS undefined"
ok  "cgterm_cpus powersave"             "$(CGTERM_POWERSAVE_CPUS=16-27 fn "$H cgterm_cpus powersave; cgterm_cpus")" "16-27"
ok  "cgterm_memnodes all"               "$(fn "$H cgterm_memnodes all; cgterm_memnodes")" "0"
ok  "cgterm_weight (read)"              "$(fn "$H cgterm_weight")" "100"
ok  "cgterm_weight 300"                 "$(fn "$H cgterm_weight 300; cgterm_weight")" "300"
has "cgterm_weight rejects 0"           "$(fn "$H cgterm_weight 0")" "integer 1-10000"
has "cgterm_weight rejects abc"         "$(fn "$H cgterm_weight abc")" "integer 1-10000"
has "cgterm_weight rejects 10001"       "$(fn "$H cgterm_weight 10001")" "integer 1-10000"
ok  "cgterm_ioweight (read strips 'default ')" "$(fn "$H cgterm_ioweight")" "100"
ok  "cgterm_ioweight 250"               "$(fn "$H cgterm_ioweight 250; cat $CG/io.weight")" "250"
has "missing controller file -> helpful error" "$(fn "$H rm $CG/io.weight; cgterm_ioweight")" "io.weight is not available"
echo "default 100" > $CG/io.weight
OUT=$(CGTERM_PERFORMANCE_CPUS=0-15 CGTERM_POWERSAVE_CPUS=16-27 fn "$H cgterm_game")
has "cgterm_game message"               "$OUT" "game mode: P-cores (0-15), weight 300/300"
ok  "cgterm_game applied cpus"          "$(cat $CG/cpuset.cpus)" "0-15"
ok  "cgterm_game applied cpu.weight"    "$(cat $CG/cpu.weight)" "300"
OUT=$(fn "$H cgterm_build")
has "cgterm_build message"              "$OUT" "build mode: all CPUs (0-27), weight 100/100"
OUT=$(CGTERM_PERFORMANCE_CPUS=0-15 fn "$H cgterm_default")
has "cgterm_default restores ALL cpus (v2 default)" "$OUT" "default mode: CPUs 0-27, weight 100/100"
OUT=$(CGTERM_DEFAULT_CPUS=performance CGTERM_PERFORMANCE_CPUS=0-15 fn "$H cgterm_default")
has "cgterm_default honours CGTERM_DEFAULT_CPUS=performance" "$OUT" "default mode: CPUs 0-15, weight 100/100"
OUT=$(CGTERM_PERFORMANCE_CPUS=0-15 CGTERM_POWERSAVE_CPUS=16-27 fn "$H cgterm_info")
has "cgterm_info cpu wt"                "$OUT" "cpu wt  : 100"
has "cgterm_info memory in MiB (integer)" "$OUT" "mem     : 117 MiB"
has "cgterm_info tasks"                 "$OUT" "tasks   : 7"
has "cgterm_info oom_kill"              "$OUT" "oom_kill: 3"
OUT=$(CGTERM_PERFORMANCE_CPUS=0-15 fn "$H cgterm_doctor")
has "doctor: app.slice weights shown"   "$OUT" "app.slice        : cpu.weight=100  io.weight=default 100"
has "doctor: app-terminals weights shown" "$OUT" "app-terminals.slice: cpu.weight=50  io.weight=default 50"
has "doctor: oom_kill of this scope"    "$OUT" "oom_kill       : 3 (this scope)"
has "doctor: generator state line"      "$OUT" "startup E-core :"
has "doctor: background weights"        "$OUT" "background.slice : cpu.weight=25  io.weight=default 25"
echo "cpu cpuset io memory" > $MGR/cgroup.controllers; echo "pids missing test" >/dev/null
echo "cpu memory pids" > $MGR/cgroup.controllers
OUT=$(fn "$H cgterm_doctor")
has "doctor: flags undelegated cpuset"  "$OUT" "'cpuset' is NOT delegated"
has "doctor: flags undelegated io"      "$OUT" "'io' is NOT delegated"
echo "enabled" > $F/sys/kernel/sched_ext_state_tmp 2>/dev/null; mkdir -p $F/sys/kernel/sched_ext/root; echo enabled > $F/sys/kernel/sched_ext/state; echo lavd_1.1.5 > $F/sys/kernel/sched_ext/root/ops
OUT=$(fn "$H cgterm_weight 150")
has "sched_ext note on weight change"   "$OUT" "sched_ext scheduler 'lavd_1.1.5' is active"
OUT=$(fn "$H cgterm_weight 150; cgterm_weight 160")
ok  "sched_ext note shown only once"    "$(echo "$OUT" | grep -c 'sched_ext scheduler')" "1"

echo; echo "== cgterm_run (shim) =="
runit(){ env CGTERM_PERFORMANCE_CPUS=0-15 CGTERM_POWERSAVE_CPUS=16-27 PATH=$T/bin:$PATH bash -c 'fish -c "$1" 2>&1' _ "source $T/main.fish; $1"; }
OUT=$(runit 'cgterm_run -g steam')
has "run -g: P-cores, weight 300, own scope in app-terminals" "$OUT" "--slice=app-terminals.slice -p CPUWeight=300 -p IOWeight=300 -p IOAccounting=yes -p AllowedCPUs=0-15 -- steam"
OUT=$(runit 'cgterm_run -b makepkg -s')
has "run -b: E-cores, weight 25" "$OUT" "-p CPUWeight=25 -p IOWeight=25 -p IOAccounting=yes -p AllowedCPUs=16-27 -- makepkg -s"
OUT=$(runit 'cgterm_run -w 7 -- true')
has "run -w: custom weight, all cores" "$OUT" "-p CPUWeight=7 -p IOWeight=7"
has "run: command flags are not eaten" "$(runit 'cgterm_run -g gcc -O2 -g x.c')" "-- gcc -O2 -g x.c"
has "run: bad weight rejected" "$(runit 'cgterm_run -w 0 true')" "integer 1-10000"
has "run: usage" "$(runit 'cgterm_run')" "usage: cgterm_run"
has "run -g without profile errors" "$(env -u CGTERM_PERFORMANCE_CPUS PATH=$T/bin:$PATH bash -c 'fish -c "$1" 2>&1' _ "source $T/main.fish; cgterm_run -g x")" "no P-core profile"

echo; echo "passed=$pass failed=$fail"
[ $fail -eq 0 ]
