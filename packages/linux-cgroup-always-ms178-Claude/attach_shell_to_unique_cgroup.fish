# linux-cgroup-always-ms178 v2 -- per-terminal cgroup scopes for fish
# Install to: /usr/share/fish/vendor_functions.d/attach_shell_to_unique_cgroup.fish
#
# Usage: put this near the TOP of ~/.config/fish/config.fish
#     attach_shell_to_unique_cgroup
# Calling it (even when it decides to do nothing) loads this file and with it
# all cgterm_* helpers below.
#
# Environment knobs (set them BEFORE the call):
#     CGTERM_DISABLE=1           never attach
#     CGTERM_DEBUG=1             print on stderr why a shell was / was not attached
#     CGTERM_DEFAULT_CPUS=...    all | performance | <cpu list>
#                                (default: all -- every thread of the CPU, builds included)
#     CGTERM_EXTRA_TERMINALS=..  comma list of extra /proc/PID/comm names to accept as terminals
#
# Run `cgterm_doctor` in any shell to see exactly what applies and what does not.

# -- Internal helpers ---------------------------------------------------------

function __cgterm_cgroup_path
    # cgroup-v2 path of this shell, without the leading slash.
    string match --regex --groups-only -- '^0::/?(.*)$' </proc/$fish_pid/cgroup
end

function __cgterm_online_cpus
    test -r /sys/devices/system/cpu/online; or return 1
    read -l online </sys/devices/system/cpu/online; or return 1
    # echo(): `string trim` returns 1 when there was nothing to trim.
    echo (string trim -- $online)
end

function __cgterm_online_nodes
    # NUMA may be disabled in the kernel config: fall back to node 0.
    if test -r /sys/devices/system/node/online
        read -l nodes </sys/devices/system/node/online; and begin
            echo (string trim -- $nodes)
            return 0
        end
    end
    echo 0
end

function __cgterm_valid_cpulist
    string match --quiet --regex -- '^[0-9]+(-[0-9]+)?(,[0-9]+(-[0-9]+)?)*$' "$argv[1]"
end

function __cgterm_default_cpus
    set -l want "$CGTERM_DEFAULT_CPUS"
    test -n "$want"; or set want all
    switch "$want"
        case all
            __cgterm_online_cpus
        case performance
            if __cgterm_valid_cpulist "$CGTERM_PERFORMANCE_CPUS"
                echo $CGTERM_PERFORMANCE_CPUS
            else
                __cgterm_online_cpus
            end
        case '*'
            if __cgterm_valid_cpulist "$want"
                echo $want
            else
                __cgterm_online_cpus
            end
    end
end

function __cgterm_set_build_affinity_env
    # P+E cores for heavy build tools (make/ninja/clang/rustc).
    if __cgterm_valid_cpulist "$CGTERM_PERFORMANCE_CPUS"; and __cgterm_valid_cpulist "$CGTERM_POWERSAVE_CPUS"
        set -gx CGTERM_BUILD_CPUS "$CGTERM_PERFORMANCE_CPUS,$CGTERM_POWERSAVE_CPUS"
    else
        set -gx CGTERM_BUILD_CPUS (__cgterm_online_cpus)
    end
end

function __cgterm_is_terminal --argument-names comm
    switch "$comm"
        # Terminal emulators / multiplexers / remote logins.
        # ghostty is deliberately absent: its "linux-cgroup = always" option
        # already isolates every surface (add it via CGTERM_EXTRA_TERMINALS if you
        # really want a second scope).  wezterm's process is "wezterm-gui".
        case alacritty foot kitty konsole qterminal yakuake wezterm-gui screen SCREEN tmux "tmux: server" sshd sshd-session
            return 0
    end
    contains -- "$comm" (string split , -- "$CGTERM_EXTRA_TERMINALS")
end

function __cgterm_attach_verdict
    # Prints "attach" or "skip: <reason>".  Always returns 0.
    status --is-interactive; or begin
        echo "skip: not an interactive shell"
        return 0
    end
    if test "$CGTERM_DISABLE" = 1
        echo "skip: CGTERM_DISABLE=1"
        return 0
    end
    command -q systemd-run; or begin
        echo "skip: systemd-run not found"
        return 0
    end
    # systemd-run --user needs the user bus.  Check up front: after `exec` a
    # failing systemd-run would kill the terminal tab.
    if test -z "$DBUS_SESSION_BUS_ADDRESS"
        if not test -n "$XDG_RUNTIME_DIR" -a -S "$XDG_RUNTIME_DIR/bus"
            echo "skip: no systemd user bus (XDG_RUNTIME_DIR/bus missing)"
            return 0
        end
    end
    # Re-entry guard: `exec systemd-run --scope` keeps our PID, so the freshly
    # exec'd fish lives in shell-<its own PID>.scope.  A shell that merely
    # INHERITED another shell's scope (tmux pane, nested terminal) has a
    # different PID and still gets its own scope.  (v0.2 bailed out on any
    # $INVOCATION_ID, which also disabled the feature for terminals that are
    # themselves started as systemd services, e.g. by Plasma.)
    set -l cpath (__cgterm_cgroup_path)
    if string match --quiet --regex -- "(^|/)shell-$fish_pid\\.scope\$" "$cpath"
        echo "skip: already running in its own scope (shell-$fish_pid.scope)"
        return 0
    end
    set -l ppid (string match --regex --groups-only -- '^PPid:\s*([0-9]+)' </proc/$fish_pid/status)
    if test -z "$ppid"; or not test -r /proc/$ppid/comm
        echo "skip: cannot determine parent process"
        return 0
    end
    read -l comm </proc/$ppid/comm
    if not __cgterm_is_terminal "$comm"
        echo "skip: parent '$comm' is not a known terminal (CGTERM_EXTRA_TERMINALS=$comm to allow)"
        return 0
    end
    echo attach
end

function __cgterm_file --argument-names name
    # Path of a cgroup interface file of this shell's cgroup, or fail with a hint.
    set -l cpath (__cgterm_cgroup_path); or return 1
    set -l f "/sys/fs/cgroup/$cpath/$name"
    if not test -e "$f"
        echo "cgterm: $name is not available in /$cpath (controller not delegated, or shell not attached) - run cgterm_doctor" >&2
        return 1
    end
    echo $f
end

function __cgterm_write --argument-names value file
    echo $value >$file 2>/dev/null; or begin
        echo "cgterm: cannot write '$value' to $file (invalid value or not permitted)" >&2
        return 1
    end
end

function __cgterm_scx_note
    # cpu.weight under sched_ext only works if the BPF scheduler implements
    # ops.cgroup_set_weight (upstream scx_lavd does not).
    set -q __cgterm_scx_noted; and return 0
    test -r /sys/kernel/sched_ext/state; or return 0
    read -l state </sys/kernel/sched_ext/state
    test "$state" = enabled; or return 0
    set -l ops "?"
    test -r /sys/kernel/sched_ext/root/ops; and read ops </sys/kernel/sched_ext/root/ops
    echo "cgterm: sched_ext scheduler '$ops' is active - cpu.weight only has an effect if it implements ops.cgroup_set_weight (cpuset and io.weight are unaffected)" >&2
    set -g __cgterm_scx_noted 1
end

# -- Main entry point ---------------------------------------------------------

function attach_shell_to_unique_cgroup
    set -l verdict (__cgterm_attach_verdict)
    if test "$verdict" != attach
        test "$CGTERM_DEBUG" = 1; and echo "cgterm: $verdict" >&2
        return 0
    end

    set -l allowed (__cgterm_default_cpus); or return 0
    __cgterm_set_build_affinity_env

    # Keep login-shell semantics across the exec.
    set -l fish_args
    status is-login; and set -a fish_args --login

    # Scope properties (all valid for transient scopes, systemd 262):
    #   Delegate=yes        rootless containers / nested tools may create sub-cgroups
    #   CPUWeight=100       forces the cpu controller on, so cpu.weight exists
    #   IOAccounting=yes    forces the io controller on, so io.weight exists
    #   AllowedCPUs         default affinity (see CGTERM_DEFAULT_CPUS); also forces the
    #                       cpuset controller on, so cpuset.cpus exists
    #   OOMPolicy=continue  a kernel OOM kill of one process (a compiler) must never
    #                       take the whole terminal scope down (this is already the
    #                       default for Delegate=yes units; stated for clarity)
    #   --slice             all terminals live in app-terminals.slice (one group to tune)
    # CPUAccounting= was removed: deprecated since systemd 25x (always available).
    # --collect: never leave a failed shell-N.scope behind (a stale name would
    # make the next shell with a recycled PID fail to start).
    test "$CGTERM_DEBUG" = 1; and echo "cgterm: attaching shell-$fish_pid.scope (AllowedCPUs=$allowed)" >&2
    exec systemd-run -q --user --scope --collect --unit="shell-$fish_pid" \
        --slice=app-terminals.slice \
        -p Delegate=yes \
        -p OOMPolicy=continue \
        -p CPUWeight=100 \
        -p IOAccounting=yes \
        -p MemoryAccounting=yes \
        -p TasksAccounting=yes \
        -p AllowedCPUs="$allowed" \
        -- (status fish-path) $fish_args
end

# -- Interactive cgroup commands ----------------------------------------------

function cgterm_cpus
    # cgterm_cpus                 show the cpuset of this shell
    # cgterm_cpus all|performance|powersave|<list>
    set -l f (__cgterm_file cpuset.cpus); or return 1
    set -l arg $argv[1]
    if test -z "$arg"
        read -l cpus <$f
        if test -z "$cpus"; and test -r (path dirname $f)/cpuset.cpus.effective
            read cpus <(path dirname $f)/cpuset.cpus.effective
        end
        echo $cpus
        return 0
    end
    switch $arg
        case all
            __cgterm_write (__cgterm_online_cpus) $f
        case performance
            if not __cgterm_valid_cpulist "$CGTERM_PERFORMANCE_CPUS"
                echo "cgterm: CGTERM_PERFORMANCE_CPUS undefined (no hybrid CPU detected?) - run cgterm_doctor" >&2
                return 1
            end
            __cgterm_write $CGTERM_PERFORMANCE_CPUS $f
        case powersave
            if not __cgterm_valid_cpulist "$CGTERM_POWERSAVE_CPUS"
                echo "cgterm: CGTERM_POWERSAVE_CPUS undefined (no hybrid CPU detected?) - run cgterm_doctor" >&2
                return 1
            end
            __cgterm_write $CGTERM_POWERSAVE_CPUS $f
        case '*'
            __cgterm_write $arg $f
    end
end

function cgterm_memnodes
    set -l f (__cgterm_file cpuset.mems); or return 1
    set -l arg $argv[1]
    if test -z "$arg"
        read -l nodes <$f
        if test -z "$nodes"; and test -r (path dirname $f)/cpuset.mems.effective
            read nodes <(path dirname $f)/cpuset.mems.effective
        end
        echo $nodes
        return 0
    end
    if test "$arg" = all
        __cgterm_write (__cgterm_online_nodes) $f
    else
        __cgterm_write $arg $f
    end
end

function cgterm_weight
    # cpu.weight, 1..10000 (default 100)
    set -l f (__cgterm_file cpu.weight); or return 1
    set -l arg $argv[1]
    if test -z "$arg"
        read -l w <$f; and echo $w
        return 0
    end
    if not string match --quiet --regex -- '^[0-9]+$' "$arg"; or test "$arg" -lt 1 -o "$arg" -gt 10000
        echo "cgterm: weight must be an integer 1-10000" >&2
        return 1
    end
    __cgterm_write $arg $f; or return 1
    __cgterm_scx_note
end

function cgterm_ioweight
    # io.weight, 1..10000 (default 100)
    set -l f (__cgterm_file io.weight); or return 1
    set -l arg $argv[1]
    if test -z "$arg"
        read -l raw <$f
        echo (string replace --regex -- '^default\s+' '' $raw)
        return 0
    end
    if not string match --quiet --regex -- '^[0-9]+$' "$arg"; or test "$arg" -lt 1 -o "$arg" -gt 10000
        echo "cgterm: weight must be an integer 1-10000" >&2
        return 1
    end
    __cgterm_write $arg $f
end

# -- Convenience mode switchers -----------------------------------------------

function cgterm_build
    # All cores, neutral weights.  Use before make -j, ninja, cargo build.
    cgterm_cpus all; or return 1
    cgterm_weight 100
    cgterm_ioweight 100
    echo "build mode: all CPUs ("(cgterm_cpus)"), weight 100/100"
end

function cgterm_game
    # P-cores only, raised weights.
    if not __cgterm_valid_cpulist "$CGTERM_PERFORMANCE_CPUS"
        echo "cgterm: no P-core profile (CGTERM_PERFORMANCE_CPUS undefined) - run cgterm_doctor" >&2
        return 1
    end
    cgterm_cpus performance; or return 1
    cgterm_weight 300
    cgterm_ioweight 300
    echo "game mode: P-cores ($CGTERM_PERFORMANCE_CPUS), weight 300/300"
end

function cgterm_default
    # Restore the state attach_shell_to_unique_cgroup created.
    set -l target (__cgterm_default_cpus); or return 1
    cgterm_cpus $target; or return 1
    cgterm_weight 100
    cgterm_ioweight 100
    echo "default mode: CPUs $target, weight 100/100"
end

function cgterm_run
    # cgterm_run [-g|-b|-a] [-w WEIGHT] [--] COMMAND [ARGS...]
    # Run ONE command in its own transient scope (sibling of your shell scope in
    # app-terminals.slice); the shell itself stays untouched.
    #   -a  all cores, weight 100 (default)   e.g.  cgterm_run -- make -j(nproc)
    #   -g  game: P-cores only, weight 300    e.g.  cgterm_run -g steam
    #   -b  background: E-cores only, weight 25   e.g.  cgterm_run -b makepkg -s
    #   -w  override the weight (1..10000)
    argparse --stop-nonopt g/game b/background a/all 'w/weight=' -- $argv; or return 2
    if test (count $argv) -eq 0
        echo "usage: cgterm_run [-g|-b|-a] [-w WEIGHT] [--] COMMAND [ARGS...]" >&2
        return 2
    end
    command -q systemd-run; or begin
        echo "cgterm: systemd-run not found" >&2
        return 1
    end
    set -l cpus (__cgterm_online_cpus); or return 1
    set -l weight 100
    if set -q _flag_game
        if not __cgterm_valid_cpulist "$CGTERM_PERFORMANCE_CPUS"
            echo "cgterm: no P-core profile (CGTERM_PERFORMANCE_CPUS undefined) - run cgterm_doctor" >&2
            return 1
        end
        set cpus $CGTERM_PERFORMANCE_CPUS
        set weight 300
    else if set -q _flag_background
        if not __cgterm_valid_cpulist "$CGTERM_POWERSAVE_CPUS"
            echo "cgterm: no E-core profile (CGTERM_POWERSAVE_CPUS undefined) - run cgterm_doctor" >&2
            return 1
        end
        set cpus $CGTERM_POWERSAVE_CPUS
        set weight 25
    end
    if set -q _flag_weight
        if not string match --quiet --regex -- '^[0-9]+$' "$_flag_weight"; or test "$_flag_weight" -lt 1 -o "$_flag_weight" -gt 10000
            echo "cgterm: weight must be an integer 1-10000" >&2
            return 1
        end
        set weight $_flag_weight
    end
    test $weight -ne 100; and __cgterm_scx_note
    systemd-run -q --user --scope --collect --slice=app-terminals.slice \
        -p CPUWeight=$weight -p IOWeight=$weight -p IOAccounting=yes \
        -p AllowedCPUs="$cpus" -- $argv
end

function cgterm_info
    set -l cpath (__cgterm_cgroup_path); or return 1
    set -l root "/sys/fs/cgroup/$cpath"
    echo "cgroup  : /$cpath"
    test -r $root/cpu.weight; and echo "cpu wt  : "(cat $root/cpu.weight)
    test -r $root/io.weight; and echo "io wt   : "(head -n1 $root/io.weight)
    if test -r $root/cpuset.cpus.effective
        echo "cpus    : "(cat $root/cpuset.cpus.effective)
    end
    test -r $root/cpuset.mems.effective; and echo "mems    : "(cat $root/cpuset.mems.effective)
    test -r $root/memory.current; and echo "mem     : "(math -s0 (cat $root/memory.current)" / 1048576")" MiB"
    test -r $root/pids.current; and echo "tasks   : "(cat $root/pids.current)
    if test -r $root/memory.events
        echo "oom_kill: "(string match --regex --groups-only -- '^oom_kill (\d+)' <$root/memory.events)
    end
    set -q CGTERM_PERFORMANCE_CPUS; and echo "P-cores : $CGTERM_PERFORMANCE_CPUS"
    set -q CGTERM_POWERSAVE_CPUS; and echo "E-cores : $CGTERM_POWERSAVE_CPUS"
    set -q CGTERM_BUILD_CPUS; and echo "build   : $CGTERM_BUILD_CPUS"
end

function cgterm_doctor
    # Explain what applies to this shell and what does not.
    set -l cpath (__cgterm_cgroup_path)
    echo "== linux-cgroup-always doctor =="
    echo "shell pid      : $fish_pid"
    echo "cgroup         : /$cpath"
    echo "attach verdict : "(__cgterm_attach_verdict)
    set -l ppid (string match --regex --groups-only -- '^PPid:\s*([0-9]+)' </proc/$fish_pid/status)
    test -r /proc/$ppid/comm; and echo "parent comm    : "(cat /proc/$ppid/comm)
    echo "INVOCATION_ID  : "(test -n "$INVOCATION_ID"; and echo set; or echo unset)" (no longer used as a guard)"
    if test -r /sys/fs/cgroup/$cpath/cgroup.controllers
        echo "controllers    : "(cat /sys/fs/cgroup/$cpath/cgroup.controllers)
    end

    # user manager cgroup and the three slices
    set -l mgr (string replace --regex -- '(user@[0-9]+\.service).*' '$1' $cpath)
    if string match --quiet --regex -- 'user@[0-9]+\.service$' "$mgr"
        set -l mc /sys/fs/cgroup/$mgr/cgroup.controllers
        if test -r $mc
            set -l have (string split ' ' -- (cat $mc))
            echo "user manager   : "(cat $mc)
            for need in cpu cpuset io memory pids
                contains -- $need $have; or echo "  !! '$need' is NOT delegated to the user manager (see 60-linux-cgroup-always-delegate.conf; needs daemon-reload + re-login)"
            end
        end
        for s in app app-terminals session background
            set -l d /sys/fs/cgroup/$mgr/$s.slice
            test "$s" = app-terminals; and set d /sys/fs/cgroup/$mgr/app.slice/app-terminals.slice
            test -d $d; or continue
            set -l cw n/a
            set -l iw n/a
            test -r $d/cpu.weight; and set cw (cat $d/cpu.weight)
            test -r $d/io.weight; and set iw (head -n1 $d/io.weight)
            printf '%-17s: cpu.weight=%s  io.weight=%s\n' $s.slice $cw "$iw"
        end
        echo "  (expected from the package: app 100/100, app-terminals 50/50, session 100/100, background 25/25)"
    end

    # OOM diagnostics (systemd >= 259 exposes OOMKills / ManagedOOMKills)
    if test -r /sys/fs/cgroup/$cpath/memory.events
        echo "oom_kill       : "(string match --regex --groups-only -- '^oom_kill (\d+)' </sys/fs/cgroup/$cpath/memory.events)" (this scope)"
    end
    if command -q systemctl
        set -l oomk (systemctl --user show shell-$fish_pid.scope -p OOMKills -p ManagedOOMKills 2>/dev/null)
        test (count $oomk) -gt 0; and echo "unit OOM props : $oomk"
    end
    # hybrid generator
    set -l gen /run/user/(id -u)/systemd/generator/background.slice.d/60-linux-cgroup-always-hybrid.conf
    if test -r $gen
        echo "startup E-core : "(string match --regex --groups-only -- '^StartupAllowedCPUs=(.*)$' <$gen)" (background.slice, login phase only)"
    else
        echo "startup E-core : not active (non-hybrid CPU, or user manager not reloaded yet)"
    end

    # CPU profile
    echo "P-cores        : "(set -q CGTERM_PERFORMANCE_CPUS; and echo $CGTERM_PERFORMANCE_CPUS; or echo "undefined (not a hybrid CPU, or detection failed)")
    echo "E-cores        : "(set -q CGTERM_POWERSAVE_CPUS; and echo $CGTERM_POWERSAVE_CPUS; or echo undefined)
    echo "default cpus   : "(__cgterm_default_cpus)" (CGTERM_DEFAULT_CPUS=$CGTERM_DEFAULT_CPUS)"

    # scheduler
    if test -r /sys/kernel/sched_ext/state
        read -l st </sys/kernel/sched_ext/state
        set -l ops ""
        test -r /sys/kernel/sched_ext/root/ops; and read ops </sys/kernel/sched_ext/root/ops
        echo "sched_ext      : $st $ops"
        test "$st" = enabled; and echo "  note: cpu.weight is ignored unless that scheduler implements ops.cgroup_set_weight"
    end

    # leftovers of the retired pool feature
    set -l stale (ls /etc/systemd/system 2>/dev/null | string match --regex -- '^set-owner-cgroup-procs-.*\.service$')
    test (count $stale) -gt 0; and echo "stale pool units: $stale  (reinstall/upgrade the package to remove them)"
    return 0
end
