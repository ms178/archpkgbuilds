# linux-cgroup-always-ms178 -- P/E core auto-detection for fish
# Install to: /usr/share/fish/vendor_functions.d/cgterm_autoprofile_by_capacity.fish
#
# Lives in vendor_functions.d (fish autoload) instead of vendor_conf.d: the
# function is found by NAME the moment 30-cgterm-14700kf-profile.fish calls it,
# so there is no conf.d file-ordering dependency (v0.2 installed the helper as
# "31-" and the caller as "30-", i.e. the caller ran first and never found it).
#
# Sets (exported, global):  CGTERM_PERFORMANCE_CPUS  CGTERM_POWERSAVE_CPUS
# Returns 1 and leaves both variables untouched on non-hybrid CPUs.

# Compact an integer list into range notation:  0 1 2 3 8 9 10  ->  0-3,8-10
function __cgterm_compact_int_list
    set -l nums $argv
    test (count $nums) -gt 0; or return 1
    set nums (printf '%s\n' $nums | sort -n -u)
    set -l ranges
    set -l start $nums[1]
    set -l prev $nums[1]
    for n in $nums[2..-1]
        if test (math "$prev + 1") -eq $n
            set prev $n
        else
            test $start -eq $prev; and set -a ranges $start; or set -a ranges "$start-$prev"
            set start $n
            set prev $n
        end
    end
    test $start -eq $prev; and set -a ranges $start; or set -a ranges "$start-$prev"
    # `string join` returns 1 when it joined nothing (single range): normalise.
    echo (string join , -- $ranges)
end

function cgterm_autoprofile_by_capacity
    set -l list_re '^[0-9]+(-[0-9]+)?(,[0-9]+(-[0-9]+)?)*$'

    # 1) x86 hybrid CPUs (Alder/Raptor/Arrow Lake, ...): the perf PMU sysfs nodes
    #    /sys/devices/cpu_core/cpus (P) and cpu_atom/cpus (E) are the reliable
    #    source.  The kernel's cpu_capacity attribute does NOT exist on x86
    #    (GENERIC_ARCH_TOPOLOGY is only selected by arm/arm64/riscv/...).
    set -l core_f /sys/devices/cpu_core/cpus
    set -l atom_f /sys/devices/cpu_atom/cpus
    if test -r $core_f -a -r $atom_f
        read -l perf < $core_f
        read -l eco < $atom_f
        set -l lp_f /sys/devices/cpu_lowpower/cpus # Meteor Lake and later: LP-E cores
        if test -r $lp_f
            read -l lp < $lp_f
            test -n "$lp"; and set eco "$eco,$lp"
        end
        if string match -qr -- $list_re "$perf"; and string match -qr -- $list_re "$eco"
            set -gx CGTERM_PERFORMANCE_CPUS "$perf"
            set -gx CGTERM_POWERSAVE_CPUS "$eco"
            return 0
        end
    end

    # 2) cpu_capacity (arm64, riscv, other GENERIC_ARCH_TOPOLOGY architectures).
    #    NB: fish has no [0-9] globs, so match cpu* and filter with a regex.
    set -l caps
    set -l maxcap 0
    for cpu_dir in /sys/devices/system/cpu/cpu*
        string match -qr -- '/cpu[0-9]+$' $cpu_dir; or continue
        test -r $cpu_dir/cpu_capacity; or continue
        read -l cap < $cpu_dir/cpu_capacity; or continue
        string match -qr -- '^[0-9]+$' "$cap"; or continue
        set -a caps (string replace -r -- '^.*/cpu' '' $cpu_dir):$cap
        test $cap -gt $maxcap; and set maxcap $cap
    end
    test (count $caps) -gt 0; or return 1

    set -l perf
    set -l eco
    for pair in $caps
        set -l p (string split : -- $pair)
        if test $p[2] -eq $maxcap
            set -a perf $p[1]
        else
            set -a eco $p[1]
        end
    end
    test (count $perf) -gt 0 -a (count $eco) -gt 0; or return 1
    set -gx CGTERM_PERFORMANCE_CPUS (__cgterm_compact_int_list $perf)
    set -gx CGTERM_POWERSAVE_CPUS (__cgterm_compact_int_list $eco)
    return 0
end
