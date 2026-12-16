#!/bin/bash
# Tests for the hybrid user generator and for what package() installs.
P=${P:-$(cd "$(dirname "$0")/.." && pwd)}
T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
pass=0; fail=0
ok(){ if [ "$2" = "$3" ]; then echo "PASS  $1"; pass=$((pass+1)); else echo "FAIL  $1"; echo "      got : [$2]"; echo "      want: [$3]"; fail=$((fail+1)); fi; }
G=$P/linux-cgroup-always-hybrid-generator
mk(){ rm -rf "$T/sys"; mkdir -p "$T/sys/devices"; }
mk; mkdir -p $T/sys/devices/cpu_core $T/sys/devices/cpu_atom; echo 0-15 > $T/sys/devices/cpu_core/cpus; echo 16-27 > $T/sys/devices/cpu_atom/cpus
rm -rf $T/o1; LCA_SYSFS=$T/sys "$G" $T/o1 $T/o1e $T/o1l; ok "14700KF layout -> StartupAllowedCPUs=E-cores" "$(grep ^StartupAllowedCPUs $T/o1/background.slice.d/60-linux-cgroup-always-hybrid.conf)" "StartupAllowedCPUs=16-27"
ok "only the startup variant is generated (no permanent pin)" "$(grep -c '^AllowedCPUs' $T/o1/background.slice.d/60-linux-cgroup-always-hybrid.conf)" "0"
ok "generator writes only into the 'normal' dir" "$(ls $T | grep -c -E '^o1e$|^o1l$')" "0"
mkdir -p $T/sys/devices/cpu_lowpower; echo 28-29 > $T/sys/devices/cpu_lowpower/cpus; rm -rf $T/o2; LCA_SYSFS=$T/sys "$G" $T/o2
ok "LP-E cores appended" "$(grep ^StartupAllowedCPUs $T/o2/background.slice.d/*.conf)" "StartupAllowedCPUs=16-27,28-29"
mk; rm -rf $T/o3; ERR=$(LCA_SYSFS=$T/sys "$G" $T/o3 2>&1); ok "non-hybrid: no output dir" "$(test -e $T/o3 && echo yes || echo no)" "no"; ok "non-hybrid: silent stderr" "${#ERR}" "0"
mk; mkdir -p $T/sys/devices/cpu_core $T/sys/devices/cpu_atom; echo 'x;y' > $T/sys/devices/cpu_core/cpus; echo 16-27 > $T/sys/devices/cpu_atom/cpus; rm -rf $T/o4; LCA_SYSFS=$T/sys "$G" $T/o4
ok "malformed cpu list: nothing written" "$(test -e $T/o4 && echo yes || echo no)" "no"
ok "no argument: exit 0" "$("$G" >/dev/null 2>&1; echo $?)" "0"
# what package() installs
rm -rf $T/src $T/pkg; mkdir -p $T/src $T/pkg; cp "$P"/*.conf "$P"/*.fish "$G" $T/src/
( srcdir=$T/src pkgdir=$T/pkg; source "$P/PKGBUILD"; package )
exp="644 ./usr/lib/systemd/system/user@.service.d/60-linux-cgroup-always-delegate.conf
755 ./usr/lib/systemd/user-generators/linux-cgroup-always-hybrid
644 ./usr/lib/systemd/user/app-terminals.slice.d/60-linux-cgroup-always-app-terminals-slice.conf
644 ./usr/lib/systemd/user/app.slice.d/60-linux-cgroup-always-app-slice.conf
644 ./usr/lib/systemd/user/background.slice.d/60-linux-cgroup-always-background-slice.conf
644 ./usr/lib/systemd/user/session.slice.d/60-linux-cgroup-always-session-slice.conf
644 ./usr/share/fish/vendor_conf.d/30-cgterm-14700kf-profile.fish
644 ./usr/share/fish/vendor_functions.d/attach_shell_to_unique_cgroup.fish
644 ./usr/share/fish/vendor_functions.d/cgterm_autoprofile_by_capacity.fish"
ok "package() installs exactly the expected tree and modes" "$(cd $T/pkg && find . -type f -printf '%m %p\n' | sort -k2)" "$exp"
ok "no file below /etc is installed" "$(cd $T/pkg && find . -path ./etc -o -path './etc/*' | wc -l)" "0"
ok "every drop-in has a [Slice]/[Service] header" "$(grep -L -E '^\[(Slice|Service)\]' $T/pkg/usr/lib/systemd/*/*.d/*.conf | wc -l)" "0"
# keys used in the drop-ins are all valid systemd.resource-control settings (v262 list)
valid='CPUWeight|StartupCPUWeight|IOWeight|StartupIOWeight|ManagedOOMMemoryPressure|ManagedOOMMemoryPressureLimit|ManagedOOMMemoryPressureDurationSec|Delegate|StartupAllowedCPUs'
ok "only known resource-control keys are used" "$(cat $T/pkg/usr/lib/systemd/*/*.d/*.conf | grep -E '^[A-Za-z]+=' | cut -d= -f1 | sort -u | grep -v -E "^($valid)\$" | wc -l)" "0"
ok "weights: nothing above the default is set in slices" "$(grep -h -E '^(CPUWeight|IOWeight)=' $T/pkg/usr/lib/systemd/user/*.slice.d/*.conf | cut -d= -f2 | awk '$1>100' | wc -l)" "0"
echo; echo "passed=$pass failed=$fail"; [ $fail -eq 0 ]
