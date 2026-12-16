#!/bin/bash
# Unit tests for cgterm_autoprofile_by_capacity against fake sysfs trees.
P=${P:-$(cd "$(dirname "$0")/.." && pwd)}
T=$(mktemp -d); trap 'rm -rf "$T"' EXIT
pass=0; fail=0
ok(){ if [ "$2" = "$3" ]; then echo "PASS  $1"; pass=$((pass+1)); else echo "FAIL  $1   got=[$2] want=[$3]"; fail=$((fail+1)); fi; }
run(){ fish -c "source $P/cgterm_autoprofile_by_capacity.fish; $1" 2>&1; }
ok "compact: 0 1 2 3 8 9 10"  "$(run '__cgterm_compact_int_list 0 1 2 3 8 9 10')" "0-3,8-10"
ok "compact: single element"  "$(run '__cgterm_compact_int_list 5')" "5"
ok "compact: unsorted+dupes"  "$(run '__cgterm_compact_int_list 9 1 2 2 0 10')" "0-2,9-10"
ok "compact: single range rc=0 (string join returns 1)" "$(run '__cgterm_compact_int_list 4 5 6 >/dev/null; echo $status')" "0"
ok "compact: empty -> rc1"    "$(run '__cgterm_compact_int_list; echo rc=$status')" "rc=1"
mk(){ rm -rf "$1"; mkdir -p "$1/devices/system/cpu"; }
seam(){ sed "s#/sys/devices#$1/devices#g" "$P/cgterm_autoprofile_by_capacity.fish" > "$1/ap.fish"; }
go(){ fish -c "source $1/ap.fish; cgterm_autoprofile_by_capacity; echo rc=\$status P=\$CGTERM_PERFORMANCE_CPUS E=\$CGTERM_POWERSAVE_CPUS"; }
mk $T/A; mkdir -p $T/A/devices/cpu_core $T/A/devices/cpu_atom; echo 0-15 > $T/A/devices/cpu_core/cpus; echo 16-27 > $T/A/devices/cpu_atom/cpus; seam $T/A
ok "Intel hybrid via PMU (i7-14700KF shape)" "$(go $T/A)" "rc=0 P=0-15 E=16-27"
mkdir -p $T/A/devices/cpu_lowpower; echo 28-29 > $T/A/devices/cpu_lowpower/cpus
ok "LP-E cores merged into E list" "$(go $T/A | sed 's/.*E=//')" "16-27,28-29"
mk $T/B; for i in 0 1 2 3; do mkdir -p $T/B/devices/system/cpu/cpu$i; echo 1024 > $T/B/devices/system/cpu/cpu$i/cpu_capacity; done
for i in 4 5 6; do mkdir -p $T/B/devices/system/cpu/cpu$i; echo 512 > $T/B/devices/system/cpu/cpu$i/cpu_capacity; done
mkdir -p $T/B/devices/system/cpu/cpufreq $T/B/devices/system/cpu/cpuidle; seam $T/B
ok "cpu_capacity (arm64/riscv style); cpufreq/cpuidle ignored" "$(go $T/B)" "rc=0 P=0-3 E=4-6"
mk $T/C; for i in 0 1 2 3; do mkdir -p $T/C/devices/system/cpu/cpu$i; echo 1024 > $T/C/devices/system/cpu/cpu$i/cpu_capacity; done; seam $T/C
ok "non-hybrid (equal capacity) -> rc1" "$(go $T/C | cut -d' ' -f1)" "rc=1"
mk $T/D; mkdir -p $T/D/devices/system/cpu/cpu0; seam $T/D
ok "plain x86, no PMU, no capacity -> rc1" "$(go $T/D | cut -d' ' -f1)" "rc=1"
mk $T/E; mkdir -p $T/E/devices/cpu_core $T/E/devices/cpu_atom; echo 'garbage;rm' > $T/E/devices/cpu_core/cpus; echo 16-27 > $T/E/devices/cpu_atom/cpus; seam $T/E
ok "malformed list is never exported" "$(fish -c "source $T/E/ap.fish; cgterm_autoprofile_by_capacity; echo rc=\$status exported=(set -q CGTERM_PERFORMANCE_CPUS; and echo yes; or echo no)")" "rc=1 exported=no"
echo; echo "passed=$pass failed=$fail"; [ $fail -eq 0 ]
