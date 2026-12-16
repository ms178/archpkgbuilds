#!/bin/bash
P=${P:-$(cd "$(dirname "$0")/.." && pwd)}
T=/tmp/t3; rm -rf $T; mkdir -p $T
pass=0; fail=0
ok(){ if [ "$2" = "$3" ]; then echo "PASS  $1"; pass=$((pass+1)); else echo "FAIL  $1"; echo "      got : [$2]"; echo "      want: [$3]"; fail=$((fail+1)); fi; }
has(){ case "$2" in *"$3"*) echo "PASS  $1"; pass=$((pass+1));; *) echo "FAIL  $1"; echo "      got : [$2]"; echo "      want to contain: [$3]"; fail=$((fail+1));; esac; }
hasnt(){ case "$2" in *"$3"*) echo "FAIL  $1"; echo "      unexpected: [$3] in [$2]"; fail=$((fail+1));; *) echo "PASS  $1"; pass=$((pass+1));; esac; }

echo "== conf.d profile flow (installed layout from PKGBUILD package(), fake hybrid sysfs) =="
# build the installed tree exactly the way PKGBUILD does
rm -rf $T/inst; mkdir -p $T/src $T/inst; cp $P/*.conf $P/*.fish $T/src/
( cd $T && srcdir=$T/src pkgdir=$T/inst; source $P/PKGBUILD; package ) 
X=$T/inst/usr/share
# fake sysfs for the autoprofile function (path-rewrite seam on the COPY only)
FS=$T/fakesys; mkdir -p $FS/devices/cpu_core $FS/devices/cpu_atom; echo 0-15 > $FS/devices/cpu_core/cpus; echo 16-27 > $FS/devices/cpu_atom/cpus
sed "s#/sys/devices#$FS/devices#g" $P/cgterm_autoprofile_by_capacity.fish > $X/fish/vendor_functions.d/cgterm_autoprofile_by_capacity.fish
runfish(){ HOME=$1 XDG_DATA_DIRS=$X bash -c 'fish -i -c "$1" 2>&1' _ "$2"; }
H1=$T/home1; mkdir -p $H1
ok  "1st interactive start exports P-cores" "$(runfish $H1 'echo $CGTERM_PERFORMANCE_CPUS')" "0-15"
ok  "1st interactive start exports E-cores" "$(runfish $H1 'echo $CGTERM_POWERSAVE_CPUS')" "16-27"
ok  "profile file written"                  "$(test -s $H1/.config/fish/conf.d/cgterm-local-profile.fish && echo yes)" "yes"
has "profile file content is loadable"      "$(cat $H1/.config/fish/conf.d/cgterm-local-profile.fish)" "set -gx CGTERM_PERFORMANCE_CPUS 0-15"
M1=$(stat -c %Y $H1/.config/fish/conf.d/cgterm-local-profile.fish); sleep 1
echo 0-7 > $FS/devices/cpu_core/cpus     # hardware "changes": saved profile must win, no rewrite
ok  "2nd start uses saved profile (no re-detect)" "$(runfish $H1 'echo $CGTERM_PERFORMANCE_CPUS')" "0-15"
ok  "profile file not rewritten"            "$(stat -c %Y $H1/.config/fish/conf.d/cgterm-local-profile.fish)" "$M1"
echo 0-15 > $FS/devices/cpu_core/cpus
H2=$T/home2; mkdir -p $H2
ok  "non-interactive shell: nothing happens" "$(HOME=$H2 XDG_DATA_DIRS=$X fish -c 'set -q CGTERM_PERFORMANCE_CPUS; and echo set; or echo unset' 2>&1)" "unset"
ok  "non-interactive shell: no file written" "$(test -e $H2/.config/fish/conf.d/cgterm-local-profile.fish && echo written || echo none)" "none"
# non-hybrid machine
rm -rf $FS/devices/cpu_core $FS/devices/cpu_atom
H3=$T/home3; mkdir -p $H3
OUT=$(runfish $H3 'echo "[$CGTERM_PERFORMANCE_CPUS]"')
ok  "non-hybrid: silent, vars unset, no errors" "$OUT" "[]"
ok  "non-hybrid: no profile file"           "$(test -e $H3/.config/fish/conf.d/cgterm-local-profile.fish && echo written || echo none)" "none"
# unwritable HOME must not produce errors
mkdir -p $FS/devices/cpu_core $FS/devices/cpu_atom; echo 0-15 > $FS/devices/cpu_core/cpus; echo 16-27 > $FS/devices/cpu_atom/cpus
H4=$T/ro-home; mkdir -p $H4; chmod 555 $H4
if [ "$(id -u)" = 0 ]; then echo "SKIP  unwritable HOME (running as root, chmod has no effect)"; else
  OUT=$(runfish $H4 'echo ok'); ok "unwritable HOME: no error output" "$OUT" "ok"; fi
# the user can pre-define the profile themselves
H5=$T/home5; mkdir -p $H5/.config/fish/conf.d; echo 'set -gx CGTERM_PERFORMANCE_CPUS 0-7
set -gx CGTERM_POWERSAVE_CPUS 8-27' > $H5/.config/fish/conf.d/cgterm-local-profile.fish
ok  "user-edited profile is respected"      "$(runfish $H5 'echo $CGTERM_PERFORMANCE_CPUS')" "0-7"

echo; echo "== .install: migration against a scratch root (LCA_ROOT) =="
mkroot(){ R=$1; rm -rf $R; mkdir -p $R/etc/systemd/system/sysinit.target.wants $R/etc/systemd/system/set-owner-cgroup-procs-0.service.d $R/etc/systemd/user $R/usr/lib/systemd/user/app.slice.d
  for u in 0 1000; do cat > $R/etc/systemd/system/set-owner-cgroup-procs-$u.service <<EOF
[Unit]
Description=Set ownership to user for the common ancestor cgroup.procs
[Service]
Type=oneshot
ExecStart=/usr/bin/chown $u /sys/fs/cgroup/user.slice/user-$u.slice/cgroup.procs
[Install]
WantedBy=sysinit.target
EOF
    ln -s ../set-owner-cgroup-procs-$u.service $R/etc/systemd/system/sysinit.target.wants/set-owner-cgroup-procs-$u.service; done
  printf '[Service]\nStartLimitIntervalSec=0\n' > $R/etc/systemd/system/set-owner-cgroup-procs-0.service.d/override.conf
  # an unrelated unit with a similar name that must survive
  printf '[Unit]\nDescription=Somebody elses thing\n' > $R/etc/systemd/system/set-owner-cgroup-procs-custom.service
  # historical drop-ins
  mkdir -p $R/etc/systemd/system/user-.slice.d $R/etc/systemd/system/user@.service.d $R/etc/systemd/system/user-1000.slice.d $R/etc/systemd/user/dmemcg-booster-user.service.d
  for f in system/user-.slice.d/98-linux-cgroup-always.conf system/user@.service.d/99-linux-cgroup-always.conf system/user-1000.slice.d/98-linux-cgroup-always.conf user/dmemcg-booster-user.service.d/98-linux-cgroup-always.conf; do echo "[X]" > $R/etc/systemd/$f; done
  echo "[Service]" > $R/etc/systemd/system/user@.service.d/50-mine.conf       # admin file must survive
  # unrelated persistent set-property overrides must survive (v0.2 wiped them)
  mkdir -p $R/etc/systemd/system.control/user@.service.d $R/etc/systemd/user.control/app.slice.d
  echo "[Service]" > $R/etc/systemd/system.control/user@.service.d/50-TasksMax.conf; echo "[Slice]" > $R/etc/systemd/user.control/app.slice.d/50-MemoryHigh.conf
  # packaged (new) drop-in must survive the cleanup
  echo "[Slice]" > $R/usr/lib/systemd/user/app.slice.d/60-linux-cgroup-always-app-slice.conf
  # cgconfig.conf with two pool groups and one foreign group
  cat > $R/etc/cgconfig.conf <<'EOF'
# libcgroup config
group user.slice/user-1000.slice/term-1 {
    perm {
        admin { uid = 1000; }
        task { uid = 1000; }
    }
}

group user.slice/user-1000.slice/term-2 {
    perm {
        admin { uid = 1000; }
        task { uid = 1000; }
    }
}

group mygroup {
    cpu { cpu.weight = 50; }
}
EOF
}
R=$T/root1; mkroot $R
OUT=$(LCA_ROOT=$R bash -c "source $P/linux-cgroup-always.install; post_install" 2>&1)
has  "reports removed pool unit"                 "$OUT" "removed stale pool unit set-owner-cgroup-procs-0.service"
ok   "pool unit uid 0 removed"                   "$(test -e $R/etc/systemd/system/set-owner-cgroup-procs-0.service && echo present || echo gone)" "gone"
ok   "pool unit uid 1000 removed"                "$(test -e $R/etc/systemd/system/set-owner-cgroup-procs-1000.service && echo present || echo gone)" "gone"
ok   "wants symlinks removed"                    "$(ls $R/etc/systemd/system/sysinit.target.wants | wc -l)" "0"
ok   "user's override.conf dir removed"          "$(test -e $R/etc/systemd/system/set-owner-cgroup-procs-0.service.d && echo present || echo gone)" "gone"
ok   "foreign look-alike unit untouched"         "$(test -e $R/etc/systemd/system/set-owner-cgroup-procs-custom.service && echo present || echo gone)" "present"
has  "foreign unit explained"                    "$OUT" "leaving set-owner-cgroup-procs-custom.service alone"
for f in system/user-.slice.d/98-linux-cgroup-always.conf system/user@.service.d/99-linux-cgroup-always.conf system/user-1000.slice.d/98-linux-cgroup-always.conf user/dmemcg-booster-user.service.d/98-linux-cgroup-always.conf; do
  ok "legacy drop-in removed: $f" "$(test -e $R/etc/systemd/$f && echo present || echo gone)" "gone"; done
ok   "admin drop-in user@.service.d/50-mine.conf kept" "$(test -e $R/etc/systemd/system/user@.service.d/50-mine.conf && echo kept || echo LOST)" "kept"
ok   "system.control override kept (v0.2 deleted it)"  "$(test -e $R/etc/systemd/system.control/user@.service.d/50-TasksMax.conf && echo kept || echo LOST)" "kept"
ok   "user.control override kept (v0.2 deleted it)"    "$(test -e $R/etc/systemd/user.control/app.slice.d/50-MemoryHigh.conf && echo kept || echo LOST)" "kept"
ok   "PACKAGED app-slice drop-in survives (v0.2 deleted it)" "$(test -e $R/usr/lib/systemd/user/app.slice.d/60-linux-cgroup-always-app-slice.conf && echo kept || echo LOST)" "kept"
ok   "cgconfig.conf: pool groups gone"           "$(grep -c 'term-' $R/etc/cgconfig.conf)" "0"
ok   "cgconfig.conf: foreign group kept"         "$(grep -c '^group mygroup' $R/etc/cgconfig.conf)" "1"
ok   "cgconfig.conf: foreign group body intact"  "$(grep -c 'cpu.weight = 50' $R/etc/cgconfig.conf)" "1"
ok   "cgconfig.conf: backup created"             "$(grep -c 'term-2' $R/etc/cgconfig.conf.linux-cgroup-always.bak)" "1"
has  "banner mentions cgterm_doctor"             "$OUT" "cgterm_doctor"
# idempotency: second run must be a no-op and not fail
OUT2=$(LCA_ROOT=$R bash -c "source $P/linux-cgroup-always.install; post_upgrade" 2>&1); RC=$?
ok   "second run (post_upgrade) rc=0"            "$RC" "0"
hasnt "second run removes nothing more"          "$OUT2" "removed stale"
ok   "packaged drop-in still present after 2nd run" "$(test -e $R/usr/lib/systemd/user/app.slice.d/60-linux-cgroup-always-app-slice.conf && echo kept || echo LOST)" "kept"
# masking warning
R2=$T/root2; mkroot $R2; mkdir -p $R2/etc/systemd/user/app.slice.d; echo "[Slice]" > $R2/etc/systemd/user/app.slice.d/60-linux-cgroup-always-app-slice.conf
OUT=$(LCA_ROOT=$R2 bash -c "source $P/linux-cgroup-always.install; post_install" 2>&1)
has  "stale /etc copy that masks vendor file is reported, not deleted" "$OUT" "masks the packaged drop-in"
ok   "…and left in place"                        "$(test -e $R2/etc/systemd/user/app.slice.d/60-linux-cgroup-always-app-slice.conf && echo kept || echo LOST)" "kept"
# cgconfig with no groups left -> hint
R3=$T/root3; mkroot $R3; printf 'group user.slice/user-1000.slice/term-1 {\n    perm {\n        admin { uid = 1000; }\n    }\n}\n' > $R3/etc/cgconfig.conf
OUT=$(LCA_ROOT=$R3 bash -c "source $P/linux-cgroup-always.install; post_install" 2>&1)
has  "empty cgconfig.conf -> hint to disable cgconfig.service" "$OUT" "systemctl disable --now cgconfig.service"
# fresh system without any leftovers
R4=$T/root4; mkdir -p $R4/etc
OUT=$(LCA_ROOT=$R4 bash -c "source $P/linux-cgroup-always.install; post_install" 2>&1); RC=$?
ok   "clean system: rc=0"                        "$RC" "0"
hasnt "clean system: no cleanup noise"           "$OUT" "removed"
# post_remove must not touch the filesystem
OUT=$(LCA_ROOT=$R bash -c "source $P/linux-cgroup-always.install; post_remove" 2>&1); ok "post_remove rc=0" "$?" "0"

echo; echo "passed=$pass failed=$fail"; [ $fail -eq 0 ]
