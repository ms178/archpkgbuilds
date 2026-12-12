#!/usr/bin/env python3
"""Data-driven test harness for linux-cgroup-always-ms178 v2.

Runs a matrix of behavioural tests against the package files using mock
cgroupfs/cpu trees, PATH shims (systemctl, systemd-run) and the real
fish + systemd-analyze binaries when available.  No root required.

    python3 harness.py          # full matrix
    python3 harness.py -k fish  # substring filter on test ids

Exit code 0 iff no test FAILed (SKIPs are fine).
"""
import os
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

SELF_DIR = Path(__file__).resolve().parent


def _find_pkg_dir() -> Path:
    """Directory holding the package sources.

    makepkg stages every local source into $srcdir BY BASENAME – a
    source=('tests/harness.py') entry lands as $srcdir/harness.py and
    the tests/ subpath is gone – and $srcdir may live anywhere (e.g.
    /tmp/makepkg/<pkg>/src).  Trust $LCA_SRC_DIR first (check() sets
    it), then look next to this file, then the working directory.
    """
    env = os.environ.get("LCA_SRC_DIR")
    if env and (Path(env) / "linux-cgroup-always-install").is_file():
        return Path(env)
    for cand in (SELF_DIR, SELF_DIR.parent, Path.cwd()):
        if (cand / "linux-cgroup-always-install").is_file():
            return cand
    return SELF_DIR


def _find_pkgbuild():
    """PKGBUILD is NOT copied into $srcdir by makepkg; check() passes
    $startdir/PKGBUILD via $LCA_PKGBUILD.  Standalone runs find it next
    to the sources."""
    env = os.environ.get("LCA_PKGBUILD")
    if env and Path(env).is_file():
        return Path(env)
    for cand in (SELF_DIR / "PKGBUILD", SELF_DIR.parent / "PKGBUILD",
                 Path.cwd() / "PKGBUILD"):
        if cand.is_file():
            return cand
    return None


PKG = _find_pkg_dir()
PKGBUILD = _find_pkgbuild()
RESULTS = []


def test(tid):
    def deco(fn):
        RESULTS.append((tid, fn))
        return fn
    return deco


def sh(cmd, env=None, cwd=None, timeout=120):
    e = dict(os.environ)
    if env:
        e.update(env)
    return subprocess.run(cmd, shell=isinstance(cmd, str), env=e, cwd=cwd or PKG,
                          capture_output=True, text=True, timeout=timeout)


def write(p, content):
    p = Path(p)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(content)
    return p


class Fail(Exception):
    pass


def check(cond, msg):
    if not cond:
        raise Fail(msg)


def pb_text():
    check(PKGBUILD is not None,
          "PKGBUILD not found – run from the repo or set LCA_PKGBUILD")
    return PKGBUILD.read_text()


# ── tool discovery ─────────────────────────────────────────────────
def find_fish():
    cand = os.environ.get("FISH")
    if cand and Path(cand).exists():
        return cand
    w = shutil.which("fish")
    if w:
        return w
    for p in (Path.home() / "work/tools/fish-root/usr/bin/fish",
              PKG.parent / "tools/fish-root/usr/bin/fish"):
        if p.exists():
            return str(p)
    return None


FISH = find_fish()
ANALYZE = shutil.which("systemd-analyze")


# ── mock builders ──────────────────────────────────────────────────
def mock_cpu(root, cpus, online=None):
    """cpus: list of (cpu_id, capacity)."""
    root = Path(root)
    for cid, cap in cpus:
        d = root / f"cpu{cid}"
        d.mkdir(parents=True, exist_ok=True)
        write(d / "cpu_capacity", f"{cap}\n")
    if online is None:
        ids = sorted(c[0] for c in cpus)
        online = f"{ids[0]}-{ids[-1]}" if len(ids) > 1 else str(ids[0])
    write(root / "online", f"{online}\n")
    return root


def mock_cgroup(root):
    c = Path(root) / "fs/cgroup"
    for f in ("cgroup.procs", "cgroup.subtree_control", "cgroup.threads"):
        write(c / f, "")
    (c / "user.slice").mkdir(parents=True, exist_ok=True)
    write(c / "user.slice/cgroup.subtree_control", "")
    write(c / "user.slice/cgroup.procs", "")
    return c


def mock_scope(cgroot, path, extra=()):
    d = Path(cgroot) / path
    d.mkdir(parents=True, exist_ok=True)
    for f in ("cgroup.procs", "cgroup.subtree_control", "cgroup.threads",
              "cpuset.cpus", "cpuset.cpus.effective", "cpuset.cpus.partition",
              "cpuset.mems", "cpuset.mems.effective", "cpu.weight", "io.weight",
              "memory.current", "pids.current"):
        write(d / f, "")
    for f, v in extra:
        write(d / f, v)
    return d


def shim(tmp, name, body):
    p = Path(tmp) / name
    write(p, "#!/bin/bash\n" + body)
    p.chmod(0o755)
    return p


HYBRID = [(i, 1024) for i in range(8)] + [(i, 485) for i in range(8, 20)]
FLAT = [(i, 1024) for i in range(8)]


# ═══════════════════════ A: installer behaviour ════════════════════
@test("A1-hybrid-setup")
def a1(tmp):
    """hybrid CPU: term-0=all, term-1=P(0-7, partition root), term-2=E(8-19, root)."""
    cg = mock_cgroup(f"{tmp}/sys")
    mock_cpu(f"{tmp}/sys/devices/system/cpu", HYBRID)
    r = sh(f"bash -x '{PKG}/linux-cgroup-always-install' --uid 1000",
           env={"CGROUP_ROOT": f"{tmp}/sys/fs/cgroup",
                "CPU_ROOT": f"{tmp}/sys/devices/system/cpu",
                "UNITDIR": f"{tmp}/nolib"})
    check(r.returncode == 0, f"rc={r.returncode} {r.stderr[-400:]}")
    base = cg / "user.slice/user-1000.slice"
    check((base / "term-0").is_dir(), "term-0 missing")
    check(read(base / "term-0/cpuset.cpus").strip() == "0-19", f"term-0 cpus {read(base/'term-0/cpuset.cpus')!r}")
    check(read(base / "term-1/cpuset.cpus").strip() == "0-7", f"term-1 cpus {read(base/'term-1/cpuset.cpus')!r}")
    check(read(base / "term-2/cpuset.cpus").strip() == "8-19", f"term-2 cpus {read(base/'term-2/cpuset.cpus')!r}")
    check(read(base / "term-1/cpuset.cpus.partition").strip() == "root", "term-1 not partition root")
    check(read(base / "term-2/cpuset.cpus.partition").strip() == "root", "term-2 not partition root")
    check(not read(base / "term-0/cpuset.cpus.partition").strip(), "term-0 should stay member")
    # controller writes hit every level (bash -x trace)
    for lvl in ("user.slice/cgroup.subtree_control", "user-1000.slice/cgroup.subtree_control",
                "term-0/cgroup.subtree_control"):
        for c in ("cpu", "io", "memory", "pids", "cpuset"):
            check(f"echo +{c}" in r.stderr, f"missing +{c} write for {lvl}")


@test("A2-flat-cpu")
def a2(tmp):
    """non-hybrid: only term-0 exists."""
    cg = mock_cgroup(f"{tmp}/sys")
    mock_cpu(f"{tmp}/sys/devices/system/cpu", FLAT)
    r = sh([f"{PKG}/linux-cgroup-always-install", "--uid", "1000"],
           env={"CGROUP_ROOT": f"{tmp}/sys/fs/cgroup", "CPU_ROOT": f"{tmp}/sys/devices/system/cpu"})
    check(r.returncode == 0, f"rc={r.returncode}")
    base = cg / "user.slice/user-1000.slice"
    check((base / "term-0").is_dir(), "term-0 missing")
    check(not (base / "term-1").exists() and not (base / "term-2").exists(), "term-1/2 must not exist on flat CPU")


@test("A3-no-cgroupfs")
def a3(tmp):
    """no cgroup hierarchy: exit 0, graceful message."""
    r = sh([f"{PKG}/linux-cgroup-always-install", "--uid", "1000"],
           env={"CGROUP_ROOT": f"{tmp}/nothing"})
    check(r.returncode == 0, f"rc={r.returncode}")
    check("nothing to do" in r.stdout, f"msg: {r.stdout!r}")


@test("A4-bad-args")
def a4(tmp):
    for args, want in ((["--uid"], 2), (["--uid", "abc"], 2), (["--bogus"], 2)):
        r = sh([f"{PKG}/linux-cgroup-always-install"] + args,
               env={"CGROUP_ROOT": f"{tmp}/nothing"})
        check(r.returncode == want, f"{args}: rc={r.returncode} want {want}")
    r = sh([f"{PKG}/linux-cgroup-always-install", "--help"])
    check(r.returncode == 0 and "delegation" in r.stdout, "--help broken")


@test("A5-idempotent")
def a5(tmp):
    cg = mock_cgroup(f"{tmp}/sys")
    mock_cpu(f"{tmp}/sys/devices/system/cpu", HYBRID)
    env = {"CGROUP_ROOT": f"{tmp}/sys/fs/cgroup", "CPU_ROOT": f"{tmp}/sys/devices/system/cpu"}
    for _ in range(2):
        r = sh([f"{PKG}/linux-cgroup-always-install", "--uid", "1000"], env=env)
        check(r.returncode == 0, f"rc={r.returncode}")
    check(read(cg / "user.slice/user-1000.slice/term-1/cpuset.cpus").strip() == "0-7", "state diverged")


@test("A6-full-mode-units")
def a6(tmp):
    """no-arg mode: daemon-reload + enable + start of both units via SYSTEMCTL shim."""
    cg = mock_cgroup(f"{tmp}/sys")
    mock_cpu(f"{tmp}/sys/devices/system/cpu", FLAT)
    (cg / "user.slice/user-42.slice").mkdir(parents=True)
    log = Path(tmp) / "shim.log"
    sysctl = shim(tmp, "systemctl-shim", f'echo "$@" >> "{log}"\nexit 0\n')
    nolib = Path(tmp) / "nolib"
    nolib.mkdir()
    for u in ("set-owner-cgroup-procs-0.service", "set-owner-cgroup-procs-1000.service"):
        shutil.copy(PKG / u, nolib / u)
    r = sh([f"{PKG}/linux-cgroup-always-install"],
           env={"CGROUP_ROOT": f"{tmp}/sys/fs/cgroup",
                "CPU_ROOT": f"{tmp}/sys/devices/system/cpu",
                "SYSTEMCTL": str(sysctl), "UNITDIR": f"{tmp}/nolib",
                "SUDO_USER": "root", "LCA_TEST_ROOTLESS": "1"})
    check(r.returncode == 0, f"rc={r.returncode}")
    calls = read(log)
    check("daemon-reload" in calls, "no daemon-reload")
    for u in ("set-owner-cgroup-procs-0.service", "set-owner-cgroup-procs-1000.service"):
        check(f"enable {u}" in calls, f"no enable {u}")
        check(f"start {u}" in calls, f"no start {u}")
    check((cg / "user.slice/user-42.slice/term-0").is_dir(), "existing uid slice not set up")


@test("A7-pool-partition-optout")
def a7(tmp):
    cg = mock_cgroup(f"{tmp}/sys")
    mock_cpu(f"{tmp}/sys/devices/system/cpu", HYBRID)
    r = sh([f"{PKG}/linux-cgroup-always-install", "--uid", "1000"],
           env={"CGROUP_ROOT": f"{tmp}/sys/fs/cgroup", "CPU_ROOT": f"{tmp}/sys/devices/system/cpu",
                "CGTERM_POOL_PARTITION": "member"})
    check(r.returncode == 0, f"rc={r.returncode}")
    base = cg / "user.slice/user-1000.slice"
    check(not read(base / "term-1/cpuset.cpus.partition").strip(), "member opt-out ignored")


# ═══════════════════════ B: bash pure functions ════════════════════
COMPACT_CASES = [
    ("0 1 2 3 8 9 10", "0-3,8-10"),
    ("5", "5"),
    ("3 1 2", "1-3"),
    ("7 7 7", "7"),
    ("0 2 4", "0,2,4"),
    ("10 9 8 4", "4,8-10"),
]


@test("B1-compact-int-list")
def b1(tmp):
    for args, want in COMPACT_CASES:
        r = sh(f"bash -c 'source \"{PKG}/linux-cgroup-always-install\"; compact_int_list {args}'")
        check(r.returncode == 0 and r.stdout.strip() == want,
              f"{args!r} -> {r.stdout.strip()!r} want {want!r}")


@test("B2-hybrid-split")
def b2(tmp):
    mock_cpu(f"{tmp}/cpu", HYBRID)
    r = sh(f'bash -c \'source "{PKG}/linux-cgroup-always-install"; CPU_ROOT={tmp}/cpu; hybrid_split; echo "P=$P_LIST E=$E_LIST"\'')
    check(r.stdout.strip() == "P=0-7 E=8-19", f"got {r.stdout.strip()!r}")
    mock_cpu(f"{tmp}/cpu2", FLAT)
    r = sh(f'bash -c \'source "{PKG}/linux-cgroup-always-install"; CPU_ROOT={tmp}/cpu2; hybrid_split; echo rc=$?\'')
    check("rc=1" in r.stdout, "flat CPU must not report hybrid split")


@test("B3-compact-empty")
def b3(tmp):
    r = sh(f"bash -c 'source \"{PKG}/linux-cgroup-always-install\"; compact_int_list; echo rc=$?'")
    check("rc=1" in r.stdout, "empty input must fail")


# ═══════════════════════ C: .install cleanup ═══════════════════════
def seeded_etc(tmp):
    etc = Path(tmp) / "etc"
    targets = {
        "systemd/user/app.slice.d/60-linux-cgroup-always-app-slice.conf": "keep",
        "systemd/user/background.slice.d/60-linux-cgroup-always-background-slice.conf": "keep",
        "systemd/user/session.slice.d/60-linux-cgroup-always-session-slice.conf": "keep",
        "systemd/system/user-.slice.d/60-linux-cgroup-always-user-slice.conf": "keep",
        "systemd/user/app.slice.d/98-linux-cgroup-always.conf": "rm",
        "systemd/user/app.slice.d/50-linux-cgroup-always-old.conf": "rm",
        "systemd/system/user-.slice.d/99-linux-cgroup-always.conf": "rm",
        "systemd/system/user@.service.d/98-linux-cgroup-always.conf": "rm",
        "systemd/user.conf.d/98-linux-cgroup-always.conf": "rm",
        "systemd/system/set-owner-cgroup-procs-0.service": "rm",
        "systemd/system/set-owner-cgroup-procs-1000.service": "rm",
        "systemd/system/set-owner-cgroup-procs-0.service.d/override.conf": "rm",
        "systemd/system/multi-user.target.wants/set-owner-cgroup-procs-0.service": "rm",
        "systemd/user/app.slice.d/50-kde.conf": "keep",
        "systemd/system/other.service": "keep",
    }
    for rel, kind in targets.items():
        write(etc / rel, kind)
    return etc, targets


@test("C1-self-destruction-regression")
def c1(tmp):
    """The v0.2 bug: cleanup globs deleted the package's own drop-ins."""
    etc, targets = seeded_etc(tmp)
    r = sh(f'bash -c \'source "{PKG}/linux-cgroup-always.install"; LCA_ROOT={tmp} _cleanup_legacy_dropins\'')
    check(r.returncode == 0, f"rc={r.returncode}")
    for rel, kind in targets.items():
        exists = (etc / rel).exists()
        if kind == "keep":
            check(exists, f"packaged/foreign file DESTROYED: {rel}")
        else:
            check(not exists, f"legacy file SURVIVED: {rel}")


@test("C2-cleanup-dryrun")
def c2(tmp):
    etc, targets = seeded_etc(tmp)
    r = sh(f'bash -c \'source "{PKG}/linux-cgroup-always.install"; LCA_ROOT={tmp} LCA_DRYRUN=1 _cleanup_legacy_dropins\'')
    listed = r.stdout
    for rel, kind in targets.items():
        name = rel.split("/")[-1]
        if ".service.d/" in rel:
            name = rel.split("/")[-2]  # the .d dir itself is removed
        if kind == "rm":
            check(name in listed, f"dryrun does not list {rel}")
        else:
            check(name not in listed, f"dryrun would remove protected {rel}")
    check(all((etc / rel).exists() for rel in targets), "dryrun must not delete anything")


# ═══════════════════════ D: unit files ═════════════════════════════
def parse_unit(path):
    sections, cur = {}, None
    for line in Path(path).read_text().splitlines():
        s = line.strip()
        if s.startswith("[") and s.endswith("]"):
            cur = s
            sections.setdefault(cur, [])
        elif s and not s.startswith("#") and "=" in s and cur:
            sections[cur].append(s)
    return sections


@test("D1-unit-contract")
def d1(tmp):
    for uid in (0, 1000):
        u = parse_unit(PKG / f"set-owner-cgroup-procs-{uid}.service")
        kv = {k.split("=", 1)[0]: k.split("=", 1)[1] for k in u.get("[Unit]", [])}
        check(kv.get("StartLimitIntervalSec") == "0", f"uid {uid}: StartLimitIntervalSec not in [Unit]")
        keys_service = {k.split("=", 1)[0] for k in u.get("[Service]", [])}
        check("StartLimitIntervalSec" not in keys_service, f"uid {uid}: key leaked into [Service]")
        check(kv.get("WantedBy" if False else "After", "").startswith(f"user-{uid}.slice"), f"uid {uid}: After wrong")
        check(kv.get("PartOf") == f"user-{uid}.slice", f"uid {uid}: PartOf wrong")
        inst = {k.split("=", 1)[0]: k.split("=", 1)[1] for k in u.get("[Install]", [])}
        check(inst.get("WantedBy") == f"user-{uid}.slice", f"uid {uid}: WantedBy wrong")
        svc = {k.split("=", 1)[0]: k.split("=", 1)[1] for k in u.get("[Service]", [])}
        check(svc.get("Type") == "oneshot", f"uid {uid}: Type")
        check(svc.get("ExecStart") == f"/usr/bin/linux-cgroup-always-install --uid {uid}", f"uid {uid}: ExecStart {svc.get('ExecStart')}")
        check("RemainAfterExit" not in svc or svc.get("RemainAfterExit") == "no", f"uid {uid}: RemainAfterExit must be absent/no")
        for h in ("ProtectSystem", "ProtectHome", "PrivateTmp", "PrivateDevices",
                  "NoNewPrivileges", "RestrictNamespaces", "CapabilityBoundingSet"):
            check(h in svc, f"uid {uid}: hardening {h} missing")
        check("ProtectKernelTunables" not in svc and "ProtectControlGroups" not in svc,
              f"uid {uid}: cgroup-blocking hardening present")


@test("D2-analyze-units")
def d2(tmp):
    """HERMETIC: `verify --root=` sees only the fake root.  Without
    --root the analyzer loads the LIVE host's /etc drop-ins – a build
    machine's leftover override.conf made this fail on host debris."""
    if not ANALYZE:
        raise Skip("systemd-analyze not available")
    root = Path(tmp) / "root"
    exe = root / "usr/bin/linux-cgroup-always-install"
    exe.parent.mkdir(parents=True)
    exe.write_text("#!/bin/sh\nexit 0\n")
    exe.chmod(0o755)
    udir = root / "usr/lib/systemd/system"
    udir.mkdir(parents=True, exist_ok=True)
    allowed_noise = ("not executable", "Cannot find unit", "not found", "No such file")
    for uid in (0, 1000):
        shutil.copy(PKG / f"set-owner-cgroup-procs-{uid}.service", udir)
        r = sh([ANALYZE, "verify", "--root", str(root),
                f"set-owner-cgroup-procs-{uid}.service"])
        out = r.stdout + r.stderr
        for line in out.splitlines():
            if "Unknown key" in line or "error" in line.lower():
                check(any(n.lower() in line.lower() for n in allowed_noise),
                      f"uid {uid}: unexpected analyzer complaint: {line}\nFULL OUTPUT:\n{out}")
        check("Unknown key" not in out, f"uid {uid}: unknown key: {out}")


# ═══════════════════════ E: slice drop-ins ═════════════════════════
KEYREG = {
    # key: (sections, min_version)
    "CPUWeight": ({"[Slice]", "[Scope]", "[Service]"}, (229,)),
    "StartupCPUWeight": ({"[Slice]", "[Scope]", "[Service]"}, (240,)),
    "IOWeight": ({"[Slice]", "[Scope]", "[Service]"}, (240,)),
    "StartupIOWeight": ({"[Slice]", "[Scope]", "[Service]"}, (240,)),
    "ManagedOOMMemoryPressure": ({"[Slice]", "[Scope]", "[Service]"}, (250,)),
    "ManagedOOMMemoryPressureLimit": ({"[Slice]", "[Scope]", "[Service]"}, (250,)),
    "ManagedOOMMemoryPressureDurationSec": ({"[Slice]", "[Scope]", "[Service]"}, (257,)),
    "ManagedOOMPreference": ({"[Slice]", "[Scope]", "[Service]"}, (252,)),
    "ActivatingConcurrencyMax": ({"[Slice]"}, (262,)),
    "DisableControllers": ({"[Slice]", "[Scope]", "[Service]"}, (258,)),
    "Delegate": ({"[Slice]", "[Scope]", "[Service]"}, (236,)),
    "AllowedCPUs": ({"[Slice]", "[Scope]", "[Service]"}, (255,)),
    "CPUSetPartition": ({"[Slice]", "[Scope]", "[Service]"}, (262,)),
    "MemoryAccounting": ({"[Slice]", "[Scope]", "[Service]"}, (229,)),
    "TasksAccounting": ({"[Slice]", "[Scope]", "[Service]"}, (229,)),
    "CPUAccounting": ({"[Slice]", "[Scope]", "[Service]"}, (229,)),
    "IOAccounting": ({"[Slice]", "[Scope]", "[Service]"}, (240,)),
}
MIN_SYSTEMD = (262, 2)


@test("E1-dropin-keys")
def e1(tmp):
    files = ["60-linux-cgroup-always-app-slice.conf", "60-linux-cgroup-always-background-slice.conf",
             "60-linux-cgroup-always-session-slice.conf", "60-linux-cgroup-always-user-slice.conf"]
    for f in files:
        u = parse_unit(PKG / f)
        check(list(u) == ["[Slice]"], f"{f}: sections {list(u)}")
        for line in u["[Slice]"]:
            k = line.split("=", 1)[0]
            check(k in KEYREG, f"{f}: key {k} not in 262.2 registry")
            secs, minv = KEYREG[k]
            check("[Slice]" in secs, f"{f}: {k} invalid for [Slice]")
            check(minv <= MIN_SYSTEMD, f"{f}: {k} needs {minv} > baseline")


@test("E2-dropin-semantics")
def e2(tmp):
    w = {}
    for f, name in (("60-linux-cgroup-always-app-slice.conf", "app"),
                    ("60-linux-cgroup-always-background-slice.conf", "background"),
                    ("60-linux-cgroup-always-session-slice.conf", "session")):
        kv = {k.split("=", 1)[0]: k.split("=", 1)[1]
              for k in parse_unit(PKG / f)["[Slice]"]}
        w[name] = kv
        check(kv.get("CPUWeight") == kv.get("IOWeight"), f"{name}: cpu/io weight mismatch")
        check("StartupCPUWeight" in kv and "StartupIOWeight" in kv, f"{name}: startup weights missing")
        check(kv.get("ManagedOOMMemoryPressure") == "kill", f"{name}: oomd")
        check(kv.get("ManagedOOMMemoryPressureLimit", "").endswith("%"), f"{name}: oomd limit")
        check(kv.get("ManagedOOMMemoryPressureDurationSec", "").endswith("s"), f"{name}: oomd duration")
        check("ActivatingConcurrencyMax" in kv, f"{name}: missing 262 ActivatingConcurrencyMax")
    check(w["app"]["CPUWeight"] == "200" and w["session"]["CPUWeight"] == "100"
          and w["background"]["CPUWeight"] == "50", "weight ladder 200/100/50 broken")
    check(w["app"]["ActivatingConcurrencyMax"] == "infinity", "app must never queue")
    check(w["session"]["ActivatingConcurrencyMax"] == "infinity", "session must never queue")
    check(w["background"]["ActivatingConcurrencyMax"] == "8", "background bound")
    check(w["session"].get("ManagedOOMPreference") == "avoid", "session oomd preference")
    kv = {k.split("=", 1)[0]: k.split("=", 1)[1]
          for k in parse_unit(PKG / "60-linux-cgroup-always-user-slice.conf")["[Slice]"]}
    check(kv.get("DisableControllers") == "rdma hugetlb", "user-.slice DisableControllers")


@test("E3-analyze-dropins")
def e3(tmp):
    if not ANALYZE:
        raise Skip("systemd-analyze not available")
    root = Path(tmp) / "root"
    known_262 = {"ActivatingConcurrencyMax"}
    for name, dropin in (("app.slice", "60-linux-cgroup-always-app-slice.conf"),
                         ("background.slice", "60-linux-cgroup-always-background-slice.conf"),
                         ("session.slice", "60-linux-cgroup-always-session-slice.conf")):
        write(root / "usr/lib/systemd/system" / name,
              f"[Unit]\nDescription=mock {name}\n[Slice]\nCPUWeight=100\n")
        ddir = root / "etc/systemd/system" / f"{name}.d"
        ddir.mkdir(parents=True, exist_ok=True)
        shutil.copy(PKG / dropin, ddir / dropin)
        r = sh(f"'{ANALYZE}' verify --root='{root}' '{name}'")
        out = r.stdout + r.stderr
        for line in out.splitlines():
            if "Unknown key" in line:
                check(any(k in line for k in known_262),
                      f"{dropin}: unexpected unknown key: {line}")
            elif re.search(r"\berror\b", line, re.I):
                check("not executable" in line or "not found" in line.lower()
                      or "No such file" in line, f"{dropin}: analyzer error: {line}")


# ═══════════════════════ F: fish ═══════════════════════════════════
class Skip(Exception):
    pass


def _fish_run_pty(code, env, timeout=120):
    """Run fish interactively on a REAL pty (own session, controlling
    terminal) so `status --is-interactive` is true on every fish."""
    import pty
    import select
    master, slave = pty.openpty()
    try:
        p = subprocess.Popen([FISH, "--no-config", "-i", "-c", code],
                             stdin=slave, stdout=slave, stderr=slave,
                             env=env, cwd=PKG, start_new_session=True,
                             close_fds=True)
    finally:
        os.close(slave)
    out = b""
    import time
    deadline = time.monotonic() + timeout
    try:
        while time.monotonic() < deadline:
            ready, _, _ = select.select([master], [], [], max(0.1, deadline - time.monotonic()))
            if not ready:
                if p.poll() is not None:
                    break
                continue
            try:
                chunk = os.read(master, 65536)
            except OSError:  # EIO: slave side fully closed -> done
                break
            if not chunk:
                break
            out += chunk
    finally:
        try:
            rc = p.wait(timeout=max(1, deadline - time.monotonic()))
        except subprocess.TimeoutExpired:
            p.kill()
            rc = p.wait()
        os.close(master)
    return subprocess.CompletedProcess(p.args, rc, out.decode(errors="replace"), "")


def fish_run(code, env=None, interactive=False):
    e = {"CGTERM_SYSFS": env.get("CGTERM_SYSFS", "/nonexistent") if env else "/nonexistent"}
    e.update(env or {})
    if not interactive:
        cmd = [FISH, "--no-config", "-c", code]
        return sh(cmd, env=e)
    # `fish -i -c` WITHOUT a tty is version-dependent: some fish report
    # status --is-interactive == false and every guard early-returns.
    # A real pty makes it unambiguous on all versions.
    try:
        return _fish_run_pty(code, e)
    except OSError:
        cmd = [FISH, "--no-config", "-i", "-c", code]
        return sh(cmd, env=e)


@test("F1-fish-syntax")
def f1(tmp):
    if not FISH:
        raise Skip("fish not available")
    for f in ("attach_shell_to_unique_cgroup.fish", "cgterm-autoprofile-init.fish",
              "cgterm-14700kf-profile.fish", "32-cgterm-load.fish"):
        r = sh([FISH, "-n", str(PKG / f)])
        check(r.returncode == 0, f"{f}: {r.stderr}")


@test("F2-compact-crosscheck")
def f2(tmp):
    if not FISH:
        raise Skip("fish not available")
    for args, want in COMPACT_CASES:
        code = (f'source "{PKG}/cgterm-autoprofile-init.fish"; '
                f'__cgterm_compact_int_list {args}')
        r = fish_run(code)
        check(r.stdout.strip() == want, f"fish {args!r} -> {r.stdout.strip()!r} want {want!r}")


@test("F3-cgroup-path-and-base")
def f3(tmp):
    if not FISH:
        raise Skip("fish not available")
    uid = os.getuid()
    cases = [
        ("0::/user.slice/user-%d.slice/shell-100.scope" % uid,
         "user.slice/user-%d.slice/shell-100.scope" % uid, "false"),
        ("0::/user.slice/user-%d.slice/term-2" % uid, "user.slice/user-%d.slice/term-2" % uid, "true"),
        ("0::/user.slice/user-%d.slice/term-10" % uid, "user.slice/user-%d.slice/term-10" % uid, "true"),
        ("0::/user.slice/user-999.slice/term-2", "user.slice/user-999.slice/term-2", "false"),
        ("0::/", "", "false"),
    ]
    for line, want_path, want_base in cases:
        code = (f'source "{PKG}/attach_shell_to_unique_cgroup.fish"; '
                f'set -l ln "{line}"; '
                'echo (__cgterm_cgroup_path "$ln"); '
                'if __cgterm_is_base_cgroup "$ln"; echo true; else; echo false; end')
        r = fish_run(code)
        got = r.stdout.splitlines()
        check(len(got) == 2 and got[0] == want_path and got[1] == want_base,
              f"{line!r}: got {got} want [{want_path} {want_base}]")


@test("F4-scope-tuners")
def f4(tmp):
    if not FISH:
        raise Skip("fish not available")
    cg = Path(tmp) / "cg"
    path = "user.slice/user-%d.slice/shell-100.scope" % os.getuid()
    d = mock_scope(cg, path, extra=[("cpu.weight", "100\n"), ("io.weight", "default 100\n")])
    cgl = write(Path(tmp) / "cgroup_line", f"0::/{path}\n")
    env = {"CGTERM_SYSFS": str(cg), "CGTERM_CGROUP_FILE": str(cgl)}
    src = f'source "{PKG}/attach_shell_to_unique_cgroup.fish"'
    r = fish_run(f"{src}; cgterm_weight 300; cgterm_ioweight 300", env=env)
    check(r.returncode == 0, f"write failed: {r.stderr}")
    check(read(d / "cpu.weight").strip() == "300", "cpu.weight not written")
    check(read(d / "io.weight").strip() == "300", "io.weight not written")
    r = fish_run(f"{src}; cgterm_ioweight", env=env)
    check(r.stdout.strip() == "300", f"ioweight read {r.stdout!r}")
    for bad in ("0", "10001", "x"):
        r = fish_run(f"{src}; cgterm_weight {bad}", env=env)
        check(r.returncode != 0, f"weight {bad} accepted")


@test("F5-attach-usage")
def f5(tmp):
    if not FISH:
        raise Skip("fish not available")
    cgl = write(Path(tmp) / "cgroup_line", "0::/user.slice/user-%d.slice/shell-1.scope\n" % os.getuid())
    r = fish_run(f'source "{PKG}/attach_shell_to_unique_cgroup.fish"; cgterm_attach abc',
                 env={"CGTERM_CGROUP_FILE": str(cgl), "CGTERM_SYSFS": str(Path(tmp) / "cg")})
    check(r.returncode == 1 and "usage" in r.stderr, f"bad arg accepted: {r.stdout} {r.stderr}")


@test("F6-attach-pool-on-demand")
def f6(tmp):
    if not FISH:
        raise Skip("fish not available")
    cg = Path(tmp) / "cg"
    uid = os.getuid()
    (cg / f"user.slice/user-{uid}.slice").mkdir(parents=True)
    cgl = write(Path(tmp) / "cgroup_line", f"0::/user.slice/user-{uid}.slice/app-foo.scope\n")
    code = (f'source "{PKG}/attach_shell_to_unique_cgroup.fish"; '
            f'cgterm_attach 7; emit fish_exit')
    r = fish_run(code, env={"CGTERM_SYSFS": str(cg), "CGTERM_CGROUP_FILE": str(cgl)})
    check(r.returncode == 0, f"rc={r.returncode} {r.stderr}")
    pool = cg / f"user.slice/user-{uid}.slice/term-7"
    check(pool.is_dir(), "term-7 not created on demand")
    check(read(pool / "cgroup.procs").strip().isdigit(), "fish_pid not migrated")


@test("F7-attach-flow-ladder")
def f7(tmp):
    if not FISH:
        raise Skip("fish not available")
    log = Path(tmp) / "srun.log"
    mode = Path(tmp) / "srun.mode"
    srun = shim(tmp, "systemd-run", f'''
echo "$@" >> "{log}"
case "$(cat "{mode}" 2>/dev/null)" in
  fail-always) exit 1 ;;
  fail-if-partition)
    for a in "$@"; do case "$a" in *CPUSetPartition*) exit 1 ;; esac; done
    exit 0 ;;
  *) exit 0 ;;
esac
''')
    cgl = write(Path(tmp) / "cgroup_line", "0::/user.slice/user-%d.slice/app-konsole-42.scope\n" % os.getuid())
    src = f'source "{PKG}/attach_shell_to_unique_cgroup.fish"'
    run = f"{src}; set -gx CGTERM_PERFORMANCE_CPUS 0-7; attach_shell_to_unique_cgroup"
    env = {"PATH": f"{tmp}:{os.environ['PATH']}", "CGTERM_CGROUP_FILE": str(cgl),
           "CGTERM_SYSFS": str(Path(tmp) / "cg"), "CGTERM_TEST_PARENT_COMM": "konsole"}

    # rung 1: everything works -> exec with pin + partition
    write(mode, "ok\n"); log.write_text("")
    r = fish_run(run, env=env, interactive=True)
    calls = log.read_text()
    check("cgterm-probe-" in calls and "CPUSetPartition=root" in calls,
          f"rung1 probes: {calls!r} rc={r.returncode} out={r.stdout[-400:]!r}")
    check(re.search(r"--unit=shell-\d+\.scope", calls), "no exec of shell scope")
    final = [ln for ln in calls.splitlines() if "--unit=shell-" in ln]
    check(len(final) == 1, f"exec count {len(final)}")
    check("CPUSetPartition=root" in final[0] and "AllowedCPUs=0-7" in final[0], f"exec props: {final[0]}")
    check("Delegate=cpuset cpu io memory pids" in final[0], "Delegate list missing")

    # rung 2: partition rejected -> pinned without partition
    write(mode, "fail-if-partition\n"); log.write_text("")
    r = fish_run(run, env=env, interactive=True)
    calls = log.read_text()
    final = [ln for ln in calls.splitlines() if "--unit=shell-" in ln]
    check(len(final) == 1 and "AllowedCPUs=0-7" in final[0] and "CPUSetPartition" not in final[0],
          f"rung2 exec: {final}")

    # rung 3: scopes rejected entirely -> stay put, rc 0
    write(mode, "fail-always\n"); log.write_text("")
    r = fish_run(run, env=env, interactive=True)
    calls = log.read_text()
    check(not [ln for ln in calls.splitlines() if "--unit=shell-" in ln], "exec'd despite failures")
    check(r.returncode == 0, f"must survive, got rc={r.returncode} {r.stderr}")

    # CGTERM_TEST_MODE=1: the no-tty/no-pty path must work identically
    # (this is what saved the run on hosts where `fish -i -c` is not
    # interactive – the ladder must not depend on tty flag semantics).
    write(mode, "ok\n"); log.write_text("")
    r = fish_run(f"{src}; set -gx CGTERM_PERFORMANCE_CPUS 0-7; attach_shell_to_unique_cgroup",
                 env={**env, "CGTERM_TEST_MODE": "1"})
    calls = log.read_text()
    check("cgterm-probe-" in calls and "--unit=shell-" in calls,
          f"CGTERM_TEST_MODE path produced no calls: {calls!r} rc={r.returncode} "
          f"out={r.stdout[-400:]!r} err={r.stderr[-400:]!r}")

    # re-entry guard: already in a shell scope -> zero systemd-run calls
    cgl2 = write(Path(tmp) / "cgroup_line2", "0::/user.slice/user-%d.slice/shell-77.scope\n" % os.getuid())
    write(mode, "ok\n"); log.write_text("")
    r = fish_run(f"{src}; attach_shell_to_unique_cgroup",
                 env={**env, "CGTERM_CGROUP_FILE": str(cgl2)}, interactive=True)
    check(log.read_text() == "", "re-entry guard failed")
    check(r.returncode == 0, f"guard rc {r.returncode}")

    # unknown parent comm -> zero calls
    log.write_text("")
    r = fish_run(f"{src}; attach_shell_to_unique_cgroup",
                 env={**env, "CGTERM_TEST_PARENT_COMM": "python3"}, interactive=True)
    check(log.read_text() == "", "unknown parent comm not filtered")


@test("F8-modes")
def f8(tmp):
    if not FISH:
        raise Skip("fish not available")
    cg = Path(tmp) / "cg"
    path = "user.slice/user-%d.slice/shell-100.scope" % os.getuid()
    d = mock_scope(cg, path, extra=[("cpuset.cpus", "0-7\n"), ("cpuset.cpus.partition", "root\n")])
    cgl = write(Path(tmp) / "cgroup_line", f"0::/{path}\n")
    env = {"CGTERM_SYSFS": str(cg), "CGTERM_CGROUP_FILE": str(cgl),
           "CGTERM_CPU_ROOT": "unset", "CGTERM_PERFORMANCE_CPUS": "0-7",
           "CGTERM_POWERSAVE_CPUS": "8-19"}
    src = f'source "{PKG}/attach_shell_to_unique_cgroup.fish"'
    r = fish_run(f"{src}; cgterm_game", env=env)
    check(r.returncode == 0, f"game rc: {r.stderr}")
    check(read(d / "cpu.weight").strip() == "300", "game weight")
    check(read(d / "cpuset.cpus").strip() == "0-7", "game cpus")
    check(read(d / "cpuset.cpus.partition").strip() == "root", "game partition")
    r = fish_run(f"{src}; cgterm_build", env=env)
    check(r.returncode == 0, f"build rc: {r.stderr}")
    check(read(d / "cpu.weight").strip() == "100", "build weight")
    check(read(d / "cpuset.cpus.partition").strip() == "member", "build must demote partition")


@test("F9-autoprofile")
def f9(tmp):
    if not FISH:
        raise Skip("fish not available")
    code = (f'source "{PKG}/cgterm-autoprofile-init.fish"; '
            'cgterm_autoprofile_by_capacity; '
            'echo "rc=$status P=[$CGTERM_PERFORMANCE_CPUS] E=[$CGTERM_POWERSAVE_CPUS]"')
    mock_cpu(f"{tmp}/cpu", HYBRID)
    r = fish_run(code, env={"CGTERM_CPU_ROOT": f"{tmp}/cpu"})
    check(r.stdout.strip() == "rc=0 P=[0-7] E=[8-19]", f"hybrid detect: {r.stdout.strip()!r}")
    mock_cpu(f"{tmp}/cpu2", FLAT)
    r = fish_run(code, env={"CGTERM_CPU_ROOT": f"{tmp}/cpu2"})
    check(r.stdout.strip() == "rc=1 P=[] E=[]", f"flat CPU must not split: {r.stdout.strip()!r}")


@test("F10-cgterm-info")
def f10(tmp):
    if not FISH:
        raise Skip("fish not available")
    cg = Path(tmp) / "cg"
    path = "user.slice/user-%d.slice/shell-100.scope" % os.getuid()
    mock_scope(cg, path, extra=[("cpu.weight", "100\n"), ("io.weight", "default 100\n"),
                                ("cpuset.cpus", "0-7\n"), ("cpuset.cpus.partition", "root\n")])
    cgl = write(Path(tmp) / "cgroup_line", f"0::/{path}\n")
    r = fish_run(f'source "{PKG}/attach_shell_to_unique_cgroup.fish"; cgterm_info',
                 env={"CGTERM_SYSFS": str(cg), "CGTERM_CGROUP_FILE": str(cgl)})
    check(r.returncode == 0 and "part    : root" in r.stdout and "cpu wt" in r.stdout,
          f"info output: {r.stdout!r}")


# ═══════════════════════ G: PKGBUILD integrity ═════════════════════
@test("G1-pkgbuild")
def g1(tmp):
    pb = pb_text()
    r = sh(["bash", "-n", str(PKGBUILD)])
    check(r.returncode == 0, f"bash -n: {r.stderr}")
    src = re.search(r"source=\(\n(.*?)\n\)", pb, re.S).group(1)
    sums = re.search(r"b2sums=\(\n(.*?)\n\)", pb, re.S).group(1)
    files = re.findall(r"'([^']+)'", src)
    b2 = re.findall(r"'([0-9a-f]{128})'", sums)
    check(len(files) == len(b2), f"source {len(files)} != b2sums {len(b2)}")
    for f, want in zip(files, b2):
        # makepkg resolves/stages local sources by BASENAME: every entry
        # must be a bare filename sitting next to the PKGBUILD.
        check("/" not in f, f"source entry {f!r} has a path – makepkg stages by basename")
        p = PKG / f
        check(p.exists(), f"source missing: {f}")
        got = sh(["b2sum", str(p)]).stdout.split()[0]
        check(got == want, f"b2sum mismatch: {f}")
    check("harness.py" in files, "harness.py not in source (check() would fail)")
    check("tests/" not in pb, "PKGBUILD references tests/ paths – makepkg flattens sources")
    check("linux-cgroup-always.install" in files, ".install not checksummed")
    check(re.search(r"^install='linux-cgroup-always\.install'", pb, re.M), "install= wrong")
    check("pkgver=3.1" in pb, "pkgver")
    check("systemd>=262.2" in pb, "baseline systemd>=262.2")
    check(re.search(r"^check\(\)", pb, re.M), "check() missing")
    check('"$srcdir/harness.py"' in pb, "check() must run the staged $srcdir copy")
    check("checkdepends=" in pb and "'python'" in pb, "checkdepends=('python') missing")
    packaged = re.findall(r"install -Dm\d+ '([^']+)'", pb)
    for f in files:
        if f.endswith((".conf", ".fish", ".service")) or f == "linux-cgroup-always-install":
            check(f in packaged, f"package() never installs source file {f}")


@test("G2-mock-makepkg-stage")
def g2(tmp):
    """Faithful makepkg simulation: sources staged into $srcdir BY
    BASENAME, no PKGBUILD copied, build dir arbitrary (e.g. /tmp).
    The staged harness must self-locate and pass the full matrix."""
    if os.environ.get("LCA_STAGE_CHILD"):
        raise Skip("running as staged child")
    pb = pb_text()
    files = re.findall(r"'([^']+)'", re.search(r"source=\(\n(.*?)\n\)", pb, re.S).group(1))
    stage = Path(tmp) / "makepkg" / "linux-cgroup-always-ms178" / "src"
    stage.mkdir(parents=True)
    for name in files:
        shutil.copy(PKG / name, stage / Path(name).name)  # basename staging
    check((stage / "harness.py").is_file(), "harness.py not staged at $srcdir root")
    check(not (stage / "tests").exists(), "makepkg must not need a tests/ dir")
    env = {"LCA_STAGE_CHILD": "1", "LCA_SRC_DIR": str(stage),
           "LCA_PKGBUILD": str(PKGBUILD)}
    r = sh([sys.executable, str(stage / "harness.py")], env=env,
           cwd=str(stage), timeout=240)
    check(r.returncode == 0, f"staged harness failed:\n{r.stdout[-1500:]}{r.stderr[-500:]}")
    check(" 0 failed" in r.stdout, f"staged run summary:\n{r.stdout[-400:]}")


# ═══════════════════════ H: cross-file consistency ═════════════════
@test("H1-cross-references")
def h1(tmp):
    pb = pb_text()
    inst = (PKG / "linux-cgroup-always.install").read_text()
    loader = (PKG / "32-cgterm-load.fish").read_text()
    check("/usr/bin/linux-cgroup-always-install" in inst, ".install installer path")
    check("${pkgdir}/usr/bin/linux-cgroup-always-install" in pb, "PKGBUILD installer path")
    check("/usr/share/fish/vendor_functions.d/attach_shell_to_unique_cgroup.fish" in loader,
          "loader source path")
    check("vendor_functions.d/attach_shell_to_unique_cgroup.fish" in pb, "functions install path")
    check("vendor_conf.d/20-cgterm-autoprofile-init.fish" in pb, "20-init install path")
    check("vendor_conf.d/30-cgterm-14700kf-profile.fish" in pb, "30-profile install path")
    check("vendor_conf.d/32-cgterm-load.fish" in pb, "32-loader install path")
    for uid in (0, 1000):
        u = (PKG / f"set-owner-cgroup-procs-{uid}.service").read_text()
        check(f"/usr/bin/linux-cgroup-always-install --uid {uid}" in u, f"unit {uid} ExecStart")
    check("user-.slice.d" in pb and "60-linux-cgroup-always-user-slice.conf" in pb,
          "user-.slice drop-in not packaged")


@test("H2-self-destruction-list")
def h2(tmp):
    """every file packaged into /etc must be protected by _rm_legacy's keep-filter."""
    pb = pb_text()
    etc_files = re.findall(r"\$\{pkgdir\}(/etc/[^\s']+)", pb)
    check(etc_files, "no /etc files packaged?")
    inst = (PKG / "linux-cgroup-always.install").read_text()
    check("60-linux-cgroup-always-*" in inst, "keep-filter pattern missing")
    for f in etc_files:
        base = f.split("/")[-1]
        check(base.startswith("60-linux-cgroup-always-"),
              f"packaged /etc file {base} is NOT covered by the keep-filter naming")


# ── runner ─────────────────────────────────────────────────────────
def read(p):
    p = Path(p)
    return p.read_text() if p.exists() else ""


def main():
    filt = None
    if "-k" in sys.argv:
        filt = sys.argv[sys.argv.index("-k") + 1]
    print(f"linux-cgroup-always-ms178 harness | fish={'yes' if FISH else 'NO'} "
          f"systemd-analyze={'yes' if ANALYZE else 'NO'}")
    npass = nfail = nskip = 0
    for tid, fn in RESULTS:
        if filt and filt not in tid:
            continue
        with tempfile.TemporaryDirectory(prefix="lca-test-") as tmp:
            try:
                fn(tmp)
                print(f"  PASS  {tid}")
                npass += 1
            except Skip as e:
                print(f"  SKIP  {tid}  ({e})")
                nskip += 1
            except Fail as e:
                print(f"  FAIL  {tid}  ({e})")
                nfail += 1
            except Exception as e:  # noqa: BLE001
                print(f"  FAIL  {tid}  (crash: {type(e).__name__}: {e})")
                nfail += 1
    print(f"\n{npass} passed, {nfail} failed, {nskip} skipped, {npass+nfail+nskip} total")
    return 1 if nfail else 0


if __name__ == "__main__":
    sys.exit(main())
