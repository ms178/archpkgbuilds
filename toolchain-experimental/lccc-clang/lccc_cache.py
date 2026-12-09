#!/usr/bin/env python3
"""Restore toolchain payloads from the ms178/lccc verified hash cache.

The upstream ``ms178/lccc`` repository publishes its reviewed toolchain
payloads through two transports:

``tag``
    An immutable git tag (``harness-cache-9``) whose tree stores the payloads
    as blobs.  Large payloads are split into ``<member>.partNN`` chunks; the
    chunks are concatenated in lexical order, which reproduces the payload
    byte for byte.

``release``
    A content addressed release asset.  The asset name embeds the SHA-256 of
    the payload, so the download URL already carries the digest that has to be
    verified.

This tool implements the restore side of that mechanism with the guarantees
upstream asks for:

* The expected SHA-256 and size are pinned in a reviewable spec file.  They
  are **not** taken from the tag that is being restored, so a rewritten tag
  cannot vouch for itself.  When a tag checkout is available the tool
  additionally cross-checks the in-tree ``MANIFEST.sha256`` and reports both
  digests when they disagree.
* A payload is never relabelled.  The version recorded in the tag's
  ``CACHE.json`` has to match the version pinned in the spec, otherwise the
  restore fails.  This is what keeps the upstream ``cache-lock.json``
  (Rust 1.100.1) and the tag transport (Rust 1.99.1) from silently
  substituting one for the other.
* Extraction is performed into a caller supplied directory and the tool can
  probe the extracted tree for the executables a consumer needs.  The Clang
  slice deliberately ships without ``llvm-profdata``; the probe reports that
  explicitly instead of letting a consumer discover it at profile merge time.

Only the Python standard library is used so that the tool can run inside a
minimal build environment.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import shutil
import subprocess
import sys
import tarfile
import urllib.error
import urllib.request
from dataclasses import dataclass
from pathlib import Path
from typing import Iterable

SPEC_SCHEMA = 1
DEFAULT_USER_AGENT = "archpkgbuilds-lccc-cache/1"


class CacheError(Exception):
    """A restore failed.  The message is meant to be shown to the user."""


@dataclass(frozen=True)
class Payload:
    name: str
    version: str
    member: str
    sha256: str
    size: int
    kind: str
    root: str
    release_asset: str | None = None
    provides: tuple[str, ...] = ()
    missing: tuple[str, ...] = ()
    note: str | None = None


@dataclass(frozen=True)
class Spec:
    repository: str
    tag: str
    release: str | None
    payloads: dict[str, Payload]
    manifest_member: str
    manifest_sha256: str | None
    cache_member: str
    cache_sha256: str | None

    def payload(self, name: str) -> Payload:
        try:
            return self.payloads[name]
        except KeyError:
            known = ", ".join(sorted(self.payloads)) or "<none>"
            raise CacheError(f"unknown payload {name!r}; known payloads: {known}") from None


def _require(mapping: dict, key: str, context: str):
    if key not in mapping:
        raise CacheError(f"{context}: missing required key {key!r}")
    return mapping[key]


def load_spec(path: Path) -> Spec:
    try:
        raw = json.loads(path.read_text(encoding="utf-8"))
    except OSError as error:
        raise CacheError(f"cannot read spec {path}: {error}") from error
    except json.JSONDecodeError as error:
        raise CacheError(f"spec {path} is not valid JSON: {error}") from error

    schema = raw.get("schema")
    if schema != SPEC_SCHEMA:
        raise CacheError(f"unsupported spec schema {schema!r} (expected {SPEC_SCHEMA})")

    metadata = raw.get("tag_metadata", {})
    manifest = metadata.get("manifest", {})
    cache = metadata.get("cache", {})

    payloads: dict[str, Payload] = {}
    for name, entry in raw.get("payloads", {}).items():
        context = f"payload {name!r}"
        payloads[name] = Payload(
            name=name,
            version=str(_require(entry, "version", context)),
            member=str(_require(entry, "member", context)),
            sha256=str(_require(entry, "sha256", context)).lower(),
            size=int(_require(entry, "size", context)),
            kind=str(entry.get("kind", "tar.xz")),
            root=str(entry.get("root", "")),
            release_asset=entry.get("release_asset"),
            provides=tuple(entry.get("provides", ())),
            missing=tuple(entry.get("missing", ())),
            note=entry.get("note"),
        )

    return Spec(
        repository=str(_require(raw, "repository", "spec")),
        tag=str(_require(raw, "tag", "spec")),
        release=raw.get("release"),
        payloads=payloads,
        manifest_member=str(manifest.get("member", "MANIFEST.sha256")),
        manifest_sha256=manifest.get("sha256"),
        cache_member=str(cache.get("member", "CACHE.json")),
        cache_sha256=cache.get("sha256"),
    )


def sha256_file(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for chunk in iter(lambda: handle.read(1024 * 1024), b""):
            digest.update(chunk)
    return digest.hexdigest()


def verify_file(path: Path, payload: Payload) -> None:
    """Check a materialised payload against the pinned digest and size."""
    if not path.is_file():
        raise CacheError(f"payload {payload.name}: {path} does not exist")
    size = path.stat().st_size
    if size != payload.size:
        raise CacheError(
            f"payload {payload.name}: size mismatch for {path}\n"
            f"  expected: {payload.size}\n"
            f"  actual:   {size}"
        )
    actual = sha256_file(path)
    if actual != payload.sha256:
        raise CacheError(
            f"payload {payload.name}: digest mismatch for {path}\n"
            f"  expected: {payload.sha256}\n"
            f"  actual:   {actual}"
        )


def _run_git(repo: Path, *arguments: str) -> str:
    try:
        result = subprocess.run(
            ["git", "-C", str(repo), *arguments],
            check=True,
            capture_output=True,
            text=True,
        )
    except FileNotFoundError:
        raise CacheError("git is required to read the tag transport") from None
    except subprocess.CalledProcessError as error:
        raise CacheError(f"git {' '.join(arguments)} failed: {error.stderr.strip()}") from error
    return result.stdout


def tag_members(repo: Path, tag: str) -> list[str]:
    return [line for line in _run_git(repo, "ls-tree", "--name-only", tag).splitlines() if line]


def materialise_from_tag(repo: Path, spec: Spec, payload: Payload, destination: Path) -> None:
    """Materialise a payload from the immutable tag.

    A member may be stored whole or split into ``<member>.partNN`` chunks.
    Concatenating the chunks in lexical order reproduces the member byte for
    byte; the digest check afterwards is what proves it, so the split width is
    not part of any contract.
    """
    members = tag_members(repo, spec.tag)
    if payload.member in members:
        blob = subprocess.run(
            ["git", "-C", str(repo), "cat-file", "blob", f"{spec.tag}:{payload.member}"],
            check=True,
            capture_output=True,
        ).stdout
        destination.write_bytes(blob)
        return

    prefix = f"{payload.member}.part"
    parts = sorted(name for name in members if name.startswith(prefix) and name[len(prefix) :].isdigit())
    if not parts:
        raise CacheError(
            f"payload {payload.name}: {payload.member} is not part of tag {spec.tag}"
        )
    with destination.open("wb") as handle:
        for part in parts:
            blob = subprocess.run(
                ["git", "-C", str(repo), "cat-file", "blob", f"{spec.tag}:{part}"],
                check=True,
                capture_output=True,
            ).stdout
            handle.write(blob)


def tag_manifest_digests(repo: Path, spec: Spec) -> dict[str, str]:
    """Return the digest table recorded in the tag's own MANIFEST."""
    members = tag_members(repo, spec.tag)
    name = spec.manifest_member
    if name not in members:
        name = f"{name}.part00"
    if name not in members:
        raise CacheError(f"tag {spec.tag} does not carry {spec.manifest_member}")
    blob = subprocess.run(
        ["git", "-C", str(repo), "cat-file", "blob", f"{spec.tag}:{name}"],
        check=True,
        capture_output=True,
    ).stdout.decode("utf-8", "replace")
    digests: dict[str, str] = {}
    for line in blob.splitlines():
        parts = line.split()
        if len(parts) == 2 and len(parts[0]) == 64:
            digests[parts[1]] = parts[0].lower()
    return digests


def tag_cache_metadata(repo: Path, spec: Spec) -> dict:
    members = tag_members(repo, spec.tag)
    name = spec.cache_member
    if name not in members:
        name = f"{name}.part00"
    if name not in members:
        raise CacheError(f"tag {spec.tag} does not carry {spec.cache_member}")
    blob = subprocess.run(
        ["git", "-C", str(repo), "cat-file", "blob", f"{spec.tag}:{name}"],
        check=True,
        capture_output=True,
    ).stdout
    return json.loads(blob.decode("utf-8"))


def check_tag_promise(repo: Path, spec: Spec, payload: Payload) -> None:
    """Cross-check the pinned digests against the tag's own manifest.

    The pinned values are the authority; the manifest is only allowed to
    agree with them.  A disagreement is reported with both digests so that a
    re-issued tag fails loudly instead of silently.
    """
    digests = tag_manifest_digests(repo, spec)
    recorded = digests.get(payload.member)
    if recorded is None:
        raise CacheError(
            f"payload {payload.name}: {payload.member} is not listed in {spec.manifest_member}"
        )
    if recorded != payload.sha256:
        raise CacheError(
            f"payload {payload.name}: the tag manifest and the pinned digest disagree\n"
            f"  pinned:    {payload.sha256}\n"
            f"  manifest:  {recorded}"
        )
    if spec.manifest_sha256:
        actual = sha256_file_of_tag_blob(repo, spec, spec.manifest_member)
        if actual and actual != spec.manifest_sha256:
            raise CacheError(
                f"{spec.manifest_member} in tag {spec.tag} does not match the pinned digest\n"
                f"  pinned:   {spec.manifest_sha256}\n"
                f"  actual:   {actual}"
            )

    metadata = tag_cache_metadata(repo, spec)
    tools = metadata.get("tools", {})
    entry = tools.get(payload.name)
    if entry is None:
        return
    tagged_version = str(entry.get("version", ""))
    if tagged_version and tagged_version != payload.version:
        raise CacheError(
            f"payload {payload.name}: the tag carries version {tagged_version} but the spec "
            f"pins {payload.version}; refusing to relabel the payload"
        )
    tagged_digest = str(entry.get("sha256", "")).lower()
    if tagged_digest and tagged_digest != payload.sha256:
        raise CacheError(
            f"payload {payload.name}: the tag metadata and the pinned digest disagree\n"
            f"  pinned:   {payload.sha256}\n"
            f"  metadata: {tagged_digest}"
        )


def sha256_file_of_tag_blob(repo: Path, spec: Spec, member: str) -> str | None:
    members = tag_members(repo, spec.tag)
    name = member if member in members else f"{member}.part00"
    if name not in members:
        return None
    blob = subprocess.run(
        ["git", "-C", str(repo), "cat-file", "blob", f"{spec.tag}:{name}"],
        check=True,
        capture_output=True,
    ).stdout
    return hashlib.sha256(blob).hexdigest()


def release_url(spec: Spec, payload: Payload) -> str:
    if not spec.release:
        raise CacheError("the spec does not pin a release; the release transport is unavailable")
    if not payload.release_asset:
        raise CacheError(f"payload {payload.name} does not pin a release asset name")
    return (
        f"https://github.com/{spec.repository}/releases/download/"
        f"{spec.release}/{payload.release_asset}"
    )


def download(url: str, destination: Path) -> None:
    request = urllib.request.Request(url, headers={"User-Agent": DEFAULT_USER_AGENT})
    try:
        with urllib.request.urlopen(request) as response, destination.open("wb") as handle:
            shutil.copyfileobj(response, handle, length=1024 * 1024)
    except urllib.error.URLError as error:
        raise CacheError(f"cannot download {url}: {error}") from error
    except OSError as error:
        raise CacheError(f"cannot write {destination}: {error}") from error


def extract_archive(archive: Path, payload: Payload, destination: Path) -> Path:
    destination.mkdir(parents=True, exist_ok=True)
    if payload.kind == "tar.xz":
        mode = "r:xz"
    elif payload.kind == "tar.gz":
        mode = "r:gz"
    elif payload.kind == "tar.zst":
        mode = "r:zst"
    elif payload.kind == "tar":
        mode = "r:"
    else:
        raise CacheError(f"payload {payload.name}: unsupported archive kind {payload.kind!r}")

    try:
        with tarfile.open(archive, mode) as tar:
            _reject_unsafe_members(tar)
            # "data" strips setuid/setgid bits and refuses links that leave
            # the destination, which the manual member check alone cannot
            # catch (a symlink member may point anywhere).
            if hasattr(tarfile, "data_filter"):
                tar.extractall(destination, filter="data")
            else:  # Python < 3.12
                tar.extractall(destination)
    except tarfile.TarError as error:
        raise CacheError(f"cannot unpack {archive}: {error}") from error

    root = destination / payload.root if payload.root else destination
    if not root.is_dir():
        raise CacheError(
            f"payload {payload.name}: expected the archive to contain {payload.root!r}"
        )
    return root


def _reject_unsafe_members(tar: tarfile.TarFile) -> None:
    """Refuse members that would write outside the destination.

    ``tarfile`` only gained a safety filter in Python 3.12, and the build host
    may run an older interpreter, so the checks are done here as well: absolute
    names, ``..`` components, and links whose resolved target leaves the
    archive root are all rejected.
    """
    for member in tar.getmembers():
        name = member.name
        if name.startswith("/") or ".." in Path(name).parts:
            raise CacheError(f"refusing to unpack unsafe archive member {name!r}")
        if member.issym() or member.islnk():
            target = Path(member.linkname)
            if target.is_absolute() or ".." in target.parts:
                raise CacheError(
                    f"refusing to unpack {name!r}: link target {member.linkname!r} "
                    "leaves the archive root"
                )
            resolved = (Path(name).parent / target)
            if any(part == ".." for part in resolved.parts):
                raise CacheError(
                    f"refusing to unpack {name!r}: link target {member.linkname!r} "
                    "leaves the archive root"
                )


def probe(root: Path, payload: Payload, required: Iterable[str]) -> list[str]:
    """Return the list of missing executables below ``root``."""
    missing: list[str] = []
    for name in required:
        if not (root / name).exists():
            missing.append(name)
    return missing


def command_info(args: argparse.Namespace) -> int:
    spec = load_spec(Path(args.spec))
    print(f"repository: {spec.repository}")
    print(f"tag:        {spec.tag}")
    print(f"release:    {spec.release or '<none>'}")
    for name in sorted(spec.payloads):
        payload = spec.payloads[name]
        print(f"  {name}:")
        print(f"    version: {payload.version}")
        print(f"    member:  {payload.member}")
        print(f"    sha256:  {payload.sha256}")
        print(f"    size:    {payload.size}")
        if payload.note:
            print(f"    note:    {payload.note}")
    return 0


def command_materialize(args: argparse.Namespace) -> int:
    spec = load_spec(Path(args.spec))
    payload = spec.payload(args.payload)
    destination = Path(args.dest)
    destination.mkdir(parents=True, exist_ok=True)

    if args.transport == "tag" and not args.repo:
        raise CacheError("the tag transport needs a local clone (--repo)")

    archive = destination / payload.member
    fetched = False
    if args.archive:
        archive = Path(args.archive)
        print(f"[lccc-cache] using the local archive {archive}")
    elif args.transport in ("release", "auto"):
        try:
            url = release_url(spec, payload)
            print(f"[lccc-cache] downloading {url}")
            download(url, archive)
            fetched = True
        except CacheError:
            if args.transport == "release":
                raise
            print("[lccc-cache] release transport unavailable, falling back to the tag")
    if not fetched and not args.archive:
        if not args.repo:
            raise CacheError("no transport could provide the payload")
        print(f"[lccc-cache] materialising {payload.member} from tag {spec.tag}")
        materialise_from_tag(Path(args.repo), spec, payload, archive)

    verify_file(archive, payload)
    print(f"[lccc-cache] digest verified: {payload.sha256}")

    if args.repo:
        check_tag_promise(Path(args.repo), spec, payload)
        print("[lccc-cache] the tag manifest agrees with the pinned digest")

    root = extract_archive(archive, payload, destination)
    print(f"[lccc-cache] extracted to {root}")

    missing = probe(root, payload, payload.provides)
    if missing:
        raise CacheError(
            f"payload {payload.name}: the extracted tree is missing {', '.join(missing)}"
        )
    absent = probe(root, payload, payload.missing)
    if absent:
        print(
            f"[lccc-cache] note: {payload.name} does not ship {', '.join(absent)}; "
            "consumers that need it must provide it separately"
        )
    if not args.keep_archive and not args.archive:
        archive.unlink()
    return 0


def command_verify(args: argparse.Namespace) -> int:
    spec = load_spec(Path(args.spec))
    payload = spec.payload(args.payload)
    verify_file(Path(args.file), payload)
    print(f"[lccc-cache] {payload.name}: digest verified ({payload.sha256})")
    if args.repo:
        check_tag_promise(Path(args.repo), spec, payload)
        print("[lccc-cache] the tag manifest agrees with the pinned digest")
    return 0


def command_probe(args: argparse.Namespace) -> int:
    spec = load_spec(Path(args.spec))
    payload = spec.payload(args.payload)
    root = Path(args.root)
    required = args.require or list(payload.provides)
    missing = probe(root, payload, required)
    for name in required:
        state = "missing" if name in missing else "present"
        print(f"[lccc-cache] {name}: {state}")
    return 1 if missing else 0


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--spec", required=True, help="path to the cache spec JSON")
    subparsers = parser.add_subparsers(dest="command", required=True)

    info = subparsers.add_parser("info", help="print the pinned payload table")
    info.set_defaults(handler=command_info)

    materialize = subparsers.add_parser(
        "materialize", help="restore, verify and unpack a payload"
    )
    materialize.add_argument("--payload", required=True)
    materialize.add_argument("--dest", required=True)
    materialize.add_argument("--transport", choices=("auto", "release", "tag"), default="auto")
    materialize.add_argument("--archive", help="use an already downloaded archive instead")
    materialize.add_argument("--repo", help="local clone of the cache repository")
    materialize.add_argument("--keep-archive", action="store_true")
    materialize.set_defaults(handler=command_materialize)

    verify = subparsers.add_parser("verify", help="verify an existing payload file")
    verify.add_argument("--payload", required=True)
    verify.add_argument("--file", required=True)
    verify.add_argument("--repo", help="local clone of the cache repository")
    verify.set_defaults(handler=command_verify)

    probe_parser = subparsers.add_parser("probe", help="check an extracted tree")
    probe_parser.add_argument("--payload", required=True)
    probe_parser.add_argument("--root", required=True)
    probe_parser.add_argument("--require", action="append", help="executable to look for")
    probe_parser.set_defaults(handler=command_probe)

    return parser


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    try:
        return int(args.handler(args))
    except CacheError as error:
        print(f"[lccc-cache] FATAL: {error}", file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
