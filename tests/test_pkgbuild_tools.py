#!/usr/bin/env python3
"""Regression tests for repository-local PKGBUILD maintenance tools."""

from __future__ import annotations

import hashlib
import json
import struct
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "tools"))

import pkgbuild_guard as guard  # noqa: E402
import pkgbuild_validate as validate  # noqa: E402


class OptimizationGuardTests(unittest.TestCase):
    def test_function_parser_skips_quoted_heredoc_body(self) -> None:
        text = """\
build() {
  cat <<'PROGRAM'
int main(void) {
  return 0;
}
PROGRAM
  echo PGO
}
next_function() {
  :
}
"""
        regions = guard.function_regions(text)
        self.assertEqual([region.name for region in regions], ["build", "next_function"])
        self.assertTrue(regions[0].text.rstrip().endswith("}"))
        self.assertNotIn("next_function", regions[0].text)

    def test_lock_detects_added_protected_content(self) -> None:
        with tempfile.TemporaryDirectory() as temporary:
            repo = Path(temporary)
            pkgdir = repo / "packages" / "demo"
            pkgdir.mkdir(parents=True)
            pkgbuild = pkgdir / "PKGBUILD"
            pkgbuild.write_text(
                "pkgname=demo\npkgver=1\npkgrel=1\n"
                "pgo_build() {\n  echo PGO\n}\n"
                "build() { pgo_build; }\n",
                encoding="utf-8",
            )
            entry = guard.entry_for_pkgbuild(repo, pkgbuild)
            self.assertIsNotNone(entry)
            assert entry is not None
            self.assertEqual([], guard.check_entry(repo, "packages/demo/PKGBUILD", entry))

            pkgbuild.write_text(
                pkgbuild.read_text(encoding="utf-8") + "bolt_extra() { echo BOLT; }\n",
                encoding="utf-8",
            )
            errors = guard.check_entry(repo, "packages/demo/PKGBUILD", entry)
            self.assertTrue(any("bolt_extra" in error for error in errors), errors)

    def test_lock_detects_new_auxiliary_optimization_file(self) -> None:
        with tempfile.TemporaryDirectory() as temporary:
            repo = Path(temporary)
            pkgdir = repo / "packages" / "demo"
            pkgdir.mkdir(parents=True)
            pkgbuild = pkgdir / "PKGBUILD"
            pkgbuild.write_text(
                "pkgname=demo\npkgver=1\npkgrel=1\n"
                "build() { echo PGO; }\n",
                encoding="utf-8",
            )
            entry = guard.entry_for_pkgbuild(repo, pkgbuild)
            assert entry is not None
            (pkgdir / "training.sh").write_text("# PGO workload\n", encoding="utf-8")
            errors = guard.check_entry(repo, "packages/demo/PKGBUILD", entry)
            self.assertTrue(any("auxiliary" in error for error in errors), errors)


class PkgbuildValidatorTests(unittest.TestCase):
    def test_literal_brace_expansion_ignores_parameter_expansion(self) -> None:
        arrays = validate.arrays(
            "source=(https://example.invalid/${pkgver}/bundle{,.sig} local.patch)\n"
            "sha256sums=(SKIP SKIP SKIP)\n"
        )
        values, uncertain = validate.source_values(arrays) or ([], True)
        self.assertEqual(
            values,
            [
                "https://example.invalid/${pkgver}/bundle",
                "https://example.invalid/${pkgver}/bundle.sig",
                "local.patch",
            ],
        )
        self.assertFalse(uncertain)

    def test_url_fragment_does_not_hide_following_source_entry(self) -> None:
        arrays = validate.arrays(
            "source=(git+https://example.invalid/project.git#tag=v1 local.patch)\n"
            "# an ordinary comment after the completed array\n"
            "sha256sums=(SKIP SKIP)\n"
        )
        values, uncertain = validate.source_values(arrays) or ([], True)
        self.assertEqual(
            values,
            ["git+https://example.invalid/project.git#tag=v1", "local.patch"],
        )
        self.assertFalse(uncertain)

    def test_conditional_source_append_is_not_assumed_to_have_fixed_arity(self) -> None:
        arrays = validate.arrays(
            "source=(upstream.tar.gz)\nif true; then\n  source+=(optional.patch)\nfi\n"
        )
        values, uncertain = validate.source_values(arrays) or ([], False)
        self.assertEqual(values, ["upstream.tar.gz", "optional.patch"])
        self.assertTrue(uncertain)

    def test_validator_checks_local_source_digest(self) -> None:
        with tempfile.TemporaryDirectory() as temporary:
            repo = Path(temporary)
            pkgdir = repo / "packages" / "demo"
            pkgdir.mkdir(parents=True)
            patch = pkgdir / "fix.patch"
            patch.write_text("first version\n", encoding="utf-8")
            digest = hashlib.sha256(patch.read_bytes()).hexdigest()
            pkgbuild = pkgdir / "PKGBUILD"
            pkgbuild.write_text(
                "pkgname=demo\npkgver=1\npkgrel=1\n"
                "source=(fix.patch)\n"
                f"sha256sums=('{digest}')\n",
                encoding="utf-8",
            )
            result = validate.ValidationResult()
            validate.validate_recipe(repo, pkgbuild, False, result)
            self.assertEqual(result.errors, [])

            patch.write_text("changed version\n", encoding="utf-8")
            result = validate.ValidationResult()
            validate.validate_recipe(repo, pkgbuild, False, result)
            self.assertTrue(any("does not match local source" in finding.message for finding in result.errors))

    def test_embedded_workload_is_not_reported_as_missing_source(self) -> None:
        text = "cat > workload.cpp <<'EOF'\nint main() {}\nEOF\n"
        self.assertTrue(validate.is_generated_source(text, "workload.cpp"))


class LcccCacheTests(unittest.TestCase):
    """The release-tag hash-cache transport has to refuse everything else."""

    def setUp(self) -> None:
        tool_dir = ROOT / "toolchain-experimental" / "lccc-clang"
        if str(tool_dir) not in sys.path:
            sys.path.insert(0, str(tool_dir))
        import lccc_cache

        self.lccc_cache = lccc_cache

    def _git(self, repo: Path, *arguments: str) -> None:
        subprocess.run(
            ["git", "-C", str(repo), *arguments],
            check=True,
            capture_output=True,
        )

    def _tag_repository(self, repo: Path, payload: bytes, member: str, version: str) -> str:
        """Create a tag repository that stores ``payload`` in split parts."""
        repo.mkdir(parents=True, exist_ok=True)
        self._git(repo, "init", "--quiet")
        self._git(repo, "config", "user.email", "test@example.invalid")
        self._git(repo, "config", "user.name", "Test")
        (repo / "payload.bin").write_bytes(payload)
        self._git(repo, "add", "payload.bin")
        self._git(repo, "commit", "--quiet", "-m", "payload")

        # Store the member as two lexical parts, like the upstream tag does
        # for payloads that a host refuses to fetch as a single blob.
        half = len(payload) // 2
        (repo / f"{member}.part00").write_bytes(payload[:half])
        (repo / f"{member}.part01").write_bytes(payload[half:])
        self._git(repo, "add", ".")
        self._git(repo, "commit", "--quiet", "-m", "split")

        digest = hashlib.sha256(payload).hexdigest()
        manifest = f"{digest}  {member}\n".encode("utf-8")
        (repo / "MANIFEST.sha256").write_bytes(manifest)
        cache = json.dumps(
            {
                "schema": 1,
                "tools": {"demo": {"file": member, "sha256": digest, "version": version}},
            }
        ).encode("utf-8")
        (repo / "CACHE.json").write_bytes(cache)
        self._git(repo, "add", ".")
        self._git(repo, "commit", "--quiet", "-m", "metadata")
        self._git(repo, "tag", "cache-tag")
        return digest

    def _spec(self, directory: Path, digest: str, member: str, version: str) -> Path:
        spec = {
            "schema": 1,
            "repository": "example/project",
            "tag": "cache-tag",
            "release": None,
            "tag_metadata": {
                "manifest": {"member": "MANIFEST.sha256"},
                "cache": {"member": "CACHE.json"},
            },
            "payloads": {
                "demo": {
                    "version": version,
                    "member": member,
                    "sha256": digest,
                    "size": 12,
                    "kind": "tar.xz",
                    "root": "",
                }
            },
        }
        path = directory / "spec.json"
        path.write_text(json.dumps(spec), encoding="utf-8")
        return path

    def test_split_payload_is_reassembled_from_the_tag(self) -> None:
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            payload = b"hello world!"
            member = "demo-1.0.tar.xz"
            repo = root / "repo"
            digest = self._tag_repository(repo, payload, member, "1.0")
            spec = self._spec(root, digest, member, "1.0")

            loaded = self.lccc_cache.load_spec(spec)
            archive = root / member
            self.lccc_cache.materialise_from_tag(repo, loaded, loaded.payload("demo"), archive)
            self.assertEqual(archive.read_bytes(), payload)
            self.lccc_cache.verify_file(archive, loaded.payload("demo"))

    def test_digest_mismatch_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            payload = b"hello world!"
            member = "demo-1.0.tar.xz"
            repo = root / "repo"
            digest = self._tag_repository(repo, payload, member, "1.0")
            spec = self._spec(root, digest, member, "1.0")

            loaded = self.lccc_cache.load_spec(spec)
            wrong = self.lccc_cache.Payload(
                name="demo",
                version="1.0",
                member=member,
                sha256="0" * 64,
                size=len(payload),
                kind="tar.xz",
                root="",
            )
            archive = root / member
            archive.write_bytes(payload)
            with self.assertRaises(self.lccc_cache.CacheError):
                self.lccc_cache.verify_file(archive, wrong)

    def test_version_relabel_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            payload = b"hello world!"
            member = "demo-1.0.tar.xz"
            repo = root / "repo"
            digest = self._tag_repository(repo, payload, member, "1.0")
            spec = self._spec(root, digest, member, "2.0")

            loaded = self.lccc_cache.load_spec(spec)
            with self.assertRaises(self.lccc_cache.CacheError) as raised:
                self.lccc_cache.check_tag_promise(repo, loaded, loaded.payload("demo"))
            self.assertIn("refusing to relabel", str(raised.exception))

    def test_local_archive_is_verified_unpacked_and_kept(self) -> None:
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            source = root / "slice"
            (source / "bin").mkdir(parents=True)
            for name in ("clang", "clang-23"):
                (source / "bin" / name).write_text("#!/bin/sh\n", encoding="utf-8")
            member = "clang-test.tar.xz"
            archive = root / member
            with tarfile.open(archive, "w:xz") as tar:
                tar.add(source, arcname="slice")

            digest = hashlib.sha256(archive.read_bytes()).hexdigest()
            spec = {
                "schema": 1,
                "repository": "example/project",
                "tag": "cache-tag",
                "release": None,
                "tag_metadata": {"manifest": {"member": "MANIFEST.sha256"}, "cache": {"member": "CACHE.json"}},
                "payloads": {
                    "demo": {
                        "version": "1.0",
                        "member": member,
                        "sha256": digest,
                        "size": archive.stat().st_size,
                        "kind": "tar.xz",
                        "root": "slice",
                        "provides": ["bin/clang", "bin/clang-23"],
                    }
                },
            }
            spec_path = root / "spec.json"
            spec_path.write_text(json.dumps(spec), encoding="utf-8")
            destination = root / "out"

            status = self.lccc_cache.main(
                [
                    "--spec",
                    str(spec_path),
                    "materialize",
                    "--payload",
                    "demo",
                    "--archive",
                    str(archive),
                    "--dest",
                    str(destination),
                ]
            )
            self.assertEqual(status, 0)
            self.assertTrue(archive.exists(), "a caller supplied archive must not be deleted")
            self.assertTrue((destination / "slice" / "bin" / "clang-23").exists())

    def test_archive_with_escaping_symlink_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            member = "escape.tar.xz"
            archive = root / member
            with tarfile.open(archive, "w:xz") as tar:
                payload = b"outside"
                info = tarfile.TarInfo("slice/bin/evil")
                info.size = len(payload)
                tar.addfile(info, __import__("io").BytesIO(payload))
                link = tarfile.TarInfo("slice/bin/escape")
                link.type = tarfile.SYMTYPE
                link.linkname = "../../../../etc/passwd"
                tar.addfile(link)

            payload = self.lccc_cache.Payload(
                name="demo",
                version="1.0",
                member=member,
                sha256=hashlib.sha256(archive.read_bytes()).hexdigest(),
                size=archive.stat().st_size,
                kind="tar.xz",
                root="slice",
            )
            with self.assertRaises(self.lccc_cache.CacheError):
                self.lccc_cache.extract_archive(archive, payload, root / "out")

    def test_probe_reports_missing_executables(self) -> None:
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            (root / "bin").mkdir()
            (root / "bin" / "clang").write_text("", encoding="utf-8")
            missing = self.lccc_cache.probe(root, None, ["bin/clang", "bin/llvm-profdata"])
            self.assertEqual(missing, ["bin/llvm-profdata"])


class PgoTrainerModelTests(unittest.TestCase):
    """The tiny GGUF trainer has to stay a structurally valid GGUF file."""

    def _load(self):
        package_dir = ROOT / "packages" / "ollama"
        if str(package_dir) not in sys.path:
            sys.path.insert(0, str(package_dir))
        import make_pgo_model

        return make_pgo_model

    def _parse_header(self, payload: bytes) -> dict[str, object]:
        """Read the GGUF header/KV block with the same struct layout as gguf-py."""
        assert payload[:4] == b"GGUF"
        version, tensor_count, kv_count = struct.unpack_from("<IQQ", payload, 4)
        offset = 24
        fields: dict[str, object] = {}

        def read_string() -> str:
            nonlocal offset
            (length,) = struct.unpack_from("<Q", payload, offset)
            offset += 8
            value = payload[offset:offset + length].decode("utf-8")
            offset += length
            return value

        def read_value(vtype: int, array: bool = False):
            nonlocal offset
            if vtype in (0, 1, 2, 3):      # u8, i8, u16, i16
                fmt, size = "<B", 1
            elif vtype == 4:
                fmt, size = "<I", 4
            elif vtype == 5:
                fmt, size = "<i", 4
            elif vtype == 6:
                fmt, size = "<f", 4
            elif vtype == 7:
                fmt, size = "<B", 1
            elif vtype == 8:
                return read_string()
            elif vtype == 9:
                (item_type,) = struct.unpack_from("<I", payload, offset)
                offset += 4
                (count,) = struct.unpack_from("<Q", payload, offset)
                offset += 8
                return [read_value(item_type, True) for _ in range(count)]
            else:
                raise AssertionError(f"unhandled GGUF value type {vtype}")
            if array and vtype == 7:
                fmt, size = "<B", 1
            value = struct.unpack_from(fmt, payload, offset)[0]
            offset += size
            return value

        for _ in range(kv_count):
            key = read_string()
            (vtype,) = struct.unpack_from("<I", payload, offset)
            offset += 4
            fields[key] = read_value(vtype)
        tensors = []
        for _ in range(tensor_count):
            name = read_string()
            (n_dims,) = struct.unpack_from("<I", payload, offset)
            offset += 4
            dims = tuple(
                struct.unpack_from("<Q", payload, offset + 8 * index)[0]
                for index in range(n_dims)
            )
            offset += 8 * n_dims
            ggml_type, tensor_offset = struct.unpack_from("<IQ", payload, offset)
            offset += 12
            tensors.append((name, dims, ggml_type, tensor_offset))

        return {
            "version": version,
            "tensor_count": tensor_count,
            "kv_count": kv_count,
            "fields": fields,
            "tensors": tensors,
            "data_offset": offset,
        }

    def test_generated_model_is_a_valid_gguf(self) -> None:
        module = self._load()
        with tempfile.TemporaryDirectory() as temporary:
            target = Path(temporary) / "pgo.gguf"
            module.build(target, layers=2, width=64, vocab=512)
            payload = target.read_bytes()
            header = self._parse_header(payload)

        self.assertEqual(header["version"], 3)
        self.assertEqual(header["kv_count"], len(header["fields"]))
        fields = header["fields"]
        self.assertEqual(fields["general.architecture"], "llama")
        self.assertEqual(fields["llama.block_count"], 2)
        self.assertEqual(fields["llama.embedding_length"], 64)
        self.assertEqual(fields["llama.vocab_size"], 512)
        # 1 token embedding + 9 blocks per layer + output norm + output.
        self.assertEqual(header["tensor_count"], 1 + 9 * 2 + 2)
        self.assertEqual(len(fields["tokenizer.ggml.tokens"]), 512)
        self.assertEqual(len(fields["tokenizer.ggml.scores"]), 512)
        self.assertEqual(len(fields["tokenizer.ggml.token_type"]), 512)

    def test_tensor_data_is_aligned_and_complete(self) -> None:
        module = self._load()
        with tempfile.TemporaryDirectory() as temporary:
            target = Path(temporary) / "pgo.gguf"
            size = module.build(target, layers=1, width=32, vocab=400)
            payload = target.read_bytes()
        self.assertEqual(size, len(payload))
        # The tensor-info block is not required to end on an alignment
        # boundary; the tensor data section is, and its absolute start is
        # what gguf-py validates when it reads the file.
        header = self._parse_header(payload)
        self.assertEqual(len(payload) % 32, 0)
        names = [entry[0] for entry in header["tensors"]]
        self.assertEqual(names[0], "token_embd.weight")
        self.assertEqual(names[-1], "output.weight")
        # token_embd is (width, vocab) in llama.cpp's ggml order.
        self.assertEqual(header["tensors"][0][1], (32, 400))


if __name__ == "__main__":
    unittest.main()
