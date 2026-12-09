# ms178's archpkgbuilds

This repository contains a couple of customized PKGBUILDs for Arch Linux and custom patches that aim to maximize performance on my hardware. Some are heavily modified and might only be usable on CPUs which are compatible with recent CPU architectures. This repository is first and foremost focused for my personal use. It is also meant to demonstrate some ideas for further refinements and performance optimizations which could trickle down to the official PKGBUILDS and upstream projects eventually. These PKGBUILDS used to produce working binaries at the time they were uploaded. Nevertheless, Arch is a rolling release and some might carry outdated versions or patches with them. Please take a look at the PKGBUILD first to make sure they fit your personal needs. Be aware that a lot of packages are targeting the head of a development branch, it can happen that you end up with an unusable package even though everything went smoothly at first. Be prepared to get back to a safe state and use them at your own risk. I also cannot guarantee that they work everywhere and at any future point in time. I'll try to keep them up to date as long as I use them myself. I cannot make any promises for timely future updates though.

***WARNING: Be aware that the toolchain packages, the Kernel and my used compiler flags deliberatly favor performance over security. You might want to change some options/compiler flags for your machine.***

## Maintenance safeguards

The collection has repository-local static validation, a byte-sensitive PGO/BOLT
lock, and changed-package Arch preflight tooling.  See
[`maintenance/README.md`](maintenance/README.md) before updating a recipe.
The maintenance scope is `packages/**`; the toolchain directories are excluded
until explicitly scheduled.

## Toolchain hash cache

`toolchain-experimental/lccc-clang/` restores Clang/LLD from the verified
`ms178/lccc` hash cache.  The payload lives in the immutable `harness-cache-9`
tag and `lccc_cache.py` implements the restore: the expected SHA-256, size and
version are pinned in `cache-spec.json`, the tag's own `MANIFEST.sha256` and
`CACHE.json` are cross-checked, and a payload whose version does not match the
pin is refused instead of being relabelled.  Extraction rejects absolute
names, `..` components and links that leave the archive root, on interpreters
that predate `tarfile`'s safety filter as well.

The same tool works on a payload that is stored in split `.partNN` blobs
inside the tag:

```bash
python3 toolchain-experimental/lccc-clang/lccc_cache.py \
    --spec toolchain-experimental/lccc-clang/cache-spec.json \
    materialize --payload clang --transport tag --repo /path/to/lccc \
    --dest /tmp/lccc-cache
```

The upstream Clang slice ships the drivers, the headers and the ASan/UBSan
runtimes, but neither `llvm-profdata` nor the compiler-rt profile runtime, so
it cannot run an IR PGO pipeline on its own.  The package links the profile
runtime from Arch's `compiler-rt` package into the slice and depends on
`llvm` for `llvm-profdata`; it refuses to build when the clang major
versions diverge.
