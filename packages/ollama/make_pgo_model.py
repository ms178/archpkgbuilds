#!/usr/bin/env python3
"""Build a tiny, runnable llama.cpp GGUF model for PGO training.

The Ollama PGO workload needs one model to make llama-server do real work.
Downloading a multi-gigabyte model during a package build is not acceptable,
so this script synthesises the smallest GGUF that llama.cpp still runs.

Two properties matter far more than model quality, because they decide which
code the profile actually describes:

* **It must be quantized before training.**  A dense F32 model never executes
  a single quantization kernel: measured against llama.cpp b12973, an F32
  trainer executed 0 ``vec_dot`` functions, while the same model quantized to
  Q4_K_M executed 52 of 56.  A real GGUF model is quantized, so training on
  F32 leaves the hottest kernels -- the ones PGO exists to optimise -- cold.
  The PKGBUILD therefore runs llama-quantize on this file before the workload;
  this script only produces the F32 input for that step.

* **It must be a mixture-of-experts model when the target is one.**  Ollama's
  real models are increasingly MoE (e.g. gemma4 26B.A4B, 128 experts, 8 used),
  whose FFN dispatch goes through ``mul_mat_id`` and the per-expert kernels
  rather than the dense matmul.  A dense trainer leaves that path almost
  untouched.  ``--experts`` switches every layer to MoE using the exact tensor
  layout llama.cpp wants (see below), which is what makes expert dispatch part
  of the profile.

The default shape is deliberately small -- four layers are enough to exercise
every kernel, and extra size costs build time without improving coverage.

Only the Python standard library is used, so the build environment does not
need numpy to produce the file.  The GGUF layout follows gguf-py: a header, a
metadata KV block, and tensor info + data blocks, all little endian.

Usage:
    python3 make_pgo_model.py OUTPUT.gguf [--layers N] [--width N] [--vocab N]
                                         [--experts N] [--experts-used N]

MoE tensor layout, as loaded by llama.cpp src/models/llama.cpp:

    blk.N.ffn_gate_inp.weight   [n_embd, n_expert]
    blk.N.ffn_down_exps.weight  [n_ff,   n_embd,   n_expert]
    blk.N.ffn_up_exps.weight    [n_embd, n_ff,     n_expert]

and -- this is the part that is easy to get wrong -- the expert tensors
*replace* the dense ffn_gate/ffn_down/ffn_up tensors rather than being added
to them.  Emitting both makes the loader expect tensors the file does not have
("done_getting_tensors: wrong number of tensors").  ffn_gate_exps is optional
upstream; this generator emits only the three required tensors so that the
file also stays small.
"""

from __future__ import annotations

import argparse
import math
import struct
from pathlib import Path

GGUF_MAGIC = b"GGUF"
GGUF_VERSION = 3
GGUF_DEFAULT_ALIGNMENT = 32

# GGUF metadata value types.
GGUF_TYPE_UINT32 = 4
GGUF_TYPE_FLOAT32 = 6
GGUF_TYPE_STRING = 8
GGUF_TYPE_ARRAY = 9

# GGML tensor types.
GGML_TYPE_F32 = 0
GGML_TYPE_F16 = 1

# GGML quantization/format registry value written into general.file_type.
GGML_FTYPE_MOSTLY_F16 = 1


class Writer:
    def __init__(self) -> None:
        self.buffer = bytearray()
        self.records = 0

    def _pack(self, fmt: str, *values: object) -> None:
        self.buffer += struct.pack("<" + fmt, *values)

    def u32(self, value: int) -> None:
        self._pack("I", value)

    def u64(self, value: int) -> None:
        self._pack("Q", value)

    def f32(self, value: float) -> None:
        self._pack("f", value)

    def string(self, value: str) -> None:
        raw = value.encode("utf-8")
        self.u64(len(raw))
        self.buffer += raw

    def kv_header(self, key: str, value_type: int) -> None:
        self.records += 1
        self.string(key)
        self.u32(value_type)

    def kv_u32(self, key: str, value: int) -> None:
        self.kv_header(key, GGUF_TYPE_UINT32)
        self.u32(value)

    def kv_f32(self, key: str, value: float) -> None:
        self.kv_header(key, GGUF_TYPE_FLOAT32)
        self.f32(value)

    def kv_string(self, key: str, value: str) -> None:
        self.kv_header(key, GGUF_TYPE_STRING)
        self.string(value)

    def kv_string_array(self, key: str, values: list[str]) -> None:
        self.kv_header(key, GGUF_TYPE_ARRAY)
        self.u32(GGUF_TYPE_STRING)
        self.u64(len(values))
        for value in values:
            self.string(value)

    def kv_f32_array(self, key: str, values: list[float]) -> None:
        self.kv_header(key, GGUF_TYPE_ARRAY)
        self.u32(GGUF_TYPE_FLOAT32)
        self.u64(len(values))
        for value in values:
            self.f32(value)

    def kv_i32_array(self, key: str, values: list[int]) -> None:
        self.kv_header(key, GGUF_TYPE_ARRAY)
        self.u32(5)  # GGUF_TYPE_INT32
        self.u64(len(values))
        for value in values:
            self._pack("i", value)

    def kv_bool(self, key: str, value: bool) -> None:
        self.kv_header(key, 7)  # GGUF_TYPE_BOOL
        self._pack("?", value)


def tokenizer_tokens(vocab: int) -> list[str]:
    """A Llama-style vocabulary: specials, bytes, and a few words."""
    if vocab < 300:
        raise SystemExit("--vocab must be at least 300 to hold the byte alphabet")

    tokens = ["<unk>", "<s>", "</s>", "<|im_start|>", "<|im_end|>", "<pad>"]
    tokens += [f"<0x{byte:02X}>" for byte in range(256)]
    words = [
        "▁the", "▁a", "▁ai", "▁model", "▁test", "▁run", "▁code", "▁and",
        "▁of", "▁to", "▁is", "▁in", "▁for", "▁with", "▁data", "▁hello",
        "▁world", "▁write", "▁prompt", "▁output", "▁fast", "▁slow",
        ".", ",", "!", "?", ":", ";", "-", "(", ")", "\n", " ",
    ]
    tokens += words
    filler = 0
    while len(tokens) < vocab:
        tokens.append(f"▁tok{filler}")
        filler += 1
    return tokens[:vocab]


def tensor(name: str, shape: tuple[int, ...], dtype: int, offset: int) -> bytes:
    """Serialise one tensor info record."""
    buffer = bytearray()
    raw_name = name.encode("utf-8")
    buffer += struct.pack("<Q", len(raw_name))
    buffer += raw_name
    buffer += struct.pack("<I", len(shape))
    for dimension in shape:
        buffer += struct.pack("<Q", dimension)
    buffer += struct.pack("<I", dtype)
    buffer += struct.pack("<Q", offset)
    return bytes(buffer)


def element_count(shape: tuple[int, ...]) -> int:
    return math.prod(shape)


def build(
    path: Path,
    layers: int,
    width: int,
    vocab: int,
    experts: int = 0,
    experts_used: int = 0,
) -> int:
    heads = max(1, width // 16)
    ffn = width * 2
    context = 2048
    tokens = tokenizer_tokens(vocab)

    tensors: list[tuple[str, tuple[int, ...]]] = [
        ("token_embd.weight", (width, vocab)),
    ]
    for layer in range(layers):
        prefix = f"blk.{layer}."
        tensors += [
            (prefix + "attn_norm.weight", (width,)),
            (prefix + "attn_q.weight", (width, width)),
            (prefix + "attn_k.weight", (width, width)),
            (prefix + "attn_v.weight", (width, width)),
            (prefix + "attn_output.weight", (width, width)),
            (prefix + "ffn_norm.weight", (width,)),
        ]
        if experts:
            # MoE layer.  The expert tensors REPLACE the dense FFN, matching
            # llama.cpp's own tensor creation when n_expert > 0; emitting both
            # sets makes the loader reject the file.  The down projection is
            # [n_ff, n_embd, n_expert], not the other way round.
            tensors += [
                (prefix + "ffn_gate_inp.weight", (width, experts)),
                (prefix + "ffn_down_exps.weight", (ffn, width, experts)),
                (prefix + "ffn_up_exps.weight", (width, ffn, experts)),
            ]
        else:
            tensors += [
                (prefix + "ffn_gate.weight", (width, ffn)),
                (prefix + "ffn_down.weight", (ffn, width)),
                (prefix + "ffn_up.weight", (width, ffn)),
            ]
    tensors.append(("output_norm.weight", (width,)))
    tensors.append(("output.weight", (width, vocab)))

    # Normalisation weights are 1.0, everything else small deterministic noise.
    infos = bytearray()
    data = bytearray()
    for index, (name, shape) in enumerate(tensors):
        counts = element_count(shape)
        values = []
        for element in range(counts):
            if name.endswith("_norm.weight"):
                values.append(1.0)
            else:
                # Cheap deterministic pseudo-random pattern around zero.
                seed = (index * 7919 + element * 104729) % 1000
                values.append((seed / 1000.0 - 0.5) * 0.08)
        payload = struct.pack(f"<{counts}f", *values)
        infos += tensor(name, shape, GGML_TYPE_F32, len(data))
        data += payload
        padding = (-len(data)) % GGUF_DEFAULT_ALIGNMENT
        data += b"\x00" * padding

    kv = Writer()
    kv.kv_string("general.architecture", "llama")
    kv.kv_string("general.name", "ollama-pgo-trainer")
    kv.kv_string(
        "general.description",
        "Tiny {} model built for Ollama PGO training".format(
            "MoE" if experts else "dense"
        ),
    )
    kv.kv_string("general.author", "archpkgbuilds")
    kv.kv_u32("general.file_type", GGML_FTYPE_MOSTLY_F16)
    kv.kv_u32("general.quantization_version", 2)
    kv.kv_u32("llama.vocab_size", vocab)
    kv.kv_u32("llama.context_length", context)
    kv.kv_u32("llama.embedding_length", width)
    kv.kv_u32("llama.block_count", layers)
    kv.kv_u32("llama.feed_forward_length", ffn)
    if experts:
        # llama.expert_count alone is not enough: llama.cpp reads
        # llama.expert_used_count for the top-k routing, and a value of zero
        # makes the model unusable.
        kv.kv_u32("llama.expert_count", experts)
        kv.kv_u32("llama.expert_used_count", experts_used or max(1, experts // 8))
    kv.kv_u32("llama.attention.head_count", heads)
    kv.kv_u32("llama.attention.head_count_kv", heads)
    kv.kv_f32("llama.attention.layer_norm_rms_epsilon", 1e-5)
    kv.kv_u32("llama.rope.dimension_count", width // heads)
    kv.kv_f32("llama.rope.freq_base", 10000.0)
    kv.kv_u32("llama.attention.key_length", width // heads)
    kv.kv_u32("llama.attention.value_length", width // heads)
    kv.kv_string("tokenizer.ggml.model", "llama")
    kv.kv_string("tokenizer.ggml.pre", "default")
    kv.kv_string_array("tokenizer.ggml.tokens", tokens)
    kv.kv_f32_array("tokenizer.ggml.scores", [0.0] * vocab)
    kv.kv_i32_array("tokenizer.ggml.token_type", [1] * 6 + [6] * 256 + [1] * (vocab - 262))
    kv.kv_u32("tokenizer.ggml.bos_token_id", 1)
    kv.kv_u32("tokenizer.ggml.eos_token_id", 2)
    kv.kv_u32("tokenizer.ggml.unknown_token_id", 0)
    kv.kv_u32("tokenizer.ggml.padding_token_id", 5)
    kv.kv_bool("tokenizer.ggml.add_bos_token", True)
    kv.kv_bool("tokenizer.ggml.add_eos_token", False)

    header = bytearray()
    header += GGUF_MAGIC
    header += struct.pack("<I", GGUF_VERSION)
    header += struct.pack("<Q", len(tensors))
    header += struct.pack("<Q", kv.records)
    header += kv.buffer
    header += infos
    # Tensor data begins after aligning the metadata block, exactly like
    # GGUFWriter.write_header_to_file() does.
    header += b"\x00" * ((-len(header)) % GGUF_DEFAULT_ALIGNMENT)
    header += data

    path.write_bytes(bytes(header))
    return len(header)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("output", type=Path)
    parser.add_argument("--layers", type=int, default=2)
    parser.add_argument("--width", type=int, default=64)
    parser.add_argument("--vocab", type=int, default=512)
    parser.add_argument(
        "--experts",
        type=int,
        default=0,
        help="experts per layer; 0 builds a dense model (default: 0)",
    )
    parser.add_argument(
        "--experts-used",
        type=int,
        default=0,
        help="experts activated per token; defaults to experts/8",
    )
    args = parser.parse_args()
    if args.experts and not args.experts_used:
        args.experts_used = max(1, args.experts // 8)
    if args.experts_used and not args.experts:
        parser.error("--experts-used requires --experts")
    if args.experts_used > args.experts:
        parser.error("--experts-used cannot exceed --experts")
    size = build(
        args.output,
        args.layers,
        args.width,
        args.vocab,
        args.experts,
        args.experts_used,
    )
    shape = "dense" if not args.experts else f"MoE {args.experts}x{args.experts_used}"
    print(
        f"[make_pgo_model] wrote {args.output} ({size} bytes, {args.layers} layers, "
        f"width {args.width}, vocab {args.vocab}, {shape})"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
