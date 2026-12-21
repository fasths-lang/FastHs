"""Prepare offsets and token IDs only. All model computation runs in FastHs/KUDA."""
import argparse
import hashlib
import json
from pathlib import Path
import struct
import subprocess

from jinja2.sandbox import ImmutableSandboxedEnvironment
from tokenizers import Tokenizer

REVISION = "15852e8c16360a2fea060d615a32b45270f8a8fc"
WEIGHTS = "model.safetensors-00001-of-00001.safetensors"
SHA256 = "aa33250c4fc64891ddfaba3a314fd9542ea371843c387178b425fbcc5ed680b1"


FILES = {
    "config.json": "ed1c1723241f23f7f4e23430759cbd7dcfb4103cbdfe052bfe7626b57c2615b4",
    "tokenizer.json": "5f9e4d4901a92b997e463c1f46055088b6cca5ca61a6522d1b9f64c4bb81cb42",
    "chat_template.jinja": "273d8e0e683b885071fb17e08d71e5f2a5ddfb5309756181681de4f5a1822d80",
    WEIGHTS: SHA256,
}


def verify(path, expected):
    digest = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(8 << 20), b""):
            digest.update(chunk)
    if digest.hexdigest() != expected:
        raise ValueError(f"{path} does not match Qwen3.5-2B {REVISION}")


def ensure_files(model, download):
    if download:
        model.mkdir(parents=True, exist_ok=True)
    for name, expected in FILES.items():
        path = model / name
        if path.is_file() or not download:
            verify(path, expected)
            continue
        tmp = model / (name + ".partial")
        url = f"https://huggingface.co/Qwen/Qwen3.5-2B/resolve/{REVISION}/{name}"
        # Restart curl to recalculate the Range offset after a partial transfer.
        for attempt in range(10):
            cmd = ["curl", "-fLSs", "--connect-timeout", "20", "--speed-limit", "10000",
                   "--speed-time", "60", "-C", "-", "-o", str(tmp), url]
            if subprocess.run(cmd).returncode == 0:
                break
        verify(tmp, expected)
        tmp.rename(path)


def offsets(path):
    with path.open("rb") as f:
        size, = struct.unpack("<Q", f.read(8))
        header = json.loads(f.read(size))

    def weight(name, shape, dtype="BF16"):
        entry = header["model.language_model." + name]
        if entry["shape"] != shape or entry["dtype"] != dtype:
            raise ValueError(f"unexpected {name} metadata")
        start, end = entry["data_offsets"]
        return struct.pack("<QQ", 8 + size + start, end - start)

    yield weight("embed_tokens.weight", [248320, 2048])
    yield weight("norm.weight", [2048])
    for i in range(24):
        prefix = f"layers.{i}."
        for key in ("input_layernorm", "post_attention_layernorm"):
            yield weight(prefix + key + ".weight", [2048])
        for key in ("gate_proj", "up_proj", "down_proj"):
            shape = [2048, 6144] if key == "down_proj" else [6144, 2048]
            yield weight(prefix + "mlp." + key + ".weight", shape)
        if i % 4 == 3:
            prefix += "self_attn."
            for key, rows in (("q", 4096), ("k", 512), ("v", 512), ("o", 2048)):
                yield weight(prefix + key + "_proj.weight", [rows, 2048])
            for key in ("q", "k"):
                yield weight(prefix + key + "_norm.weight", [256])
        else:
            prefix += "linear_attn."
            for key, rows in (("qkv", 6144), ("z", 2048), ("a", 16), ("b", 16)):
                yield weight(prefix + "in_proj_" + key + ".weight", [rows, 2048])
            yield weight(prefix + "out_proj.weight", [2048, 2048])
            yield weight(prefix + "conv1d.weight", [6144, 1, 4])
            yield weight(prefix + "norm.weight", [128], "F32")
            yield weight(prefix + "dt_bias", [16])
            yield weight(prefix + "A_log", [16], "F32")


def encode(model, data):
    tokenizer = Tokenizer.from_file(str(model / "tokenizer.json"))
    template = ImmutableSandboxedEnvironment().from_string(
        (model / "chat_template.jinja").read_text(encoding="utf8"))
    seen = set()
    batches = {"train": [], "test": []}
    for line in data.read_text(encoding="utf8").splitlines():
        sample = json.loads(line)
        text = sample["text"].strip()
        if not text or text in seen:
            raise ValueError(f"empty or repeated ticket {text!r}")
        seen.add(text)
        question = "Route the ticket to A, B or C. Reply with a single letter.\nTicket: " + text
        prompt = template.render(messages=[dict(role="user", content=question)],
                                 add_generation_prompt=True, enable_thinking=False)
        ids = tokenizer.encode(prompt, add_special_tokens=False).ids
        answer = tokenizer.encode(prompt + sample["label"], add_special_tokens=False).ids
        if len(ids) > 128 or answer[:-1] != ids or sample["label"] not in ("A", "B", "C"):
            raise ValueError(f"expected <=128 tokens and one A/B/C answer for {text}")
        batches[sample["split"]].append((ids, answer[-1]))
    return batches


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("model", type=Path)
    parser.add_argument("out", type=Path)
    parser.add_argument("--data", type=Path, default=Path(__file__).with_name("tickets.jsonl"))
    parser.add_argument("--download", action="store_true", help="fetch missing pinned files with curl")
    args = parser.parse_args()
    ensure_files(args.model, args.download)
    batches = encode(args.model, args.data)
    index = b"".join(offsets(args.model / WEIGHTS))
    counts = [len(batch) for batch in batches.values()]
    if not all(0 < n <= 64 for n in counts):
        raise ValueError("need 1..64 tickets per split")
    with args.out.open("wb") as out:
        out.write(struct.pack("<8sII", b"FHQ35v1", *counts))
        out.write(index)
        for batch in batches.values():
            for ids, target in batch:
                out.write(struct.pack(f"<II{len(ids)}I", len(ids), target, *ids))
    print(f"Qwen3.5-2B verified, train={counts[0]} test={counts[1]}, wrote {args.out}")


if __name__ == "__main__":
    main()
