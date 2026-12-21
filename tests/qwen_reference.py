"""Optional independent comparison with Transformers 5.5.0 on CPU.

Run from the repository root, after preparing the bundled ticket data.
Requires a CPU PyTorch installation and about 10 GiB of available RAM.
"""
import argparse
import json
import os
from pathlib import Path
import struct
import subprocess
import sys
import tempfile

from safetensors import safe_open
import torch
from transformers.models.qwen3_5.configuration_qwen3_5 import Qwen3_5TextConfig
from transformers.models.qwen3_5.modeling_qwen3_5 import Qwen3_5TextModel

sys.path.insert(0, str(Path("examples/llm").resolve()))
from prepare_qwen import WEIGHTS, encode


def read_logits(path, batches):
    with path.open("rb") as f:
        if f.read(8) != struct.pack("<4sI", b"FHK1", 2):
            raise ValueError("invalid FastHs logits file")
        for batch in batches:
            rows, cols = struct.unpack("<II", f.read(8))
            if rows != len(batch) or cols != 248320:
                raise ValueError("unexpected logits shape")
            yield torch.frombuffer(bytearray(f.read(cols * 4)), dtype=torch.float32)
            f.seek((rows - 1) * cols * 4, 1)


@torch.no_grad()
def check(model_dir, plan):
    batches = list(encode(model_dir, Path("examples/llm/tickets.jsonl")).values())
    with tempfile.TemporaryDirectory() as tmp:
        raw = Path(tmp) / "base.fhk"
        subprocess.run(["build/qwen-lora", "--logits", model_dir / WEIGHTS, plan, raw],
                       env=dict(os.environ, FASTHS_KUDA="cuda"), check=True, timeout=300)
        native = list(read_logits(raw, batches))
    config = Qwen3_5TextConfig(**json.loads((model_dir / "config.json").read_text())["text_config"])
    config._attn_implementation = "eager"
    with torch.device("meta"):
        model = Qwen3_5TextModel(config)
    with safe_open(model_dir / WEIGHTS, framework="pt") as f:
        prefix = "model.language_model."
        weights = {k[len(prefix):]: f.get_tensor(k).float() for k in f.keys() if k.startswith(prefix)}
    model.load_state_dict(weights, assign=True, strict=True)
    model.rotary_emb = model.rotary_emb.__class__(config)
    model.eval()
    for batch, actual in zip(batches, native):
        ids, _ = batch[0]
        hidden = model(input_ids=torch.tensor([ids]), use_cache=False).last_hidden_state[0, -1]
        ref = hidden @ model.embed_tokens.weight.T
        torch.testing.assert_close(actual, ref, rtol=1e-4, atol=1e-3)
        if actual.argmax() != ref.argmax():
            raise AssertionError("greedy prediction differs")
        print(f"tokens={len(ids)} top1={ref.argmax().item()} max_abs={(actual-ref).abs().max().item():.6g}")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("model", type=Path)
    parser.add_argument("plan", type=Path)
    args = parser.parse_args()
    torch.set_num_threads(6)
    check(args.model, args.plan)
