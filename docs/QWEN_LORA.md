# Fine-tune a Qwen adapter

Use the text backbone of Qwen3.5-2B to classify short support tickets. Train only the low-rank update to the final feed-forward down projection. The example requires a compatible NVIDIA GPU and a separate download of model weights.

## 1. Build the trainer

Build FastHs on Linux and check the GPU before downloading weights. The reference setup used a 6 GB card. Available memory depends on the driver and other processes.

~~~sh
make build/qwen-lora
make test-kuda-gpu
python3 -m venv build/env-guide
build/env-guide/bin/python -m pip install tokenizers==0.22.2 jinja2==3.1.6
~~~

The [training entry](../examples/llm/QwenLoRA.hs) uses [AI.Qwen](../lib/AI/Qwen.hs). This walkthrough concerns a small classification task. It does not train the full backbone.

## 2. Prepare the input

Review the [model source and its terms](https://huggingface.co/Qwen/Qwen3.5-2B) before the multi-gigabyte download. The [preparation script](../examples/llm/prepare_qwen.py) pins the revision and verifies the file digests. Keep long-lived weights outside `build/` if you use `make clean`.

~~~sh
build/env-guide/bin/python examples/llm/prepare_qwen.py build/qwen build/qwen.bin --download
~~~

With an existing cache omit `--download`. The plan holds tensor locations and token data. Keep it paired with the exact weights and dataset used to generate it.

## 3. Check the split

The [example dataset](../examples/llm/tickets.jsonl) contains 12 training and six held-out tickets. A denotes refunds, B shipping and C account access. The prompt asks for a single letter. Each answer must append exactly one token to a prompt of at most 128 tokens. Repeated or empty tickets are rejected.

~~~json
{"split":"train","text":"I canceled my order. When will I get my money back?","label":"A"}
~~~

## 4. Locate the trainable parameters

Cache the final prompt features that precede the adapted projection. The low-rank update uses two matrices of shapes `6144 × rank` and `rank × 2048`. Initializing the second to zero makes the first prediction agree with the frozen projection. Moving the update to an earlier layer would invalidate this feature cache.

## 5. Train and evaluate

~~~sh
WEIGHTS=build/qwen/model.safetensors-00001-of-00001.safetensors
FASTHS_KUDA=cuda build/qwen-lora "$WEIGHTS" build/qwen.bin build/qwen.fhk
FASTHS_KUDA=cuda build/qwen-lora --eval "$WEIGHTS" build/qwen.bin build/qwen.fhk
~~~

The first process checks training loss and reloads the adapter. The second evaluates the saved parameters in a new process. Compare predictions on the same held-out rows. Keep both the initial and final loss. Six test cases cannot estimate production accuracy.

## 6. Repeat or change the data

~~~sh
make test-qwen QWEN_PYTHON=build/env-guide/bin/python QWEN_DIR=build/qwen
cp examples/llm/tickets.jsonl build/my-tickets.jsonl
build/env-guide/bin/python examples/llm/prepare_qwen.py build/qwen build/my.bin --data build/my-tickets.jsonl
~~~

Use 1 to 64 distinct records per split. Keep the held-out split independent. Regenerate the plan and train a new adapter after edits. Results from older prompts and ticket text are not comparable. For a separate numerical check see [the reference driver](../tests/qwen_reference.py).
