# Train a character Transformer

Build a 28-symbol language model, train it on a tiny string and check that a saved model reproduces a generated sample. The example uses local data and runs on the CPU.

## 1. Run the example

Follow the [build guide](../README.md#quick-start) first. On Linux x86-64 with an NVPTX-capable Clang, run these commands in the repository root.

~~~sh
make build/tiny
FASTHS_KUDA=cpu build/tiny
~~~

Expect the device name, periodic losses, a sample starting with `fasths ` and `model reload OK`. Look at the [complete program](../examples/llm/TinyGPT.hs) and [tensor operations](../lib/AI/LLM.hs) together. The training step is small enough to follow by hand.

## 2. Predict the next character

The alphabet contains 26 lowercase letters, a space and a period. Each window takes 33 characters and forms 32 input/target pairs. For `fast` the first three pairs are `f → a`, `a → s` and `s → t`. A target belongs one step ahead of its input. Using the same character for both makes the task trivial.

## 3. Follow the shapes

The sequence length is 32 and the model width is 48. Multiply the token representation by the embedding matrix and add the positional embedding. Each row is one position. Keep the residual stream at width 48. The final projection should produce one score for each of the 28 symbols in each row.

## 4. Mask future positions

Project the normalized input into queries, keys and values. Form a square score matrix with one row per query and one column per key. A causal mask hides columns after the current row before normalization. Inspect the first row. It should attend only to the first position. Multiply by the values, project and add the original residual.

## 5. Compute the loss

The gated feed-forward block uses two projections and `siluMul`, followed by a projection back to the residual width. Add the second residual, normalize and compute logits. The loss compares each row with the shifted target. Use the same evaluation window before and after training.

## 6. Read the backward pass

For the attention product `Y = P V`, the two gradients are `dV = Pᵀ dY` and `dP = dY Vᵀ`. The softmax backward operation turns `dP` into score gradients and applies the scale. Continue through queries and keys. Sum the gradients at each residual join. The example implements the backward pass explicitly and updates the parameters with Adam.

## 7. Save and reload

The driver runs 600 steps, synchronizes before reading the training clock and writes `build/tiny.fhk`. A fresh model loads the checkpoint and generates from the same prefix. A changed sample fails the run. A lower window loss on a memorized corpus is a smoke test for training and serialization. It establishes no generalization score.

## 8. Change one parameter

Copy the program, adjust the example or prefix within the vocabulary and keep the first run as a control.

~~~sh
cp examples/llm/TinyGPT.hs build/MyGPT.hs
bin/fhs -O2 --recursion-limit=4096 build/MyGPT.hs -o build/my-gpt
FASTHS_KUDA=cpu build/my-gpt
~~~

To compare devices use `FASTHS_KUDA=cuda` on compatible hardware. Compare loss and reload behavior first, then separate the training clock from end-to-end time. See [KUDA measurements](KUDA.md).
