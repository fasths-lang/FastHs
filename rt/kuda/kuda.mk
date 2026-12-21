# Optional Linux/WSL library. No GPU or CUDA toolkit needed at build time.
KU := rt/kuda
KU_SRC := $(wildcard $(KU)/*.c $(KU)/*.cu $(KU)/*.h $(KU)/upstream/src/*.[ch] $(KU)/upstream/include/*.h $(KU)/upstream/ops/*.cu)

.PHONY: kuda
kuda: build/libkuda.a

# Share the deterministic build recipe with the native stack verifier.
build/libkuda.a: $(KU_SRC) $(KU)/ptx.S $(KU)/descriptors.py rt/parallel.c rt/parallel_cpu.inc tools/verify/kuda.py
	python3 -I -B tools/verify/kuda.py "$(CLANG)"

KU_HS := lib/Control/KUDA.hs lib/AI/LLM.hs lib/AI/Qwen.hs
.PHONY: kuda-examples bench-kuda
kuda-examples: build/tiny build/qwen-lora
bench-kuda: build/kuda-bench
	python3 bench/kuda.py

build/tiny: examples/llm/TinyGPT.hs
build/qwen-lora: examples/llm/QwenLoRA.hs
build/kuda-bench: bench/fasths/kuda.hs
build/kuda-launch: bench/fasths/kuda_launch.hs
build/kuda-test: tests/kuda.hs
build/tiny build/qwen-lora build/kuda-bench build/kuda-launch build/kuda-test: bin/fhs rt/fastrt.o build/libkuda.a $(KU_HS)
	FASTHS_DIR=. bin/fhs -O2 --recursion-limit=4096 $(filter-out $(KU_HS),$(filter %.hs,$^)) -o $@

build/kuda-driver: tests/kuda_driver.c build/libkuda.a
	"$(CLANG)" -O2 -I$(KU)/upstream/include $^ -ldl -lm -o $@

build/kuda-streams: tests/kuda_streams.c build/libkuda.a
	"$(CLANG)" -O2 -Wall -Wextra -Werror -I$(KU) -I$(KU)/upstream/include $^ -ldl -lm -o $@

build/kuda-training: tests/kuda_training.c build/libkuda.a
	"$(CLANG)" -O2 -Wall -Wextra -Werror -I$(KU)/upstream/include $^ -ldl -lm -o $@

.PHONY: test-kuda-training
test-kuda-training: build/kuda-training
	@dir=$$(mktemp -d build/ku-training.XXXXXX) && echo "$$dir" && \
	    CLANG="$(CLANG)" python3 -B tests/kuda_training.py "$$dir/raw" && \
	    python3 -B tests/kuda_training.py "$$dir/raw" --replay

.PHONY: test-kuda-stride
test-kuda-stride: tests/kuda_stride.c $(KU)/upstream/ops/vec_add.cu $(KU)/upstream/ops/vec_mul.cu
	@mkdir -p build
	"$(CC)" -O1 -Wall -Wextra -Werror -fsanitize=signed-integer-overflow -fno-sanitize-recover=all -I$(KU)/upstream/ops $< -o build/kuda-stride
	build/kuda-stride

.PHONY: test-kuda-error
test-kuda-error: build/kuda-test
	@dir=$$(mktemp -d build/ku-error.XXXXXX) && echo "$$dir" && \
	    CLANG="$(CLANG)" python3 -B tests/kuda_error.py --capture "$$dir/raw" --out "$$dir/report.json"

.PHONY: test-kuda test-kuda-gpu
test-kuda test-kuda-gpu: build/kuda-test build/kuda-driver build/kuda-streams kuda-examples
	FASTHS_KUDA=$(if $(filter test-kuda-gpu,$@),cuda,cpu) build/kuda-streams
	python3 tests/kuda_stack.py
	python3 tests/kuda.py $(if $(filter test-kuda-gpu,$@),cuda,cpu)
	FASTHS_KUDA=$(if $(filter test-kuda-gpu,$@),cuda,cpu) build/tiny

# Uses already downloaded weights. Never fetch a multi-GB model from ordinary CI.
QWEN_DIR ?= build/qwen
QWEN_PYTHON ?= python3
QWEN_WEIGHTS = $(QWEN_DIR)/model.safetensors-00001-of-00001.safetensors
.PHONY: test-qwen
test-qwen: build/qwen-lora
	"$(QWEN_PYTHON)" examples/llm/prepare_qwen.py "$(QWEN_DIR)" build/qwen.bin
	FASTHS_KUDA=cuda build/qwen-lora "$(QWEN_WEIGHTS)" build/qwen.bin build/qwen.fhk
	FASTHS_KUDA=cuda build/qwen-lora --eval "$(QWEN_WEIGHTS)" build/qwen.bin build/qwen.fhk
