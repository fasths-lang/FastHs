.PHONY: all verify-deps bootstrap-check test bench fmt fmt-check update-seed clean z3-verify-all z3-coverage-check z3-self-coverage z3-formula-check

POOL       ?= 4294967296
CLANG      ?= clang
export CLANG
ifeq ($(shell uname -s),Darwin)
SHA256 = shasum -a 256
else
SHA256 = sha256sum
endif

SRCS := src/Main.hs $(wildcard src/Fhs/*.hs)
LIBS := $(wildcard lib/*.hs)
VERIFIER := bootstrap/host.py $(wildcard tools/verify/*.py) tools/verify/requirements.txt

all: bin/fhs rt/fastrt.o rt/parallel.o bin/fhsi bin/fhsfmt bin/fhsls

# Explicit installation only. A build never downloads anything.
verify-deps:
	python3 -m pip install --only-binary=:all: --upgrade --target build/verify-python -r tools/verify/requirements.txt

rt/fastrt.o: rt/fastrt.c rt/float.inc rt/list.inc rt/sha2.inc rt/binary.inc rt/simd.inc rt/linear.inc rt/media.inc rt/columns.inc rt/wide.inc rt/io.inc
	"$(CLANG)" -O2 -fno-stack-protector -fno-builtin -ffunction-sections -fdata-sections -c rt/fastrt.c -o rt/fastrt.o

rt/parallel.o: rt/parallel.c rt/parallel_cpu.inc
	"$(CLANG)" -O2 -pthread -fno-stack-protector -fno-builtin -ffunction-sections -fdata-sections -c $< -o $@

bin/fhsi: bin/fhs rt/fastrt.o src/Fhsi.hs src/Fhs/Util.hs rt/fhsi_term.c
	@mkdir -p bin build
	ulimit -s unlimited 2>/dev/null || true; python3 -I -B bootstrap/host.py $(@F) $(POOL)

bin/fhsfmt: bin/fhs rt/fastrt.o src/Fhsfmt.hs src/Fmt/Format.hs src/Fhs/Util.hs rt/fhsfmt_fs.c
	@mkdir -p bin build
	ulimit -s unlimited 2>/dev/null || true; python3 -I -B bootstrap/host.py $(@F) $(POOL)

bin/fhsls: bin/fhs rt/fastrt.o src/Fhsls.hs src/Lsp/Index.hs src/Lsp/Server.hs src/Fmt/Format.hs src/Fhs/Util.hs rt/fhsls_io.c rt/fhsfmt_fs.c
	@mkdir -p bin build
	ulimit -s unlimited 2>/dev/null || true; python3 -I -B bootstrap/host.py $(@F) $(POOL)

bin/fhs0: bootstrap/fhs.ll.gz rt/fastrt.c rt/fhs_winenv.c rt/float.inc rt/list.inc rt/sha2.inc rt/binary.inc rt/simd.inc rt/linear.inc rt/media.inc rt/columns.inc rt/wide.inc rt/io.inc $(VERIFIER)
	@mkdir -p bin build
	ulimit -s unlimited 2>/dev/null || true; python3 -I -B bootstrap/host.py $(@F) $(POOL)

bin/fhs: bin/fhs0 $(SRCS) $(LIBS) rt/fastrt.c rt/fhs_winenv.c rt/float.inc rt/list.inc rt/sha2.inc rt/binary.inc rt/simd.inc rt/linear.inc rt/media.inc rt/columns.inc rt/wide.inc rt/io.inc rt/list.ll
	@mkdir -p bin build
	ulimit -s unlimited 2>/dev/null || true; python3 -I -B bootstrap/host.py $(@F) $(POOL)

bootstrap-check: bin/fhs
	@mkdir -p build
	ulimit -s unlimited 2>/dev/null || true; FASTHS_DIR=. bin/fhs --allow-io --legacy-regions -O1 -S --pool=$(POOL) -isrc src/Main.hs -o build/fhs-stage3.ll
	cmp bin/fhs.ll build/fhs-stage3.ll
	gzip -dc bootstrap/fhs.ll.gz | cmp - bin/fhs.ll
	$(SHA256) bin/fhs.ll build/fhs-stage3.ll
	@echo "bootstrap fixpoint OK"

# Preserve the original language surface of historical fixtures. The
# defaults suite drops these flags before invoking the public compiler.
test bench perf: export FASTHS_COMPAT_FLAGS = --allow-io --legacy-regions
test-% z3-% qa-% bench-% perf-%: export FASTHS_COMPAT_FLAGS = --allow-io --legacy-regions

test: bin/fhs rt/fastrt.o rt/parallel.o bin/fhsi bin/fhsfmt bin/fhsls test-dependent
	python3 -B tests/resource_defaults.py
	python3 -B tests/demand_gate.py
	ulimit -s unlimited 2>/dev/null || true; cd tests && FHS=../bin/fhs FASTHS_DIR=.. RT_C=../rt/fastrt.c sh run.sh

.PHONY: test-dependent
test-dependent: bin/fhs rt/fastrt.o rt/parallel.o
	python3 tests/dependent.py
	python3 tests/dependent_differential.py

.PHONY: test-stats
test-stats: bin/fhs rt/fastrt.o
	python3 tests/stats_reference.py
	python3 tests/stats_glm.py
	python3 tests/stats_native.py
	python3 tests/stats_svg.py

.PHONY: test-cran
test-cran: bin/fhs rt/fastrt.o
	python3 tests/stats_cran.py

.PHONY: design-demo test-design test-design-editor test-design-web
design-demo: bin/fhs rt/fastrt.o rt/parallel.o
	python3 -B examples/design/run.py

test-design: bin/fhs rt/fastrt.o rt/parallel.o
	python3 -B tests/design.py

test-design-editor: bin/fhs
	node tests/design_editor.cjs

test-design-web: bin/fhs
	node tests/design_browser.cjs

.PHONY: test-packages test-goal test-clients
test-clients: bin/fhs rt/fastrt.o
	python3 -B qa/abi/clients.py
	python3 -B qa/abi/visit.py

test-packages: bin/fhs rt/fastrt.o
	python3 -B tests/packages.py

.PHONY: test-library-extensions
test-library-extensions: bin/fhs rt/fastrt.o
	@set -e; d=$$(mktemp -d build/extensions.XXXXXXXX); echo "$$d"; \
	  python3 -B tests/library_extensions.py --out "$$d/results"

test-goal: test-packages test-library-extensions rt/parallel.o
	python3 -B tests/debug_adapter.py
	python3 -B tests/agent_interface.py
	python3 -B tests/loop_differential.py
	python3 -B tests/list_fusion.py
	python3 -B tests/ordered_float.py
	python3 -B tests/split_float.py
	python3 -B tests/ownership.py
	python3 -B tests/serial_cost.py
	python3 -B tests/translation_checks.py
	python3 -B qa/tests/test_mir_model.py
	python3 -B qa/tests/test_rattle_spec.py
	python3 -B qa/tests/test_whole_program.py
	python3 -B qa/tests/test_target_os.py
	python3 -B qa/tests/test_symbolic_program.py
	python3 -B qa/contracts/test_contracts.py
	python3 -B qa/tests/test_replay_ledger.py
	python3 -B bench/rattle/test_score.py

.PHONY: test-algorithm-contracts
test-algorithm-contracts: bin/fhs rt/fastrt.o
	python3 -B qa/contracts/test_contracts.py
	@set -e; d=$$(mktemp -d build/contracts.XXXXXXXX); echo "$$d"; \
	  python3 -B qa/contracts/check_numbers.py --out "$$d/numbers"; \
	  PYTHONPATH="$(CURDIR)/build/studio/deps$${PYTHONPATH:+:$$PYTHONPATH}" python3 -B qa/contracts/check_formats.py --out "$$d/formats"

.PHONY: studio3d test-studio3d test-studio3d-web bench-studio3d bench-studio3d-blender bench-studio3d-cycles bench-studio3d-webgpu
bench-studio3d-webgpu: studio3d
	node bench/studio3d/webgpu.cjs build/studio3d/FastHs-Studio.html

bench-studio3d-cycles:
	python3 -B bench/studio3d/cycles.py

bench-studio3d-blender:
	python3 -B bench/studio3d/blender.py

studio3d:
	python3 -B tools/studio3d.py

test-studio3d: bin/fhs rt/fastrt.o
	ulimit -s unlimited 2>/dev/null || true; python3 -B tests/studio3d.py

test-studio3d-web: bin/fhs rt/fastrt.o studio3d
	ulimit -s unlimited 2>/dev/null || true; python3 -B tests/studio3d.py --wasm
	node tests/studio3d/browser.cjs build/studio3d/FastHs-Studio.html

bench-studio3d: bin/fhs rt/fastrt.o
	ulimit -s unlimited 2>/dev/null || true; python3 -B bench/studio3d/run.py

.PHONY: test-studio
test-studio: bin/fhs rt/fastrt.o
	bash tests/studio_native.sh
	PYTHONPATH="$(CURDIR)/build/studio/deps$${PYTHONPATH:+:$$PYTHONPATH}" OPENBLAS_NUM_THREADS=1 python3 tests/studio_checks.py
	PYTHONPATH="$(CURDIR)/build/studio/deps$${PYTHONPATH:+:$$PYTHONPATH}" python3 bench/studio/test_runner.py

.PHONY: test-flow
test-flow: bin/fhs rt/fastrt.o
	bash tests/linear_native.sh
	PYTHONPATH="$(CURDIR)/build/studio/deps$${PYTHONPATH:+:$$PYTHONPATH}" OPENBLAS_NUM_THREADS=1 python3 tests/flow_checks.py
	python3 tests/flow_storage.py
	PYTHONPATH="$(CURDIR)/build/studio/deps$${PYTHONPATH:+:$$PYTHONPATH}" python3 bench/flow/test_runner.py

fmt: bin/fhsfmt
	./bin/fhsfmt

fmt-check: bin/fhsfmt
	./bin/fhsfmt --check

bench: bin/fhs rt/fastrt.o
	python3 bench/run.py

.PHONY: install-hooks ci-local test-ci test-perf perf perf-full perf-smoke
install-hooks:
	bash tools/install_hooks.sh

ci-local:
	bash -o pipefail -c 'git show :tools/local_ci.py | python3 -IB -'

test-ci:
	python3 -B tests/local_ci.py

test-perf:
	python3 -B -m unittest bench.perf.test_perf

perf: PERF_SUITE = pr
perf-full: PERF_SUITE = full
perf-smoke: PERF_SUITE = smoke
perf perf-full perf-smoke: test-perf
	ulimit -s unlimited && python3 -B -u -m bench.perf --suite $(PERF_SUITE) $(PERF_ARGS)

update-seed: bin/fhs
	@mkdir -p build bootstrap
	ulimit -s unlimited 2>/dev/null || true; FASTHS_DIR=. bin/fhs --allow-io --legacy-regions -O1 -S --pool=$(POOL) -isrc src/Main.hs -o build/fhs-stage3.ll
	cmp bin/fhs.ll build/fhs-stage3.ll
	gzip -9 -n -c bin/fhs.ll > bootstrap/fhs.ll.gz
	$(SHA256) bin/fhs.ll build/fhs-stage3.ll bootstrap/fhs.ll.gz
	@echo "seed updated and fixpoint verified"

clean:
	rm -rf bin build bench/build rt/fastrt.o rt/parallel.o

include rt/kuda/kuda.mk

# Each invocation uses a fresh evidence directory. A partial job cannot certify a release.
QA_OUT ?= build/qa-$(shell date -u +%Y%m%dT%H%M%SZ)
QA_PARTS ?= build/parts
QA_SEED ?= 419
.PHONY: qa-pr qa-nightly qa-native qa-release qa-release-linux qa-soak qa-shard qa-accept
qa-pr qa-nightly qa-native qa-soak:
	python3 qa/gate.py $(patsubst qa-%,%,$@) --seed $(QA_SEED) --out "$(QA_OUT)"

qa-release-linux:
	python3 qa/gate.py release --out "$(QA_PARTS)/release"

qa-release:
	python3 qa/accept.py --run-linux --parts "$(QA_PARTS)" --out "$(QA_OUT)/acceptance.json"

qa-shard:
	python3 qa/gate.py shard --index "$(SHARD)" --out "$(QA_OUT)"

qa-accept:
	python3 qa/accept.py --parts "$(QA_PARTS)" --out "$(QA_OUT)/acceptance.json"

z3-verify-all: all
	python3 tools/z3_verify/run_all.py

z3-coverage-check: all
	python3 tests/z3_verify_gate.py
	python3 tools/z3_verify/run_all.py --audit

z3-self-coverage: all
	python3 tools/z3_verify/self_coverage.py

z3-formula-check: z3-coverage-check z3-self-coverage
	python3 tools/z3_verify/compare_formulas.py build/z3-goal/report.json build/z3-goal/self_run.json

.PHONY: test-backend
test-backend: bin/fhs
	ulimit -s unlimited 2>/dev/null || true; PYTHONPATH=build/backend-deps:build/verify-python python3 -B tests/backend/run_all.py

.PHONY: test-native
test-native: bin/fhs
	ulimit -s unlimited 2>/dev/null || true; python3 tests/native/run.py
