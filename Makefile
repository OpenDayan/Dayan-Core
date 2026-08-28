VERILATOR_FLAGS = --top-module $(TOP) \
	--assert \
	--output-split 500 \
	--output-split-cfuncs 500 \
	-I$(abspath generated)

ARG_FORWARD_GOALS := testonly testwave testwave-fst surver
ifneq ($(filter $(firstword $(MAKECMDGOALS)),$(ARG_FORWARD_GOALS)),)
$(foreach goal,$(wordlist 2,$(words $(MAKECMDGOALS)),$(MAKECMDGOALS)),$(eval .PHONY: $(goal))$(eval $(goal):;@:))
endif

all: sim-build

VERILOG_TOP ?= top.RVTNGTopDemo
VERILOG_MODULE_PREFIX ?= dayan_
SIM_TOP ?= RVTNGTestTop
SIM_TOP_PACKAGE ?= top
SIM_MODULE_PREFIX ?= $(VERILOG_MODULE_PREFIX)
SIM_RTL_TOP ?= $(SIM_MODULE_PREFIX)$(SIM_TOP)
SIM_BUILD_DIR ?= sim/build
SIM_CMAKE_ARGS ?=
SIM_BUILD_JOBS ?=
NPU_QEMU_DIR ?= dependencies/npu-qemu
NPU_QEMU_BIN ?= $(NPU_QEMU_DIR)/build/dl-riscv64
NPU_QEMU_JOBS ?= 16
NPU_FIRMWARE_DIR ?= dependencies/npu-firmware/bl0
NPU_FIRMWARE_ELF ?= $(NPU_FIRMWARE_DIR)/bootrom.elf

.PHONY: all CodeStatistics Idea verilog sram-wrappers deps bsp test testonly testwave testwave-fst surver qemu firmware sim-verilog sim-config sim-build sim sim-clean clean force-npu-qemu-build

bsp:
	./mill mill.bsp.BSP/install

deps:
	scripts/update-submodules.py

qemu: $(NPU_QEMU_BIN)

ifeq ($(abspath $(NPU_QEMU_BIN)),$(abspath $(NPU_QEMU_DIR)/build/dl-riscv64))
$(NPU_QEMU_BIN): force-npu-qemu-build
endif

force-npu-qemu-build:

$(NPU_QEMU_BIN):
	@if [ ! -d "$(NPU_QEMU_DIR)" ]; then \
		echo "Missing $(NPU_QEMU_DIR). Run 'make deps' first."; \
		exit 1; \
	fi
	mkdir -p $(NPU_QEMU_DIR)/build
	@if [ ! -f "$(NPU_QEMU_DIR)/build/Makefile" ]; then \
		cd $(NPU_QEMU_DIR)/build && ../configure --target-list=riscv64-softmmu; \
	fi
	$(MAKE) -C $(NPU_QEMU_DIR)/build -j$(NPU_QEMU_JOBS)

firmware: $(NPU_FIRMWARE_ELF)

$(NPU_FIRMWARE_ELF):
	@if [ ! -d "$(NPU_FIRMWARE_DIR)" ]; then \
		echo "Missing $(NPU_FIRMWARE_DIR). Run 'make deps' first."; \
		exit 1; \
	fi
	$(MAKE) -C $(NPU_FIRMWARE_DIR)

CodeStatistics:
	git ls-files | xargs wc -l

verilog:
	./mill $(JAVA_OPTS) -D top=$(VERILOG_TOP) -D module-prefix=$(VERILOG_MODULE_PREFIX) gen

sim-verilog:
	./mill $(JAVA_OPTS) -D top=$(SIM_TOP_PACKAGE).$(SIM_TOP) -D module-prefix=$(SIM_MODULE_PREFIX) gen

sim-config: sim-verilog
	cmake -S sim -B $(SIM_BUILD_DIR) -DTOP_NAME=$(SIM_RTL_TOP) -DTOP_CLASS=$(SIM_TOP) -DTOP_PACKAGE=$(SIM_TOP_PACKAGE) -DNPU_QEMU_BIN=$(abspath $(NPU_QEMU_BIN)) -DNPU_FIRMWARE_ELF=$(abspath $(NPU_FIRMWARE_ELF)) $(SIM_CMAKE_ARGS)

sim-build: sim-config qemu firmware
	@build_jobs="$(SIM_BUILD_JOBS)"; \
	if [ -z "$$build_jobs" ]; then \
		build_jobs=$$(printf '%s\n' "$$MAKEFLAGS" | sed -nE 's/(^|.*[[:space:]])-j([0-9]+)($$|[[:space:]].*)/\2/p'); \
	fi; \
	if [ -n "$$build_jobs" ]; then \
		CMAKE_BUILD_PARALLEL_LEVEL=$$build_jobs cmake --build $(SIM_BUILD_DIR) --target $(SIM_RTL_TOP) -j $$build_jobs; \
	else \
		cmake --build $(SIM_BUILD_DIR) --target $(SIM_RTL_TOP) -j; \
	fi

sim: sim-build wave
	$(SIM_BUILD_DIR)/$(SIM_RTL_TOP)

sim-clean:
	rm -rf $(SIM_BUILD_DIR)/

CodeStatisticsScala:
	git ls-files | grep "scala" | xargs wc -l

wave:
	mkdir -p wave

test:
	./mill test

testonly:
	@specs="$(filter-out $@,$(MAKECMDGOALS))"; \
	if [ -z "$$specs" ]; then \
		echo "Usage: make testonly <mill-test-pattern> [more patterns...]"; \
		exit 1; \
	fi; \
	./mill test.testOnly $$specs

testwave:
	@specs="$(filter-out $@,$(MAKECMDGOALS))"; \
	if [ -z "$$specs" ]; then \
		echo "Usage: make testwave <mill-test-pattern> [more patterns...]"; \
		exit 1; \
	fi; \
	./mill test.testOnly $$specs -- -DemitVcd=1

testwave-fst:
	@specs="$(filter-out $@,$(MAKECMDGOALS))"; \
	if [ -z "$$specs" ]; then \
		echo "Usage: make testwave-fst <mill-test-pattern> [more patterns...]"; \
		exit 1; \
	fi; \
	./mill test.testOnly $$specs -- -DemitFst=1

FLEXVEC_INTEGRATION_SPECS := \
	rvtng.flexvec.FlexVecInstructionThroughputSpec \
	rvtng.flexvec.FlexVecAttentionSpec \
	rvtng.flexvec.FlexVecActivationSpec \
	rvtng.flexvec.FlexVecRadixSortSpec
FLEXVEC_SIM_JOBS ?= 4

.PHONY: test-flexvec test-flexvec-parallel test-flexvec-quick
test-flexvec:
	./mill --no-server test.testOnly $(FLEXVEC_INTEGRATION_SPECS)

test-flexvec-parallel:
	RVTNG_FLEXVEC_PARALLEL=1 RVTNG_CHISELSIM_JOBS=$(FLEXVEC_SIM_JOBS) \
		./mill --no-server -j 4 test.testOnly $(FLEXVEC_INTEGRATION_SPECS)

test-flexvec-quick:
	RVTNG_FLEXVEC_QUICK=1 ./mill --no-server test.testOnly \
		rvtng.flexvec.FlexVecInstructionThroughputSpec

surver:
	@args="$(filter-out $@,$(MAKECMDGOALS))"; \
	python3 scripts/chiselsim_wave.py $$args

# Main verilog target: depends on filelist.f, then generates wrappers
.PHONY: verilog
RVTNG.tar: generated/RVTNGTop/filelist.f
	$(MAKE) -C sram-ip-wrapper-generator update-filelist
	tar -cvf RVTNG.tar generated/RVTNGTop/

clean:
	./mill $(JAVA_OPTS) clean gen
	rm -rf build
	rm -rf generated
	rm -rf wave
	rm -rf $(SIM_BUILD_DIR)/
