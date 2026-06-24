VERILATOR_FLAGS = --top-module $(TOP) \
	--assert \
	--output-split 500 \
	--output-split-cfuncs 500 \
	-I$(abspath generated)

ARG_FORWARD_GOALS := testonly testwave surver
ifneq ($(filter $(firstword $(MAKECMDGOALS)),$(ARG_FORWARD_GOALS)),)
$(foreach goal,$(wordlist 2,$(words $(MAKECMDGOALS)),$(MAKECMDGOALS)),$(eval .PHONY: $(goal))$(eval $(goal):;@:))
endif

all: sim-build

VERILOG_TOP ?= top.RVTNGTestTop
SIM_TOP ?= RVTNGTestTop
SIM_TOP_PACKAGE ?= top
SIM_BUILD_DIR ?= sim/build
SIM_CMAKE_ARGS ?=
SIM_BUILD_JOBS ?=
NPU_QEMU_DIR ?= dependencies/npu-qemu
NPU_QEMU_BIN ?= $(NPU_QEMU_DIR)/build/dl-riscv64
NPU_QEMU_JOBS ?= 16
NPU_FIRMWARE_DIR ?= dependencies/npu-firmware/bl0
NPU_FIRMWARE_ELF ?= $(NPU_FIRMWARE_DIR)/bootrom.elf

.PHONY: all CodeStatistics Idea verilog sram-wrappers deps bsp test testonly testwave surver qemu firmware sim-verilog sim-config sim-build sim sim-clean clean

bsp:
	./mill mill.bsp.BSP/install

deps:
	scripts/update-submodules.py

qemu: $(NPU_QEMU_BIN)

$(NPU_QEMU_BIN):
	@if [ ! -d "$(NPU_QEMU_DIR)" ]; then \
		echo "Missing $(NPU_QEMU_DIR). Run 'make deps' first."; \
		exit 1; \
	fi
	mkdir -p $(NPU_QEMU_DIR)/build
	cd $(NPU_QEMU_DIR)/build && ../configure --target-list=riscv64-softmmu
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
	./mill $(JAVA_OPTS) -D top=$(VERILOG_TOP) gen

sim-verilog:
	./mill $(JAVA_OPTS) -D top=$(SIM_TOP_PACKAGE).$(SIM_TOP) gen

sim-config: sim-verilog
	@$(MAKE) -s sim-clean
	cmake -S sim -B $(SIM_BUILD_DIR) -DTOP_NAME=$(SIM_TOP) -DTOP_PACKAGE=$(SIM_TOP_PACKAGE) -DNPU_QEMU_BIN=$(abspath $(NPU_QEMU_BIN)) -DNPU_FIRMWARE_ELF=$(abspath $(NPU_FIRMWARE_ELF)) $(SIM_CMAKE_ARGS)

sim-build: qemu firmware
	@build_jobs="$(SIM_BUILD_JOBS)"; \
	if [ -z "$$build_jobs" ]; then \
		build_jobs=$$(printf '%s\n' "$$MAKEFLAGS" | sed -nE 's/(^|.*[[:space:]])-j([0-9]+)($$|[[:space:]].*)/\2/p'); \
	fi; \
	if [ -n "$$build_jobs" ]; then \
		cmake -S sim -B $(SIM_BUILD_DIR) -DTOP_NAME=$(SIM_TOP) -DTOP_PACKAGE=$(SIM_TOP_PACKAGE) -DNPU_QEMU_BIN=$(abspath $(NPU_QEMU_BIN)) -DNPU_FIRMWARE_ELF=$(abspath $(NPU_FIRMWARE_ELF)) -DVERILATOR_COMPILE_JOBS=$$build_jobs -DVERILATOR_HIERARCHICAL_THREADS=$$build_jobs -DVERILATOR_VERILATE_JOBS=$$build_jobs -DVERILATOR_BUILD_JOBS=$$build_jobs $(SIM_CMAKE_ARGS); \
		CMAKE_BUILD_PARALLEL_LEVEL=$$build_jobs cmake --build $(SIM_BUILD_DIR) --target $(SIM_TOP) -j $$build_jobs; \
	else \
		cmake --build $(SIM_BUILD_DIR) --target $(SIM_TOP) -j; \
	fi

sim: sim-build wave
	$(SIM_BUILD_DIR)/$(SIM_TOP)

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
