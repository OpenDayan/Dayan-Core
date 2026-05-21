VERILATOR_FLAGS = --top-module $(TOP) \
	--assert \
	--output-split 500 \
	--output-split-cfuncs 500 \
	-I$(abspath generated)

ARG_FORWARD_GOALS := testonly testwave surver
ifneq ($(filter $(firstword $(MAKECMDGOALS)),$(ARG_FORWARD_GOALS)),)
$(foreach goal,$(wordlist 2,$(words $(MAKECMDGOALS)),$(MAKECMDGOALS)),$(eval .PHONY: $(goal))$(eval $(goal):;@:))
endif

ifeq ($(filter clean _%, $(MAKECMDGOALS)),)
_UNIT_TEST_DEPS := GenerateMakefile.py UnitTestConfig.json
ifeq ($(wildcard UnitTest.mk),)
_UNIT_TEST_NEED_GEN := 1
else
_UNIT_TEST_NEED_GEN := $(shell \
	for dep in $(_UNIT_TEST_DEPS); do \
		if [ "$$dep" -nt UnitTest.mk ]; then echo 1 && exit 0; fi; \
	done; echo 0)
endif
ifeq ($(_UNIT_TEST_NEED_GEN),1)
$(shell mkdir -p generated/testbenchTemplate && python3 GenerateMakefile.py)
endif
endif

all: UnitTest.mk

VERILOG_TOP ?= top.RVTNGTestTop

.PHONY: UnitTest.mk CodeStatistics Idea verilog sram-wrappers deps bsp test testonly testwave surver

include UnitTest.mk

bsp:
	./mill mill.bsp.BSP/install

deps:
	scripts/update-submodules.py

CodeStatistics:
	git ls-files | xargs wc -l

verilog:
	./mill $(JAVA_OPTS) -D top=$(VERILOG_TOP) gen


CodeStatisticsScala:
	git ls-files | grep "scala" | xargs wc -l

generated/testbenchTemplate:
	mkdir -p generated/testbenchTemplate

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

# Main verilog target: depends on UnitTest.mk and filelist.f, then generates wrappers
.PHONY: verilog
RVTNG.tar: UnitTest.mk generated/RVTNGTop/filelist.f
	$(MAKE) -C sram-ip-wrapper-generator update-filelist
	tar -cvf RVTNG.tar generated/RVTNGTop/

clean:
	rm -rf build
	rm -rf generated
	rm -rf wave
	rm -rf UnitTest.mk
