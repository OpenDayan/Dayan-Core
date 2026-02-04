VERILATOR_FLAGS = --top-module $(TOP) \
	--assert \
	--output-split 500 \
	--output-split-cfuncs 500 \
	-I$(abspath generated)

all: UnitTest.mk

.PHONY: UnitTest.mk CodeStatistics Idea verilog sram-wrappers
UnitTest.mk: GenerateMakefile.py UnitTestConfig.json generated/testbenchTemplate
	python3 GenerateMakefile.py

include UnitTest.mk

Idea:
	./mill mill.idea.GenIdea/idea

CodeStatistics:
	git ls-files | xargs wc -l

CodeStatisticsScala:
	git ls-files | grep "scala" | xargs wc -l

generated/testbenchTemplate:
	mkdir -p generated/testbenchTemplate

run_mattest:
	python3 GenerateMatTest.py > MatTest.mk
	$(MAKE) -f MatTest.mk testall
	python3 MergeReports.py

wave:
	mkdir -p wave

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
	touch UnitTest.mk
