import json
import sys

module_map = {}
with open('UnitTestConfig.json', 'r') as f:
    module_map = json.load(f)

# 收集所有依赖，用于去重
# key: 依赖目标名称
# value: (deps, cmd, phony, 首次出现的模块名)
all_deps = {}
dep_conflicts = []

def collect_dependency(dep_target: str, dep_config: dict, module_name: str):
    """收集依赖信息，处理冲突"""
    if dep_target in all_deps:
        # 检查冲突
        existing_module = all_deps[dep_target][3]
        if existing_module != module_name:
            # 相同依赖在不同模块中：记录警告（使用第一次定义）
            dep_conflicts.append((dep_target, existing_module, module_name))
        return False  # 已存在，跳过
    else:
        # 首次定义
        deps = dep_config.get('deps')
        cmd = dep_config.get('cmd')
        phony = dep_config.get('phony')
        all_deps[dep_target] = (deps, cmd, phony, module_name)
        return True

# Generate dependency definitions section (only once per unique dependency)
def generate_dependency_definitions():
    """为所有唯一的依赖生成定义（每个依赖只生成一次）"""
    str_builder = '\n# ====== Dependency Definitions (deduplicated) ======\n'
    for dep_name in all_deps:
        deps, cmd, phony, first_module = all_deps[dep_name]
        if cmd != None:
            str_builder += f'{dep_name}: {deps}\n\t{cmd}\n'
        if phony == True:
            str_builder += f'.PHONY: {dep_name}\n'
    str_builder += '# ====== End Dependency Definitions ======\n\n'
    return str_builder

# Generate One Module Makefile
def generateOneModuleMakefile(moduleName: str, modulePackage: str, AdditionDeps: dict, NeedEMU: bool, threads: int):
    str_builder = ''
    # 只生成模块对依赖的引用，不生成依赖的完整定义
    for dep in AdditionDeps:
        str_builder +='build/V{Package}.{Name}/V{Package}.{Name}: {depName}\n'.format(Package = modulePackage, Name=moduleName, depName=dep)

    str_builder += '''
build/V{Package}.{Name}/V{Package}.{Name}: generated/{Package}.{Name}/filelist.f build/V{Package}.{Name}
	verilator --threads {Threads} --output-split 3000 --compiler clang --build-jobs 0 --assert --trace --trace-structs --trace-fst \
-CFLAGS -Wno-unknown-warning-option -CFLAGS -DVL_USER_FATAL -CFLAGS -DVL_USER_STOP -CFLAGS -Wno-narrowing '''
    str_builder += '''--top {Name} -Mdir build/V{Package}.{Name} -y generated/{Package}.{Name}/ --cc -f generated/{Package}.{Name}/filelist.f \
-CFLAGS -I../../csrc/utils/ -CFLAGS -I../../csrc/gen/ -CFLAGS -I../../csrc/DRAMsim3/src \
-CFLAGS -I../../csrc/DRAMsim3/ext/headers -CFLAGS -g \
--exe csrc/test/{Package}.{Name}Test.cpp{ADDITION_DEPS}
	$(MAKE) CXX=clang CC=clang -C build/V{Package}.{Name} -f V{Package}.{Name}.mk V{Package}.{Name}

.PHONY: generated/{Package}.{Name}/filelist.f
generated/{Package}.{Name}/filelist.f:
	mill -D top={Package}.{Name} gen

build/V{Package}.{Name}:
	mkdir -p build/V{Package}.{Name}

wave/{Package}.{Name}.fst: build/V{Package}.{Name}/V{Package}.{Name} wave
	'''
    str_builder += '''build/V{Package}.{Name}/V{Package}.{Name} --trace-fst --trace-structs
'''
    if not NeedEMU:
        str_builder += '''
.PHONY: surver_{Package}.{Name}
surver_{Package}.{Name}: wave/{Package}.{Name}.fst
	surver wave/{Package}.{Name}.fst --port 4000 --token 00000000
'''
    else:
        str_builder += '''
.PHONY: run_{Package}.{Name}
run_{Package}.{Name}:
	build/V{Package}.{Name}/V{Package}.{Name} --trace-fst --trace-structs
'''
    return str_builder.format(Name=moduleName, Threads=threads, Package=modulePackage, ADDITION_DEPS = ''' csrc/utils/bar.cpp \
csrc/utils/cliUtils.cpp csrc/utils/DPIAXI4.cpp -LDFLAGS ../../csrc/DRAMsim3/libdramsim3.a''' if(NeedEMU) else '')

# 第一遍：收集所有依赖
for name in module_map:
    deps = module_map[name].get('AdditionDeps')
    if deps == None:
        continue
    for dep_name in deps:
        collect_dependency(dep_name, deps[dep_name], name)

# 输出冲突警告
# if dep_conflicts:
#     print('Dependency configuration conflicts detected:', file=sys.stderr)
#     for dep, first_module, current_module in dep_conflicts:
#         print(f'  {dep}: using definition from {first_module} (conflicts with {current_module})', file=sys.stderr)

# 先生成 'all' 目标
str_builder = 'all:'
for name in module_map:
    if module_map[name].get('NeedEMU') != True:
        str_builder += ' wave/{Package}.{Name}.fst'.format(Package = module_map[name]['Package'], Name = name)

str_builder += '\n\n' + generate_dependency_definitions() + '\n'

# 然后为每个模块生成规则
for name in module_map:
    deps = module_map[name].get('AdditionDeps')
    threads = 2
    if deps == None:
        deps = {}
    NeedEMU = module_map[name].get('NeedEMU')
    if NeedEMU == None:
        NeedEMU = False
    if module_map[name].get('Threads') != None:
        threads = module_map[name].get('Threads')
    str_builder += generateOneModuleMakefile(name, module_map[name]['Package'], deps, NeedEMU, threads)

with open('UnitTest.mk', 'w') as f:
    f.write(str_builder)

# Generate Testbench Template
def generateOneTestbenchTemplate(moduleName: str):
    return '''#include <stdlib.h>
#include <iostream>
#include <verilated.h>
#include "verilated_fst_c.h"
#include "V{Name}.h"
#include <vector>
#include <queue>
#define MAX_SIM_TIME 1000
VerilatedContext *contextp;
V{Name} *dut;
unsigned long long sim_time = 0;
unsigned int stopFlag = 0;

static inline void mainLoop()
{{
}}
int main(int argc, char **argv)
{{
    contextp = new VerilatedContext;
    contextp->commandArgs(argc, argv);
    dut = new V{Name};
    Verilated::traceEverOn(true);
    VerilatedFstC *m_trace = new VerilatedFstC;
    dut->trace(m_trace, 99);
    m_trace->open(\"wave/{Package}.{Name}.fst\");
    dut->clock = 0;
    dut->reset = 1;
    dut->eval();
    m_trace->dump(contextp->time());
    contextp->timeInc(1);
    for (int i = 0; i < 20; i++)
    {{
        dut->clock ^= 1;
        dut->eval();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);
    }}
    dut->reset = 0;
    while (sim_time < MAX_SIM_TIME)
    {{
        dut->clock ^= 1;
        dut->eval();
        mainLoop();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);
        dut->clock ^= 1;
        dut->eval();
        m_trace->dump(contextp->time());
        contextp->timeInc(1);
        sim_time++;
        if(stopFlag != 0) {{
            if((--stopFlag) == 1) break;
        }}
    }}
    if(!stopFlag) {{
        printf("\\033[42;32mVerilator: {Package}.{Name} Test PASS!\\033[0m\\n");
    }} else {{
        printf("\\033[41;32mVerilator: {Package}.{Name} Test FAILED!\\033[0m\\n");
    }}
    m_trace->close();
    delete dut;
    exit(EXIT_SUCCESS);
}}

void vl_fatal(const char* filename, int line, const char* func, const char* msg) {{
    std::cerr << "Fatal error occurred at " << filename << ":" << line << " (function: " << func << ") - " << msg << std::endl;
    stopFlag = 5;
}}

void vl_stop(const char* filename, int line, const char* func) {{
    std::cerr << "stop occurred at " << filename << ":" << line << " (function: " << func << ")" << std::endl;
    stopFlag = 5;
}}
'''.format(Package = module_map[moduleName]['Package'], Name=moduleName)

for name in module_map:
    with open('generated/testbenchTemplate/{Package}.{Name}Test.cpp'.format(Package = module_map[name]['Package'], Name = name), 'w') as f:
        f.write(generateOneTestbenchTemplate(name))
