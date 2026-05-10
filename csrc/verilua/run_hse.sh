#!/bin/bash
set -e

cd "$(dirname "$0")/../.."
PROJECT_DIR="$(pwd)"

# 加载 Verilua 环境
source ~/verilua/verilua.sh

# 设置 HSE 配置
export VERILUA_CFG="${PROJECT_DIR}/csrc/verilua/cfg.lua"
export SIM=verilator

echo "[HSE] VERILUA_CFG=${VERILUA_CFG}"

# 确保 Verilog 已生成
if [ ! -f generated/PartialURAM/filelist.f ]; then
    echo "[HSE] Generating Verilog..."
    ./mill -i 'rvtng[6.6.0].runMain' rvtng.neouram.PartialURAM
fi

# 创建构建目录
mkdir -p build/VPartialURAM

# 使用 vl-verilator 编译（自动注入 --vpi --public-flat-rw +define+VERILUA）
echo "[HSE] Compiling with vl-verilator..."
vl-verilator --cc --exe --build -Mdir build/VPartialURAM -j 0 \
    --threads 2 --output-split 3000 --compiler clang --build-jobs 0 \
    --assert --trace --trace-structs --trace-fst \
    -CFLAGS -Wno-unknown-warning-option \
    -CFLAGS -DVL_USER_FATAL \
    -CFLAGS -DVL_USER_STOP \
    -CFLAGS -Wno-narrowing \
    --top PartialURAM \
    -y generated/PartialURAM/ \
    -f generated/PartialURAM/filelist.f \
    -CFLAGS -I../../csrc/utils/ \
    -CFLAGS -I../../csrc/gen/ \
    -CFLAGS -g \
    --exe csrc/test/PartialURAMTest.cpp

# 运行
echo "[HSE] Running simulation..."
./build/VPartialURAM/VPartialURAM
