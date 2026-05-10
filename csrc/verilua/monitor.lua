-- URAM Illegal Request Monitor (Verilua HSE)
-- 通过 VPI 旁路监听 PartialURAM 各通道请求，独立检测非法操作

local URAM_SIZE = 64 * 16 * 1024  -- 1MB

-- 通道配置（与 URAMChannelParms 对应）
local channels = {
    {ch=0, portCount=8, portBytes=32, readable=true,  writeable=false, hasWE=false},
    {ch=1, portCount=8, portBytes=32, readable=true,  writeable=false, hasWE=false},
    {ch=2, portCount=1, portBytes=32, readable=false, writeable=true,  hasWE=false},
    {ch=3, portCount=1, portBytes=32, readable=true,  writeable=false, hasWE=false},
    {ch=4, portCount=8, portBytes=8,  readable=true,  writeable=false, hasWE=false},
    {ch=5, portCount=8, portBytes=8,  readable=false, writeable=true,  hasWE=false},
    {ch=6, portCount=1, portBytes=32, readable=true,  writeable=false, hasWE=false},
    {ch=7, portCount=1, portBytes=32, readable=true,  writeable=false, hasWE=false},
    {ch=8, portCount=2, portBytes=32, readable=false, writeable=true,  hasWE=false},
    {ch=9, portCount=1, portBytes=64, readable=true,  writeable=true,  hasWE=true},
}

local errCount = 0
local checkCount = 0

local function report(ch, port, msg)
    errCount = errCount + 1
    printf("[URAM-MONITOR] ERROR ch=%d port=%d: %s\n", ch, port, msg)
end

-- 缓存所有信号 handle，初始化时创建
local sigCache = {}

local function sig(ch, field)
    local key = ch .. "_" .. field
    if not sigCache[key] then
        sigCache[key] = dut["io_ifs_" .. ch .. "_" .. field]:chdl()
    end
    return sigCache[key]
end

local function check_port(cfg, port)
    local ch = cfg.ch
    local a_valid = sig(ch, "a_valid"):get()
    local a_ready = sig(ch, "a_ready"):get()
    if a_valid == 0 or a_ready == 0 then return end  -- 未握手

    local p_valid = sig(ch, "a_bits_port_" .. port .. "_valid"):get()
    if p_valid == 0 then return end

    checkCount = checkCount + 1

    local addr = sig(ch, "a_bits_port_" .. port .. "_bits_address"):get()
    local be   = sig(ch, "a_bits_port_" .. port .. "_bits_byteEnable"):get()

    -- 检查 1: 地址越界
    if addr >= URAM_SIZE then
        report(ch, port, string.format("addr 0x%x out of URAM range (>= 0x%x)", addr, URAM_SIZE))
    end

    -- 检查 2: 地址未对齐到 portBytes
    if addr % cfg.portBytes ~= 0 then
        report(ch, port, string.format("addr 0x%x not aligned to %dB", addr, cfg.portBytes))
    end

    -- 检查 5: 地址低 log2PortBytes bit 非 0（SyncBar assert 等价检查）
    local log2PortBytes = 0
    local pb = cfg.portBytes
    while pb > 1 do log2PortBytes = log2PortBytes + 1; pb = pb >> 1 end
    if log2PortBytes > 0 and (addr & ((1 << log2PortBytes) - 1)) ~= 0 then
        report(ch, port, string.format("addr 0x%x low %d bits nonzero", addr, log2PortBytes))
    end

    -- 检查 3: byteEnable 超宽
    local maxBe
    if cfg.portBytes >= 32 then
        maxBe = 0xFFFFFFFF
    else
        maxBe = (1 << cfg.portBytes) - 1
    end
    if (be & ~maxBe) ~= 0 then
        report(ch, port, string.format("byteEnable 0x%x exceeds portBytes %dB (max=0x%x)", be, cfg.portBytes, maxBe))
    end

    -- 检查 4: byteEnable 全零但 port_valid=1
    if be == 0 then
        report(ch, port, string.format("byteEnable=0 with port_valid=1, addr=0x%x", addr))
    end

    -- 检查 6/7: 读写方向（仅 ch9 有 writeEnable 信号）
    -- RO 通道：无法从信号直接判断是否"写"（无 WE 信号），但 SyncBar 内部会隐式强制
    -- WO 通道：同理，无法从信号直接判断是否"读"
    -- ch9 (RW)：可以通过 writeEnable 信号判断，但两种方向都合法，无需检查
    -- 这些检查在 C++ Model 级别通过 check_lane_req 完成，VPI 端口级无法直接观测
end

-- 主 Monitor 循环
fork {
    function()
        printf("[URAM-MONITOR] Starting HSE Monitor for PartialURAM\n")

        local clock = dut.clock:chdl()

        for _, cfg in ipairs(channels) do
            printf("[URAM-MONITOR] ch=%d ports=%d bytes=%d r=%s w=%s\n",
                cfg.ch, cfg.portCount, cfg.portBytes,
                tostring(cfg.readable), tostring(cfg.writeable))
        end

        while true do
            for _, cfg in ipairs(channels) do
                for p = 0, cfg.portCount - 1 do
                    check_port(cfg, p)
                end
            end
            clock:posedge()
        end
    end
}

final {
    function()
        printf("[URAM-MONITOR] === Final Report ===\n")
        printf("[URAM-MONITOR] Checks performed: %d\n", checkCount)
        printf("[URAM-MONITOR] Errors detected:  %d\n", errCount)
        if errCount == 0 then
            printf("[URAM-MONITOR] \27[42;32mALL CHECKS PASSED\27[0m\n")
        else
            printf("[URAM-MONITOR] \27[41;32mILLEGAL REQUESTS DETECTED\27[0m\n")
        end
    end
}
