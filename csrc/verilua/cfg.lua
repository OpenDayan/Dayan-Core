local cfg = {}

cfg.simulator = os.getenv("SIM") or "verilator"

-- Verilator 内部层次路径前缀为 TOP.
if cfg.simulator == "verilator" then
    cfg.top = "TOP.PartialURAM"
else
    cfg.top = "PartialURAM"
end

-- Lua Monitor 脚本路径
cfg.script = "./csrc/verilua/monitor.lua"

-- HSE 模式：旁路监听，不驱动仿真
cfg.is_hse = true

return cfg
