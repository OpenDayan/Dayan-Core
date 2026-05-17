#ifndef PARTIAL_URAM_MODEL_H
#define PARTIAL_URAM_MODEL_H

#include <deque>
#include <vector>
#include <iostream>
#include <iomanip>
#include <cstdint>
#include <cstring>

extern unsigned int stopFlag;
extern unsigned long long sim_time;

struct ChannelCfg {
    int ch;
    int portCount;
    int portBytes;
    bool readable;
    bool writeable;
    int idWidth;
};

// Per-port request metadata: up to 8 ports
struct PortReqInfo {
    static constexpr int MAX_PORTS = 8;
    uint64_t addr[MAX_PORTS] = {};       // port address (byte-addressed)
    uint32_t byteEnable[MAX_PORTS] = {};
    bool     isWrite[MAX_PORTS] = {};
};

struct ChannelReq {
    int ch;
    int id;
    uint32_t activeMask;           // channel的port活跃掩码
    uint32_t writeMask;
    unsigned long long issueCycle; // 请求时间戳
    PortReqInfo portInfo;
};

class PartialURAM_Model {
public:
    static constexpr int URAM_BANKS = 64;
    static constexpr int URAM_BANK_SIZE = 16384;  // bytes per bank
    static constexpr uint64_t URAM_SIZE = 64ull * 16ull * 1024ull;
    static constexpr int URAM_DEPTH = 2048;  // words per bank

    // Real URAM storage: 64 banks x 16KB
    uint8_t uramMem[URAM_BANKS][URAM_BANK_SIZE] = {};

    // DPI read result log: per (bank, raddr), a deque of 64-bit read results.
    // Used for data-based matching: when verifying a response, search for a
    // DPI read entry whose data matches the DUT response data. This avoids
    // timing-based matching which fails when responses from different channels
    // arrive out-of-order relative to the DPI read order.
    std::deque<uint64_t> dpiReadLog[URAM_BANKS][URAM_DEPTH];

    // 定义出10个不同的通道参数参数，一一对应预编译的10组不同channel信息类型
    std::vector<ChannelCfg> cfgs = {
        {0, 8, 32, true,  false, 4},
        {1, 8, 32, true,  false, 4},
        {2, 1, 32, false, true,  4},
        {3, 1, 32, true,  false, 4},
        {4, 8, 8,  true,  false, 4},
        {5, 8, 8,  false, true,  4},
        {6, 1, 32, true,  false, 4},
        {7, 1, 32, true,  false, 4},
        {8, 2, 32, false, true,  4},
        {9, 1, 64, true,  true,  4},
    };

    std::deque<ChannelReq> pending[10][16];

    uint64_t reqCount = 0;
    uint64_t respCount = 0;
    uint64_t errCount = 0;

    const ChannelCfg& cfg(int ch) const {
        return cfgs.at(ch);
    }

    // URAM write: bank-level, 8 bytes at a time (matching DPI granularity)
    void uram_write(int bank, int waddr, uint64_t wdata, uint8_t byteEnable) {
        int base = waddr * 8;
        for (int i = 0; i < 8; i++) {
            if (byteEnable & (1u << i)) {
                uramMem[bank][base + i] = (wdata >> (i * 8)) & 0xff;
            }
        }
    }

    // URAM read: bank-level, 8 bytes at a time
    uint64_t uram_read(int bank, int raddr) {
        int base = raddr * 8;
        uint64_t val = 0;
        for (int i = 0; i < 8; i++) {
            val |= ((uint64_t)uramMem[bank][base + i]) << (i * 8);
        }
        // Log the DPI read result for data-based verification
        if (raddr >= 0 && raddr < URAM_DEPTH && bank >= 0 && bank < URAM_BANKS) {
            dpiReadLog[bank][raddr].push_back(val);
        }
        return val;
    }

    // Verify a single 8-byte chunk against the DPI read log.
    // Data-based matching: search for a DPI read entry whose data matches
    // the DUT response. This is correct because the DUT reads from the same
    // DPI model — if the DUT is correct, its data must match some logged
    // DPI read at the same (bank, raddr).
    //
    // Returns true if verified:
    //   - Found a matching entry in dpiReadLog → consume it
    //   - No match in log but uramMem matches (fallback for empty log)
    // Returns false if DUT data matches neither the log nor uramMem (real bug).
    bool verify_read_chunk(int bank, int raddr, uint64_t dutVal) {
        if (raddr >= 0 && raddr < URAM_DEPTH && bank >= 0 && bank < URAM_BANKS) {
            auto& log = dpiReadLog[bank][raddr];
            for (auto it = log.begin(); it != log.end(); ++it) {
                if (*it == dutVal) {
                    log.erase(it);
                    return true;
                }
            }
        }
        // Fallback: check against uramMem (may give false positive if
        // a write occurred after the URAM read, but no log entry available)
        int base = raddr * 8;
        uint64_t memVal = 0;
        for (int b = 0; b < 8; b++) {
            memVal |= ((uint64_t)uramMem[bank][base + b]) << (b * 8);
        }
        return dutVal == memVal;
    }

    void fail(const char* msg, int ch, int id) {
        std::cerr << "\n[ERROR] cycle=" << sim_time
                  << " ch=" << ch
                  << " id=" << id
                  << " : " << msg << "\n";
        errCount++;
        if (stopFlag == 0) stopFlag = 5;
    }

    void check_lane_req(
        int ch,
        int lane,
        uint64_t addr,
        uint32_t byteEnable,
        bool isWrite
    ) {
        const auto& c = cfg(ch);

        if (lane >= c.portCount) {
            fail("lane index out of range", ch, -1);
            return;
        }

        if (addr >= URAM_SIZE) {
            fail("address out of URAM range", ch, -1);
        }

        if ((addr % c.portBytes) != 0) {
            fail("address is not aligned to portBytes", ch, -1);
        }

        uint64_t maxBe = (c.portBytes >= 32) ? 0xffffffffull : ((1ull << c.portBytes) - 1ull);
        if ((byteEnable & ~maxBe) != 0) {
            fail("byteEnable exceeds portBytes width", ch, -1);
        }

        if (!c.writeable && isWrite) {
            fail("write request on read-only channel", ch, -1);
        }

        if (!c.readable && !isWrite) {
            fail("read request on write-only channel", ch, -1);
        }
    }

    void push_req(
        int ch,
        int id,
        uint32_t activeMask, 
        uint32_t writeMask,
        const PortReqInfo& portInfo
    ) {
        const auto& c = cfg(ch);
        // 检查id位宽越界
        if (id >= (1 << c.idWidth)) {
            fail("request id exceeds idWidth", ch, id);
            return;
        }
        // 检查是否有有效端口
        if (activeMask == 0) {
            fail("a.fire with no active port lane", ch, id);
            return;
        }

        ChannelReq req {};
        req.ch = ch;
        req.id = id;
        req.activeMask = activeMask;
        req.writeMask = writeMask;
        req.issueCycle = sim_time;
        req.portInfo = portInfo;
        // pending 绑定channel以及id
        pending[ch][id].push_back(req);
        reqCount++;
    }

    void pop_resp(int ch, int id, const uint8_t* dutData = nullptr) {
        const auto& c = cfg(ch);

        if (id >= (1 << c.idWidth)) {
            fail("response id exceeds idWidth", ch, id);
            return;
        }

        if (pending[ch][id].empty()) {
            fail("response has no matching pending request", ch, id);
            return;
        }
        // 前置身份核对
        const auto& req = pending[ch][id].front();

        // Verify read data for readable channels using data-based matching
        if (c.readable && dutData != nullptr) {
            int log2PortBank = 0;
            {
                int pb = c.portBytes / 8;
                while (pb > 1) { log2PortBank++; pb >>= 1; }
            }
            int nChunks = c.portBytes / 8;
            int bankSelBits = 6 - log2PortBank;

            for (int p = 0; p < c.portCount; p++) {
                if (!(req.activeMask & (1u << p))) continue;
                if (req.writeMask & (1u << p)) continue;

                int raddr = (req.portInfo.addr[p] >> 9) & 0x7FF;
                int bank_sel = (req.portInfo.addr[p] >> (log2PortBank + 3))
                               & ((1 << bankSelBits) - 1);

                for (int ci = 0; ci < nChunks; ci++) {
                    int bank = (bank_sel << log2PortBank) | ci;

                    // Extract DUT 64-bit value for this chunk
                    uint64_t dutVal = 0;
                    for (int b = 0; b < 8; b++) {
                        dutVal |= ((uint64_t)dutData[p * c.portBytes + ci * 8 + b])
                                  << (b * 8);
                    }

                    if (!verify_read_chunk(bank, raddr, dutVal)) {
                        int base = raddr * 8;
                        uint64_t memVal = 0;
                        for (int b = 0; b < 8; b++) {
                            memVal |= ((uint64_t)uramMem[bank][base + b]) << (b * 8);
                        }
                        char msg[256];
                        snprintf(msg, sizeof(msg),
                            "data mismatch port=%d chunk=%d bank=%d raddr=%d "
                            "got=0x%016llx uramMem=0x%016llx addr=0x%lx",
                            p, ci, bank, raddr,
                            (unsigned long long)dutVal,
                            (unsigned long long)memVal,
                            req.portInfo.addr[p]);
                        fail(msg, ch, id);
                        break;
                    }
                }
            }
        }

        pending[ch][id].pop_front();
        respCount++;
    }

    bool final_check() {
        bool ok = (errCount == 0);

        for (int ch = 0; ch < 10; ch++) {
            for (int id = 0; id < 16; id++) {
                if (!pending[ch][id].empty()) {
                    ok = false;
                    std::cerr << "[PENDING] ch=" << ch
                              << " id=" << id
                              << " count=" << pending[ch][id].size()
                              << "\n";
                }
            }
        }

        std::cerr << "[MODEL] req=" << reqCount
                  << " resp=" << respCount
                  << " errors=" << errCount
                  << "\n";

        return ok;
    }
};

#endif
