#ifndef PARTIAL_URAM_MODEL_H
#define PARTIAL_URAM_MODEL_H

#include <deque>
#include <vector>
#include <iostream>
#include <iomanip>
#include <cstdint>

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
    uint32_t activeMask;
    uint32_t writeMask;
    unsigned long long issueCycle;
    PortReqInfo portInfo;  // per-port addr/be/isWrite for read-back verification
};

class PartialURAM_Model {
public:
    static constexpr int URAM_BANKS = 64;
    static constexpr int URAM_BANK_SIZE = 16384;  // bytes per bank
    static constexpr uint64_t URAM_SIZE = 64ull * 16ull * 1024ull;
    static constexpr int URAM_DEPTH = 2048;  // words per bank

    // Real URAM storage: 64 banks x 16KB
    uint8_t uramMem[URAM_BANKS][URAM_BANK_SIZE] = {};

    // DPI read result log: per (bank, raddr), a deque of read results
    // in the order DPI reads were performed. This captures the EXACT
    // data the hardware sees, avoiding timing mismatches from writes
    // that happen between a URAM read and the response check.
    struct DPIReadEntry { uint64_t data; unsigned long long cycle; };
    std::deque<DPIReadEntry> dpiReadLog[URAM_BANKS][URAM_DEPTH];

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
        int base = waddr * 8;  // waddr is 8-byte aligned offset within bank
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
        // Log the DPI read result for data verification
        if (raddr >= 0 && raddr < URAM_DEPTH) {
            dpiReadLog[bank][raddr].push_back({val, sim_time});
        }
        return val;
    }

    // Read expected data for a port, using DPI read results when available.
    // SyncBar transforms: internal_addr = {addr[19:log2PortBytes], bankPartialId, 3'b000}
    // PartialURAM extracts:
    //   raddr = addr[19:9]  (same for all channels)
    //   bank  = {addr[8:log2PortBank+3], bankPartialId}
    void read_port_expected(uint64_t addr, int portBytes, uint8_t* out,
                            unsigned long long reqCycle = 0) {
        memset(out, 0, portBytes);
        int log2PortBank = 0;
        {
            int pb = portBytes / 8;
            while (pb > 1) { log2PortBank++; pb >>= 1; }
        }
        int nChunks = portBytes / 8;
        int raddr = (addr >> 9) & 0x7FF;
        int bankSelBits = 6 - log2PortBank;
        int bank_sel = (addr >> (log2PortBank + 3)) & ((1 << bankSelBits) - 1);
        for (int c = 0; c < nChunks; c++) {
            int bank = (bank_sel << log2PortBank) | c;
            // Try to find a matching DPI read result.
            // Search for the earliest DPI read at (bank, raddr) that was
            // recorded at or after reqCycle. This handles the case where
            // a write from another channel updates the location between
            // the request issue and the URAM read.
            bool found = false;
            if (raddr >= 0 && raddr < URAM_DEPTH) {
                auto& log = dpiReadLog[bank][raddr];
                for (auto it = log.begin(); it != log.end(); ++it) {
                    if (it->cycle >= reqCycle) {
                        uint64_t val = it->data;
                        for (int b = 0; b < 8; b++) {
                            out[c * 8 + b] = (val >> (b * 8)) & 0xff;
                        }
                        log.erase(it);  // consume this entry
                        found = true;
                        break;
                    }
                }
            }
            if (!found) {
                // Fallback: read directly from uramMem (for locations
                // that haven't been DPI-read yet, e.g. initial reads
                // before any write occurred)
                int base = raddr * 8;
                for (int b = 0; b < 8; b++) {
                    out[c * 8 + b] = uramMem[bank][base + b];
                }
            }
        }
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

        if (id >= (1 << c.idWidth)) {
            fail("request id exceeds idWidth", ch, id);
            return;
        }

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

        const auto& req = pending[ch][id].front();

        // Verify read data for readable channels using DPI read log
        if (c.readable && dutData != nullptr) {
            uint8_t expected[PortReqInfo::MAX_PORTS * 64];
            for (int p = 0; p < c.portCount; p++) {
                if (!(req.activeMask & (1u << p))) continue;
                if (req.writeMask & (1u << p)) continue;  // skip write ports

                read_port_expected(req.portInfo.addr[p], c.portBytes, expected,
                                   req.issueCycle);

                for (int b = 0; b < c.portBytes; b++) {
                    uint8_t got = dutData[p * c.portBytes + b];
                    if (got != expected[b]) {
                        int log2PB = 0;
                        { int t = c.portBytes / 8; while (t > 1) { log2PB++; t >>= 1; } }
                        int chunk = b / 8;
                        int raddr = (req.portInfo.addr[p] >> 9) & 0x7FF;
                        int bankSel = (req.portInfo.addr[p] >> (log2PB + 3)) & ((1 << (6 - log2PB)) - 1);
                        int bank = (bankSel << log2PB) | chunk;
                        char msg[256];
                        snprintf(msg, sizeof(msg),
                            "data mismatch port=%d byte=%d got=0x%02x expected=0x%02x "
                            "addr=0x%lx bank=%d raddr=%d reqCycle=%llu respCycle=%llu",
                            p, b, got, expected[b], req.portInfo.addr[p], bank, raddr,
                            (unsigned long long)req.issueCycle, (unsigned long long)sim_time);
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
