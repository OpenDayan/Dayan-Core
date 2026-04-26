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

struct ChannelReq {
    int ch;
    int id;
    uint32_t activeMask;
    uint32_t writeMask;
    unsigned long long issueCycle;
};

class PartialURAM_Model {
public:
    static constexpr uint64_t URAM_SIZE = 64ull * 16ull * 1024ull;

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
        uint32_t writeMask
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

        ChannelReq req {
            ch,
            id,
            activeMask,
            writeMask,
            sim_time
        };

        pending[ch][id].push_back(req);
        reqCount++;
    }

    void pop_resp(int ch, int id) {
        const auto& c = cfg(ch);

        if (id >= (1 << c.idWidth)) {
            fail("response id exceeds idWidth", ch, id);
            return;
        }

        if (pending[ch][id].empty()) {
            fail("response has no matching pending request", ch, id);
            return;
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
