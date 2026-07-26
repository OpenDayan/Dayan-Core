#include <stdint.h>
#include <string>
#include <queue>
#include <memory>
#include <cstring>
#include <cstdio>

#include <svdpi.h>

#include "configuration.h"
#include "dram_system.h"
#include "cliUtils.h"

#ifndef RVTNG_DRAM_CONFIG
#define RVTNG_DRAM_CONFIG "sim/configs/LPDDR5_8Gb_x16_6400_4ch.ini"
#endif

extern double npu_cycle, dram_cycle, npu_freq, dram_freq;
extern uint8_t *dram;

#define DRAM_CYCLE (dram_cycle)
#define NPU_CYCLE  (npu_cycle)

class MyAXIImpl {
public:
    MyAXIImpl(
        int id,
        int addr_bits,
        int data_bits,
        const std::string &ini_file = RVTNG_DRAM_CONFIG
    ) : id_(id),
        addr_bits_(addr_bits),
        data_bits_(data_bits),
        data_bytes_(data_bits / 8)
    {
        cli_debug_message(
            "Memory Simulator: Get Init signal id:%d, addr_bits:%d, data_bits:%d.\n",
            id_, addr_bits_, data_bits_
        );

        config_ = std::make_unique<dramsim3::Config>(ini_file, ".");
        dram_cycle = config_->tCK;
        dram_freq = 2000.0 / dram_cycle;
        cli_debug_message(
            "DRAMSim3: %s, %.1f MT/s (CK %.1f MHz, %.4f ns), %d channels.\n",
            ini_file.c_str(), dram_freq, dram_freq / 2.0, dram_cycle,
            config_->channels
        );
        sys_ = std::make_unique<dramsim3::JedecDRAMSystem>(
            *config_,
            ".",
            [this](uint64_t addr, uint64_t id) {
                this->callBackRead(addr, id);
            },
            [this](uint64_t addr, uint64_t id) {
                this->callBackWrite(addr, id);
            }
        );
        r_addr_.resize(max_id);
        r_beat_.resize(max_id);
        w_beat_.resize(max_id);
    }

    ~MyAXIImpl() = default;

    void tick(
        unsigned char reset,

        unsigned char ar_valid,
        unsigned char *ar_ready,
        long long int ar_addr,
        int ar_id,
        int ar_size,
        int ar_len,
        int ar_burst,

        unsigned char aw_valid,
        unsigned char *aw_ready,
        long long int aw_addr,
        int aw_id,
        int aw_size,
        int aw_len,
        int aw_burst,

        unsigned char w_valid,
        unsigned char *w_ready,
        long long int w_strb,
        const svOpenArrayHandle w_data,
        unsigned char w_last,

        unsigned char *r_valid,
        unsigned char r_ready,
        int *r_id,
        int *r_resp,
        const svOpenArrayHandle r_data,
        unsigned char *r_last,

        unsigned char *b_valid,
        unsigned char b_ready,
        int *b_id,
        int *b_resp
    ) {
        if (reset) {
            resetState();

            *ar_ready = 1;
            *aw_ready = 1;
            *w_ready  = 1;
            *r_valid  = 0;
            *b_valid  = 0;
            return;
        }

        bool ar_fire = local_ar_left_ == 0 && ar_valid;
        bool aw_fire = local_aw_left_ == 0 && aw_valid;
        bool w_fire  = local_w_ready_ && w_valid;

        bool r_deny = local_r_valid_ && !r_ready;
        bool b_deny = local_b_valid_ && !b_ready;

        bool aw_back_fire = false;

        handleAR(
            ar_fire,
            ar_addr,
            ar_id,
            ar_size,
            ar_len,
            ar_burst
        );

        handleAW(
            aw_fire,
            aw_addr,
            aw_id,
            aw_size,
            aw_len,
            aw_burst
        );

        handleW(
            w_fire,
            w_valid,
            w_data,
            aw_back_fire
        );

        advanceDRAMClock();

        handleR(
            r_deny,
            r_valid,
            r_ready,
            r_id,
            r_resp,
            r_data,
            r_last
        );

        handleB(
            b_deny,
            b_valid,
            b_ready,
            b_id,
            b_resp
        );

        *ar_ready = local_ar_left_ == 0;
        *aw_ready = local_aw_left_ == 0;
        *w_ready  = local_w_ready_;
        *r_valid  = local_r_valid_;
        *b_valid  = local_b_valid_;
    }

private:
    int id_ = 0;
    int addr_bits_ = 0;
    int data_bits_ = 0;
    int data_bytes_ = 0;

    // Beat Board
    uint64_t max_id = 256;
    std::vector<uint8_t> r_beat_;
    std::vector<uint64_t> r_addr_;
    std::vector<uint8_t> w_beat_;

    static constexpr uint64_t dram_base_ = 0x80000000ull;

    std::unique_ptr<dramsim3::Config> config_;
    std::unique_ptr<dramsim3::JedecDRAMSystem> sys_;

    std::queue<std::pair<uint64_t, uint64_t>> read_resp_;
    std::queue<std::pair<uint64_t, uint64_t>> write_resp_;

    uint16_t local_ar_left_ = 0;
    uint16_t local_aw_left_ = 0;

    bool local_w_ready_ = true;
    bool local_r_valid_ = false;
    bool local_b_valid_ = false;

    uint64_t local_ar_addr_ = 0;
    uint64_t local_ar_id_   = 0;
    uint64_t local_aw_addr_ = 0;
    uint64_t local_aw_id_   = 0;

    char local_w_data_[64] = {};

    double npu_time_  = 0;
    double dram_time_ = 0;
    void callBackRead(uint64_t addr, uint64_t id) {
        read_resp_.push(std::make_pair(addr, id));
    }

    void callBackWrite(uint64_t addr, uint64_t id) {
        write_resp_.push(std::make_pair(addr, id));
    }

    void resetState() {
        local_ar_left_ = 0;
        local_aw_left_ = 0;

        local_w_ready_ = true;
        local_r_valid_ = false;
        local_b_valid_ = false;

        local_ar_addr_ = 0;
        local_ar_id_   = 0;
        local_aw_addr_ = 0;
        local_aw_id_   = 0;

        npu_time_ = 0;
        dram_time_ = 0;

        while (!read_resp_.empty()) {
            read_resp_.pop();
        }

        while (!write_resp_.empty()) {
            write_resp_.pop();
        }
    }

    void handleAR(
        bool ar_fire,
        uint64_t ar_addr,
        int ar_id,
        int ar_size,
        int ar_len,
        int ar_burst
    ) {
        if (ar_fire) {
            // cli_debug_message("AR: ar_addr=0x%lx, ar_id=%d, ar_size=%d, ar_len=%d, ar_burst=%d\n",
            //     ar_addr, ar_id, ar_size, ar_len, ar_burst
            // );
            if (ar_burst != 1 && ar_len != 0) {
                cli_debug_message("Warning: ar_burst is not INCR, which may cause issues since we only support INCR burst.\n");
            }

            if (ar_size != 6 && ar_len != 0) {
                cli_debug_message("Warning: Narrow burst may cause issues.\n");
            }

            local_ar_left_ = ar_len + 1;
            local_ar_addr_ = ar_addr;
            local_ar_id_   = ar_id;
            if(ar_id >= max_id) {
                cli_debug_message("Warning: ar_id %d exceed current max_id %ld.\n", ar_id, max_id);
                max_id = ar_id + 1;
                r_addr_.resize(max_id);
                r_beat_.resize(max_id);
                w_beat_.resize(max_id);
            }
            r_beat_[ar_id] = ar_len;
            r_addr_[ar_id] = ar_addr;

            uint64_t begin_4k = ar_addr & ~uint64_t(4095);
            uint64_t end_4k   = (ar_addr + data_bytes_ * local_ar_left_ - 1) & ~uint64_t(4095);

            if (end_4k != begin_4k) {
                cli_debug_message("Warning: ar burst cross 4K boundary, which may cause issues.\n");
            }
        }

        if (local_ar_left_) {
            if (sys_->WillAcceptTransaction(local_ar_addr_, false)) {
                sys_->AddTransaction(local_ar_addr_, false, local_ar_id_ | ((uint64_t)local_ar_left_ << 32));
                local_ar_left_ -= 1;
                local_ar_addr_ += data_bytes_;
            }
        }
    }

    void handleAW(
        bool aw_fire,
        uint64_t aw_addr,
        int aw_id,
        int aw_size,
        int aw_len,
        int aw_burst
    ) {
        if (aw_fire) {
            if (aw_burst != 1 && aw_len != 0) {
                cli_debug_message("Warning: aw_burst is not INCR, which may cause issues since we only support INCR burst.\n");
            }

            if ((1 << aw_size) != data_bytes_ && aw_len != 0) {
                cli_debug_message("Warning: Narrow burst may cause issues.\n");
            }

            local_aw_left_ = aw_len + 1;
            local_aw_addr_ = aw_addr;
            local_aw_id_   = aw_id;
            if(aw_id >= max_id) {
                cli_debug_message("Warning: aw_id %d exceed current max_id %ld.\n", aw_id, max_id);
                max_id = aw_id + 1;
                r_addr_.resize(max_id);
                r_beat_.resize(max_id);
                w_beat_.resize(max_id);
            }
            w_beat_[aw_id] = aw_len;
        }
    }

    void handleW(
        bool w_fire,
        unsigned char w_valid,
        const svOpenArrayHandle w_data,
        bool &aw_back_fire
    ) {
        if (local_aw_left_) {
            if (w_valid || !local_w_ready_) {
                if (sys_->WillAcceptTransaction(local_aw_addr_, true)) {
                    sys_->AddTransaction(local_aw_addr_, true, local_aw_id_ | (static_cast<uint64_t>(local_aw_left_) << 32));

                    const char *src =
                        local_w_ready_
                            ? reinterpret_cast<const char *>(svGetArrayPtr(w_data))
                            : local_w_data_;

                    memcpy(
                        dram + local_aw_addr_ - dram_base_,
                        src,
                        data_bytes_
                    );

                    local_aw_left_ -= 1;
                    local_aw_addr_ += data_bytes_;

                    local_w_ready_ = true;
                    aw_back_fire = true;
                }
            }
        }

        if (w_fire && !aw_back_fire) {
            local_w_ready_ = false;

            memcpy(
                local_w_data_,
                reinterpret_cast<const char *>(svGetArrayPtr(w_data)),
                data_bytes_
            );
        }
    }

    void advanceDRAMClock() {
        npu_time_ += NPU_CYCLE;

        while (npu_time_ > dram_time_) {
            sys_->ClockTick();
            dram_time_ += DRAM_CYCLE;
        }
    }

    void handleR(
        bool r_deny,
        unsigned char *r_valid,
        unsigned char r_ready,
        int *r_id,
        int *r_resp,
        const svOpenArrayHandle r_data,
        unsigned char *r_last
    ) {
        if (r_deny) {
            return;
        }

        if (!read_resp_.empty()) {
            auto resp = read_resp_.front();
            read_resp_.pop();

            local_r_valid_ = true;

            uint32_t rid = resp.second & 0xffffffff;
            *r_id   = static_cast<int>(rid);
            auto &beat = r_beat_[rid];
            auto &addr = r_addr_[rid];
            *r_resp = 0;

            // cli_debug_message("R: r_id=%d, r_resp=%d, beat=%d, addr=0x%lx hi=0x%x\n", *r_id, *r_resp, beat, addr, resp.second >> 32);

            if(beat) {
                *r_last = 0;
                beat--;
            } else {
                *r_last = 1;
            }

            memcpy(
                reinterpret_cast<char *>(svGetArrayPtr(r_data)),
                dram + addr - dram_base_,
                data_bytes_
            );
            addr += data_bytes_;
        } else {
            local_r_valid_ = false;
        }
    }

    void handleB(
        bool b_deny,
        unsigned char *b_valid,
        unsigned char b_ready,
        int *b_id,
        int *b_resp
    ) {
        if (b_deny) {
            return;
        }

        if (!write_resp_.empty()) {
            auto resp = write_resp_.front();
            write_resp_.pop();

            
            uint32_t wid = resp.second & 0xffffffff;
            
            auto &beat = w_beat_[wid];

            local_b_valid_ = beat == 0;

            beat--;

            *b_id   = static_cast<int>(wid);
            *b_resp = 0;
        } else {
            local_b_valid_ = false;
        }
    }
};

extern "C" void *DPIAXI4Init(
    int id,
    int addr_bits,
    int data_bits,
    int id_bits
) {
    (void)id_bits;
    auto *impl = new MyAXIImpl(id, addr_bits, data_bits);
    return reinterpret_cast<void *>(impl);
}

extern "C" void DPIAXI4Tick(
    void *channel,

    unsigned char reset,

    unsigned char ar_valid,
    unsigned char *ar_ready,
    long long int ar_addr,
    int ar_id,
    int ar_size,
    int ar_len,
    int ar_burst,

    unsigned char aw_valid,
    unsigned char *aw_ready,
    long long int aw_addr,
    int aw_id,
    int aw_size,
    int aw_len,
    int aw_burst,

    unsigned char w_valid,
    unsigned char *w_ready,
    long long int w_strb,
    const svOpenArrayHandle w_data,
    unsigned char w_last,

    unsigned char *r_valid,
    unsigned char r_ready,
    int *r_id,
    int *r_resp,
    const svOpenArrayHandle r_data,
    unsigned char *r_last,

    unsigned char *b_valid,
    unsigned char b_ready,
    int *b_id,
    int *b_resp
) {
    auto *impl = reinterpret_cast<MyAXIImpl *>(channel);

    impl->tick(
        reset,

        ar_valid,
        ar_ready,
        ar_addr,
        ar_id,
        ar_size,
        ar_len,
        ar_burst,

        aw_valid,
        aw_ready,
        aw_addr,
        aw_id,
        aw_size,
        aw_len,
        aw_burst,

        w_valid,
        w_ready,
        w_strb,
        w_data,
        w_last,

        r_valid,
        r_ready,
        r_id,
        r_resp,
        r_data,
        r_last,

        b_valid,
        b_ready,
        b_id,
        b_resp
    );
}
