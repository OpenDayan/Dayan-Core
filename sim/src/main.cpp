#include <fcntl.h>
#include <signal.h>
#include <stdlib.h>
#include <sys/wait.h>
#include <unistd.h>

#include <atomic>
#include <chrono>
#include <cstdint>
#include <cstring>
#include <filesystem>
#include <iostream>
#include <memory>
#include <string>

#include <svdpi.h>
#include <verilated.h>
#include <verilated_fst_c.h>

#ifndef RVTNG_DUT_HEADER
#define RVTNG_DUT_HEADER "Vdayan_RVTNGTestTop.h"
#endif

#ifndef RVTNG_DUT_CLASS
#define RVTNG_DUT_CLASS Vdayan_RVTNGTestTop
#endif

#ifndef RVTNG_TOP_NAME
#define RVTNG_TOP_NAME "dayan_RVTNGTestTop"
#endif

#include RVTNG_DUT_HEADER
#include "bar.h"
#include "cliUtils.h"
#include "utils/fst_snapshot.h"
#include "rvtng-intf.h"

#ifndef RVTNG_QEMU_BIN
#define RVTNG_QEMU_BIN "dependencies/npu-qemu/build/dl-riscv64"
#endif

#ifndef RVTNG_FIRMWARE_ELF
#define RVTNG_FIRMWARE_ELF "dependencies/npu-firmware/bl0/bootrom.elf"
#endif

#ifndef RVTNG_DRAM_CONFIG
#define RVTNG_DRAM_CONFIG "sim/configs/LPDDR5_8Gb_x16_6400_4ch.ini"
#endif

#ifndef RVTNG_WAVE_FILE
#define RVTNG_WAVE_FILE "wave/dayan_RVTNGTestTop.fst"
#endif

extern int fdInstReq;
extern int fdInstRsp;
extern int fdMsg;

namespace {

using RvtngDut = RVTNG_DUT_CLASS;

constexpr uint64_t kUramBytes = 1536ull * 1024ull;
constexpr uint64_t kDramBytes = 16ull * 1024ull * 1024ull * 1024ull;
constexpr uint64_t kMaxCycle = 100'000'000ull;
constexpr int kResetCycles = 20;
constexpr int kUramBanks = 32;
constexpr int kUramWordBytes = 32;
constexpr int kUramWordsPerBank = kUramBytes / kUramBanks / kUramWordBytes;
// Cosim-only cycle-window markers. Unit 15 and TCSR IDs 1022/1023 are outside
// the architectural tensor instruction space. The START marker is write-like
// (non-blocking in QEMU); END is read-like and returns the measured RTL cycles.
constexpr uint32_t kCycleMarkerMask = 0xfffff07fU;
constexpr uint32_t kCycleStartMarkerBase = 0x07ffc00bU;
constexpr uint32_t kCycleEndMarkerBase = 0x07fff00bU;
constexpr char kQemuLogPath[] = ".emu_log";

std::unique_ptr<VerilatedContext> contextp;
std::unique_ptr<RvtngDut> dut;
#if VM_TRACE
std::unique_ptr<FstHistoryWriter> fst_writer;
#endif
uint64_t sim_time = 0;
pid_t qemu_pid = -1;
bool cycle_window_active = false;
bool cycle_window_started = false;
bool cycle_window_has_commit = false;
uint64_t cycle_window_start = 0;
uint64_t cycle_window_last_commit = 0;
rvt_pack_t held_inst{};
bool held_inst_valid = false;
bool qemu_interrupt_level = false;

[[noreturn]] void cycle_marker_fail(const char* message) {
  std::cerr << "NeoMat cycle marker error: " << message << std::endl;
  exit(EXIT_FAILURE);
}

bool is_cycle_marker(uint64_t raw, uint32_t base) {
  return (raw >> 32) == 0 &&
         (static_cast<uint32_t>(raw) & kCycleMarkerMask) == base;
}

void begin_cycle_window(uint64_t raw) {
  if (((raw >> 7) & 0x1fU) != 0) {
    cycle_marker_fail("START marker must encode rd=x0");
  }
  if (cycle_window_active) {
    cycle_marker_fail("nested START marker");
  }
  cycle_window_active = true;
  cycle_window_started = false;
  cycle_window_has_commit = false;
}

void commit_cycle_window(uint64_t raw) {
  const uint64_t rd = (raw >> 7) & 0x1fU;
  if (rd == 0) {
    cycle_marker_fail("END marker encoded with rd=x0");
  }
  if (!cycle_window_active || !cycle_window_started ||
      !cycle_window_has_commit) {
    cycle_marker_fail("END marker without a complete RTL window");
  }
  if (cycle_window_last_commit < cycle_window_start) {
    cycle_marker_fail("cycle window timestamps are not monotonic");
  }

  rvt_commit_t commit{};
  commit.rd = rd;
  commit.data = cycle_window_last_commit - cycle_window_start;
  commit.timestamp = cycle_window_last_commit;
  if (backend_instruction_commit(fdMsg, 0, &commit) != 1) {
    cycle_marker_fail("failed to commit END marker");
  }
  cycle_window_active = false;
}

void cleanup_qemu() {
  if (qemu_pid > 0) {
    kill(qemu_pid, SIGTERM);
    for (int i = 0; i < 20; ++i) {
      if (waitpid(qemu_pid, nullptr, WNOHANG) == qemu_pid) {
        qemu_pid = -1;
        return;
      }
      usleep(100000);
    }
    kill(qemu_pid, SIGKILL);
    waitpid(qemu_pid, nullptr, 0);
    qemu_pid = -1;
  }
}

void trace_dump() {
#if VM_TRACE
  if (enable_waveform && fst_writer) {
    fst_writer->dump(contextp->time());
  }
#endif
}

void half_cycle() {
  dut->clock ^= 1;
  dut->eval();
  trace_dump();
  contextp->timeInc(1);
}

void initialize_dut_inputs() {
  dut->clock = 0;
  dut->reset = 1;
  dut->instReq_valid = 0;
  dut->instResp_ready = 1;
  // 独立单核仿真没有 Cluster 共享管理器；Local Resource 可用，共享端口保持背压。
  // dut->resourceClear = 0;
  dut->sharedResource_req_ready = 0;
  dut->sharedResource_resp_valid = 0;
  dut->sharedResource_resp_bits_success = 0;
  dut->sharedResource_resp_bits_error = 0;
  dut->sharedResource_resp_bits_role = 0;
  dut->sharedResource_resp_bits_state_valid = 0;
  dut->sharedResource_resp_bits_state_busy = 0;
  dut->sharedResource_resp_bits_state_phase = 0;
  dut->axi4s_ar_valid = 0;
  dut->axi4s_ar_bits_addr = 0;
  dut->axi4s_ar_bits_id = 0;
  dut->axi4s_ar_bits_size = 0;
  dut->axi4s_ar_bits_len = 0;
  dut->axi4s_ar_bits_burst = 0;
  dut->axi4s_aw_valid = 0;
  dut->axi4s_aw_bits_addr = 0;
  dut->axi4s_aw_bits_id = 0;
  dut->axi4s_aw_bits_size = 0;
  dut->axi4s_aw_bits_len = 0;
  dut->axi4s_aw_bits_burst = 0;
  dut->axi4s_w_valid = 0;
  dut->axi4s_w_bits_strb = 0;
  for (auto& word : dut->axi4s_w_bits_data.m_storage) {
    word = 0;
  }
  dut->axi4s_w_bits_last = 0;
  dut->axi4s_r_ready = 0;
  dut->axi4s_b_ready = 0;
}

void reset_dut() {
  initialize_dut_inputs();
  dut->eval();
  trace_dump();
  contextp->timeInc(1);

  for (int i = 0; i < kResetCycles; ++i) {
    half_cycle();
  }
  dut->reset = 0;
}

void tick_qemu_frontend(bool inst_req_fire) {
  dut->instResp_ready = 1;

  const bool interrupt_level = dut->__SYM__interrupt != 0;
  if (interrupt_level != qemu_interrupt_level) {
    backend_interrupt_update(fdMsg, 0, interrupt_level);
    qemu_interrupt_level = interrupt_level;
  }

  if (dut->instResp_valid) {
    rvt_commit_t commit{};
    commit.data = dut->instResp_bits_data;
    commit.rd = dut->instResp_bits_rd;
    commit.timestamp = sim_time;
    if (cycle_window_active && cycle_window_started) {
      cycle_window_last_commit = sim_time;
      cycle_window_has_commit = true;
    }
    backend_instruction_commit(fdMsg, 0, &commit);
  }

  if (inst_req_fire) {
    if (cycle_window_active && !cycle_window_started) {
      cycle_window_start = sim_time;
      cycle_window_started = true;
    }
    held_inst_valid = false;
  }

  if (!held_inst_valid) {
    held_inst_valid =
        backend_instruction_fetch(fdInstReq, fdInstRsp, 0, &held_inst) != 0;
    if (held_inst_valid &&
        is_cycle_marker(held_inst.inst, kCycleStartMarkerBase)) {
      begin_cycle_window(held_inst.inst);
      held_inst_valid = false;
    } else if (held_inst_valid &&
               is_cycle_marker(held_inst.inst, kCycleEndMarkerBase)) {
      commit_cycle_window(held_inst.inst);
      held_inst_valid = false;
    }
  }

  if (held_inst_valid) {
    dut->instReq_valid = 1;
    dut->instReq_bits_instWord = held_inst.inst;
    dut->instReq_bits_rdData = held_inst.rd;
    dut->instReq_bits_rs1Data = held_inst.rs1;
    dut->instReq_bits_rs2Data = held_inst.rs2;
  } else {
    dut->instReq_valid = 0;
  }
}

void validate_runtime_dependencies() {
  if (!std::filesystem::exists(RVTNG_QEMU_BIN)) {
    std::cerr << "Missing npu-qemu binary: " << RVTNG_QEMU_BIN << std::endl;
    std::cerr << "Build dependencies/npu-qemu or reconfigure with -DNPU_QEMU_BIN=..."
              << std::endl;
    exit(EXIT_FAILURE);
  }
  if (!std::filesystem::exists(RVTNG_FIRMWARE_ELF)) {
    std::cerr << "Missing npu-firmware ELF: " << RVTNG_FIRMWARE_ELF
              << std::endl;
    std::cerr << "Build dependencies/npu-firmware or reconfigure with "
                 "-DNPU_FIRMWARE_ELF=..."
              << std::endl;
    exit(EXIT_FAILURE);
  }
  if (!std::filesystem::exists(RVTNG_DRAM_CONFIG)) {
    std::cerr << "Missing DRAMsim3 config: " << RVTNG_DRAM_CONFIG << std::endl;
    std::cerr << "Reconfigure with -DRVTNG_DRAM_CONFIG=..." << std::endl;
    exit(EXIT_FAILURE);
  }
}

void launch_qemu() {
  qemu_pid = fork();
  if (qemu_pid == -1) {
    perror("fork qemu");
    exit(EXIT_FAILURE);
  }

  if (qemu_pid == 0) {
    const int stdin_fd = open("/dev/null", O_RDONLY | O_CLOEXEC);
    if (stdin_fd == -1) {
      perror("open /dev/null");
      _exit(EXIT_FAILURE);
    }
    const int log_fd =
        open(kQemuLogPath, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, 0644);
    if (log_fd == -1) {
      perror("open .emu_log");
      close(stdin_fd);
      _exit(EXIT_FAILURE);
    }
    if (dup2(stdin_fd, STDIN_FILENO) == -1 ||
        dup2(log_fd, STDOUT_FILENO) == -1 ||
        dup2(log_fd, STDERR_FILENO) == -1) {
      perror("redirect qemu stdio");
      close(stdin_fd);
      close(log_fd);
      _exit(EXIT_FAILURE);
    }
    close(stdin_fd);
    close(log_fd);

    execlp(RVTNG_QEMU_BIN, "QEMU_THREAD", "-monitor", "null", "-bios",
           RVTNG_FIRMWARE_ELF, "-machine", "rvtng-v0", "-nographic", "-m",
           "16384", nullptr);
    perror("execlp qemu");
    _exit(EXIT_FAILURE);
  }

  atexit(cleanup_qemu);
}

}  // namespace

std::atomic<uint32_t> stopFlag{0};
int fdInstReq = -1;
int fdInstRsp = -1;
int fdMsg = -1;
uint8_t* uram = nullptr;
uint8_t* dram = nullptr;

uint8_t* dpiram_word_ptr(int id, int address) {
  if (id < 0 || id >= kUramBanks || address < 0 ||
      address >= kUramWordsPerBank) {
    std::cerr << "DPIRAM address out of range: bank=" << id
              << " word=0x" << std::hex << address << std::dec << std::endl;
    return nullptr;
  }
  const uint64_t word_index =
      static_cast<uint64_t>(address) * kUramBanks + static_cast<uint64_t>(id);
  return uram + word_index * kUramWordBytes;
}

extern "C" void DPIRamRead(int id, int address, svBitVecVal* data) {
  auto* src = dpiram_word_ptr(id, address);
  if (!src) {
    std::memset(data, 0, kUramWordBytes);
    return;
  }
  std::memcpy(data, src, kUramWordBytes);
}

extern "C" void DPIRamWrite(int id, int byte_enable, int address,
                            const svBitVecVal* data) {
  auto* dst = dpiram_word_ptr(id, address);
  if (!dst) {
    return;
  }

  const auto* src = reinterpret_cast<const uint8_t*>(data);
  uint32_t mask = static_cast<uint32_t>(byte_enable);
  for (int i = 0; i < kUramWordBytes; ++i) {
    if ((mask & (1u << i)) != 0) {
      dst[i] = src[i];
    }
  }
}

void run_next_cycle(uint64_t n, bool print_progress) {
  const uint64_t total = n < 2 ? 2 : n;
  for (uint64_t i = 0; i < total; ++i) {
    const bool inst_req_fire = dut->instReq_valid && dut->instReq_ready;
    dut->clock = 1;
    dut->eval();
    tick_qemu_frontend(inst_req_fire);
    trace_dump();
    contextp->timeInc(1);

    dut->clock = 0;
    dut->eval();
    trace_dump();
    contextp->timeInc(1);

    ++sim_time;
    cli_perf_note_cycles(1);

    if (print_progress) {
      print_progress_with_speed_multithread(i + 1, total, 0);
    }

    if (stopFlag != 0 && --stopFlag == 1) {
      break;
    }
  }

  if (print_progress) {
    wait_for_render_completion();
    set_progress_result(stopFlag == 0);
    const std::string result =
        std::string("Verilator: ") + RVTNG_TOP_NAME +
        (stopFlag == 0 ? " Run Next Cycle Success!"
                       : " Run Next Cycle FAILED!");
    cli_debug_message(result.c_str());
  }
  stopFlag = 0;
}

void run_until_success() {
  while (contextp->time() < kMaxCycle && stopFlag == 0) {
    run_next_cycle(1, false);
    if ((sim_time & 0xfff) == 0) {
      cli_debug_message(("Running cycle " + std::to_string(sim_time)).c_str());
    }
  }

  if (contextp->time() >= kMaxCycle) {
    cli_debug_message("Max cycle reached.");
  }
  stopFlag = 0;
}

void dump_waveform() {
#if VM_TRACE
  if (!fst_writer) {
    cli_debug_message("Waveform trace is not initialized.");
    return;
  }
  fst_writer->snapshot(RVTNG_WAVE_FILE);
  start_surfer_process((char*)RVTNG_WAVE_FILE);
#else
  cli_debug_message("Waveform dump is disabled. Rebuild with TRACE_FST=ON.");
#endif
}

void vl_fatal(const char* filename, int line, const char* func,
              const char* msg) {
  std::cerr << "Fatal error at " << filename << ":" << line << " (" << func
            << "): " << msg << std::endl;
  stopFlag = 5;
}

void vl_stop(const char* filename, int line, const char* func) {
  std::cerr << "Stop at " << filename << ":" << line << " (" << func << ")"
            << std::endl;
  stopFlag = 5;
}

int main(int argc, char** argv) {
  validate_runtime_dependencies();
  std::filesystem::create_directories("wave");

  uram = static_cast<uint8_t*>(backend_get_shm_ptr("/uram_shm_0", kUramBytes));
  dram = static_cast<uint8_t*>(backend_get_shm_ptr("/dram_shm_0", kDramBytes));
  if (!uram || !dram) {
    std::cerr << "Failed to map RVTNG shared memory." << std::endl;
    return EXIT_FAILURE;
  }

  std::cout << "Note: if simulator exits with SIGBUS, resize /dev/shm, e.g. "
               "sudo mount -o remount,size=32G /dev/shm"
            << std::endl;
  dram[0x100000000ull - 1] = 0;

  launch_qemu();
  int msg_fd = -1;
  int inst_req_fd = -1;
  int inst_rsp_fd = -1;
  backend_init(&msg_fd, &inst_req_fd, &inst_rsp_fd);
  fdMsg = msg_fd;
  fdInstReq = inst_req_fd;
  fdInstRsp = inst_rsp_fd;
  std::cout << "Main: QEMU Ready!" << std::endl;

  contextp = std::make_unique<VerilatedContext>();
  contextp->commandArgs(argc, argv);
  dut = std::make_unique<RvtngDut>(contextp.get());

#if VM_TRACE
  contextp->traceEverOn(true);
  initialize_dut_inputs();
  dut->eval();
  fst_writer = std::make_unique<FstHistoryWriter>(dut.get(), 99);
  fst_writer->open(RVTNG_WAVE_FILE ".tmp");
#endif

  reset_dut();
  const int rc = cli_main();

#if VM_TRACE
  if (fst_writer) {
    fst_writer->snapshot(RVTNG_WAVE_FILE);
    fst_writer->close();
  }
#endif
  dut.reset();
  contextp.reset();
  cleanup_qemu();
  return rc;
}
