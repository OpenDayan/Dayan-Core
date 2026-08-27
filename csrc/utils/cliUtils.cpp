#include "cliUtils.h"

#include <ctype.h>
#include <fcntl.h>
#include <signal.h>
#include <spdlog/details/log_msg.h>
#include <spdlog/sinks/callback_sink.h>
#include <spdlog/spdlog.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/prctl.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

#include <algorithm>
#include <array>
#include <atomic>
#include <cerrno>
#include <chrono>
#include <condition_variable>
#include <cstdint>
#include <cstdio>
#include <cstdarg>
#include <climits>
#include <deque>
#include <memory>
#include <mutex>
#include <queue>
#include <sstream>
#include <string>
#include <thread>
#include <vector>

#include "ftxui/component/app.hpp"
#include "ftxui/component/component.hpp"
#include "ftxui/component/component_options.hpp"
#include "ftxui/component/event.hpp"
#include "ftxui/dom/elements.hpp"
#include "ftxui/screen/color.hpp"
#include "ftxui/screen/terminal.hpp"
#include "bar.h"

extern void run_until_success();

// dram_freq 表示双倍数据速率（MT/s），dram_cycle 表示 CK 周期（ns）。
double npu_cycle = 1000.f / 1000.f, dram_cycle = 2000.f / 6400.f,
       npu_freq = 1000.f, dram_freq = 6400.f;

#define MAX_HISTORY_SIZE 100
#define MAX_LINE_LENGTH 256
#define MAX_DEBUG_LINES 400
#define PERF_CORE_COUNT 4
#define PERF_URAM_BANK_COUNT 32
#define DEFAULT_PERF_REFRESH_CYCLES 1000
#define DEFAULT_PERF_REFRESH_MS 1000
#define PERF_EVENTS_PER_CORE 1024
#define PERF_EVENT_MATMUL_EXEC 0
#define PERF_EVENT_MEM_READ 1
#define PERF_EVENT_MEM_WRITE 2
#define PERF_VEC_GROUP_COUNT 2
#define PERF_VEC_GROUP_EVENT_COUNT 20
#define PERF_EVENT_VEC_GROUP_BASE 3
#define PERF_EVENT_URAM_BANK_RD_BASE \
  (PERF_EVENT_VEC_GROUP_BASE + \
   PERF_VEC_GROUP_COUNT * PERF_VEC_GROUP_EVENT_COUNT)
#define PERF_EVENT_URAM_BANK_WR_BASE \
  (PERF_EVENT_URAM_BANK_RD_BASE + PERF_URAM_BANK_COUNT)
#define PERF_EVENT_AXI_SLAVE_READ_BEAT \
  (PERF_EVENT_URAM_BANK_WR_BASE + PERF_URAM_BANK_COUNT)
#define PERF_EVENT_AXI_SLAVE_WRITE_BEAT \
  (PERF_EVENT_AXI_SLAVE_READ_BEAT + 1)
#define PERF_AXI_SLAVE_BYTES_PER_BEAT 64

enum PerfVecGroupEvent {
  PERF_VEC_ISSUE = 0,
  PERF_VEC_IDLE,
  PERF_VEC_FETCH_WAIT,
  PERF_VEC_SOURCE_DEPENDENCY,
  PERF_VEC_DESTINATION_QUEUE,
  PERF_VEC_VARIABLE_ID,
  PERF_VEC_RF_WAIT,
  PERF_VEC_ALU_CONFLICT,
  PERF_VEC_LSU_CREDIT,
  PERF_VEC_LSU_DATA,
  PERF_VEC_SHUFFLE_DATA,
  PERF_VEC_SCALAR,
  PERF_VEC_WRITEBACK,
  PERF_VEC_OTHER,
  PERF_VEC_ALU_MUX_MIN_MAX,
  PERF_VEC_ALU_FP_ADD_SUB,
  PERF_VEC_ALU_MULTIPLY,
  PERF_VEC_ALU_INTEGER,
  PERF_VEC_ALU_SFU,
  PERF_VEC_ALU_CONVERT,
};

static_assert(PERF_VEC_ALU_CONVERT + 1 == PERF_VEC_GROUP_EVENT_COUNT);

typedef struct {
  char commands[MAX_HISTORY_SIZE][MAX_LINE_LENGTH];
  int count;
  int current;
} History;

static History history = {.count = 0, .current = 0};

#ifdef VM_TRACE
int enable_waveform = 1;
#else
int enable_waveform = 0;
#endif

namespace {

using ftxui::Element;

std::mutex debug_mutex;
std::deque<std::string> debug_lines;
std::string uart_line;
std::mutex command_mutex;
std::condition_variable command_cv;
std::queue<std::string> command_queue;
std::atomic<bool> command_worker_done{false};
std::atomic<bool> command_running{false};
ftxui::App* active_screen = nullptr;
constexpr auto kRefreshInterval = std::chrono::milliseconds(250);
std::shared_ptr<spdlog::sinks::callback_sink_mt> tui_log_sink;
struct LogSinkBackup {
  std::weak_ptr<spdlog::logger> logger;
  std::vector<spdlog::sink_ptr> sinks;
};
std::vector<LogSinkBackup> log_sink_backups;

struct PerfCoreCounters {
  uint64_t committed_instr = 0;
  uint64_t dma_read_complete = 0;
  uint64_t dma_write_complete = 0;
  std::array<uint64_t, PERF_URAM_BANK_COUNT> uram_bank_read = {};
  std::array<uint64_t, PERF_URAM_BANK_COUNT> uram_bank_write = {};
  std::array<std::array<uint64_t, PERF_VEC_GROUP_EVENT_COUNT>,
             PERF_VEC_GROUP_COUNT>
      vec_group = {};
  uint64_t matmul_exec = 0;
  uint64_t axi_slave_read_beats = 0;
  uint64_t axi_slave_write_beats = 0;
};

struct PerfSnapshot {
  std::array<PerfCoreCounters, PERF_CORE_COUNT> cores = {};
  std::array<PerfCoreCounters, PERF_CORE_COUNT> delta = {};
  uint64_t cycle = 0;
  uint64_t delta_cycles = 0;
  uint64_t refresh_cycles = DEFAULT_PERF_REFRESH_CYCLES;
  uint64_t refresh_ms = DEFAULT_PERF_REFRESH_MS;
  double elapsed_seconds = 0.0;
  bool valid = false;
};

std::mutex perf_mutex;
std::array<PerfCoreCounters, PERF_CORE_COUNT> perf_counters = {};
PerfSnapshot perf_visible_snapshot;
std::atomic<uint64_t> perf_cycle{0};
uint64_t perf_last_publish_cycle = 0;
uint64_t perf_refresh_cycles = DEFAULT_PERF_REFRESH_CYCLES;
uint64_t perf_refresh_ms = DEFAULT_PERF_REFRESH_MS;
auto perf_last_publish_time = std::chrono::steady_clock::now();

void append_debug_line(const std::string& line);

uint64_t perf_uram_total(const PerfCoreCounters& counters) {
  uint64_t total = 0;
  for (size_t bank = 0; bank < PERF_URAM_BANK_COUNT; ++bank) {
    total += counters.uram_bank_read[bank];
    total += counters.uram_bank_write[bank];
  }
  return total;
}

uint64_t perf_dma_total(const PerfCoreCounters& counters) {
  return counters.dma_read_complete + counters.dma_write_complete;
}

uint64_t perf_uram_read_total(const PerfCoreCounters& counters) {
  uint64_t total = 0;
  for (uint64_t value : counters.uram_bank_read) {
    total += value;
  }
  return total;
}

uint64_t perf_uram_write_total(const PerfCoreCounters& counters) {
  uint64_t total = 0;
  for (uint64_t value : counters.uram_bank_write) {
    total += value;
  }
  return total;
}

void record_perf_increment(uint32_t core_id, uint32_t event_id,
                           uint8_t increment) {
  if (core_id >= PERF_CORE_COUNT || increment == 0) {
    return;
  }

  auto& counters = perf_counters[core_id];
  switch (event_id) {
    case PERF_EVENT_MATMUL_EXEC:
      counters.matmul_exec += increment;
      break;
    case PERF_EVENT_MEM_READ:
      counters.dma_read_complete += increment;
      break;
    case PERF_EVENT_MEM_WRITE:
      counters.dma_write_complete += increment;
      break;
    case PERF_EVENT_AXI_SLAVE_READ_BEAT:
      counters.axi_slave_read_beats += increment;
      break;
    case PERF_EVENT_AXI_SLAVE_WRITE_BEAT:
      counters.axi_slave_write_beats += increment;
      break;
    default:
      if (event_id >= PERF_EVENT_VEC_GROUP_BASE &&
          event_id < PERF_EVENT_URAM_BANK_RD_BASE) {
        const uint32_t vec_event = event_id - PERF_EVENT_VEC_GROUP_BASE;
        const uint32_t group = vec_event / PERF_VEC_GROUP_EVENT_COUNT;
        const uint32_t event = vec_event % PERF_VEC_GROUP_EVENT_COUNT;
        counters.vec_group[group][event] += increment;
      } else if (event_id >= PERF_EVENT_URAM_BANK_RD_BASE &&
          event_id < PERF_EVENT_URAM_BANK_RD_BASE + PERF_URAM_BANK_COUNT) {
        counters.uram_bank_read[event_id - PERF_EVENT_URAM_BANK_RD_BASE] +=
            increment;
      } else if (event_id >= PERF_EVENT_URAM_BANK_WR_BASE &&
                 event_id <
                     PERF_EVENT_URAM_BANK_WR_BASE + PERF_URAM_BANK_COUNT) {
        counters.uram_bank_write[event_id - PERF_EVENT_URAM_BANK_WR_BASE] +=
            increment;
      }
      break;
  }
}

void sample_perf_counters_from_dpi() {
  // PMU counters are maintained by npu_pmu_event DPI callbacks.
}

double hardware_seconds(uint64_t cycles) {
  if (cycles == 0 || npu_freq <= 0.0) {
    return 0.0;
  }
  return static_cast<double>(cycles) / (npu_freq * 1000000.0);
}

double requests_to_gb_per_second(uint64_t requests, uint64_t bytes_per_request,
                                 uint64_t cycles) {
  const double seconds = hardware_seconds(cycles);
  if (seconds <= 0.0) {
    return 0.0;
  }
  return static_cast<double>(requests) * bytes_per_request / seconds / 1.0e9;
}

double matmul_to_flops(uint64_t matmul_exec, uint64_t cycles) {
  constexpr double kFlopsPerMatmul = 4096.0;
  const double seconds = hardware_seconds(cycles);
  if (seconds <= 0.0) {
    return 0.0;
  }
  return static_cast<double>(matmul_exec) * kFlopsPerMatmul / seconds;
}

std::string format_count(uint64_t value) {
  char buffer[32];
  if (value >= 1000000000ULL) {
    snprintf(buffer, sizeof(buffer), "%.2fG", value / 1000000000.0);
  } else if (value >= 1000000ULL) {
    snprintf(buffer, sizeof(buffer), "%.2fM", value / 1000000.0);
  } else if (value >= 1000ULL) {
    snprintf(buffer, sizeof(buffer), "%.2fk", value / 1000.0);
  } else {
    snprintf(buffer, sizeof(buffer), "%llu",
             static_cast<unsigned long long>(value));
  }
  return buffer;
}

std::string format_gb_per_second(double value) {
  char buffer[32];
  snprintf(buffer, sizeof(buffer), "%.2f GB/s", value);
  return buffer;
}

std::string format_percent(double value) {
  char buffer[32];
  snprintf(buffer, sizeof(buffer), "%.1f%%", value * 100.0);
  return buffer;
}

std::string format_flops(double flops) {
  char buffer[32];
  if (flops >= 1.0e12) {
    snprintf(buffer, sizeof(buffer), "%.3f TFLOPS", flops / 1.0e12);
  } else if (flops >= 1.0e9) {
    snprintf(buffer, sizeof(buffer), "%.3f GFLOPS", flops / 1.0e9);
  } else if (flops >= 1.0e6) {
    snprintf(buffer, sizeof(buffer), "%.3f MFLOPS", flops / 1.0e6);
  } else {
    snprintf(buffer, sizeof(buffer), "%.0f FLOPS", flops);
  }
  return buffer;
}

std::string format_hardware_time(uint64_t cycles) {
  const double seconds = hardware_seconds(cycles);
  char buffer[32];
  if (seconds >= 1.0e-3) {
    snprintf(buffer, sizeof(buffer), "%.3fms", seconds * 1.0e3);
  } else if (seconds >= 1.0e-6) {
    snprintf(buffer, sizeof(buffer), "%.3fus", seconds * 1.0e6);
  } else {
    snprintf(buffer, sizeof(buffer), "%.3fns", seconds * 1.0e9);
  }
  return buffer;
}

PerfSnapshot get_perf_snapshot_for_render() {
  std::lock_guard<std::mutex> lock(perf_mutex);

  const auto now = std::chrono::steady_clock::now();
  const auto elapsed_ms =
      std::chrono::duration_cast<std::chrono::milliseconds>(
          now - perf_last_publish_time)
          .count();
  const uint64_t current_cycle = perf_cycle.load();
  const uint64_t elapsed_cycles = current_cycle - perf_last_publish_cycle;

  if (!perf_visible_snapshot.valid ||
      (elapsed_cycles >= perf_refresh_cycles &&
       static_cast<uint64_t>(elapsed_ms) >= perf_refresh_ms)) {
    PerfSnapshot next;
    next.cores = perf_counters;
    next.cycle = current_cycle;
    next.delta_cycles = elapsed_cycles;
    next.refresh_cycles = perf_refresh_cycles;
    next.refresh_ms = perf_refresh_ms;
    next.elapsed_seconds = elapsed_ms / 1000.0;
    next.valid = true;

    for (size_t core = 0; core < PERF_CORE_COUNT; ++core) {
      const auto& current = perf_counters[core];
      const auto& previous = perf_visible_snapshot.cores[core];
      auto& delta = next.delta[core];
      delta.committed_instr =
          current.committed_instr - previous.committed_instr;
      delta.dma_read_complete =
          current.dma_read_complete - previous.dma_read_complete;
      delta.dma_write_complete =
          current.dma_write_complete - previous.dma_write_complete;
      delta.matmul_exec = current.matmul_exec - previous.matmul_exec;
      delta.axi_slave_read_beats =
          current.axi_slave_read_beats - previous.axi_slave_read_beats;
      delta.axi_slave_write_beats =
          current.axi_slave_write_beats - previous.axi_slave_write_beats;
      for (size_t bank = 0; bank < PERF_URAM_BANK_COUNT; ++bank) {
        delta.uram_bank_read[bank] =
            current.uram_bank_read[bank] - previous.uram_bank_read[bank];
        delta.uram_bank_write[bank] =
            current.uram_bank_write[bank] - previous.uram_bank_write[bank];
      }
      for (size_t group = 0; group < PERF_VEC_GROUP_COUNT; ++group) {
        for (size_t event = 0; event < PERF_VEC_GROUP_EVENT_COUNT; ++event) {
          delta.vec_group[group][event] =
              current.vec_group[group][event] -
              previous.vec_group[group][event];
        }
      }
    }

    perf_visible_snapshot = next;
    perf_last_publish_cycle = current_cycle;
    perf_last_publish_time = now;
  }

  return perf_visible_snapshot;
}

std::string trim_copy(const std::string& value) {
  const auto begin =
      std::find_if_not(value.begin(), value.end(), [](unsigned char ch) {
        return std::isspace(ch);
      });
  const auto end =
      std::find_if_not(value.rbegin(), value.rend(), [](unsigned char ch) {
        return std::isspace(ch);
      }).base();
  return begin < end ? std::string(begin, end) : std::string();
}

void request_redraw() {
  if (active_screen) {
    active_screen->PostEvent(ftxui::Event::Custom);
  }
}

std::string add_cycle_prefix(const std::string& line) {
  char buffer[32];
  snprintf(buffer, sizeof(buffer), "[%8llu] ",
           static_cast<unsigned long long>(perf_cycle.load()));
  return std::string(buffer) + line;
}

void append_debug_line(const std::string& line) {
  {
    std::lock_guard<std::mutex> lock(debug_mutex);
    debug_lines.push_back(add_cycle_prefix(line));
    while (debug_lines.size() > MAX_DEBUG_LINES) {
      debug_lines.pop_front();
    }
  }
  request_redraw();
}

void append_multiline_debug(const std::string& text) {
  std::stringstream stream(text);
  std::string line;
  while (std::getline(stream, line)) {
    append_debug_line(line);
  }
}

void append_prefixed_pipe_output(int fd, const std::string& prefix) {
  char buffer[512];
  std::string pending;
  while (true) {
    const ssize_t n = read(fd, buffer, sizeof(buffer));
    if (n == 0) {
      break;
    }
    if (n < 0) {
      if (errno == EINTR) {
        continue;
      }
      break;
    }

    for (ssize_t i = 0; i < n; ++i) {
      const char ch = buffer[i];
      if (ch == '\0' || ch == '\r') {
        continue;
      }
      if (ch == '\n') {
        if (!pending.empty()) {
          append_debug_line(prefix + pending);
          pending.clear();
        }
        continue;
      }
      pending.push_back(ch);
      if (pending.size() >= MAX_LINE_LENGTH) {
        append_debug_line(prefix + pending);
        pending.clear();
      }
    }
  }

  if (!pending.empty()) {
    append_debug_line(prefix + pending);
  }
}

std::string format_time_mmss(double seconds) {
  if (seconds < 0.0) {
    seconds = 0.0;
  }
  const int total = static_cast<int>(seconds);
  char buffer[16];
  snprintf(buffer, sizeof(buffer), "%02d:%02d", total / 60, total % 60);
  return buffer;
}

std::string format_speed_string(double speed) {
  char buffer[32];
  return format_progress_speed(speed, buffer, sizeof(buffer));
}

Element render_debug_panel() {
  using namespace ftxui;

  std::vector<std::string> lines;
  {
    std::lock_guard<std::mutex> lock(debug_mutex);
    lines.assign(debug_lines.begin(), debug_lines.end());
    if (!uart_line.empty()) {
      lines.push_back("UART: " + uart_line);
    }
  }

  Elements items;
  const size_t max_visible = 200;
  const size_t first = lines.size() > max_visible ? lines.size() - max_visible : 0;
  for (size_t i = first; i < lines.size(); ++i) {
    items.push_back(paragraph(lines[i]));
  }
  if (items.empty()) {
    items.push_back(text("等待命令或仿真调试输出...") | dim);
  }

  return window(text(" Debug Output ") | bold | color(Color::CyanLight),
                vbox(std::move(items)) | focusPosition(0, INT_MAX) |
                    vscroll_indicator | frame | flex) |
         flex;
}

Element render_progress_panel() {
  using namespace ftxui;

  const progress_snapshot_t snapshot = get_progress_snapshot();
  const std::string status =
      snapshot.completed ? (snapshot.success ? "Success" : "Failed")
                         : (snapshot.active ? "Running" : "Idle");
  const Color status_color =
      snapshot.completed ? (snapshot.success ? Color::GreenLight : Color::RedLight)
                         : (snapshot.active ? Color::YellowLight
                                            : Color::GrayLight);

  Element bar = gauge(static_cast<float>(snapshot.progress)) | flex;
  if (snapshot.progress < 0.3) {
    bar = bar | color(Color::RedLight);
  } else if (snapshot.progress < 0.7) {
    bar = bar | color(Color::YellowLight);
  } else {
    bar = bar | color(Color::GreenLight);
  }

  Elements info = {
      text("Status: ") | bold,
      text(status) | color(status_color) | bold,
      text("  Progress: ") | bold,
      text(std::to_string(static_cast<int>(snapshot.progress * 100.0)) + "%"),
      text("  Cycles: ") | bold,
      text(std::to_string(snapshot.current) + "/" +
           std::to_string(snapshot.total)),
      text("  Speed: ") | bold,
      text(format_speed_string(snapshot.speed)),
      text("  Avg: ") | bold,
      text(format_speed_string(snapshot.avg_speed)),
      text("  Time: ") | bold,
      text(format_time_mmss(snapshot.elapsed_seconds) + "<" +
           format_time_mmss(snapshot.remaining_seconds)),
  };

  return window(text(" Simulation Progress ") | bold | color(Color::GreenLight),
                vbox({
                    hbox(std::move(info)),
                    separator(),
                    bar,
                })) |
         size(ftxui::HEIGHT, ftxui::EQUAL, 6);
}

Element metric_line(const std::string& label, const std::string& value,
                    const std::string& rate = "") {
  using namespace ftxui;
  return hbox({
      text(label) | dim | size(WIDTH, EQUAL, 11),
      text(value) | bold | flex,
      rate.empty() ? text("") : text(rate) | color(Color::CyanLight),
  });
}

Element utilization_bar(const std::string& label, double utilization,
                        ftxui::Color color_value) {
  using namespace ftxui;
  const double clamped = std::clamp(utilization, 0.0, 1.0);
  return dbox({
             gauge(static_cast<float>(clamped)) | color(color_value) | flex,
             hbox({
                 text(" " + label) | bold,
                 filler(),
                 text(format_percent(clamped) + " ") | bold,
             }) |
                 flex,
         }) |
         size(HEIGHT, EQUAL, 1);
}

std::string format_compact_percent(double value) {
  char buffer[16];
  snprintf(buffer, sizeof(buffer), "%.0f%%", value * 100.0);
  return buffer;
}

Element compact_utilization_bar(const std::string& label, double utilization,
                                ftxui::Color color_value) {
  using namespace ftxui;
  const double clamped = std::clamp(utilization, 0.0, 1.0);
  return dbox({
      gauge(static_cast<float>(clamped)) | color(color_value) | flex,
      text(label + format_compact_percent(clamped)) | bold | center,
  });
}

Element render_uram_bank_chart(const PerfCoreCounters& delta,
                               uint64_t delta_cycles, int panel_width) {
  using namespace ftxui;

  constexpr size_t kBanksPerRow = 4;
  const int chart_width = std::max(48, panel_width - 4);
  const int bank_width =
      std::max(12, (chart_width - static_cast<int>(kBanksPerRow - 1)) /
                       static_cast<int>(kBanksPerRow));
  const uint64_t uram_read_total = perf_uram_read_total(delta);
  const uint64_t uram_write_total = perf_uram_write_total(delta);
  const double read_utilization =
      delta_cycles > 0
          ? static_cast<double>(uram_read_total) /
                (static_cast<double>(delta_cycles) * PERF_URAM_BANK_COUNT)
          : 0.0;
  const double write_utilization =
      delta_cycles > 0
          ? static_cast<double>(uram_write_total) /
                (static_cast<double>(delta_cycles) * PERF_URAM_BANK_COUNT)
          : 0.0;

  Elements rows;
  for (size_t base = 0; base < PERF_URAM_BANK_COUNT; base += kBanksPerRow) {
    Elements columns;
    for (size_t i = 0; i < kBanksPerRow; ++i) {
      const size_t bank = base + i;
      const double read_occupancy =
          delta_cycles > 0
              ? std::min(1.0, static_cast<double>(delta.uram_bank_read[bank]) /
                                    static_cast<double>(delta_cycles))
              : 0.0;
      const double write_occupancy =
          delta_cycles > 0
              ? std::min(1.0, static_cast<double>(delta.uram_bank_write[bank]) /
                                    static_cast<double>(delta_cycles))
              : 0.0;
      char label[8];
      snprintf(label, sizeof(label), "B%02zu", bank);
      columns.push_back(
          hbox({text(label) | dim | size(WIDTH, EQUAL, 4),
                compact_utilization_bar("R", read_occupancy,
                                        Color::CyanLight) |
                    flex,
                compact_utilization_bar("W", write_occupancy,
                                        Color::MagentaLight) |
                    flex}) |
          size(WIDTH, EQUAL, bank_width));
    }
    rows.push_back(hbox(std::move(columns)));
  }

  return vbox({
      hbox({
          text("URAM Bank Occupancy") | bold | color(Color::YellowLight),
          filler(),
          text("R") | color(Color::CyanLight) | bold,
          text("/"),
          text("W") | color(Color::MagentaLight) | bold,
      }),
      utilization_bar("URAM R Util", read_utilization, Color::CyanLight),
      utilization_bar("URAM W Util", write_utilization, Color::MagentaLight),
      vbox(std::move(rows)),
  });
}

Element render_vec_group_window(const PerfCoreCounters& delta,
                                uint64_t delta_cycles, size_t group) {
  const auto& events = delta.vec_group[group];
  const auto fraction = [delta_cycles](uint64_t cycles) {
    return delta_cycles > 0
               ? static_cast<double>(cycles) / static_cast<double>(delta_cycles)
               : 0.0;
  };

  char ipc[16];
  snprintf(ipc, sizeof(ipc), "%.3f", fraction(events[PERF_VEC_ISSUE]));
  constexpr std::array<const char*, 6> kAluLabels = {
      "MUX", "FP", "MUL", "INT", "SFU", "CVT"};
  size_t top_alu = 0;
  for (size_t alu = 1; alu < kAluLabels.size(); ++alu) {
    if (events[PERF_VEC_ALU_MUX_MIN_MAX + alu] >
        events[PERF_VEC_ALU_MUX_MIN_MAX + top_alu]) {
      top_alu = alu;
    }
  }
  const uint64_t top_alu_cycles = events[PERF_VEC_ALU_MUX_MIN_MAX + top_alu];
  const std::string detail =
      "RF" + format_compact_percent(fraction(events[PERF_VEC_RF_WAIT])) + " A" +
      format_compact_percent(fraction(events[PERF_VEC_ALU_CONFLICT])) +
      (top_alu_cycles == 0
           ? ""
           : "(" + std::string(kAluLabels[top_alu]) +
                 format_compact_percent(fraction(top_alu_cycles)) + ")") +
      " D" +
      format_compact_percent(fraction(events[PERF_VEC_SOURCE_DEPENDENCY]));
  return metric_line("Vec G" + std::to_string(group) + " IPC", ipc, detail);
}

Element render_perf_core_panel(size_t core_id, const PerfSnapshot& snapshot,
                               int panel_width) {
  using namespace ftxui;

  const auto& total = snapshot.cores[core_id];
  const auto& delta = snapshot.delta[core_id];
  const uint64_t uram_total = perf_uram_total(total);
  const double ipc = snapshot.delta_cycles > 0
                         ? static_cast<double>(delta.committed_instr) /
                               static_cast<double>(snapshot.delta_cycles)
                         : 0.0;
  const double dma_read_bandwidth = requests_to_gb_per_second(
      delta.dma_read_complete, 64, snapshot.delta_cycles);
  const double dma_write_bandwidth = requests_to_gb_per_second(
      delta.dma_write_complete, 64, snapshot.delta_cycles);
  const double axi_slave_read_bandwidth = requests_to_gb_per_second(
      delta.axi_slave_read_beats, PERF_AXI_SLAVE_BYTES_PER_BEAT,
      snapshot.delta_cycles);
  const double axi_slave_write_bandwidth = requests_to_gb_per_second(
      delta.axi_slave_write_beats, PERF_AXI_SLAVE_BYTES_PER_BEAT,
      snapshot.delta_cycles);
  const double matmul_utilization =
      snapshot.delta_cycles > 0
          ? static_cast<double>(delta.matmul_exec) /
                static_cast<double>(snapshot.delta_cycles)
          : 0.0;
  const double matmul_flops =
      matmul_to_flops(delta.matmul_exec, snapshot.delta_cycles);

  char ipc_buffer[32];
  snprintf(ipc_buffer, sizeof(ipc_buffer), "%.3f", ipc);

  const std::string title =
      " Core " + std::to_string(core_id) + " Performance ";
  return window(
             text(title) | bold | color(Color::GreenLight),
             vbox({
	                 hbox({
	                     text("Window: ") | dim,
	                     text(std::to_string(snapshot.delta_cycles) + " cyc"),
	                     text(" / ") | dim,
	                     text(format_hardware_time(snapshot.delta_cycles)),
	                     filler(),
	                     text(std::to_string(static_cast<int>(npu_freq)) + "MHz") |
	                         color(Color::YellowLight),
	                 }),
	                 separator(),
	                 metric_line("IPC", ipc_buffer,
	                             "scalar off"),
	                 render_vec_group_window(delta, snapshot.delta_cycles, 0),
	                 render_vec_group_window(delta, snapshot.delta_cycles, 1),
	                 metric_line("DMA R BW", format_gb_per_second(dma_read_bandwidth),
	                             "req " + format_count(delta.dma_read_complete)),
	                 metric_line("DMA W BW", format_gb_per_second(dma_write_bandwidth),
	                             "req " + format_count(delta.dma_write_complete)),
	                 metric_line(
	                     "AXI S R BW",
	                     format_gb_per_second(axi_slave_read_bandwidth),
	                     "window " + format_count(delta.axi_slave_read_beats) +
	                         " beats"),
	                 metric_line(
	                     "AXI S W BW",
	                     format_gb_per_second(axi_slave_write_bandwidth),
	                     "window " + format_count(delta.axi_slave_write_beats) +
	                         " beats"),
	                 metric_line("Mat util", format_percent(matmul_utilization),
	                             "exec " + format_count(delta.matmul_exec)),
	                 metric_line("Mat perf", format_flops(matmul_flops),
	                             "4096F/op"),
	                 separator(),
	                 metric_line("Scalar insn", format_count(total.committed_instr)),
	                 metric_line("DMA total", format_count(perf_dma_total(total)),
	                             "R " + format_count(total.dma_read_complete) +
	                                 " W " +
	                                 format_count(total.dma_write_complete)),
	                 metric_line("URAM total", format_count(uram_total)),
	                 metric_line("Mat total", format_count(total.matmul_exec)),
	                 separator(),
	                 render_uram_bank_chart(delta, snapshot.delta_cycles,
	                                        panel_width) |
	                     flex,
	             }) |
                 flex) |
         flex;
}

Element render_perf_panel(int width) {
  using namespace ftxui;

  const PerfSnapshot snapshot = get_perf_snapshot_for_render();
  const int core_panel_width = std::max(24, (width - 2) / 2);
  return window(
             text(" Performance Counters ") | bold | color(Color::MagentaLight),
             vbox({
                 hbox({
                     text("Profile interval: ") | dim,
                     text(std::to_string(snapshot.refresh_cycles) + " cyc"),
                     text(" / ") | dim,
                     text(std::to_string(snapshot.refresh_ms) + " ms"),
                     filler(),
                     text("refresh on both limits") | dim,
                 }),
                 separator(),
                 hbox({
                     render_perf_core_panel(0, snapshot, core_panel_width),
                     render_perf_core_panel(1, snapshot, core_panel_width),
                 }) | flex,
                 hbox({
                     render_perf_core_panel(2, snapshot, core_panel_width),
                     render_perf_core_panel(3, snapshot, core_panel_width),
                 }) | flex,
             }) |
                 flex) |
         flex;
}

void add_to_history(const char* command) {
  if (command[0] == '\0' || command[0] == '\n') {
    return;
  }

  if (history.count > 0 &&
      strcmp(history.commands[history.count - 1], command) == 0) {
    history.current = history.count;
    return;
  }

  if (history.count >= MAX_HISTORY_SIZE) {
    for (int i = 1; i < MAX_HISTORY_SIZE; i++) {
      strcpy(history.commands[i - 1], history.commands[i]);
    }
    history.count--;
  }

  strncpy(history.commands[history.count], command, MAX_LINE_LENGTH - 1);
  history.commands[history.count][MAX_LINE_LENGTH - 1] = '\0';
  history.count++;
  history.current = history.count;
}

bool parse_number(const char* str, uint64_t* result) {
  char* endptr = nullptr;
  uint64_t num = strtoull(str, &endptr, 10);

  if (endptr == str) {
    return false;
  }

  if (endptr[0] == 'k' || endptr[0] == 'K') {
    num *= 1000;
  }

  *result = num;
  return true;
}

void run_next_cycle_abstract(uint64_t n) {
  if (n < 2) {
    n = 2;
  }
  append_debug_line("执行 run_next_cycle(" + std::to_string(n) + ")");
  run_next_cycle(n, true);
}

void dump_waveform_abstract() {
  append_debug_line("执行 dump_waveform()");
  dump_waveform();
}

void set_profile_interval(uint64_t cycles, uint64_t milliseconds) {
  if (cycles == 0 || milliseconds == 0) {
    append_debug_line("错误：profile 间隔必须大于 0");
    return;
  }

  {
    std::lock_guard<std::mutex> lock(perf_mutex);
    perf_refresh_cycles = cycles;
    perf_refresh_ms = milliseconds;
    perf_visible_snapshot.cores = perf_counters;
    perf_visible_snapshot.delta = {};
    perf_visible_snapshot.cycle = perf_cycle.load();
    perf_visible_snapshot.delta_cycles = 0;
    perf_visible_snapshot.refresh_cycles = cycles;
    perf_visible_snapshot.refresh_ms = milliseconds;
    perf_visible_snapshot.elapsed_seconds = 0.0;
    perf_visible_snapshot.valid = true;
    perf_last_publish_cycle = perf_visible_snapshot.cycle;
    perf_last_publish_time = std::chrono::steady_clock::now();
  }

  append_debug_line("Profile 间隔设置为 " + std::to_string(cycles) +
                    " cycles / " + std::to_string(milliseconds) + " ms");
}

void process_command(const char* command) {
  while (isspace((unsigned char)*command)) {
    command++;
  }

  if (*command == '\0' || *command == '#') {
    return;
  }

  switch (command[0]) {
    case 'n': {
      const char* arg = command[1] == 'd' ? command + 2 : command + 1;

      while (isspace((unsigned char)*arg)) {
        arg++;
      }

      if (*arg == '\0') {
        append_debug_line("错误：n 命令需要参数");
        return;
      }

      uint64_t n = 0;
      if (parse_number(arg, &n)) {
        run_next_cycle_abstract(n);
      } else {
        append_debug_line(std::string("错误：无效的数字参数 '") + arg + "'");
      }
      if (command[1] == 'd') {
        dump_waveform_abstract();
      }
      break;
    }

    case 'f': {
      const char* arg = command + 2;

      while (isspace((unsigned char)*arg)) {
        arg++;
      }

      if (*arg == '\0') {
        append_debug_line("错误：f 命令需要参数");
        return;
      }

      uint64_t n = 0;
      if (parse_number(arg, &n)) {
        if (command[1] == 'n') {
          npu_freq = (double)n;
          npu_cycle = 1000.f / npu_freq;
          char buffer[128];
          snprintf(buffer, sizeof(buffer),
                   "调整 NPU 频率为 %lfMHz (周期长 %0.4lf ns)", npu_freq,
                   npu_cycle);
          append_debug_line(buffer);
        } else if (command[1] == 'd') {
          dram_freq = (double)n;
          dram_cycle = 2000.f / dram_freq;
          char buffer[128];
          snprintf(buffer, sizeof(buffer),
                   "调整 DRAM 数据速率为 %lfMT/s (CK %lfMHz，"
                   "周期长 %0.4lf ns)",
                   dram_freq, dram_freq / 2.0, dram_cycle);
          append_debug_line(buffer);
        } else {
          append_debug_line("错误：f[d/n] 命令需要制定目标 [d/n]");
        }
      } else {
        append_debug_line(std::string("错误：无效的数字参数 '") + arg + "'");
      }
      break;
    }

    case 'p': {
      const char* arg = command + 1;
      if (strncmp(command, "profile", 7) == 0) {
        arg = command + 7;
      }

      while (isspace((unsigned char)*arg)) {
        arg++;
      }

      uint64_t cycles = 0;
      if (!parse_number(arg, &cycles)) {
        append_debug_line("错误：profile 命令需要周期数参数");
        return;
      }

      while (*arg && !isspace((unsigned char)*arg)) {
        arg++;
      }
      while (isspace((unsigned char)*arg)) {
        arg++;
      }

      uint64_t milliseconds = 0;
      if (!parse_number(arg, &milliseconds)) {
        append_debug_line("错误：profile 命令需要毫秒数参数");
        return;
      }

      set_profile_interval(cycles, milliseconds);
      break;
    }

    case 'c': {
      append_debug_line("执行 run_until_success()");
      run_until_success();
      break;
    }

    case 'd':
      dump_waveform_abstract();
      break;

    case 't':
#if VM_TRACE
      enable_waveform = !enable_waveform;
      append_debug_line(std::string("目前波形记录状态：") +
                        (enable_waveform ? "记录" : "不记录"));
#else
      append_debug_line("波形记录功能未启用（请重新编译以支持波形记录）");
#endif
      break;

    default:
      append_debug_line(std::string("错误：未知命令 '") + command[0] + "'");
      append_multiline_debug(
          "可用命令：\n"
          "  n [数字] - 执行指定的周期数\n"
          "  nd [数字] - 执行指定的周期数并导出波形\n"
          "  c        - 运行直到仿真终止标志指令\n"
          "  d        - 导出波形数据，并启用 surfer 查看\n"
          "  fn [数字] - 指定 NPU 的频率\n"
          "  fd [数字] - 指定 DRAM 数据速率（MT/s）\n"
          "  p [周期] [毫秒] - 设置 Profile 刷新间隔\n"
          "  profile [周期] [毫秒] - 设置 Profile 刷新间隔\n"
          "  t        - 切换波形记录状态\n"
          "  q        - 退出");
      break;
  }
}

void enqueue_command(const std::string& command) {
  {
    std::lock_guard<std::mutex> lock(command_mutex);
    command_queue.push(command);
  }
  command_cv.notify_one();
}

void command_worker_entry() {
  while (!command_worker_done.load()) {
    std::string command;
    {
      std::unique_lock<std::mutex> lock(command_mutex);
      command_cv.wait(lock, [] {
        return command_worker_done.load() || !command_queue.empty();
      });
      if (command_worker_done.load() && command_queue.empty()) {
        break;
      }
      command = command_queue.front();
      command_queue.pop();
    }

    command_running = true;
    process_command(command.c_str());
    command_running = false;
    request_redraw();
  }
}

void install_tui_log_sink() {
  if (tui_log_sink) {
    return;
  }

  tui_log_sink = std::make_shared<spdlog::sinks::callback_sink_mt>(
      [](const spdlog::details::log_msg& msg) {
        std::string payload(msg.payload.data(), msg.payload.size());
        if (msg.logger_name.size()) {
          payload = "[" +
                    std::string(msg.logger_name.data(), msg.logger_name.size()) +
                    "] " + payload;
        }
        append_debug_line(payload);
      });

  log_sink_backups.clear();
  spdlog::apply_all([](std::shared_ptr<spdlog::logger> logger) {
    auto& sinks = logger->sinks();
    log_sink_backups.push_back({logger, sinks});
    sinks.clear();
    sinks.push_back(tui_log_sink);
  });
}

void restore_log_sinks() {
  for (auto& backup : log_sink_backups) {
    if (auto logger = backup.logger.lock()) {
      logger->sinks() = std::move(backup.sinks);
    }
  }
  log_sink_backups.clear();
  tui_log_sink.reset();
}

}  // namespace

extern "C" void npu_pmu_event(int core_id, int event_id, char increment) {
  if (core_id < 0 || event_id < 0) {
    return;
  }

  std::lock_guard<std::mutex> lock(perf_mutex);
  record_perf_increment(static_cast<uint32_t>(core_id),
                        static_cast<uint32_t>(event_id),
                        static_cast<uint8_t>(increment));
}

extern "C" void npu_pmu_reset() {
  std::lock_guard<std::mutex> lock(perf_mutex);
  perf_counters = {};
  perf_visible_snapshot = {};
  perf_last_publish_cycle = perf_cycle.load();
  perf_last_publish_time = std::chrono::steady_clock::now();
}

pid_t start_surfer_process(char* filename) {
  static pid_t child_pid = 0;

  if (child_pid > 0) {
    if (kill(child_pid, 0) == 0) {
      if (kill(child_pid, SIGTERM) == 0) {
        for (int i = 0; i < 50; ++i) {
          if (kill(child_pid, 0) == -1) {
            break;
          }
          usleep(100000);
        }

        if (kill(child_pid, 0) == 0) {
          kill(child_pid, SIGKILL);
        }
      }
    }
  }

  int output_pipe[2];
  if (pipe(output_pipe) != 0) {
    append_debug_line("surver: failed to create output pipe");
    return -1;
  }
  fcntl(output_pipe[0], F_SETFD, FD_CLOEXEC);
  fcntl(output_pipe[1], F_SETFD, FD_CLOEXEC);

  pid_t pid = fork();

  if (pid == -1) {
    close(output_pipe[0]);
    close(output_pipe[1]);
    return -1;
  } else if (pid == 0) {
    close(output_pipe[0]);
    int devnull = open("/dev/null", O_RDONLY);
    if (devnull < 0) {
      perror("open /dev/null");
      exit(1);
    }
    dup2(devnull, STDIN_FILENO);
    close(devnull);
    dup2(output_pipe[1], STDOUT_FILENO);
    dup2(output_pipe[1], STDERR_FILENO);
    close(output_pipe[1]);
    prctl(PR_SET_PDEATHSIG, SIGHUP);
    execlp("surver", "surver", filename, "--port", "4000", "--token",
           "00000000", NULL);
    perror("execlp surver");
    exit(EXIT_FAILURE);
  } else {
    close(output_pipe[1]);
    child_pid = pid;
    std::thread([fd = output_pipe[0]] {
      append_prefixed_pipe_output(fd, "[surver] ");
      close(fd);
    }).detach();
    signal(SIGCHLD, SIG_IGN);
    return pid;
  }
}


void cli_debug_message(const char* fmt, ...) {
  if (!fmt) return;

  char buf[4096];

  va_list args;
  va_start(args, fmt);
  std::vsnprintf(buf, sizeof(buf), fmt, args);
  va_end(args);

  append_multiline_debug(buf);
}

void cli_debug_uart_char(char ch) {
  if (!active_screen) {
    putchar(ch);
    fflush(stdout);
    return;
  }

  std::lock_guard<std::mutex> lock(debug_mutex);
  if (ch == '\n' || ch == '\r') {
    if (!uart_line.empty()) {
      debug_lines.push_back(add_cycle_prefix("UART: " + uart_line));
      uart_line.clear();
    }
  } else {
    uart_line.push_back(ch);
    if (uart_line.size() >= 160) {
      debug_lines.push_back(add_cycle_prefix("UART: " + uart_line));
      uart_line.clear();
    }
  }
  while (debug_lines.size() > MAX_DEBUG_LINES) {
    debug_lines.pop_front();
  }
  request_redraw();
}

void cli_perf_note_cycles(uint64_t cycles) {
  perf_cycle.fetch_add(cycles);
  sample_perf_counters_from_dpi();
}

int cli_main() {
  using namespace ftxui;

  install_tui_log_sink();
  append_multiline_debug(
      "=================== RVTNG CLI Shell ===================\n"
      "输入 'quit' 或 'exit' 退出 Shell\n"
      "输入 'help' 显示帮助信息\n"
      "使用 ↑/↓ 键浏览历史命令");

  std::string input;
  InputOption input_option;
  input_option.content = &input;
  input_option.placeholder = "输入命令，例如 n 1000 / nd 10k / help";
  input_option.multiline = false;
  input_option.transform = [](InputState state) {
    Element element = state.element | flex;
    if (state.is_placeholder) {
      element |= dim;
    }
    if (state.focused) {
      element |= color(Color::White);
    } else {
      element |= color(Color::GrayLight);
    }
    return element | size(HEIGHT, EQUAL, 1);
  };
  input_option.on_enter = [&] {
    const std::string command = trim_copy(input);
    input.clear();
    history.current = history.count;

    if (command.empty()) {
      return;
    }

    append_debug_line("➜ " + command);
    add_to_history(command.c_str());

    if (command == "quit" || command == "exit" || command == "q") {
      append_debug_line("RVT CLI退出");
      if (active_screen) {
        active_screen->Exit();
      }
      return;
    }

    if (command == "help") {
      append_multiline_debug(
          "可用命令：\n"
          "  n [十进制数字]  - 调用函数 run_next_cycle(n)\n"
          "  nd [十进制数字] - 调用函数 run_next_cycle(n);dump_waveform();\n"
          "  fd [数字]       - 指定 DRAM 数据速率（MT/s）\n"
          "  fn [数字]       - 指定 NPU 的频率\n"
          "  p [周期] [毫秒] - 设置 Profile 刷新间隔\n"
          "  profile [周期] [毫秒] - 设置 Profile 刷新间隔\n"
          "  c               - 运行直到仿真终止标志指令\n"
          "  d               - 调用函数 dump_waveform()\n"
          "  t               - 切换波形记录状态\n"
          "  help            - 显示此帮助信息\n"
          "  q, quit, exit   - 退出RVT CLI\n"
          "\n使用 ↑/↓ 键浏览历史命令");
      return;
    }

    enqueue_command(command);
  };

  auto input_component = Input(input_option);
  input_component |= CatchEvent([&](Event event) {
    if (event == Event::ArrowUp) {
      if (history.count > 0) {
        if (history.current > 0) {
          history.current--;
        }
        input = history.commands[history.current];
      }
      return true;
    }

    if (event == Event::ArrowDown) {
      if (history.count > 0) {
        if (history.current < history.count - 1) {
          history.current++;
          input = history.commands[history.current];
        } else {
          history.current = history.count;
          input.clear();
        }
      }
      return true;
    }

    if (event == Event::CtrlC) {
      append_debug_line("SIGINT: 请求停止当前仿真");
      extern std::atomic<uint32_t> stopFlag;
      stopFlag += 2;
      return true;
    }

    return false;
  });

  auto renderer = Renderer(input_component, [&] {
    const std::string run_state =
        command_running.load() ? "命令执行中" : "等待命令";
    const int content_width = std::max(88, Terminal::Size().dimx - 2);
    const int left_width = std::max(29, content_width / 3);
    const int right_width = content_width - left_width;
    Element left_panel =
        vbox({
            render_debug_panel(),
            render_progress_panel(),
            window(text(" Command ") | bold | color(Color::YellowLight),
                   hbox({
                       text("➜ ") | color(Color::GreenLight) | bold,
                       input_component->Render() | flex,
                       text("  " + run_state) | dim,
                   }) | size(HEIGHT, EQUAL, 1)),
        }) |
        size(WIDTH, EQUAL, left_width) | flex;
    Element right_panel =
        render_perf_panel(right_width) | size(WIDTH, EQUAL, right_width) |
        flex;
    return hbox({
               left_panel,
               right_panel,
           }) |
           borderHeavy;
  });

  auto screen = App::Fullscreen();
  screen.ForceHandleCtrlC(false);
  active_screen = &screen;

  command_worker_done = false;
  std::thread worker(command_worker_entry);
  std::atomic<bool> refresher_done{false};
  std::thread refresher([&] {
    while (!refresher_done.load()) {
      std::this_thread::sleep_for(kRefreshInterval);
      request_redraw();
    }
  });

  screen.Loop(renderer);

  command_worker_done = true;
  command_cv.notify_all();
  if (worker.joinable()) {
    worker.join();
  }
  refresher_done = true;
  if (refresher.joinable()) {
    refresher.join();
  }
  active_screen = nullptr;
  restore_log_sinks();

  return 0;
}
