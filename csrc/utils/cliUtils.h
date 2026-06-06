#ifndef CLI_UTILS_H
#define CLI_UTILS_H

#include <sys/types.h>

#include <cstdint>

extern int enable_waveform;
extern double npu_cycle, dram_cycle, npu_freq, dram_freq;
pid_t start_surfer_process(char* filename);
int cli_main();
void cli_debug_message(const char* fmt, ...);
void cli_debug_uart_char(char ch);
void cli_perf_note_cycles(uint64_t cycles);

// 需要实现的函数声明
void run_next_cycle(uint64_t n, bool print_progress);
// void run_until_empty(void);
void dump_waveform(void);

#endif
