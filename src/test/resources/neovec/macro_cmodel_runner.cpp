// Execute the actual rvtng-cmodel instruction queue in an isolated process.
// The model has no stop operation; _Exit avoids destroying its live worker.
#include "rvt64.hpp"
#include <chrono>
#include <cstdlib>
#include <fstream>
#include <future>
#include <iostream>
#include <thread>

static uint64_t read_u64(std::istream& input) {
    uint64_t result = 0;
    for (unsigned i = 0; i != 8; ++i) {
        const int byte = input.get();
        if (byte < 0) throw std::runtime_error("truncated input");
        result |= uint64_t(byte) << (8 * i);
    }
    return result;
}

int main(int argc, char** argv) {
    try {
        if (argc != 3) throw std::runtime_error("usage: macro_cmodel_runner input output");
        std::ifstream input(argv[1], std::ios::binary);
        const auto size = read_u64(input);
        const auto count = read_u64(input);
        if (size > (1u << 21) || count > 10000) throw std::runtime_error("invalid input dimensions");
        auto* memory = new std::vector<uint8_t>(1u << 21);
        input.read(reinterpret_cast<char*>(memory->data()), size);
        if (!input) throw std::runtime_error("truncated memory image");
        std::vector<rvt_pack_t> instructions(count);
        for (auto& inst : instructions) {
            inst.inst = read_u64(input);
            inst.rs1 = read_u64(input);
            inst.rs2 = read_u64(input);
            inst.rd = read_u64(input);
        }
        auto* parent = new RVTNG::exec_unit_t;
        auto* interrupts = new RVTNG::interrupt_controller_t;
        auto* model = new RVTNG::rvt64_t(parent, memory->data(), nullptr, interrupts);
        auto* done = new std::promise<void>;
        auto finished = done->get_future();
        parent->register_commit_callback([done](const rvt_commit_t* result) {
            if (result->rd == 31) done->set_value();
        });
        std::thread([model] { model->execute(); }).detach();
        for (const auto& inst : instructions) {
            if (model->issue(&inst) != 1) throw std::runtime_error("instruction rejected");
        }
        if (finished.wait_for(std::chrono::seconds(10)) != std::future_status::ready)
            throw std::runtime_error("completion timeout");
        finished.get();
        std::ofstream output(argv[2], std::ios::binary);
        output.write(reinterpret_cast<const char*>(memory->data()), size);
        output.close();
        if (!output) throw std::runtime_error("failed to write output image");
        std::cout << "interrupts=" << interrupts->count() << std::endl;
        std::_Exit(0);
    } catch (const std::exception& error) {
        std::cerr << error.what() << std::endl;
        std::_Exit(1);
    }
}
