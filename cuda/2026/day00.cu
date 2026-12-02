// Template / smoke test: sums the integers in the input file (one per line) on the GPU.
// Copy to dayNN.cu, re-run `cmake --preset release` so the glob picks it up.
//
//   ./build/release/bin/2026_day00 2026/input00.txt

#include "aoc.cuh"

__global__ void sum_kernel(const long long* xs, size_t n, unsigned long long* out) {
  size_t i = blockIdx.x * size_t(blockDim.x) + threadIdx.x;
  if (i < n) atomicAdd(out, static_cast<unsigned long long>(xs[i]));
}

int main(int argc, char** argv) {
  const char* path = argc > 1 ? argv[1] : "input.txt";

  std::vector<long long> xs;
  for (const auto& line : aoc::read_lines(path))
    if (!line.empty()) xs.push_back(std::stoll(line));

  aoc::DeviceBuffer<long long> d_xs(xs);
  aoc::DeviceBuffer<unsigned long long> d_out(1);
  d_out.zero();

  constexpr unsigned block = 256;
  aoc::GpuTimer t;
  t.start();
  sum_kernel<<<aoc::ceil_div(xs.size(), block), block>>>(d_xs.ptr, xs.size(), d_out.ptr);
  CUDA_CHECK_LAUNCH();
  float ms = t.stop_ms();

  std::printf("part 1: %lld  (%.3f ms)\n", static_cast<long long>(d_out.download()[0]), ms);
}
