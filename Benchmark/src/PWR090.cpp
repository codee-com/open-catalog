#include "Benchmark.h"

// Forward-declare the functions to benchmark
extern "C" {
void compute_bessel_f(int n, double *radius, double *result);
void compute_bessel_improved_f(int n, double *radius, double *result);
}

// Size adjusted to fit execution on micro-seconds
constexpr int N = 1024 * 64;

#if OCB_ENABLE_Fortran

static void FortranExampleBench(benchmark::State &state) {
  auto radius = OpenCatalog::CreateRandomVector<double>(N, /*lowerBound=*/0.0,
                                                       /*upperBound=*/20.0);
  auto result = OpenCatalog::CreateZeroVector<double>(N);

  for (auto _ : state) {
    compute_bessel_f(N, radius.data(), result.data());
    benchmark::DoNotOptimize(result);
  }
}

static void FortranImprovedBench(benchmark::State &state) {
  auto radius = OpenCatalog::CreateRandomVector<double>(N, /*lowerBound=*/0.0,
                                                       /*upperBound=*/20.0);
  auto result = OpenCatalog::CreateZeroVector<double>(N);

  for (auto _ : state) {
    compute_bessel_improved_f(N, radius.data(), result.data());
    benchmark::DoNotOptimize(result);
  }
}

// The goal of these benchmarks is to demonstrate that the suggested code
// modernization does not incur any performance penalty
OC_BENCHMARK("PWR090 Fortran Example", FortranExampleBench);
OC_BENCHMARK("PWR090 Fortran Improved", FortranImprovedBench);

#endif
