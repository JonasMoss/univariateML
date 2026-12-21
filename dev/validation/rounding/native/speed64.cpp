// Compare the same inputs and compiler settings, alternating timing order.
#include "profile64.hpp"
#include <array>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <ctime>
#include <random>

#ifdef PROFILE64_LANES
namespace {
volatile double sink;

double run(cppunivariate::span x, profile32::Family f, int method) {
  const double mu = f==profile32::Family::Frechet ? 0.0625 : 0.;
  const auto r = method==1 ? profile64::fit_impl<false>(x,f,mu,true)
                           : profile64::fit_impl<true>(x,f,mu,method==2);
  if (r.status!=(method==0 ? profile32::Status::Proposal : profile32::Status::Certified))
    std::abort();
  return r.first.hi+r.second.hi;
}

void compare(cppunivariate::span x, profile32::Family f) {
  std::array<std::array<double,15>,3> times{};
  auto cpu = times;
  const int repeats = std::max(1, 80000/int(x.size()));
  for (int i=0; i<3; ++i) sink = run(x,f,i);
  for (int trial=0; trial<15; ++trial) {
    for (int j=0; j<3; ++j) {
      const int method = (j+trial)%3;
      const auto tick = std::clock();
      const auto start = std::chrono::steady_clock::now();
      for (int k=0; k<repeats; ++k) sink = run(x,f,method);
      times[method][trial] = std::chrono::duration<double,std::micro>(
          std::chrono::steady_clock::now()-start).count()/repeats;
      cpu[method][trial] = 1e6*(std::clock()-tick)/CLOCKS_PER_SEC/repeats;
    }
  }
  for (auto& row : times) std::sort(row.begin(),row.end());
  for (auto& row : cpu) std::sort(row.begin(),row.end());
  const double ordinary=times[0][7], scalar=times[1][7], wide=times[2][7];
  std::printf("%d %zu %.3f %.3f %.3f %.2f %.2f %.3f %.3f %.3f\n",
              int(f),x.size(),ordinary,scalar,wide,scalar/wide,wide/ordinary,
              cpu[0][7],cpu[1][7],cpu[2][7]);
  std::fflush(stdout);
}
}  // namespace

int main() {
  std::mt19937 rng(94);
  std::puts("family n newton_us scalar_us simd_us speedup simd_over_newton cpu_newton cpu_scalar cpu_simd");
  for (int n : {10,1000,10000}) {
    // Match the generator state of bench.cpp after its binary32 sample.
    rng.discard(n);
    std::vector<double> y(n);
    for (double& v : y) v = .125+3.875*std::generate_canonical<double,53>(rng);
    for (auto f : {profile32::Family::Weibull, profile32::Family::Gumbel,
                   profile32::Family::Frechet})
      compare({y.data(),y.size()},f);
  }
}
#else
#error "Build the comparison on an AVX-512F target"
#endif
