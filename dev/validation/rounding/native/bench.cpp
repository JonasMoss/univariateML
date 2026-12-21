#include "profile32.hpp"
#include "cppunivariate/distributions/frechet/mle.hpp"
#include "cppunivariate/distributions/weibull/mle.hpp"
#include <array>
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <iostream>
#include <random>

namespace {
volatile double sink = 0;
template<class F>
double time_us(int loops, F call) {
  std::array<double,7> times{};
  for (double& elapsed : times) {
    const auto start = std::chrono::steady_clock::now();
    for (int j=0; j<loops; ++j) sink = call();
    elapsed = std::chrono::duration<double,std::micro>(
        std::chrono::steady_clock::now()-start).count()/loops;
  }
  std::sort(times.begin(),times.end());
  return times[3];
}

void benchmark() {
  std::mt19937 rng(94);
  std::puts("family n proposal_us native_us package_us");
  for (int n : {10,1000,10000}) {
    std::vector<float> x(n);
    for (auto& v : x) v = 0.125f + 3.875f*(rng()>>8)*0x1p-24f;
    const std::vector<double> y(x.begin(),x.end());
    const cppunivariate::span data{y.data(),y.size()};
    for (auto f : {profile32::Family::Weibull, profile32::Family::Gumbel,
                   profile32::Family::Frechet}) {
      const float mu = f==profile32::Family::Frechet ? .0625f : 0.f;
      auto run = [&](bool cert) {
        auto r = profile32::fit({x.data(),x.size()},f,mu,cert);
        if (r.status != (cert ? profile32::Status::Certified : profile32::Status::Proposal))
          std::abort();
        return r.a+r.b;
      };
      auto ordinary = [&]() {
        if (f==profile32::Family::Weibull) {
          auto r = cppunivariate::weibull_mle(data,1e-10,100);
          if (r.status!=cppunivariate::WeibullStatus::Ok) std::abort();
          return r.shape+r.scale+r.logLik;
        }
        if (f==profile32::Family::Gumbel) {
          auto r = cppunivariate::fit_gumbel_newton(data,1e-10,100);
          if (r.status!=cppunivariate::GumbelStatus::Ok) std::abort();
          return r.mu+r.sigma+r.logLik;
        }
        auto r = cppunivariate::frechet_mle(data,1e-10,100,mu);
        if (r.status!=cppunivariate::FrechetStatus::Ok) std::abort();
        return r.lambda+r.sigma+r.logLik;
      };
      const double proposal = time_us(100000/n,[&](){return run(false);});
      const double native = time_us(100000/n,[&](){return run(true);});
      const double package = time_us(10000/n,ordinary);
      std::printf("%d %d %.3f %.3f %.3f\n",int(f),n,proposal,native,package);
      std::fflush(stdout);
    }
  }
}
}  // namespace

int main(int argc, char**) {
  if (argc>1) {
    benchmark();
    return 0;
  }
  int family;
  double mu;
  std::size_t n;
  while (std::cin >> family >> mu >> n) {
    if (family < 0 || family > 2 || n > (1u<<24) ||
        std::abs(mu) > std::numeric_limits<float>::max()) return 2;
    std::vector<float> x(n);
    for (auto& v : x) {
      double a;
      if (!(std::cin >> a) || std::abs(a) > std::numeric_limits<float>::max()) return 2;
      v = static_cast<float>(a);
    }
    auto r = profile32::fit({x.data(),x.size()},static_cast<profile32::Family>(family),
                            static_cast<float>(mu));
    std::printf("%d %a %a %a %a %a %a\n",int(r.status),r.first,r.second,r.a,r.da,r.b,r.db);
  }
}
