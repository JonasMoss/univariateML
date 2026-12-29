// Compile once against each include tree. Compare the first 17 fields before timing.
#include "cppunivariate/distributions/nhyper/mle.hpp"
#include "json_loader.hpp"
#include <chrono>
#include <ctime>
#include <iomanip>
#include <iostream>
#include <random>

void bench(const std::string& id, const std::vector<double>& x, double r = NAN, int maxit = 100) {
  const auto cpu = std::clock();
  const auto start = std::chrono::steady_clock::now();
  const auto f = cppunivariate::nhyper_mle({x.data(), x.size()}, r, NAN, NAN, maxit);
  const double wall = std::chrono::duration<double>(std::chrono::steady_clock::now() - start).count();
  const double seconds = double(std::clock() - cpu) / CLOCKS_PER_SEC;
  const auto& d = f.stop_detail;
  std::cout << std::setprecision(17) << id << '\t' << f.m << '\t' << f.N << '\t' << f.r << '\t'
            << f.logLik << '\t' << f.tie << '\t' << int(f.status) << '\t' << f.certified << '\t'
            << f.unique << '\t' << f.uniqueness_known << '\t' << f.singleton_proved << '\t'
            << int(f.maximizers.size) << '\t' << f.iterations << '\t' << d.budget_exhausted << '\t'
            << int(d.limit_model) << ',' << d.limit_loglik;
  for (double v : d.limit_coef) std::cout << ',' << v;
  std::cout << '\t' << d.loglik_lower << ',' << d.loglik_upper << '\t' << d.candidates.size();
  for (const auto& p : d.candidates) {
    std::cout << '|' << int(p.model) << ',' << p.loglik_lower << ',' << p.loglik_upper;
    for (double v : p.coef) std::cout << ',' << v;
  }
  std::cout << '\t' << std::fixed << std::setprecision(6) << seconds << '\t' << wall << std::endl;
}

std::vector<double> sequence(int a, int b) {
  std::vector<double> x;
  for (int i = a; i <= b; ++i) x.push_back(i);
  return x;
}

int main() {
  std::cout << "sample\tm\tN\tr\tlogLik\ttie\tstatus\tcertified\tunique\tuniqueness_known\t"
               "singleton_proved\tpieces\titerations\tbudget\tface\tbounds\tcandidates\tcpu_s\twall_s\n";
  const auto x = mltest::load_golden("univariateML-cpp/include/cppunivariate/distributions/nhyper/golden.json").data;
  bench("golden", x);
  bench("golden_r3", x, 3);
  bench("shift", {5, 9, 2, 10, 5, 6, 5000});
  bench("distant", {293, 208, 240, 164, 240, 210});
  bench("50-67", sequence(50, 67));
  bench("180-220", sequence(180, 220));
  bench("500-550", sequence(500, 550));
  bench("golden_short", x, NAN, 1);
  bench("constant_r", {4, 4, 4}, 2);
  bench("face", {1, 1, 1, 1, 1, 30});
  std::mt19937 gen(123);
  for (int i = 0; i < 50; ++i) {
    const int lo = 1 + gen() % 12;
    std::vector<double> sample{double(lo)};
    for (int j = 0; j < 3 + i % 7; ++j) sample.push_back(lo + gen() % (2 + i % 15));
    bench("free" + std::to_string(i), sample, NAN, 1);
    bench("held" + std::to_string(i), sample, 1 + gen() % lo, 1);
  }
}
