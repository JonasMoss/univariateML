// Benchmark: old branch-and-bound scan against the Taylor-model certificate on the
// same fitted candidate (validation only). Input lines: name distinct v1 c1 ...
// Output: name k m fit_size fit_certified fast_complete fast_size models coefficients pieces points
// heights units fast_seconds old_complete old_evaluations old_seconds.
#include "cppunivariate/distributions/binom/mle.hpp"
#include <chrono>
#include <iostream>
#include <vector>
int main(int argc, char** argv) {
  const std::int64_t old_budget = argc > 1 ? std::atoll(argv[1]) : 12800;
  std::string name; int k;
  while (std::cin >> name >> k) {
    std::vector<int> values(k), counts(k), x;
    std::uint64_t sum = 0;
    for (int i = 0; i < k; ++i) {
      std::cin >> values[i] >> counts[i];
      x.insert(x.end(), counts[i], values[i]);
      sum += std::uint64_t(values[i]) * counts[i];
    }
    const auto fit = cppunivariate::binom_mle({x.data(), x.size()}, NAN);
    std::cout.precision(15);
    std::cout << name << ' ' << k << ' ' << values.back() << ' ' << fit.size << ' ' << fit.certified;
    if (fit.status != cppunivariate::BinomStatus::Ok) { std::cout << " status=" << int(fit.status) << '\n'; continue; }
    const auto size = static_cast<std::uint64_t>(fit.size);
    using clock = std::chrono::steady_clock;
    auto t0 = clock::now();
    cppunivariate::binom_detail::TaylorScan t;
    int reps = 0;
    do { t = cppunivariate::binom_detail::taylor_certificate(
             {values.data(), values.size()}, {counts.data(), counts.size()}, x.size(), sum, size,
             cppunivariate::certificate_budget(100)); ++reps; }
    while (std::chrono::duration<double>(clock::now() - t0).count() < 0.05);
    const double fast_s = std::chrono::duration<double>(clock::now() - t0).count() / reps;
    t0 = clock::now();
    const auto o = cppunivariate::binom_detail::scan_profile(
        {values.data(), values.size()}, {counts.data(), counts.size()}, x.size(), sum, size, old_budget);
    const double old_s = std::chrono::duration<double>(clock::now() - t0).count();
    std::cout << ' ' << t.complete << ' ' << t.size << ' ' << t.models << ' ' << t.coefficients << ' ' << t.pieces << ' '
              << t.points << ' ' << t.heights << ' ' << t.used << ' ' << fast_s << ' '
              << o.complete << ' ' << o.evaluations << ' ' << old_s << '\n';
  }
}
