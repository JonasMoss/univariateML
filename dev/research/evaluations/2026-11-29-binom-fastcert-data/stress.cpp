// Stress harness: full fitter plus the Taylor certificate counters (validation only).
// Input lines: name distinct v1 c1 ...; output: name size certified singleton fast_complete
// fast_size models coefficients pieces points heights units old_evaluations.
#include "cppunivariate/distributions/binom/mle.hpp"
#include <iostream>
#include <vector>
int main() {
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
    std::cout.precision(17);
    std::cout << name << ' ' << int(fit.status) << ' ' << fit.size << ' ' << fit.certified << ' '
              << fit.singleton_proved;
    if (fit.status == cppunivariate::BinomStatus::Ok) {
      const auto t = cppunivariate::binom_detail::taylor_certificate(
          {values.data(), values.size()}, {counts.data(), counts.size()}, x.size(), sum,
          static_cast<std::uint64_t>(fit.size), cppunivariate::certificate_budget(100));
      std::cout << ' ' << t.complete << ' ' << t.size << ' ' << t.models << ' ' << t.coefficients
                << ' ' << t.pieces << ' ' << t.points << ' ' << t.heights << ' ' << t.used;
    }
    std::cout << '\n';
  }
}
