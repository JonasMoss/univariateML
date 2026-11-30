// Wired-fitter probe (validation only, TASK-599). Reads the review's case lines
// (name k v1 c1 ... hint budget) and fits the expanded sample with binom_mle at
// iterlim = budget/128. Output, in the review's cert format plus fit flags:
// name complete size status certified singleton known skipped, where complete
// means Ok with a certified singleton. Samples above max_n observations are
// skipped (complete 0, skipped 1); the review's cert probe covers them.
#include "cppunivariate/distributions/binom/mle.hpp"
#include <cstdlib>
#include <iostream>
#include <string>
#include <vector>
int main(int argc, char** argv) {
  const std::uint64_t max_n = argc > 1 ? std::strtoull(argv[1], nullptr, 10) : 40000000ULL;
  std::string name;
  int k;
  while (std::cin >> name >> k) {
    std::vector<int> values(k), counts(k);
    std::uint64_t n = 0, hint;
    std::int64_t budget;
    for (int i = 0; i < k; ++i) {
      std::cin >> values[i] >> counts[i];
      n += counts[i];
    }
    std::cin >> hint >> budget;
    std::cout.precision(17);
    if (n > max_n) {
      std::cout << name << " 0 0 -1 0 0 0 1\n";
      continue;
    }
    std::vector<int> x;
    x.reserve(n);
    for (int i = 0; i < k; ++i) x.insert(x.end(), counts[i], values[i]);
    const auto fit = cppunivariate::binom_mle({x.data(), x.size()}, NAN, 1e-10,
                                              static_cast<int>(budget / 128));
    const auto claim = cppunivariate::outcome(fit);
    const bool ok = fit.status == cppunivariate::BinomStatus::Ok;
    const bool complete = ok && claim.certified && fit.singleton_proved;
    std::cout << name << ' ' << complete << ' '
              << (ok ? static_cast<unsigned long long>(fit.size) : 0ULL) << ' '
              << int(fit.status) << ' ' << claim.certified << ' ' << fit.singleton_proved << ' '
              << claim.uniqueness_known << " 0\n";
  }
}
