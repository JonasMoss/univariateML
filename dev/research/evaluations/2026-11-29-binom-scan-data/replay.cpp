#include "cppunivariate/distributions/binom/mle.hpp"

#include <iomanip>
#include <iostream>
#include <map>
#include <vector>

int main() {
  std::string name;
  int maxit, distinct;
  std::uint64_t override_size;
  while (std::cin >> name >> maxit >> override_size >> distinct) {
    std::vector<int> values(distinct), counts(distinct), x;
    std::uint64_t sum = 0;
    for (int i = 0; i < distinct; ++i) {
      std::cin >> values[i] >> counts[i];
      x.insert(x.end(), counts[i], values[i]);
      sum += std::uint64_t(values[i]) * counts[i];
    }
    const auto fit = cppunivariate::binom_mle({x.data(), x.size()}, NAN, 1e-10, maxit);
    std::cout << std::setprecision(17) << name << ',' << maxit << ','
              << static_cast<int>(fit.status) << ',' << fit.size << ','
              << fit.certified << ',' << fit.singleton_proved << ',' << fit.iterations;
    if (fit.status == cppunivariate::BinomStatus::Ok) {
      const auto scan = cppunivariate::binom_detail::scan_profile(
          {values.data(), values.size()}, {counts.data(), counts.size()}, x.size(), sum,
          override_size ? override_size : static_cast<std::uint64_t>(fit.size),
          cppunivariate::certificate_budget(maxit));
      std::cout << ',' << scan.evaluations << ',' << scan.size << ',' << scan.complete;
    }
    std::cout << '\n';
  }
}
