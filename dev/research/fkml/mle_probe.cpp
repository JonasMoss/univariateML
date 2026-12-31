#include <cppunivariate/distributions/fkml/restricted.hpp>

#include <iomanip>
#include <iostream>

// Input: n, followed by n observations. One unrestricted fit on the
// principal square per row. No rounded probability or parameter conversions.
int main() {
  std::cout << std::setprecision(17);
  std::size_t n;
  while (std::cin >> n) {
    std::vector<double> x(n);
    for (double &value : x)
      if (!(std::cin >> value)) return 1;
    const auto result=cppunivariate::fkml::fit_restricted({x.data(),n},{},1e-10);
    std::cout << cppunivariate::fkml::status_name(result.status) << ' '
              << result.mu << ' ' << result.sigma << ' ' << result.a << ' '
              << result.b << ' ' << result.loglik << ' ' << result.evaluations << '\n';
  }
  return std::cin.eof() ? 0 : 1;
}
