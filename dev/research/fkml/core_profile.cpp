// Print the proof enclosures in the order required by local_check.py.
#include <cppunivariate/distributions/fkml/global_certificate.hpp>
#include <iomanip>
#include <iostream>

int main() {
  int n, budget;
  if (!(std::cin >> n >> budget) || n < 1 || n > 10000 || budget < 1) return 1;
  std::vector<double> x(n);
  for (auto& v : x) if (!(std::cin >> v)) return 1;
  const auto result = cppunivariate::fkml::bounded_search({x.data(), x.size()}, {}, 1e-10, budget);
  const auto& fit = result.fit;
  if (fit.evaluations > budget || result.comparison.nodes > fit.evaluations) return 2;
  std::cout << std::setprecision(17) << status_name(fit.status) << ' ' << fit.evaluations
            << ' ' << result.comparison.nodes << ' ' << result.comparison.retried;
  for (double v : {fit.mu, fit.sigma, fit.a, fit.b}) std::cout << ' ' << v;
  for (auto v : result.local.coefficients) std::cout << ' ' << v.l;
  for (auto v : result.local.coefficients) std::cout << ' ' << v.h;
  std::cout << ' ' << result.local.loglik.l << ' ' << result.local.loglik.h << ' ' << fit.loglik
            << ' ' << result.comparison.lower << ' ' << result.comparison.upper << '\n';
}
