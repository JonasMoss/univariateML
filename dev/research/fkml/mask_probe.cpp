// Binary64 results and outward enclosures for mask_check.py.
#include <cppunivariate/distributions/fkml/local_certificate.hpp>
#include <iomanip>
#include <iostream>

namespace fk = cppunivariate::fkml;

int main() {
  std::vector<double> x;
  double value;
  while (std::cin >> value) x.push_back(value);
  const cppunivariate::span data{x.data(), x.size()};
  std::cout << std::setprecision(17);
  for (int mask = 0; mask < 15; ++mask) {
    fk::Holds h{};
    if (mask & 1) h.mu = 0;
    if (mask & 2) h.sigma = 1;
    if (mask & 4) h.a = -.125;
    if (mask & 8) h.b = -.25;
    auto fit = fk::fit_restricted(data, h, 1e-10, 50000);
    fk::proof::LocalProof proof;
    if (outcome(fit).kind != cppunivariate::OutcomeKind::Failure ||
        !fk::proof::polish(data, h, fit, 1e-10, 50000, proof) ||
        fit.status != fk::FitStatus::local || outcome(fit).certified ||
        outcome(fit).uniqueness_known || fit.evaluations > 50000) return 1 + mask;
    std::cout << mask;
    for (double t : {fit.mu, fit.sigma, fit.a, fit.b, fit.loglik}) std::cout << ' ' << t;
    for (const auto& b : proof.coefficients) std::cout << ' ' << b.l << ' ' << b.h;
    std::cout << ' ' << proof.loglik.l << ' ' << proof.loglik.h << '\n';
  }
}
