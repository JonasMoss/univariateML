// Binary64 results and outward enclosures for mask_check.py.
#include <cppunivariate/distributions/fkml/checked_search.hpp>
#include <iomanip>
#include <iostream>

namespace fk = cppunivariate::fkml;

int main(int argc, char**) {
  const bool contacts = argc == 2;
  std::vector<double> x;
  double value;
  while (std::cin >> value) x.push_back(value);
  const cppunivariate::span data{x.data(), x.size()};
  std::cout << std::setprecision(17);
  for (int mask = 0; mask < 15; ++mask) {
    fk::Holds h{};
    if (mask & 1) h.mu = contacts ? 1 : 0;
    if (mask & 2) h.sigma = 1;
    if (mask & 4) h.a = contacts ? 1 : -.125;
    if (mask & 8) h.b = -.25;
    auto fit = fk::fit_restricted(data, h, 1e-10, 50000);
    fk::proof::LocalProof proof;
    if (outcome(fit).kind != cppunivariate::OutcomeKind::Failure) return 20 + mask;
    const bool ok = contacts
        ? fk::proof::single_contact(data, h, fit, 1e-10, 50000, proof, false)
        : fk::proof::polish(data, h, fit, 1e-10, 50000, proof);
    if (!ok ||
        fit.status != fk::FitStatus::local || outcome(fit).certified ||
        outcome(fit).uniqueness_known || fit.evaluations > 50000) return 1 + mask;
    const auto checked = fk::checked_search(data, h);
    if (checked.status != fit.status || checked.mu != fit.mu || checked.sigma != fit.sigma ||
        checked.a != fit.a || checked.b != fit.b || checked.loglik != fit.loglik) return 40 + mask;
    std::cout << mask;
    for (double t : {fit.mu, fit.sigma, fit.a, fit.b, fit.loglik}) std::cout << ' ' << t;
    for (const auto& b : proof.coefficients) std::cout << ' ' << b.l << ' ' << b.h;
    std::cout << ' ' << proof.loglik.l << ' ' << proof.loglik.h << '\n';
  }
}
