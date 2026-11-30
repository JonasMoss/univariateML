// Counterexample to the generic enclose_model contract with valid individual
// coefficient radii. This array is not claimed to come from a binomial model.
#include "cppunivariate/distributions/binom/mle.hpp"

#include <array>
#include <iomanip>
#include <iostream>
#include <limits>

int main() {
  namespace bd = cppunivariate::binom_detail;
  using Real = cppunivariate::ExtendedReal;
  constexpr int degree = 64;
  constexpr Real eps = std::numeric_limits<Real>::epsilon();
  std::array<Real, degree + 1> c{}, e{};
  e.fill(eps * Real(0.375));
  e[degree] = 1;
  const auto bound = bd::enclose_model(c, e, degree, 1, 1, 0, 0).value;
  // Choose exact coefficients c_star[j] = e[j]. The sum is exactly representable.
  const Real expected = Real(1) + degree * e[0];
  std::cout << std::setprecision(std::numeric_limits<Real>::max_digits10)
            << "exact value " << expected << ", upper endpoint " << bound.upper()
            << ", deficit in eps " << (expected - bound.upper()) / eps << '\n';
  return expected > bound.upper() ? 0 : 1;
}
