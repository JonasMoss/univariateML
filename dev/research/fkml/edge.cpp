// Local certificate on the left-contact edge. See edge.md.
#include <cppunivariate/distributions/fkml/scalar_certificate.hpp>
#include <iostream>
#include <stdexcept>

namespace sc = cppunivariate::fkml::scalar_certificate;
using sc::Box;
using Real = long double;
constexpr Real B0 = 1.9912641444897583L, r0 = .011158942144912013L;
constexpr Real dr = .00002L, dB = .0001L;

void require(bool ok) {
  if (!ok)
    throw std::runtime_error("edge verification inconclusive");
}
Box power(Box u, Box b) {
  require(u.lo > 0 && u.hi < 1 && b.lo > 0 && b.hi < 1);
  return {sc::power(u.lo, b.hi).value.lo, sc::power(u.hi, b.lo).value.hi};
}
Box band(Real x, Real width) { return Box(x) + Box(-width, width); }
Real mag(Box x) {
  require(x.valid());
  return std::max(-x.lo, x.hi);
}

// Survival probability at the proposed point. Bisection proposes,
// and a verified residual with derivative >= 2 bounds the inverse.
Box inverse(Box t) {
  Real lo = 0, hi = 1;
  for (int j = 0; j < 66; ++j) {
    Real u = (lo + hi) / 2;
    if (B0 * std::pow(u, 1 / B0) + u < r0 + (1 + B0 - r0) * t.lo)
      lo = u;
    else
      hi = u;
  }
  Box b = Box(1) / B0;
  Box residual = B0 * power(lo, b) + lo - r0 - (1 + Box(B0) - r0) * t;
  Box u = band(lo, sc::up(mag(residual) / 2));
  return Box(lo) - residual / (1 + power(u, b) / u);
}

struct Terms {
  Box U, X, f, d, F, P;
  Terms(Box t, Box u, Box b)
      : U(sc::logarithm(u.lo).lo, sc::logarithm(u.hi).hi), X(power(u, b)), f(X / (X + u)),
        d(Box(1) / (X + u)), F((b - 1) * f * d), P(X * (1 - b * U) - t) {}
};

int main() try {
  require(std::numeric_limits<Real>::is_iec559 && std::numeric_limits<Real>::digits >= 64 &&
          std::fegetround() == FE_TONEAREST);
#ifdef __FAST_MATH__
  require(false);
#endif
  constexpr int n = 16383;
  std::array<long long, n> x;
  for (int i = 0; i < n; ++i)
    require(bool(std::cin >> x[i]) && std::abs(Real(x[i])) < 0x1p38L && (!i || x[i] > x[i - 1]));
  Box b = Box(1) / band(B0, dB), b0 = Box(1) / B0;
  Box inv = Box(1) / (1 + band(B0, dB) - band(r0, dr)), common = n * inv * inv;
  Box sr = 0 - Box(n) / (1 + Box(B0) - r0), sB = 0 - sr;
  Box rr = 0 - common, rB = common, BB = 0 - common;
  // The minimum has density 1/(2 sigma), entirely in the common terms.
  for (int i = 1; i < n; ++i) {
    Box t = Box(x.back() - x[i]) / (x.back() - x.front()), p = inverse(t);
    Terms center(t, p, b0);
    sr = sr + center.F * (t - 1);
    sB = sB + center.F * center.P + center.f * b0 * b0 * center.U;

    Box change = band(0, dr) * (t - 1) + band(0, dB) * Terms(t, p, b).P;
    Box u = p + band(0, .5L) * mag(change);
    for (int j = 0; j < 3; ++j) {
      Box lower = 1 + power(u.hi, b) / u.hi;
      u = p + band(0, 1) * mag(change) / lower;
    }
    Terms z(t, u, b);
    const auto &[U, X, f, d, F, P] = z;
    Box q = 1 - b, K = f * q * d * d * (b + 2 * (1 - f) * q);
    Box Z = f * b * b * (d * (U * q - 1) + 2 * U * F);
    rr = rr - K * (t - 1) * (t - 1);
    rB = rB + (Z - K * P) * (t - 1);
    BB = BB + (2 * Z - K * P) * P - f * (1 - f) * b * b * b * b * U * U +
         b * b * b * (F * X * U * U - 2 * f * U);
  }
  Box first = (0 - rr) / n - 1.L / 32, second = (0 - BB) / n - 1.L / 32;
  Box det = first * second - (rB / n) * (rB / n);
  require(first.valid() && first.lo > 0 && det.valid() && det.lo > 0);
  std::cout << "Edge mean score bounds " << mag(sr / n) << " " << mag(sB / n) << std::endl;
  require(mag(sr / n) + mag(sB / n) < 1e-14L);
  Box B = band(B0, 1e-12L), r = band(r0, 1e-12L);
  Box sigma = (Box(x.back() - x.front()) / 0x1p36L) / (1 + B - r);
  Box mu = Box(x.front()) / 0x1p36L + sigma;
  require(mag(Box(1) / B - .5021935451242L) < 1e-12L && mag(sigma - 1.0013713244830L) < 1e-12L &&
          mag(mu - .0014933957560L) < 1e-12L);
  std::cout << "Unique edge stationary point verified\n";
} catch (const std::exception &e) {
  std::cerr << e.what() << '\n';
  return 1;
}
