// Included by asymmetric.hpp. The proposed words still require Lean replay.
#pragma once

namespace asym_pair {
// For log excesses ±log 2, put h = precision * log 2 and x=1/A, y=1/B.
// At the maximum h = atanh(x/h) + atanh(y/h). Taking tanh gives a
// bounded residual at both extremes, even if the root rounds to max(x,y).
Real solve(const Real& x, const Real& y) {
  Real lo = std::max(x, y), hi = 2 * std::max(lo, sqrt(x+y));
  for (int step = 0; step < 200; ++step) {
    const Real h = (lo+hi)/2;
    // The discarded terms in these two regimes are below the bisection
    // resolution. The checker works from the original scores.
    const Real t = h > 100 ? Real(1) : h < Real("1e-40") ? h : tanh(h);
    if ((h*h + x*y)*t < h*(x+y)) lo = h;
    else hi = h;
  }
  return (lo+hi)/2;
}

std::string propose(const std::vector<Word>& xs, double a, double b, double mu) {
  if (xs.size() != 2) return "defer";
  using rect::Rat;
  if (Rat(word_double(xs[0])) - Rat(mu) != Rat(1, 2) ||
      Rat(word_double(xs[1])) - Rat(mu) != 2) return "defer";
  const Real A(a), B(b), log2 = log(Real(2));
  const Real h = solve(1/A, 1/B), k = h/log2;
  // Recover location from the observation whose inverse score stays
  // nonsingular as h approaches its lower limit.
  Real c = 0, t = 0;
  if (A < B) {
    t = log((B-1/h)/(A+1/h));
    c = -log2 - t/k;
  }
  if (A > B) {
    t = log((B+1/h)/(A-1/h));
    c = log2 - t/k;
  }
  if (!(abs(c) <= 746)) return "defer";
  const double power = double(k), scale = double(exp(c));
  if (!(power > 0 && scale > 0) || !std::isfinite(power) || !std::isfinite(scale))
    return "defer";
  const int exponent = std::ilogb(scale);
  const Integer unit = pow(Integer(10), 200), fine = pow(Integer(10), 40);
  const Real limit = 1/std::min(A, B);
  Box root;
  if (limit >= 32) {
    // Use exact rational division at the singular endpoint, even if the
    // lower limit has hundreds of decimal digits.
    const Rat scaled = Rat(unit) / Rat(std::min(a, b));
    root.lo = numerator(scaled) / denominator(scaled);
    root.hi = scaled_floor(limit*(1 + Real("1e-24")), unit) + 1;
  } else {
    const Real radius = h * Real("1e-34");
    root = {scaled_floor(h-radius, unit), scaled_floor(h+radius, unit)+1};
  }
  // Screen the lower-limit branch with the same capped argument as
  // the verifier. Away from the singularity replay covers 2*h ≤ 4.
  const Real lo = Real(root.lo)/Real(unit), hi = Real(root.hi)/Real(unit);
  if (limit >= 32) {
    const Real cap = hi >= 64 ? 128 : 64;
    if ((A*hi-1)*(B*hi-1)*exp(cap) <= (A*hi+1)*(B*hi+1)) return "defer";
  } else if (hi > 2) return "defer";
  if (!(midpoint(power, 0) < lo/log2 && hi/log2 < midpoint(power, INFINITY)))
    return "defer";
  const Real dt = limit >= 32 ? Real("1e-23") : Real("1e-30");
  const Box score{scaled_floor(t-dt, fine), scaled_floor(t+dt, fine)+1};
  const Real s = exp(c-exponent*log2), ds("1e-23");
  const Box result{scaled_floor(s-ds, fine), scaled_floor(s+ds, fine)+1};
  if (!(ldexp(midpoint(scale, 0), -exponent) < s-ds &&
        s+ds < ldexp(midpoint(scale, INFINITY), -exponent))) return "defer";
  // Unequal but nearly coincident shapes can still amplify error in
  // the inverse response. Screen both ends and all products t/k.
  if (A != B) {
    for (const Real& u : {lo, hi}) {
      const Real v = A < B ? (B-1/u)/(A+1/u) : (B+1/u)/(A-1/u);
      if (!(v > 0 && abs(log(v)-t) < dt)) return "defer";
      for (const Real& w : {t-dt, t+dt}) {
        const Real z = (A < B ? -log2 : log2) - w*log2/u;
        if (!(abs(exp(z - exponent*log2)-s) < ds)) return "defer";
      }
    }
  }
  std::ostringstream out;
  out << "ok " << certified64::exact::bits(power) << ' '
      << certified64::exact::bits(scale) << " 1 asympair " << exponent
      << root << score << result;
  return out.str();
}
}  // namespace asym_pair
