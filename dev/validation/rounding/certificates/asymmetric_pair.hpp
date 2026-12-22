// Included by asymmetric.hpp. The proposed words still require Lean replay.
#pragma once

namespace asym_pair {
// Let h be precision times half the log range and x=1/A, y=1/B.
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

std::string propose(const std::vector<Word>& xs, const std::vector<Real>& logs,
                    double a, double b, double mu) {
  if (xs.size() != 2) return "defer";
  using rect::Rat;
  // Preserve the shorter original certificate for the ordered reciprocal pair.
  const bool reciprocal = Rat(word_double(xs[0])) - Rat(mu) == Rat(1, 2) &&
                          Rat(word_double(xs[1])) - Rat(mu) == 2;
  const Real A(a), B(b), log2 = log(Real(2));
  const Real left = reciprocal ? -log2 : std::min(logs[0], logs[1]);
  const Real right = reciprocal ? log2 : std::max(logs[0], logs[1]);
  const Box zl = asym::around(asym::fine, left, asym::fine.padding);
  const Box zr = asym::around(asym::fine, right, asym::fine.padding);
  if (zr.lo <= zl.hi) return "defer";
  const Real divisor = 2*Real(asym::fine.unit);
  const Real dLo = Real(zr.lo-zl.hi)/divisor, dHi = Real(zr.hi-zl.lo)/divisor;
  const Real h = solve(1/A, 1/B), k = h/((right-left)/2);
  // Recover location from the observation whose inverse score stays
  // nonsingular as h approaches its lower limit.
  Real c = (left+right)/2, t = 0;
  if (A < B) {
    t = log((B-1/h)/(A+1/h));
    c = left - t/k;
  }
  if (A > B) {
    t = log((B+1/h)/(A-1/h));
    c = right - t/k;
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
  if (!(midpoint(power, 0) < lo/dHi && hi/dLo < midpoint(power, INFINITY)))
    return "defer";
  const Real dt = limit >= 32 ? Real("1e-23") : Real("1e-30");
  const Box score{scaled_floor(t-dt, fine), scaled_floor(t+dt, fine)+1};
  const Real s = exp(c-exponent*log2);
  Real ds("1e-23");
  // Screen both ends of the log odds and all interval products t/k.
  // The two log boxes also affect k, especially for adjacent observations.
  if (A != B) {
    if (A < B ? B*lo <= 1 : A*lo <= 1) return "defer";
    for (const Real& u : {lo, hi}) {
      const Real v = A < B ? (B-1/u)/(A+1/u) : (B+1/u)/(A-1/u);
      if (!(v > 0 && abs(log(v)-t) < dt)) return "defer";
    }
    const Real endpoint = A < B ? left : right;
    for (const Real& w : {Real(score.lo)/Real(fine), Real(score.hi)/Real(fine)}) {
      for (const Real& r : {dLo/hi, dHi/lo}) {
        const Real delta = endpoint - w*r - c;
        if (abs(delta) > Real("1e-15")) return "defer";
        // Covers the location endpoint and log 2 uncertainties as well.
        ds = std::max(ds, abs(s*(exp(delta)-1)) + Real("1e-35"));
      }
    }
  }
  const Box result{scaled_floor(s-ds, fine), scaled_floor(s+ds, fine)+1};
  if (!(ldexp(midpoint(scale, 0), -exponent) < Real(result.lo)/Real(fine) &&
        Real(result.hi)/Real(fine) < ldexp(midpoint(scale, INFINITY), -exponent)))
    return "defer";
  std::ostringstream out;
  out << "ok " << certified64::exact::bits(power) << ' '
      << certified64::exact::bits(scale) << (reciprocal ? " 1 asympair " : " 1 asymgeneral ")
      << exponent << root << score << result;
  if (!reciprocal) out << zl << zr;
  return out.str();
}
}  // namespace asym_pair
