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
  // At adjacent levels k can be nearly halfway between two words.
  // Small logs admit a tight Taylor bound without binade reduction.
  const Integer logUnit = pow(Integer(10), 60);
  auto logBox = [&](const Real& z) -> Box {
    const Real pad = abs(z) <= 2 ? Real("1e-55") : Real("3.2e-47");
    return {scaled_floor(z-pad, logUnit), scaled_floor(z+pad, logUnit)+1};
  };
  const Box zl = logBox(left), zr = logBox(right);
  if (zr.lo <= zl.hi) return "defer";
  const Real divisor = 2*Real(logUnit);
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
  const double power = double(k);
  if (!(power > 0) || !std::isfinite(power)) return "defer";
  const Integer unit = pow(Integer(10), 200), fine = pow(Integer(10), 40);
  const Real limit = 1/std::min(A, B);
  Box root;
  bool capped = false;
  const bool deep = !reciprocal && limit >= 128;
  // A direct bracket is tighter when the lower root is separated from
  // the singular endpoint. Otherwise use a capped exponential bound.
  if (limit >= 32 && (reciprocal || h >= 64 || h <= limit*(1 + Real("1e-33")))) {
    // Use exact rational division at the singular endpoint, even if the
    // lower limit has hundreds of decimal digits.
    const Rat scaled = Rat(unit) / Rat(std::min(a, b));
    root.lo = numerator(scaled) / denominator(scaled);
    root.hi = scaled_floor(limit*(1 + Real(deep ? "1e-38" : "1e-24")), unit) + 1;
    const Real hi = Real(root.hi)/Real(unit);
    const Real cap = deep ? 256 : hi >= 64 ? 128 : 64;
    capped = (A*hi-1)*(B*hi-1)*exp(cap) > (A*hi+1)*(B*hi+1);
  }
  if (!capped) {
    // Intermediate h can require evaluation at both endpoints, even
    // for small equal shapes. Keep the exact Taylor inputs compact.
    const Real radius = h * Real("1e-34");
    const Integer& grid = h > 2 ? fine : unit;
    const Integer factor = unit/grid;
    root = {scaled_floor(h-radius, grid)*factor, (scaled_floor(h+radius, grid)+1)*factor};
  }
  const Real lo = Real(root.lo)/Real(unit), hi = Real(root.hi)/Real(unit);
  if (!capped && (hi > 64 || (hi >= 32 && lo <= limit))) return "defer";
  if (!(midpoint(power, 0) < lo/dHi && hi/dLo < midpoint(power, INFINITY)))
    return "defer";
  const Real dt = capped ? Real("1e-23") : Real("1e-30");
  const Box score{scaled_floor(t-dt, fine), scaled_floor(t+dt, fine)+1};
  // Work in log coordinates for boundary claims. In particular, a fitted
  // log scale can be far outside the range where exp(c) is representable.
  // Lean checks the location enclosure and the power word independently.
  std::ostringstream out;
  if (c < -1075*log2 || c > 1024*log2) {
    out << (c < 0 ? "scalezero " : "scaleoverflow ")
        << certified64::exact::bits(power) << " asymboundary" << root << score << zl << zr;
    return out.str();
  }
  const double scale = double(exp(c));
  if (!(scale > 0) || !std::isfinite(scale)) return "defer";
  const int exponent = std::ilogb(scale);
  const Real s = exp(c-exponent*log2);
  // A geometric mean of adjacent levels can be within O(ulp²) of a
  // rounding cut. Start narrow and expand below for the t/k uncertainty.
  Real ds(reciprocal ? "1e-23" : "1e-37");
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
  out << "ok " << certified64::exact::bits(power) << ' '
      << certified64::exact::bits(scale) << (reciprocal ? " 1 asympair " : " 1 asymgeneral ")
      << exponent << root << score << result;
  if (!reciprocal) out << zl << zr;
  return out.str();
}
}  // namespace asym_pair
