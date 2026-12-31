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

// Return the even neighbour only at an exact geometric-mean tie.
Word midpoint_word(const rect::Rat& product, double scale) {
  using rect::Rat;
  for (double other : {std::nextafter(scale, 0.), std::nextafter(scale, INFINITY)}) {
    if (!std::isfinite(other)) continue;
    const Rat sum = Rat(scale)+Rat(other);
    if (sum*sum != 4*product) continue;
    Word w = certified64::exact::bits(scale);
    if (w % 2) w = certified64::exact::bits(other);
    return w;
  }
  return 0;
}

// Keep the gap exact until after subtraction. Bound log(H/L)
// between delta/(1+delta) and delta even if the two logs coincide.
std::string scaled(const rect::Rat& L, const rect::Rat& H, double a, double b) {
  using rect::Rat;
  const Rat gap = (H-L)/L, product = L*H;
  const Real delta(gap), h = solve(1/Real(a), 1/Real(b));
  if (h >= 32) return "defer";
  const Integer unit = pow(Integer(10), 200);
  const Real radius = h*Real("1e-34");
  const Box root{scaled_floor(h-radius, unit), scaled_floor(h+radius, unit)+1};
  const double power = double(2*h/delta);
  if (!(power > 0) || !std::isfinite(std::nextafter(power, INFINITY)) ||
      !(midpoint(power, 0) < 2*Real(root.lo)/Real(unit)/delta &&
        2*Real(root.hi)/Real(unit)*(1+delta)/delta < midpoint(power, INFINITY)))
    return "defer";
  double scale = double(sqrt(Real(product)));
  if (!(scale > 0) || !std::isfinite(std::nextafter(scale, INFINITY))) return "defer";
  if (a != b) {
    // The geometric center only proposes a word. Check the entire
    // interval allowed by the shift of the response zero, log(b/a)/k.
    if (root.lo <= 0) return "defer";
    const Rat ratio = Rat(std::max(a,b))/Rat(std::min(a,b));
    const Rat retained = 1 - ratio*gap*unit/(2*root.lo);
    if (retained <= 0 || 2*L*retained <= Rat(scale)+Rat(std::nextafter(scale, 0.)) ||
        2*H >= retained*(Rat(scale)+Rat(std::nextafter(scale, INFINITY)))) return "defer";
  } else {
    for (double other : {std::nextafter(scale, 0.), std::nextafter(scale, INFINITY)}) {
      const Rat sum = Rat(scale)+Rat(other);
      if (sum*sum == 4*product ? certified64::exact::bits(scale)%2 :
          (other < scale ? sum*sum > 4*product : sum*sum < 4*product)) {
        scale = other;
        break;
      }
    }
    if (!(scale > 0)) return "defer";
  }
  std::ostringstream out;
  out << "ok " << certified64::exact::bits(power) << ' ' << certified64::exact::bits(scale)
      << " 1 asymscaled" << root;
  return out.str();
}

// A,D scale the high response and C,B the low response. Since AB=CD,
// taking tanh of the log-odds gap cancels the quadratic numerator term.
Real weighted_root(const Real& A, const Real& B, const Real& C, const Real& D) {
  Real lo = 1/std::min(A,B);
  if (lo > 100) return lo;
  const Real sum = A+B+C+D;
  // tanh(h) >= h/(1+h). At hi, AB h² >= sum and AB h >= 2(A+B).
  Real hi = std::max(4*lo, sqrt(sum/(A*B)));
  for (int step = 0; step < 200; ++step) {
    const Real h = (lo+hi)/2;
    const Real t = h > 100 ? Real(1) : h < Real("1e-40") ? h : tanh(h);
    if ((2*A*B*h*h + (C+D-A-B)*h + 2)*t < sum*h) lo = h;
    else hi = h;
  }
  return (lo+hi)/2;
}

std::string propose(const std::vector<Word>& xs, const std::vector<Real>& logs,
                    double a, double b, double mu) {
  const bool levels = xs.size() > 2;
  const auto ends = std::minmax_element(xs.begin(), xs.end(), [](Word x, Word y) {
    return word_double(x) < word_double(y);
  });
  const Word x = *ends.first, y = *ends.second;
  size_t low = 0;
  for (Word w : xs) {
    if (word_double(w) == word_double(x)) ++low;
    else if (word_double(w) != word_double(y)) return "defer";
  }
  if (!low || low == xs.size()) return "defer";
  using rect::Rat;
  // Preserve the shorter original certificate for the ordered reciprocal pair.
  const bool reciprocal = !levels && Rat(word_double(xs[0])) - Rat(mu) == Rat(1, 2) &&
                          Rat(word_double(xs[1])) - Rat(mu) == 2;
  const Real P = Real(2*(xs.size()-low))/xs.size(), Q = Real(2*low)/xs.size();
  const Real A = P*a, B = Q*b, C = Q*a, D = P*b, log2 = log(Real(2));
  // Compare before division by sample size so exact ties survive.
  const bool use_left = levels ? Real(a)*(xs.size()-low) <= Real(b)*low : A < B;
  const bool symmetric = !levels && A == B;
  const Real left = reciprocal ? -log2 : *std::min_element(logs.begin(), logs.end());
  const Real right = reciprocal ? log2 : *std::max_element(logs.begin(), logs.end());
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
  const Real h = levels ? weighted_root(A, B, C, D) : solve(1/A, 1/B);
  const Real k = h/((right-left)/2);
  // Recover location from the observation whose inverse score stays
  // nonsingular as h approaches its lower limit.
  Real c = (left+right)/2, t = 0;
  if (use_left) {
    if (B*h <= 1) return "defer";
    t = log((B-1/h)/(C+1/h));
    c = left - t/k;
  }
  if (!use_left && !symmetric) {
    t = log((D+1/h)/(A-1/h));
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
    const Rat upper = Rat(a) * (2*(xs.size()-low)), lower = Rat(b) * (2*low);
    const Rat scaled = Rat(unit) * xs.size() / std::min(upper, lower);
    root.lo = numerator(scaled) / denominator(scaled);
    root.hi = scaled_floor(limit*(1 + Real(deep ? "1e-38" : "1e-24")), unit) + 1;
    const Real hi = Real(root.hi)/Real(unit);
    const Real cap = deep ? 256 : hi >= 64 ? 128 : 64;
    capped = (A*hi-1)*(B*hi-1)*exp(cap) > (C*hi+1)*(D*hi+1);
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
        << certified64::exact::bits(power) << (levels ? " levelsboundary" : " asymboundary");
    if (levels) out << ' ' << x << ' ' << y;
    out << root << score << zl << zr;
    return out.str();
  }
  const double scale = double(exp(c));
  if (!(scale > 0) || !std::isfinite(scale)) return "defer";
  // For equal shapes the scale is the geometric mean. Compare
  // squared cuts with the exact product before rounding either excess.
  if (symmetric) {
    const Rat product = (Rat(word_double(x))-Rat(mu)) * (Rat(word_double(y))-Rat(mu));
    if (Word w = midpoint_word(product, scale)) {
      out << "ok " << certified64::exact::bits(power) << ' ' << w
          << " 1 asymtie" << root << score << zl << zr;
      return out.str();
    }
  }
  const int exponent = std::ilogb(scale);
  const Real s = exp(c-exponent*log2);
  // A geometric mean of adjacent levels can be within O(ulp²) of a
  // rounding cut. Start narrow and expand below for the t/k uncertainty.
  Real ds(reciprocal ? "1e-23" : "1e-37");
  // Screen both ends of the log odds and all interval products t/k.
  // The two log boxes also affect k, especially for adjacent observations.
  if (!symmetric) {
    if (use_left ? B*lo <= 1 : A*lo <= 1) return "defer";
    for (const Real& u : {lo, hi}) {
      const Real v = use_left ? (B-1/u)/(C+1/u) : (D+1/u)/(A-1/u);
      if (!(v > 0 && abs(log(v)-t) < dt)) return "defer";
    }
    const Real endpoint = use_left ? left : right;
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
      << certified64::exact::bits(scale) << " 1 ";
  if (levels) out << "asymlevels " << x << ' ' << y << ' ';
  else out << (reciprocal ? "asympair " : "asymgeneral ");
  out << exponent << root << score << result;
  if (!reciprocal) out << zl << zr;
  return out.str();
}
}  // namespace asym_pair
