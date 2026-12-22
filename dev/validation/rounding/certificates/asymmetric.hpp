// Included in produce.cpp. The proposal uses high precision to find the
// rectangle. Only independent Lean replay can accept either output word.
#pragma once

namespace asym {
struct Grid {
  Integer unit, bound;
  Real padding;
  int reduction;
  const char* tag;
};

// The finer grid uses 48 Taylor terms on replay instead of 32.
const Grid ordinary{pow(Integer(10), 30), pow(Integer(10), 50), Real("3.2e-29"), 16, "asym"};
const Grid fine{pow(Integer(10), 48), pow(Integer(10), 70), Real("3.2e-47"), 64, "asymfine"};

// Extreme-shape witnesses share the finer input log grid and the
// reduced scale grid. Their score enclosures use separate coordinates.
const Grid log_grid{pow(Integer(10), 60), pow(Integer(10), 80), 0, 0, ""};
const Grid scale_grid{pow(Integer(10), 40), pow(Integer(10), 45), Real("1e-37"), 0, ""};

Box around(const Grid& grid, const Real& x, const Real& radius) {
  const Integer& unit = grid.unit;
  return {scaled_floor(x - radius, unit), scaled_floor(x + radius, unit) + 1};
}

Box log_interval(const Real& x) {
  return around(log_grid, x, abs(x) <= 2 ? Real("1e-55") : Real("3.2e-47"));
}

// Allow for the Taylor remainder at the selected verifier precision.
Box powers(const Grid& grid, const Real& lo, const Real& hi) {
  const Integer& unit = grid.unit;
  const Real a = exp(lo), b = exp(hi);
  const Real padding = (1 + b) * grid.padding;
  return {scaled_floor(a - padding, unit), scaled_floor(b + padding, unit) + 1};
}

bool paired(std::vector<Box> z, const Box& c) {
  std::sort(z.begin(), z.end(), [](const Box& a, const Box& b) { return a.lo < b.lo; });
  for (std::size_t i = 0; i < z.size(); ++i) {
    const Box& other = z[z.size() - 1 - i];
    if (z[i].lo + other.lo < 2*c.lo || z[i].hi + other.hi > 2*c.hi) return false;
  }
  return true;
}

// Let y be a centered, range-normalized log excess. Solve the two scores
// in t = intercept + slope*y. The Hessian of the negative log likelihood
// is the weighted design Gram matrix plus n/slope² in the slope entry.
bool solve(const std::vector<Real>& logs, Real A, Real B,
           Real& center, Real& precision, Real& aspect, Real& paired_aspect,
           std::string_view& stage) {
  const auto range = std::minmax_element(logs.begin(), logs.end());
  const Real origin = (*range.second + *range.first) / 2;
  const Real span = (*range.second - *range.first) / 2;
  stage = "log-span";
  if (!(span > 0)) return false;
  Real intercept = log(B / A);
  Real slope = 1;
  stage = "initial-intercept";
  // Keep the pair fallback at the old rectangle cutoff. Profile probes
  // support |t| up to 64 and the starting normalized slope is one.
  if (abs(intercept) > (logs.size() == 2 ? 46 : 63)) return false;
  // Start close to the quadratic limit for large balanced shapes.
  if (A == B && A > 1) slope = sqrt(2 / A);
  for (int step = 0; step < 96; ++step) {
    Real f = 0, g = -Real(logs.size()) / slope;
    Real h = 0, j = 0, l = -g / slope;
    Real p = 0, q = 0, signed_q = 0, v = logs.size();
    stage = "newton-argument";
    for (const Real& z : logs) {
      const Real y = (z - origin) / span;
      const Real t = intercept + slope * y;
      if (abs(t) > 64) return false;
      const Real e = exp(t);
      const Real psi = (A * e - B) / (1 + e);
      const Real d = (A + B) * e / ((1 + e) * (1 + e));
      f += psi;
      g += y * psi;
      h += d;
      j += y * d;
      l += y * y * d;
      p += abs(psi);
      q += abs(t) * d;
      signed_q += t * d;
      v += t * t * d;
    }
    const Real det = h * l - j * j;
    stage = "newton-curvature";
    if (!(det > 0)) return false;
    const Real da = (l * f - j * g) / det;
    const Real dk = (h * g - j * f) / det;
    const Real move = std::max(abs(da) + abs(dk), 2 * abs(dk) / slope);
    if (move < Real("1e-50")) {
      precision = slope / span;
      center = origin - intercept / precision;
      // First-order interval constraints on precision * center half-width
      // divided by relative precision half-width. Check actual boxes below.
      stage = "aspect";
      if (!(p + q > 0)) return false;
      const Real cap = v / (p + q);
      // If a full-face box has no room, try the larger one-sided
      // derivative sum for a bisected face. Keep equal-shape pairing.
      Real floor = q / h;
      if (floor >= cap && A != B) floor = (q + abs(signed_q)) / (2*h);
      aspect = floor < cap ? (floor + cap) / 2 : Real(0);
      // On a horizontal face, subdividing c recovers cancellation
      // between observations. The limiting derivative is signed_q.
      if (aspect == 0 && A != B && abs(signed_q) > 0 && floor*abs(signed_q) < v)
        aspect = (floor + v / abs(signed_q)) / 2;
      // Paired signs hold for every precision, so only the upper bound matters.
      paired_aspect = A == B ? cap / 2 : Real(0);
      stage = "range";
      return precision < Real("1e20") && abs(center) < Real("1e20");
    }
    // Damping keeps the slope positive and each standardized step bounded.
    const Real divisor = std::max(Real(1), move);
    intercept -= da / divisor;
    slope -= dk / divisor;
  }
  stage = "iteration-limit";
  return false;
}

// On either half of the precision interval, one sign of the residuals
// retains its old worst endpoint. Tighten the others via exp(delta) >=
// 1 + delta, using only the full-face exponential witnesses sent to Lean.
bool split_face(const Grid& grid, const std::vector<Box>& out,
                const std::vector<Box>& logs, const Box& c, const Box& k,
                const rect::Rat& A, const rect::Rat& B, bool lower) {
  using rect::Rat;
  const Integer& unit = grid.unit;
  const Rat step = Rat(k.hi-k.lo) / (2*unit*unit);
  Rat low = 0, high = 0;
  for (std::size_t i = 0; i < logs.size(); ++i) {
    const auto& e = out[out.size()-logs.size()+i];
    const Integer z = lower ? logs[i].lo-c.hi : logs[i].hi-c.lo;
    const Rat factor = 1 + step*abs(Rat(z));
    const Rat full = lower ? e.lo : e.hi;
    const Rat tight = lower ? Rat(full*factor) : Rat(full/factor);
    const auto response = [&](const Rat& u) -> Rat {
      return (A*u - B*unit) / (unit + u);
    };
    const bool tighten_low = lower ? z < 0 : z > 0;
    low += response(tighten_low ? tight : full);
    high += response(tighten_low ? full : tight);
  }
  return lower ? low >= 0 && high >= 0 : low <= 0 && high <= 0;
}

// Bound the spread score on a fixed-precision face. Restricting the
// location by delta tightens the exponential via exp(k*delta) >= 1+k*delta.
bool spread_part(const Grid& grid, const std::vector<Box>& out,
                 const std::vector<Box>& logs, const Box& c, const Integer& k,
                 const rect::Rat& A, const rect::Rat& B, bool lower,
                 const rect::Rat& left, const rect::Rat& right, int depth) {
  using rect::Rat;
  const auto& unit = grid.unit;
  const Rat step = Rat(k) / (unit*unit);
  const Rat up = 1 + step*(c.hi - right), down = 1 + step*(left - c.lo);
  Rat score = -Rat(logs.size())*unit/k;
  auto response = [&](const Rat& u) -> Rat { return (A*u - B*unit)/(unit + u); };
  for (std::size_t i = 0; i < logs.size(); ++i) {
    const auto& e = out[out.size()-logs.size()+i];
    const Rat a = logs[i].lo - right, b = logs[i].hi - left;
    const Rat l = response(e.lo*up), h = response(e.hi/down);
    const Rat al = a*l, ah = a*h, bl = b*l, bh = b*h;
    score += (lower ? std::min({al, ah, bl, bh}) : std::max({al, ah, bl, bh})) / unit;
  }
  if (lower ? score >= 0 : score <= 0) return true;
  if (!depth) return false;
  const Rat mid = (left+right)/2;
  return spread_part(grid, out, logs, c, k, A, B, lower, left, mid, depth-1) &&
         spread_part(grid, out, logs, c, k, A, B, lower, mid, right, depth-1);
}

// Check the worst score bound on one full face. All affine, product and
// response bounds below use the transmitted grid, including the log errors.
bool face(const Grid& grid, std::vector<Box>& out, const std::vector<Box>& logs, Box c, Box k,
          const rect::Rat& A, const rect::Rat& B, int side, bool reflected, int reduction) {
  const Integer& unit = grid.unit;
  const bool vertical = side < 2;
  const bool lower = side == 0 || side == 3;
  if (side == 0) c.hi = c.lo;
  if (side == 1) c.lo = c.hi;
  if (side == 2) k.hi = k.lo;
  if (side == 3) k.lo = k.hi;
  rect::Rat score = 0;
  auto response = [&](const Integer& e) -> rect::Rat {
    return (A * e - B * unit) / (unit + e);
  };
  for (const auto& z : logs) {
    const Integer a = z.lo - c.hi, b = z.hi - c.lo;
    const Real lo = Real(a * (a < 0 ? k.hi : k.lo)) / Real(unit * unit);
    const Real hi = Real(b * (b < 0 ? k.lo : k.hi)) / Real(unit * unit);
    if (lo <= -reduction || hi >= reduction) return false;
    const Box e = powers(grid, lo, hi);
    if (e.lo <= 0 || e.hi >= grid.bound) return false;
    out.push_back(e);
    if (vertical && !reflected) score += response(lower ? e.lo : e.hi);
  }
  if (!vertical)
    return spread_part(grid, out, logs, c, k.lo, A, B, lower, c.lo, c.hi, 6);
  if (lower ? score >= 0 : score <= 0) return true;
  return split_face(grid, out, logs, c, k, A, B, lower);
}

bool fits(const Grid& grid, const Box& box, double x, int exponent = 0) {
  const Integer& unit = grid.unit;
  return box.lo > 0 && box.hi < grid.bound &&
         ldexp(midpoint(x, 0), -exponent) * Real(unit) < Real(box.lo) &&
         Real(box.hi) < ldexp(midpoint(x, INFINITY), -exponent) * Real(unit);
}
}  // namespace asym

#include "asymmetric_pair.hpp"
#include "asymmetric_profile.hpp"
#include "asymmetric_balanced.hpp"
#include "asymmetric_huge.hpp"
#include "asymmetric_tail.hpp"
#include "asymmetric_even.hpp"

std::string asymmetric_payload(const std::vector<Word>& xs, Word upper, Word lower,
                               Word threshold, std::string* audit) {
  const double a = word_double(upper), b = word_double(lower), mu = word_double(threshold);
  if (!(a > 0 && b > 0) || !std::isfinite(a) || !std::isfinite(b) ||
      !std::isfinite(mu)) return "defer";
  for (Word w : xs)
    if (!std::isfinite(word_double(w))) return "defer";
  for (Word w : xs)
    if (word_double(w) <= mu) return "invalid";
  if (std::all_of(xs.begin(), xs.end(), [&](Word w) {
        return word_double(w) == word_double(xs.front());
      })) return "unbounded";
  // At the maximum, reciprocal power is bounded by the log range
  // times the smaller shape. Try cheap rational range bounds first.
  using rect::Rat;
  const Integer K = Integer(1) << 1024;
  const Rat mK = Rat(std::min(a, b))*K;
  if (4096*mK <= 1) return "poweroverflow";
  const auto extrema = std::minmax_element(xs.begin(), xs.end(), [](Word x, Word y) {
    return word_double(x) < word_double(y);
  });
  const Rat low(word_double(*extrema.first)), high(word_double(*extrema.second));
  const Rat L = low-Rat(mu), H = high-Rat(mu);
  if ((6*mK <= 1 && H <= 64*L) || mK*(high-low) <= L) return "poweroverflow";

  // At least one endpoint is half the range from any pivot. The
  // symmetric log bound dominates that distance divided by H.
  if (mK*(high-low) <= 2*xs.size()*H) {
    // The empirical A/(A+B) quantile minimizes the analogous weighted
    // absolute log distances. Only the exact sum below authorizes a claim.
    const Rat A(a), B(b);
    std::size_t j = 0;
    while (j+1 < xs.size() && (j+1)*B < (xs.size()-j-1)*A) ++j;
    auto ordered = xs;
    std::nth_element(ordered.begin(), ordered.begin()+j, ordered.end(), [](Word x, Word y) {
      return word_double(x) < word_double(y);
    });
    const Rat p = Rat(word_double(ordered[j]))-Rat(mu);
    Rat cost = 0;
    for (Word w : xs) {
      const Rat x = Rat(word_double(w))-Rat(mu);
      cost += (x >= p ? A : B)*abs(x/p-p/x)/2;
      if (cost*K > xs.size()) break;
    }
    if (cost*K <= xs.size()) return "poweroverflow";
  }
  if (xs.size() == 2 && a == b && (H-L)*pow(Integer(10), 35) < L) {
    auto proposal = asym_pair::scaled(L, H, a);
    if (proposal != "defer") return proposal;
  }
  std::vector<Real> logs;
  bool wide = false, reduced = false;
  for (Word w : xs) {
    const double x = word_double(w);
    logs.push_back(log(Real(x) - Real(mu)));
    if (abs(logs.back()) >= asym::fine.reduction) reduced = true;
    if (abs(logs.back()) >= asym::ordinary.reduction) wide = true;
  }
  if (xs.size() > 2) {
    auto proposal = asym_pair::propose(xs, logs, a, b, mu);
    if (proposal != "defer") return proposal;
  }
  // Larger samples have already tried the scalar path above.
  auto fallback = [&]() -> std::string {
    if (xs.size() > 2 && a == b && a >= 0x1p64) return asym_balanced::propose(logs, a);
    if (xs.size() > 2 && a != b && std::min(a,b) > 0x1p32)
      return asym_huge::propose(logs, a, b);
    // Cap the smaller shape so the reduced exponential grid can still
    // resolve the local location probes near the response zero.
    if (xs.size() > 2 && std::min(a,b) <= 0x1p32) {
      // An exact split can cancel the saturated score to working
      // precision even at a wrong location. Try the gap first.
      auto proposal = asym_even::propose(logs, a, b);
      if (proposal != "defer") return proposal;
      return asym_tail::propose(logs, a, b, L, H, xs, mu);
    }
    return xs.size() == 2 ? asym_pair::propose(xs, logs, a, b, mu) : "defer";
  };
  Real c, k, regular, reflected;
  std::string_view stage;
  const bool solved = asym::solve(logs, a, b, c, k, regular, reflected, stage);
  if (audit) {
    // These are unverified Newton candidates, never certificate words.
    *audit = solved ? "witness" : stage;
    if (solved || stage == "range") {
      const double scale = c > 746 ? INFINITY : c < -746 ? 0. : double(exp(c));
      *audit += " " + std::to_string(certified64::exact::bits(double(k))) +
                " " + std::to_string(certified64::exact::bits(scale));
    }
  }
  if (!solved) return fallback();
  if (xs.size() > 2) {
    auto proposal = asym::profile(logs, a, b, c, k);
    if (proposal != "defer") return proposal;
  }
  if (abs(c) >= 746) return fallback();
  // A log error delta shifts the standardized argument by k * delta.
  // For nearly constant data this can swamp the width of a score rectangle.
  // The center can also lie outside the ordinary exp range, even when
  // each standardized argument on a face is small.
  if (abs(c) >= asym::ordinary.reduction) wide = true;
  // Recover scale from a mantissa and an exact power of two.
  // Keep the original log coordinates on the score faces.
  const bool steep = k > Real("1e8");
  if (abs(c) >= asym::fine.reduction || (abs(c) > 40 && !steep)) reduced = true;
  // A binary scale offset restores range, but does not reduce k times
  // the log enclosure error. Use the fine grid for steep fits even then.
  bool fine = steep || (wide && !reduced) || k < Real("1e-7");
  for (const Real& z : logs) {
    const Real t = abs(k*(z-c));
    if (t >= 16 && reduced) return fallback();
    if (t > 10) fine = true;
  }
  const auto& grid = fine ? asym::fine : asym::ordinary;
  const double power = double(k), scale = double(exp(c));
  if (!(power > 0 && scale > 0) || !std::isfinite(scale))
    return fallback();
  const int exponent = reduced ? std::ilogb(scale) : 0;
  const Real offset = exponent * log(Real(2));
  std::vector<Box> z;
  for (const Real& t : logs) {
    const Box log_box = asym::around(grid, t, grid.padding);
    if (!reduced && (log_box.lo < -grid.reduction * grid.unit ||
                     log_box.hi > grid.reduction * grid.unit))
      return "defer";
    z.push_back(log_box);
  }
  const rect::Rat A(a), B(b);
  for (bool pairing : {false, true}) {
    const Real aspect = pairing ? reflected : regular;
    if (aspect == 0) continue;
    for (int digits : {20, 22, 18, 24, 26}) {
      const Real epsilon = pow(Real(10), -digits);
      const Box center = asym::around(grid, c, epsilon * aspect / k);
      if (pairing && !asym::paired(z, center)) continue;
      const Box precision = asym::around(grid, k, epsilon * k);
      if (!asym::fits(grid, precision, power)) continue;
      const Real lo = Real(center.lo) / Real(grid.unit) - offset;
      const Real hi = Real(center.hi) / Real(grid.unit) - offset;
      if (lo <= -grid.reduction || hi >= grid.reduction) continue;
      const Box result = asym::powers(grid, lo, hi);
      if (!asym::fits(grid, result, scale, exponent)) continue;
      std::vector<Box> faces;
      bool good = true;
      const int reduction = reduced ? 16 : grid.reduction;
      for (int side = 0; side < 4; ++side)
        if (!asym::face(grid, faces, z, center, precision, A, B, side, pairing, reduction)) {
          good = false;
          break;
        }
      if (!good) continue;
      std::ostringstream out;
      out << "ok " << certified64::exact::bits(power) << ' '
          << certified64::exact::bits(scale) << " 1 ";
      if (reduced) out << (fine ? "asym2fine " : "asym2 ") << exponent;
      else out << grid.tag;
      for (const auto& value : z) out << value;
      out << center << precision;
      for (const auto& value : faces) out << value;
      out << result;
      return out.str();
    }
  }
  return fallback();
}
