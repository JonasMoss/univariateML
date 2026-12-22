// Included by asymmetric.hpp after asymmetric_tail.hpp. An exact split at
// the A/(A+B) quantile puts the limiting location in a gap. For equal
// shapes this is the median gap of an even sample.
#pragma once

namespace asym_even {
std::string propose(const std::vector<Real>& logs, const Real& a, const Real& b) {
  auto sorted = logs;
  std::sort(sorted.begin(), sorted.end());
  // The observations below this gap contribute -b and those above +a.
  std::size_t split = 1;
  while (split < sorted.size() && split*b != (sorted.size()-split)*a) ++split;
  if (split >= sorted.size()) return "defer";
  const Real left = sorted[split-1], right = sorted[split];
  const Real span = sorted.back()-sorted.front(), mid = (left+right)/2;
  if (!(left < right)) return "defer";
  const Real m = std::min(a,b);
  Real mass = 0;
  for (const auto& x : logs) mass += abs(x-mid)*((x < mid ? b : a)/m);
  // The limiting spread is constant over the quantile gap. Where the
  // derivative is resolvable refine both location and power by Newton.
  Real k = logs.size()/(m*mass), center_log = mid;
  // At the gap edges L and R copies contribute corrections proportional
  // to L exp(-k(c-left)) and R exp(-k(right-c)). Balance their logs.
  const auto L = std::count(logs.begin(), logs.end(), left);
  const auto R = std::count(logs.begin(), logs.end(), right);
  const Real offset = log(Real(L)/R)/2;
  const Real half_gap = k*(right-left)/2;
  const bool refine = half_gap < 90;
  // In a deep gap the limiting responses cancel exactly. Divide the
  // corrections by exp(-power*(right-left)/2), retaining contributions
  // from observations near each edge as well as ties. The neglected
  // logistic denominators differ from one by order exp(-half_gap).
  auto location = [&](const Real& power) -> Real {
    if (refine || half_gap > 1600) return mid + offset/power;
    Real l = 0, r = 0;
    for (const auto& x : logs) {
      const Real distance = power*(x <= left ? left-x : x-right);
      if (distance <= 1600) (x <= left ? l : r) += exp(-distance);
    }
    return mid + log(l/r)/(2*power);
  };
  center_log = location(k);
  asym_tail::Problem problem{a, b, m, span, {}};
  Real d = k*(left-center_log);
  if (refine) {
    for (const auto& x : logs) problem.y.push_back((x-left)/span);
    Real lambda = k*m*span;
    for (int step = 0; ; ++step) {
      const auto s = problem.scores(d, lambda);
      if (!(s.fd > 0) || step == 24) return "defer";
      if (abs(s.f) < s.fd*Real("1e-40") && abs(s.g)*lambda < Real("1e-40")) break;
      const Real det = s.fd*s.gl-s.fl*s.gd;
      if (!(det > 0)) return "defer";
      d -= (s.f*s.gl-s.g*s.fl)/det;
      lambda -= (s.g*s.fd-s.f*s.gd)/det;
      if (!(lambda > 0)) return "defer";
    }
    k = lambda/(m*span);
    center_log = left-d/k;
  }
  // Compare normalized tail corrections without forming tiny exponentials.
  // Lean checks the same sufficient inequality on the transmitted intervals.
  if (half_gap > 1600) {
    for (int side : {-1, 1}) {
      Real cost = 0;
      for (const auto& x : logs) {
        const Real distance = side*(x-mid);
        if (distance <= 0) continue;
        const Real gap = k*(distance-(right-left)/2+Real("2e-29")*span) - 2*side*offset;
        if (abs(gap) >= Real("0.1") && abs(gap) <= 1)
          cost += (1+Real("1e-26"))*exp(-gap);
        else if (gap >= 0)
          cost += 2/(1+pow(1+gap/4,4));
        else return "defer";
      }
      // Each occurrence at the opposite endpoint supplies a correction.
      if (cost > (side > 0 ? L : R))
        return "defer";
    }
  }
  const double power = double(k), scale = double(exp(center_log));
  if (!(power > 0 && scale > 0) || !std::isfinite(power) || !std::isfinite(scale))
    return "defer";
  const int exponent = std::ilogb(scale);
  const Real log2 = log(Real(2));
  const Box precision = asym::around(asym_tail::slope, k, Real("1e-24")*k);
  if (!asym::fits(asym_tail::slope, precision, power)) return "defer";
  const auto index = std::find(logs.begin(), logs.end(), left)-logs.begin();
  const Box center = asym::around(asym::fine, center_log-left, Real("8e-24")*span);
  const Box pivot = asym::log_interval(left);
  const Real lo = Real(pivot.lo)/Real(asym::log_grid.unit)
                  + Real(center.lo)/Real(asym::fine.unit);
  const Real hi = Real(pivot.hi)/Real(asym::log_grid.unit)
                  + Real(center.hi)/Real(asym::fine.unit);
  const Box result = asym::powers(asym::scale_grid, lo-exponent*log2, hi-exponent*log2);
  if (!asym::fits(asym::scale_grid, result, scale, exponent)) return "defer";
  std::ostringstream out;
  out << "ok " << certified64::exact::bits(power) << ' ' << certified64::exact::bits(scale)
      << " 1 asymtail " << exponent << ' ' << index;
  for (const auto& x : logs) out << asym::log_interval(x);
  if (refine) {
    Box bottom, top;
    std::ostringstream faces;
    if (!problem.probe(precision.lo, d, bottom, faces) ||
        !problem.probe(precision.hi, d, top, faces)) return "defer";
    out << center << precision << bottom << top << faces.str() << result;
    return out.str();
  }
  // Unequal counts move the location with the power. Center each
  // probe separately so its narrow interval still brackets the zero.
  out << center << precision;
  std::ostringstream faces;
  for (const auto& p : {precision.lo, precision.hi}) {
    const Real power_at_face = Real(p)/Real(asym_tail::slope.unit);
    const Box local = asym::around(asym_tail::local, location(power_at_face)-left,
                                   Real("1e-29")*span);
    out << local;
    for (const auto& c : {local.lo, local.hi}) {
      for (const auto& x : logs) {
        const Real t = power_at_face*(x-left-Real(c)/Real(asym_tail::local.unit));
        if (abs(t) > 1600) {
          faces << (t > 0 ? " 4097 0 0" : " -4097 0 0");
        } else {
          const int e = int(floor(t/log2));
          faces << ' ' << e << asym::around(asym::scale_grid, exp(t-e*log2), Real("1e-34"));
        }
      }
    }
  }
  out << faces.str() << result;
  return out.str();
}
}  // namespace asym_even
