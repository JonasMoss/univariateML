// Included after asymmetric_balanced.hpp. Shift the residual by the
// response zero so that the log scale no longer dwarfs the input logs.
// Lean checks the exact shifted scores and the public scale boundary.
#pragma once

namespace asym_huge {
std::string propose(const std::vector<Real>& logs, const Real& A, const Real& B) {
  if (A == B || std::min(A,B) < 0x1p300) return "defer";
  const Real n = logs.size();
  Real mean = 0;
  for (const auto& x : logs) mean += x/n;
  Real mad = 0, m2 = 0, radius = 0;
  std::vector<Box> z;
  for (const auto& x : logs) {
    const Real d = abs(x-mean);
    mad += d/n;
    m2 += d*d/n;
    radius = std::max(radius, d);
    z.push_back(asym::log_interval(x));
  }
  if (!(m2 > 0 && mad > 0)) return "defer";
  // At t = log(B/A) the derivative is AB/(A+B). Match it with a
  // balanced score. The relative nonlinear correction is O(k*radius),
  // well below the screening margin in the range used here.
  const Real slope = A*B/(A+B);
  const Real k = 1/sqrt(slope*m2);
  if (k*radius > Real("1e-40")) return "defer";
  const double power = double(k);
  if (!(power > 0) || !std::isfinite(power)) return "defer";
  const Real shift = log(B/A);
  const Box delta = asym::log_interval(shift);
  const Real aspect = (mad+m2/mad)/2;
  for (int digits : {24, 21, 27, 19}) {
    const Real eps = pow(Real(10), -digits);
    const Box center = asym::around(asym::log_grid, mean, eps*aspect);
    const Box precision = asym::around(asym_balanced::slope, k, eps*k);
    if (!asym::fits(asym_balanced::slope, precision, power)) continue;
    // Public log scale = shifted center - shift/k. Require the full
    // enclosure to be outside the finite positive binary64 range.
    const Real kh = Real(precision.hi)/Real(asym_balanced::slope.unit);
    const Real unit(asym::log_grid.unit);
    const bool overflow = shift < 0;
    if (overflow ? Real(center.lo)-Real(delta.hi)/kh <= 746*unit
                 : Real(center.hi)-Real(delta.lo)/kh >= -746*unit) continue;
    int side = 0;
    while (side < 4 && asym_balanced::face(z, center, precision, 2*slope, side)) ++side;
    if (side != 4) continue;
    std::ostringstream out;
    out << (overflow ? "scaleoverflow " : "scalezero ") << certified64::exact::bits(power)
        << " hugeboundary";
    for (const auto& value : z) out << value;
    out << center << precision << delta;
    return out.str();
  }
  return "defer";
}
}  // namespace asym_huge
