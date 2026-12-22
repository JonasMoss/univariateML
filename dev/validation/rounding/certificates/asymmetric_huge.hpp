// Included after asymmetric_balanced.hpp. Shift the residual by the
// response zero so that the log scale no longer dwarfs the input logs.
// Lean checks the exact shifted scores and the public scale result.
#pragma once

namespace asym_huge {
std::string propose(const std::vector<Real>& logs, const Real& A, const Real& B) {
  if (A == B || std::min(A,B) <= 0x1p32) return "defer";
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
  // Divide the shifted response by its slope at zero. Its value is
  // expm1(t)/(1+skew*expm1(t)), even near equal held shapes.
  const Real slope = A*B/(A+B), skew = B/(A+B);
  Real k = 1/sqrt(slope*m2), center_log = mean;
  if (k*radius >= Real("1e-3")) return "defer";
  if (k*radius > Real("1e-40")) {
    // Solve in the intercept d = k*(mean-center_log) and power k.
    // The second score uses deviations from the mean, since the first
    // score vanishes at the fitted point.
    Real d = 0;
    for (int step = 0; ; ++step) {
      if (step == 12 || !(k > 0) || abs(d)+k*radius >= Real("1e-3")) return "defer";
      Real f = 0, g = -n/(slope*k), fd = 0, fk = 0, gk = n/(slope*k*k);
      for (const auto& x : logs) {
        const Real y = x-mean, w = expm1(d+k*y), den = 1+skew*w;
        const Real r = w/den, dr = (1+w)/(den*den);
        f += r;
        g += y*r;
        fd += dr;
        fk += y*dr;
        gk += y*y*dr;
      }
      if (abs(f)/(k*radius)+abs(g)*slope*k < Real("1e-40")) break;
      const Real det = fd*gk-fk*fk;
      if (!(det > 0)) return "defer";
      d -= (gk*f-fk*g)/det;
      k -= (fd*g-fk*f)/det;
    }
    center_log -= d/k;
  }
  const double power = double(k);
  if (!(power > 0) || !std::isfinite(power)) return "defer";
  const Real shift = log(B/A);
  const Box delta = asym::log_interval(shift);
  const Real aspect = (mad+m2/mad)/2;
  for (int digits : {24, 21, 27, 19}) {
    const Real eps = pow(Real(10), -digits);
    const Box center = asym::around(asym::log_grid, center_log, eps*aspect);
    const Box precision = asym::around(asym_balanced::slope, k, eps*k);
    if (!asym::fits(asym_balanced::slope, precision, power)) continue;
    // Restore the public log scale using both ends of the power box.
    const Real kl = Real(precision.lo)/Real(asym_balanced::slope.unit);
    const Real kh = Real(precision.hi)/Real(asym_balanced::slope.unit);
    const Real unit(asym::log_grid.unit);
    const Real lo = (Real(center.lo)-Real(delta.hi)/(delta.hi > 0 ? kl : kh))/unit;
    const Real hi = (Real(center.hi)-Real(delta.lo)/(delta.lo < 0 ? kl : kh))/unit;
    const bool boundary = lo > 746 || hi < -746;
    Box result;
    double scale = 0;
    int exponent = 0;
    if (!boundary) {
      if (lo < -747 || hi > 747) continue;
      scale = double(exp(center_log-shift/k));
      if (!(scale > 0) || !std::isfinite(scale)) continue;
      exponent = std::ilogb(scale);
      const Real offset = exponent*log(Real(2));
      result = asym::powers(asym::scale_grid, lo-offset, hi-offset);
      if (!asym::fits(asym::scale_grid, result, scale, exponent)) continue;
    }
    int side = 0;
    while (side < 4 && asym_balanced::face(z, center, precision, 2*slope, side, skew)) ++side;
    if (side != 4) continue;
    std::ostringstream out;
    if (boundary)
      out << (lo > 746 ? "scaleoverflow " : "scalezero ") << certified64::exact::bits(power)
          << " hugeboundary";
    else
      out << "ok " << certified64::exact::bits(power) << ' ' << certified64::exact::bits(scale)
          << " 1 asymshift " << exponent;
    for (const auto& value : z) out << value;
    out << center << precision << delta;
    if (!boundary) out << result;
    return out.str();
  }
  return "defer";
}
}  // namespace asym_huge
