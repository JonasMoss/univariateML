// Included in asymmetric.hpp. For large equal shapes, an expansion at
// t = 0 avoids both a long Newton descent and cancellation in exp(t)-1.
// These are proposals only. Lean bounds the original scores on each face.
#pragma once

namespace asym_balanced {
const asym::Grid slope{pow(Integer(10),200), pow(Integer(10),240), 0, 0, ""};

// Screen the rectangle using the transmitted endpoints. At |t| < 1e-8
// the omitted terms of tanh(t/2) are much smaller than the screening margin.
bool face(const std::vector<Box>& logs, Box c, Box k, const Real& A, int side,
          const Real& skew = 0) {
  if (side == 0) c.hi = c.lo;
  if (side == 1) c.lo = c.hi;
  if (side == 2) k.hi = k.lo;
  if (side == 3) k.lo = k.hi;
  const Real kl = Real(k.lo)/Real(slope.unit), kh = Real(k.hi)/Real(slope.unit);
  const bool lower = side == 0 || side == 3;
  const Real target = side < 2 ? Real(0) : logs.size()/kl;
  Real sum = -target, magnitude = target;
  auto response = [&](const Real& t) -> Real {
    if (skew == 0) return A*t/2*(1-t*t/12);
    const Real w = expm1(t);
    return A/2*w/(1+skew*w);
  };
  const Real limit = skew == 0 ? Real("1e-8") : Real("1e-3");
  for (const auto& z : logs) {
    const Real a = Real(z.lo-c.hi)/Real(asym::log_grid.unit);
    const Real b = Real(z.hi-c.lo)/Real(asym::log_grid.unit);
    const Real l = a*(a < 0 ? kh : kl), h = b*(b < 0 ? kl : kh);
    if (l <= -limit || h >= limit) return false;
    const Real p = response(l), q = response(h);
    Real term = lower ? p : q;
    if (side >= 2) {
      const Real ap = a*p, aq = a*q, bp = b*p, bq = b*q;
      term = lower ? std::min({ap,aq,bp,bq}) : std::max({ap,aq,bp,bq});
    }
    sum += term;
    magnitude += abs(term);
  }
  return (lower ? sum : -sum) > magnitude*Real("1e-30");
}

std::string propose(const std::vector<Real>& logs, const Real& A) {
  const Real n = logs.size();
  Real mean = 0;
  for (const auto& x : logs) mean += x/n;
  Real mad = 0, m2 = 0, m3 = 0, m4 = 0;
  std::vector<Box> z;
  for (const auto& x : logs) {
    const Real d = x-mean;
    mad += abs(d)/n;
    m2 += d*d/n;
    m3 += d*d*d/n;
    m4 += d*d*d*d/n;
    z.push_back(asym::log_interval(x));
  }
  if (!(m2 > 0 && mad > 0)) return "defer";
  // Solve the linear response first, then insert the cubic term once
  // into sum psi = 0 and k sum (x-c) psi = n.
  const Real k2 = 2/(A*m2);
  const Real c = mean-k2*m3/12, k = sqrt(k2)*(1+k2*m4/(24*m2));
  if (abs(c) >= 746) return "defer";
  const double power = double(k), scale = double(exp(c));
  if (!(power > 0 && scale > 0) || !std::isfinite(power) || !std::isfinite(scale))
    return "defer";
  const int exponent = std::ilogb(scale);
  const Real offset = exponent*log(Real(2));
  // To first order, the location faces need radius > mad*epsilon,
  // the spread faces radius < m2/mad*epsilon. Split the difference.
  const Real aspect = (mad+m2/mad)/2;
  for (int digits : {24, 21, 27, 19}) {
    const Real epsilon = pow(Real(10), -digits);
    const Box center = asym::around(asym::log_grid, c, epsilon*aspect);
    const Box precision = asym::around(slope, k, epsilon*k);
    if (!asym::fits(slope, precision, power)) continue;
    const Real lo = Real(center.lo)/Real(asym::log_grid.unit)-offset;
    const Real hi = Real(center.hi)/Real(asym::log_grid.unit)-offset;
    const Box result = asym::powers(asym::scale_grid, lo, hi);
    if (!asym::fits(asym::scale_grid, result, scale, exponent)) continue;
    int side = 0;
    while (side < 4 && face(z, center, precision, A, side)) ++side;
    if (side != 4) continue;
    std::ostringstream out;
    out << "ok " << certified64::exact::bits(power) << ' '
        << certified64::exact::bits(scale) << " 1 asymbalanced " << exponent;
    for (const auto& value : z) out << value;
    out << center << precision << result;
    return out.str();
  }
  return "defer";
}
}  // namespace asym_balanced
