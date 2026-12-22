// Included by asymmetric.hpp. Only the rational Lean checker accepts a fit.
#pragma once

namespace asym {
// At a fixed power, Newton solves just the strictly decreasing location
// score. The proposed root is used only to choose two score probes.
bool profile_probe(const std::vector<Real>& logs, const std::vector<Box>& z,
                   const rect::Rat& A, const rect::Rat& B, const Integer& power,
                   Real c, const Real& radius, bool upper, Box& local,
                   std::vector<Box>& faces) {
  const auto& unit = fine.unit;
  const Real k = Real(power)/Real(unit), a(A), b(B);
  for (int step = 0; step < 4; ++step) {
    Real score = 0, slope = 0;
    for (const auto& y : logs) {
      const Real t = k*(y-c);
      if (abs(t) >= 64) return false;
      const Real e = exp(t);
      score += (a*e-b)/(1+e);
      slope += (a+b)*e/((1+e)*(1+e));
    }
    if (!(slope > 0)) return false;
    c += score/(k*slope);
    if (abs(score) < slope*radius*k/4) break;
  }
  local = around(fine, c, radius);
  // exp(64) has 28 integer digits. Keep all 48 fractional digits.
  static const Grid exponential{fine.unit, pow(Integer(10), 76), fine.padding, 64, ""};
  const auto base = faces.size();
  for (int side : {0, 1})
    if (!face(exponential, faces, z, local, {power, power}, A, B, side, false, 64))
      return false;
  // A response decreases in location. The outer endpoints enclose the
  // response at the unknown location zero, without another exponential.
  std::vector<Box> envelope;
  for (std::size_t i = 0; i < z.size(); ++i)
    envelope.push_back({faces[base+z.size()+i].lo, faces[base+i].hi});
  return spread_part(fine, envelope, z, local, power, A, B, upper, local.lo, local.hi, 0);
}

// Compare every standardized argument at the lower power with the
// corresponding interval over the whole power bracket.
bool transports(const std::vector<Box>& z, const Box& k, const Box& local, const Box& c) {
  for (const auto& y : z) {
    const Integer lo = y.lo-c.lo, hi = y.hi-c.hi;
    if ((y.hi-local.lo)*k.lo > lo*(lo < 0 ? k.hi : k.lo) ||
        (y.lo-local.hi)*k.lo < hi*(hi < 0 ? k.lo : k.hi)) return false;
  }
  return true;
}

std::string profile(const std::vector<Real>& logs, double a, double b,
                    const Real& c, const Real& k) {
  const double power = double(k);
  if (!(power > 0) || !std::isfinite(power)) return "defer";
  const Real log2 = log(Real(2));
  const bool boundary = c > 1024*log2 || c < -1075*log2;
  const double scale = boundary ? 1. : double(exp(c));
  if (!(scale > 0) || !std::isfinite(scale)) return "defer";
  const int exponent = std::ilogb(scale);
  const Real offset = exponent*log2;
  const rect::Rat A(a), B(b);
  std::vector<Box> z;
  Real span = 0;
  for (const auto& y : logs) {
    span = std::max(span, abs(y-c));
    if (k*span >= 64) return "defer";
    z.push_back(around(fine, y, fine.padding));
  }
  // Far from balanced shapes, small fixed-grid exponentials can have
  // larger relative error. Separate the two location signs accordingly.
  const Real separation = abs(log(Real(b)/Real(a))) > 46 ? Real("1e-3") : Real("1e-5");
  for (int digits : {22, 25, 19, 28}) {
    const Real eps = pow(Real(10), -digits);
    const Box precision = around(fine, k, eps*k);
    if (precision.lo <= 0 || precision.hi >= fine.bound || !fits(fine, precision, power))
      continue;
    const Real radius = eps*separation/k + 16*fine.padding;
    const Box center = around(fine, c, 5*eps*span + 4*radius);
    Box result;
    if (boundary) {
      const Real lo = Real(center.lo)/Real(fine.unit);
      const Real hi = Real(center.hi)/Real(fine.unit);
      if (!(lo > 1024*log2 || hi < -1075*log2)) continue;
    } else {
      const Real lo = Real(center.lo)/Real(fine.unit)-offset;
      const Real hi = Real(center.hi)/Real(fine.unit)-offset;
      if (lo < -2 || hi > 2) continue;
      result = powers(fine, lo, hi);
      if (!fits(fine, result, scale, exponent)) continue;
    }
    Box bottom, top;
    std::vector<Box> faces;
    if (!profile_probe(logs, z, A, B, precision.lo, c, radius, false, bottom, faces) ||
        !transports(z, precision, bottom, center) ||
        !profile_probe(logs, z, A, B, precision.hi, c, radius, true, top, faces)) continue;
    std::ostringstream out;
    if (boundary)
      out << (c > 0 ? "scaleoverflow " : "scalezero ")
          << certified64::exact::bits(power) << " profileboundary";
    else
      out << "ok " << certified64::exact::bits(power) << ' '
        << certified64::exact::bits(scale) << " 1 asymprofile " << exponent;
    for (const auto& y : z) out << y;
    out << center << precision << bottom << top;
    for (const auto& w : faces) out << w;
    if (!boundary) out << result;
    return out.str();
  }
  return "defer";
}
}  // namespace asym
