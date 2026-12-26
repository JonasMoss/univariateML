// Rational enclosures for positive arguments. See digamma.md.
#pragma once
#include "nbinom_cut.hpp"

namespace certified64::digamma {
using counts::nb::Int;
using counts::nb::Rat;
using counts::nb::Bounds;

struct Witness {
  // All bounds have the implicit denominator 2^bits.
  unsigned shifts, bits;
  Bounds log_shifted, psi;
};

// The analytic width is 691/(32760*(x+shifts)^12).
inline std::optional<Witness> enclose(const Rat& x, unsigned shifts, unsigned bits) {
  if (x <= 0 || shifts > 4096 || bits < 16 || bits > 4096) return std::nullopt;
  const Rat y = x + shifts;
  if (y < 1) return std::nullopt;
  const Int grid = Int(1) << bits;
  auto log = counts::nb::log_bounds(y, bits);
  --log.lo;
  ++log.hi;
  // Each truncated reciprocal is low by less than one grid unit.
  const Int q = denominator(x), scaled = q*grid;
  Int p = numerator(x), sum = 0;
  for (unsigned i = 0; i < shifts; ++i, p += q) sum += scaled/p;
  const Rat t = 1/y, v = t*t;
  const Rat upper = t/2 + v*(Rat(1,12) + v*(-Rat(1,120) + v*(Rat(1,252)
                    + v*(-Rat(1,240) + v/132))));
  const Rat lower = upper - Rat(691,32760)*v*v*v*v*v*v;
  const Rat u = upper*grid, l = lower*grid;
  // One grid unit covers truncation toward zero of either sign.
  const Int hi = numerator(u)/denominator(u) + 1;
  const Int lo = numerator(l)/denominator(l) - 1;
  return Witness{shifts, bits, log, {log.lo - hi - sum - shifts, log.hi - lo - sum}};
}
}  // namespace certified64::digamma
