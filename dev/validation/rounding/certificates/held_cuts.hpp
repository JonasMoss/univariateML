// Included inside produce.cpp's private namespace. The two tests use the
// public rounding cuts, before transforming either coordinate.
#pragma once

bool held_cuts(std::ostream& out, cppunivariate::span xs, certified64::Family family,
               bool center, double fixed, double threshold, double value) {
  using certified64::Family;
  const bool logged = family != Family::Gumbel && family != Family::Logistic;
  const bool reverse = family == Family::Gumbel || family == Family::Frechet;
  if (!std::isfinite(fixed) || !std::isfinite(threshold) ||
      !std::isfinite(value) || std::abs(value) == std::numeric_limits<double>::max())
    return false;

  // Real-line coordinates are reconstructed directly from the original
  // words in Lean. Logged coordinates need an explicit log enclosure.
  auto axis = [&](const Real& x, rect::Range& r) {
    if (!logged) {
      r = {x, x};
      return true;
    }
    if (!(x > 0)) return false;
    const Box z = x == 1 ? Box{0, 0} : log_box(log(x));
    if (z.lo < -6 * grid || z.hi > 6 * grid) return false;
    out << z;
    r = {Real(z.lo) / Real(grid), Real(z.hi) / Real(grid)};
    return true;
  };

  std::vector<rect::Range> data(xs.size());
  for (std::size_t i = 0; i < xs.size(); ++i) {
    if (!std::isfinite(xs[i])) return false;
    Real x(xs[i]);
    if (family == Family::Frechet) x -= Real(threshold);
    if (!axis(x, data[i])) return false;
  }

  const Real cuts[] = {midpoint(value, -INFINITY), midpoint(value, INFINITY)};
  rect::Range centers[2];
  for (int j = 0; j < 2; ++j)
    if (!axis(center ? cuts[j] : Real(fixed), centers[j])) return false;

  for (int j = 0; j < 2; ++j) {
    const Real other = center ? Real(fixed) : cuts[j];
    if (!(other > 0)) return false;
    const Real k = logged ? other : 1 / other;
    const auto& c = centers[j];
    for (const auto& z : data) {
      // Fréchet and Gumbel negate both axis coordinates.
      const Real lo = k * (reverse ? c.lo - z.hi : z.lo - c.hi);
      const Real hi = k * (reverse ? c.hi - z.lo : z.hi - c.lo);
      if (lo < -6 || hi > 6) return false;
      out << Box{scaled_floor(exp(lo)) - 1, scaled_floor(exp(hi)) + 2};
    }
  }
  return true;
}
