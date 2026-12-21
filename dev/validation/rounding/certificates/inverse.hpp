// Both profiles reduce to Weibull. Work from the original words so that
// neither an excess nor a transformed rounding cut passes through double.
bool inverse_witness(std::ostream& out, cppunivariate::span xs,
                     double first, double second, bool frechet, double threshold) {
  if (xs.empty() || !(second > 0) || !std::isfinite(second)) return false;
  if (!std::isfinite(std::nextafter(second, INFINITY))) return false;
  const Real unit = frechet ? 1. : witness_unit(out, first, second);
  if (frechet) {
    if (!(first > 0 && first < 1e20)) return false;
  } else if (!(abs(Real(first) / unit) < 1e14 && Real(second) / unit > 1e-20 &&
               std::isfinite(std::nextafter(std::abs(first), INFINITY)))) return false;

  std::vector<Real> logs;
  for (double x : xs) {
    if (frechet) {
      const Real excess = Real(x) - Real(threshold);
      if (!(excess > 0)) return false;
      logs.push_back(-log(excess));
    } else {
      if (!(abs(Real(x) / unit) < 1e14)) return false;
      logs.push_back(-Real(x) / unit);
    }
  }

  // The Gumbel shape coordinate in the transformed problem is 1 / scale.
  Real lo = frechet ? midpoint(first, 0) : unit / midpoint(second, INFINITY);
  Real hi = frechet ? midpoint(first, INFINITY) : unit / midpoint(second, 0);
  // Both transformed scales decrease in the original coordinate. Reverse
  // the cuts before comparing to the transformed power means.
  const Real lower = frechet ? -log(midpoint(second, INFINITY)) : -midpoint(first, INFINITY) / unit;
  const Real upper = frechet ? -log(midpoint(second, 0)) : -midpoint(first, -INFINITY) / unit;
  return scalar_witness(out, logs, lo, hi, lower, upper, frechet);
}
