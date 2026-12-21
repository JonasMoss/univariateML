// Both profiles reduce to Weibull. Work from the original words so that
// neither an excess nor a transformed rounding cut passes through double.
bool inverse_witness(std::ostream& out, cppunivariate::span xs,
                     double first, double second, bool frechet, double threshold) {
  if (xs.empty() || !(second > 0) || !std::isfinite(second)) return false;
  if (frechet) {
    if (!(first > 0 && first < 1e14 && second > 0.002 && second < 404)) return false;
  } else if (!(std::abs(first) < 1e14 && second > 1e-14)) return false;

  std::vector<Real> logs;
  std::vector<Box> zs;
  Real mean = 0;
  for (double x : xs) {
    if (frechet) {
      const Real excess = Real(x) - Real(threshold);
      if (!(excess > 0.002 && excess < 404)) return false;
      logs.push_back(-log(excess));
    } else {
      if (!(std::abs(x) < 1e14)) return false;
      logs.push_back(-Real(x));
    }
    mean += logs.back();
    zs.push_back(log_box(logs.back()));
    // For Gumbel, Lean constructs the point boxes for -x itself.
    if (frechet) out << zs.back();
  }

  // The Gumbel shape coordinate in the transformed problem is 1 / scale.
  Real lo = frechet ? midpoint(first, 0) : 1 / midpoint(second, INFINITY);
  Real hi = frechet ? midpoint(first, INFINITY) : 1 / midpoint(second, 0);
  const Real left = lo, right = hi;
  if (!refine(logs, mean / xs.size(), lo, hi)) return false;

  // Both transformed scales decrease in the original coordinate. Reverse
  // the cuts before comparing to the transformed power means.
  const Real lower = frechet ? -log(midpoint(second, INFINITY)) : -midpoint(first, INFINITY);
  const Real upper = frechet ? -log(midpoint(second, 0)) : -midpoint(first, -INFINITY);
  return padded_probe(out, lo, left, zs, lower, frechet, true) &&
         padded_probe(out, hi, right, zs, upper, frechet, false);
}
