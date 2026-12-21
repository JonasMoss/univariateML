// Included in produce.cpp's private namespace. Lean checks the same reversal.
#pragma once

bool held_reflect(cppunivariate::span xs, double fixed, Word& word) {
  namespace exact = certified64::exact;
  if (!certified64::supported_environment() || !exact::valid(xs) ||
      !std::isfinite(fixed) || !(fixed > 0)) return false;

  // Compare opposite sums on the integer grid, including the middle pair
  // of an odd sample. Floating addition could overflow or hide a mismatch.
  const auto last = xs.size() - 1;
  exact::Sum pair;
  pair.add(xs[0]);
  pair.add(xs[last]);
  for (std::size_t i = 1; i <= last / 2; ++i) {
    auto delta = pair;
    delta.add(xs[i], true);
    delta.add(xs[last - i], true);
    if (compare(delta.positive, delta.negative) != 0) return false;
  }

  // Half a sum in units of 2^-1074 is already in the 2^-1075 cut units.
  const auto magnitude = pair.magnitude();
  const auto result = exact::nearest(
      [&](const exact::UInt& cut) { return compare(magnitude, cut); }, pair.below_zero());
  if (!result.coefficients) return false;
  word = exact::bits(result.coefficients->front());
  return true;
}
