// Inverse Pareto uses exact reciprocals, including beyond the binary64 range.
#pragma once
#include "lomax64.hpp"

namespace certified64::invpareto {
enum class Hold { Scale, Shape };

inline Result<1> fit(cppunivariate::span xs, Hold hold, double fixed) {
  const auto mode = hold == Hold::Scale ? lomax::Hold::Lambda : lomax::Hold::Kappa;
  return lomax::detail::conditional<true>(xs, mode, fixed);
}
}  // namespace certified64::invpareto
