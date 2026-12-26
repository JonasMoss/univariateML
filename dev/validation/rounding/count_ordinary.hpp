// Shared ordinary count proposals for validation timings.
#pragma once
#include "cppunivariate/distributions/nbinom/mle.hpp"
#include "cppunivariate/distributions/pig/mle.hpp"

#include <algorithm>
#include <array>
#include <cfenv>
#include <chrono>
#include <cstdint>
#include <cstring>
#include <iomanip>
#include <iostream>
#include <limits>
#include <sstream>
#include <string>
#include <string_view>
#include <vector>

namespace count_ordinary {
using namespace cppunivariate;

struct Fit {
  std::string_view status;
  double first, second;
};

inline Fit pig(ispan x) {
  const auto r = pig_mle(x, 1e-10, 200);
  const char* status = "search";
  switch (r.status) {
    case PigStatus::Ok: status = r.unique ? "ok" : "zero"; break;
    case PigStatus::PoissonLimit: status = "poisson"; break;
    case PigStatus::ZeroLimit: status = "zero_limit"; break;
    case PigStatus::InvalidInput: status = "invalid"; break;
    case PigStatus::AccuracyFailure: status = "precision"; break;
    case PigStatus::SearchFailure:
      if (r.stop_detail.budget_exhausted) status = "budget";
      else if (r.stop_detail.comparison_tie) status = "tie";
      break;
  }
  return {status, r.mean, r.shape};
}

inline Fit nbinom(ispan x) {
  const auto r = nbinom_mle(x, 1e-10, 100);
  const char* status = "precision";
  switch (r.status) {
    case NbinomStatus::Ok: status = r.unique ? "ok" : "zero"; break;
    case NbinomStatus::Underdispersed: status = "poisson"; break;
    case NbinomStatus::ZeroLimit: status = "zero_limit"; break;
    case NbinomStatus::InvalidInput: status = "invalid"; break;
    case NbinomStatus::PrecisionFailure:
      if (r.certificate_failure == NbinomCertificateFailure::Budget) status = "budget";
      break;
  }
  return {status, r.size, r.prob};
}

inline std::uint64_t bits(double x) {
  static_assert(sizeof(x) == sizeof(std::uint64_t) && std::numeric_limits<double>::is_iec559);
  std::uint64_t w;
  std::memcpy(&w, &x, sizeof(w));
  return w;
}

}  // namespace count_ordinary
