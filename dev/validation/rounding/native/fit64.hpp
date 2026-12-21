// Certification-only entry points for the native binary64 research pilots.
#pragma once
#include "held64.hpp"
#include "logistic64.hpp"
#include "exact64.hpp"

namespace certified64 {
namespace detail {
// Legacy diagnostics (including benchmark proposals) must never leak values.
template<std::size_t N>
inline Result<N> finish(profile32::Status status, std::array<double,N> values) {
  switch (status) {
    case profile32::Status::Certified: return {Status::Certified, values};
    case profile32::Status::Invalid: return {Status::Invalid};
    case profile32::Status::Unbounded: return {Status::Unbounded};
    default: return {Status::Unresolved};
  }
}
}  // namespace detail

// Location, scale for real families. Shape, scale for positive families.
// Only Fréchet accepts a nonzero threshold.
[[nodiscard]] inline Result<2> fit(cppunivariate::span x, Family family,
                                   double threshold = 0.) {
  if (!supported_environment()) return {Status::Unresolved};
  if (family != Family::Frechet && threshold != 0.) return {Status::Invalid};
  profile64::Result r{profile32::Status::Unresolved};
  switch (family) {
    case Family::Normal: return exact::normal(x,false);
    case Family::HalfNormal: return exact::normal(x,true);
    case Family::Weibull: r = profile64::fit(x,profile32::Family::Weibull); break;
    case Family::Gumbel: r = profile64::fit(x,profile32::Family::Gumbel); break;
    case Family::Frechet: r = profile64::fit(x,profile32::Family::Frechet,threshold); break;
    case Family::Logistic: r = logistic64::fit(x); break;
    case Family::LogLogistic: r = logistic64::fit_llogis(x); break;
    default: return {Status::Invalid};
  }
  return detail::finish<2>(r.status,{r.first.hi,r.second.hi});
}

// Center is location on the real line, scale for positive families.
// The other parameter is Spread on the real line and Shape otherwise.
[[nodiscard]] inline Result<1> fit_held(cppunivariate::span x, Family family,
                                        Free free, double fixed, double threshold = 0.) {
  if (family==Family::Normal || family==Family::HalfNormal || family==Family::Laplace) {
    if (!supported_environment()) return {Status::Unresolved};
    if (threshold!=0) return {Status::Invalid};
    return exact::held(x,family,free,fixed);
  }
  const auto r = held64::fit(x,family,free,fixed,threshold);
  return detail::finish<1>(r.status,{r.value});
}
}  // namespace certified64
