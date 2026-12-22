// Certification-only entry points for the native binary64 research pilots.
#pragma once
#include "held64.hpp"
#include "logistic64.hpp"
#include "exact64.hpp"
#include "rational64.hpp"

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

// A power-of-two translation preserves both adjacent gaps and parity in
// the normal interior. Refuse the transition to the subnormal grid.
inline bool shift_cell(double& value, int shift) {
  if (!(std::abs(value)>std::numeric_limits<double>::min()) || !std::isfinite(value))
    return false;
  const int e = std::ilogb(value)+shift;
  if (e < -1022 || e > 1023) return false;
  value = std::ldexp(value,shift);
  return std::abs(value)>std::numeric_limits<double>::min();
}

// Called after the original verifier has checked domain and degeneracy.
// See wide64.md for the perturbation budget on real-line samples.
inline Result<2> extended(cppunivariate::span x, Family family) {
  constexpr auto certified = profile32::Status::Certified;
  const bool real = family==Family::Logistic || family==Family::Gumbel;
  profile64::Result r{profile32::Status::Unresolved};
  if (real) {
    double largest = 0;
    for (double v : x) largest = std::max(largest,std::abs(v));
    const int shift = std::ilogb(largest);
    std::vector<double> y;
    y.reserve(x.size());
    bool clipped = false;
    for (double v : x) {
      if (v!=0 && std::ilogb(v)<shift-200) {
        clipped = true;
        y.push_back(0);
      } else {
        y.push_back(std::ldexp(v,-shift));
      }
    }
    const cppunivariate::span normalized{y.data(),y.size()};
    r = family==Family::Logistic ? logistic64::fit(normalized) :
        profile64::fit(normalized,profile32::Family::Gumbel);
    // Exact reflection of a clipped sample need not hold before clipping.
    if (r.status!=certified) return {Status::Unresolved};
    if (clipped && (r.first_radius==0 || r.second.hi<0x1p-60 ||
                    !inside(r.first,2*r.first_radius) || !inside(r.second,2*r.second_radius)))
      return {Status::Unresolved};
    if (!shift_cell(r.first.hi,shift)) return {Status::Unresolved};
    r.second_shift = shift;
  } else if (family==Family::LogLogistic) {
    r = logistic64::fit_impl<true,true>(x,true);
  } else {
    r = profile64::fit_impl<false,true>(x,family==Family::Weibull ?
        profile32::Family::Weibull : profile32::Family::Frechet,0,true);
  }
  if (r.status!=certified || !shift_cell(r.second.hi,r.second_shift))
    return {Status::Unresolved};
  return finish<2>(r.status,{r.first.hi,r.second.hi});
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
  if (r.status==profile32::Status::Unresolved && threshold==0 && x.size()<=(1u<<24) &&
      std::any_of(x.begin(),x.end(),[](double v){return !profile64::detail::supported(v);}))
    return detail::extended(x,family);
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
