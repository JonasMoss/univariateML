// Exact integer fits. See urn64.md for finite search bounds and tie sets.
#pragma once
#include "result64.hpp"
#include <boost/multiprecision/cpp_int.hpp>
#include <algorithm>
#include <cstdint>
#include <limits>
#include <vector>

namespace certified64::urn {
using Count = std::int64_t;
using Data = std::vector<Count>;
enum class Law { Hyper, Negative };
// Last coordinate is k (draws) or r (stopping count). Negative-law data
// are total draws, including the final marked draw.
struct Point { Count m, N, last; };
struct Fit {
  Status status;
  std::vector<Point> winners{};
  // An infinite population ray starts at its only stored point.
  bool ray = false;
};

namespace detail {
using Int = boost::multiprecision::cpp_int;

inline Int choose(Count n, Count k) {
  Int c = 1;
  k = std::min(k,n-k);
  for (Count i=1; i<=k; ++i) c = c*(n-k+i)/i;
  return c;
}

struct Best {
  Int num = 0, den = 1;
  std::vector<Point> winners;
  void visit(const Data& xs, Law law, Point p) {
    const auto [m,N,k] = p;
    const bool hyper = law == Law::Hyper;
    const Int divisor = choose(N,hyper ? k : m);
    Int a=1,b=1;
    for (Count x : xs) {
      if (hyper) {
        if (x > m || x > k || k-x > N-m) return;
        a *= choose(m,x)*choose(N-m,k-x);
      } else if (k == 0) {
        if (x != 0) return;
        continue;
      } else {
        if (x < k || x-k > N-m) return;
        a *= choose(x-1,k-1)*choose(N-x,m-k);
      }
      b *= divisor;
    }
    const Int delta = a*den-b*num;
    if (delta > 0) {
      num = a;
      den = b;
      winners.clear();
    }
    if (delta >= 0) winners.push_back(p);
  }
  Fit result() {
    if (winners.empty()) return {Status::Invalid};
    return {winners.size()==1 ? Status::Certified : Status::Multiple, std::move(winners)};
  }
};
}  // namespace detail

// With N fixed, hold either of the other two counts or neither.
inline Fit fixed(const Data& xs, Law law, Count N, std::optional<Count> marked = {},
                 std::optional<Count> last = {}) {
  if (xs.empty() || N < 0 || (marked && last) ||
      (marked && (*marked < 0 || *marked > N)) ||
      (last && (*last < 0 || *last > N))) return {Status::Invalid};
  for (auto x : xs) if (x < 0 || x > N) return {Status::Invalid};
  if (N > 80 || xs.size() > 128) return {Status::Unresolved};
  detail::Best best;
  for (Count m=marked.value_or(0); m<=marked.value_or(N); ++m) {
    const Count top = law == Law::Hyper ? N : m;
    for (Count k=last.value_or(0); k<=last.value_or(top) && k<=top; ++k)
      best.visit(xs,law,{m,N,k});
  }
  return best.result();
}

// Unknown population. A free stopping count is supported for the
// negative law when m is fixed.
inline Fit population(const Data& xs, Law law, Count m, std::optional<Count> last = {}) {
  const bool hyper = law == Law::Hyper;
  if (xs.empty() || m < 0 || (hyper && !last) ||
      (last && (*last < 0 || (!hyper && *last > m)))) return {Status::Invalid};
  const auto [lo,hi] = std::minmax_element(xs.begin(),xs.end());
  if (*lo < 0) return {Status::Invalid};
  if (hyper) {
    if (*hi > std::min(m,*last)) return {Status::Invalid};
    if (*hi == 0) {
      if (m && *last) return {Status::Unattained};
      return {Status::Multiple,{{m,std::max(m,*last),*last}},true};
    }
  } else {
    if (*hi == 0 && last.value_or(0)==0) return {Status::Multiple,{{m,m,0}},true};
    if (*lo == 0 || !m || (last && (!*last || *last > *lo))) return {Status::Invalid};
  }
  if (xs.size() > 128) return {Status::Unresolved};
  if (last) {
    // On both population rays, once L(N+1)/L(N) <= 1 all later
    // ratios are strictly smaller than one. Search the first crossing.
    using detail::Int;
    const Count k = *last;
    auto sign = [&](const Int& N) {
      const Int t = N+1;
      Int num = 1, den = 1;
      for (auto x : xs) {
        num *= (t-m)*(t-(hyper ? k : x));
        if (hyper) den *= t*(t-m-k+x);
        else den *= t*(t-m-x+k);
      }
      return (num > den)-(num < den);
    };
    Int left = m, right = std::numeric_limits<Count>::max();
    left += hyper ? k-*lo : *hi-k;
    // At equality the second winner is outside the output type.
    if (left > right || sign(right) >= 0) return {Status::OutOfRange};
    while (left < right) {
      const Int mid = (left+right)/2;
      if (sign(mid) > 0) left = mid+1;
      else right = mid;
    }
    const auto N = left.convert_to<Count>();
    if (!sign(left)) return {Status::Multiple,{{m,N,k},{m,N+1,k}}};
    return {Status::Certified,{{m,N,k}}};
  }
  // Negative law with marks held and both N and r free.
  if (m > 256 || *hi > 256 || xs.size() > 64) return {Status::Unresolved};
  detail::Best best;
  Count remaining = 4096;
  for (Count k=1; k<=std::min(m,*lo); ++k) {
    const Count first = m+*hi-k, end = m*(*hi)/k;
    if (end-first+1 > remaining) return {Status::Unresolved};
    remaining -= end-first+1;
    for (Count N=first; N<=end; ++N) best.visit(xs,law,{m,N,k});
  }
  return best.result();
}
}  // namespace certified64::urn
