// Logarithmic series from positive int64 counts. See lgser64.md.
#pragma once
#include "count64.hpp"

namespace certified64::lgser {
struct Probe {
  unsigned bits = 0;
  counts::nb::Bounds log{0, 0};
};

struct Fit {
  Result<1> theta;
  Probe lower = {}, upper = {};
};

namespace detail {
using counts::nb::Int;
using counts::nb::Rat;
using exact::Word;
constexpr Word one = UINT64_C(0x3ff0000000000000);

// For c = p/q strictly between zero and one, compare the empirical
// mean times -log(1-c) with c/(1-c). Never round the count total.
inline int compare(const Int& total, std::size_t n, Word w, Probe& witness) {
  const Rat c = counts::detail::cut(w);
  const Int p = numerator(c), q = denominator(c), tail = q-p;
  const Int weight = total*tail;
  const Rat arg(q,tail);
  for (unsigned bits = 96; bits <= 3072; bits *= 2) {
    auto b = counts::nb::log_bounds(arg,bits);
    // Include one unit of slack on each side for independent replay.
    --b.lo;
    ++b.hi;
    const Int scaled = (n*p) << bits;
    const int sign = (weight*b.lo > scaled) - (weight*b.hi < scaled);
    if (sign) {
      witness = {bits,std::move(b)};
      return sign;
    }
  }
  return 0;  // Inconclusive. Never infer equality from overlap.
}
}  // namespace detail

inline Fit fit(cppunivariate::basic_span<std::int64_t> xs) {
  if (xs.empty()) return {{Status::Invalid}};
  counts::nb::Int total = 0;
  for (auto x : xs) {
    if (x <= 0) return {{Status::Invalid}};
    total += x;
  }
  if (total == xs.size()) return {{Status::Unattained}};

  // Seed with 2^-64 to skip tiny cuts. Even if this word wins we
  // explicitly check its lower midpoint before reporting success.
  exact::Word lo = exact::Word(1023-64) << 52, hi = detail::one;
  Probe lower, upper;
  while (lo < hi) {
    const auto mid = lo+(hi-lo)/2;
    Probe z;
    const int s = detail::compare(total,xs.size(),mid,z);
    if (s > 0) {
      lo = mid+1;
      lower = std::move(z);
    } else if (s < 0) {
      hi = mid;
      upper = std::move(z);
    } else return {{Status::Unresolved}};
  }
  if (!lower.bits && detail::compare(total,xs.size(),lo-1,lower) != 1)
    return {{Status::Unresolved}};
  double value;
  std::memcpy(&value,&lo,sizeof value);
  return {{Status::Certified,std::array<double,1>{value},lo != detail::one},
          std::move(lower),std::move(upper)};
}
}  // namespace certified64::lgser
