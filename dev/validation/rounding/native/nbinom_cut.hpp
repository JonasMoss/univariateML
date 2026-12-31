// Research verifier for joint negative binomial fits. See count64.md.
#pragma once
#include <boost/multiprecision/cpp_int.hpp>
#include <cstddef>
#include <optional>
#include <vector>

namespace certified64::counts::nb {
typedef boost::multiprecision::cpp_int Int;
typedef boost::multiprecision::cpp_rational Rat;

struct Bounds { Int lo, hi; };

// Integer enclosure for 2^bits log(p/q), 1 <= p/q <= 2.
// Odd powers of z = (p-q)/(p+q) are rounded down. The error stays
// below two grid units since every step contracts by at least 1/9.
inline Bounds reduced_log(const Int& p, const Int& q, unsigned bits) {
  if (p == q) return {0, 0};
  const Int a = p-q, b = p+q, aa = a*a, bb = b*b;
  Int power = (a << bits)/b, lo = 0, hi = 0;
  for (unsigned j = 1; power != 0; j += 2) {
    lo += power/j;
    hi += (power + j + 1)/j;
    power = (power*aa)/bb;
  }
  // The omitted sum before doubling is below 2/(1-1/9).
  return {2*lo, 2*(hi+3)};
}

inline Bounds log_bounds(const Rat& x, unsigned bits) {
  const Int p = numerator(x), q = denominator(x);
  unsigned e = boost::multiprecision::msb(p) - boost::multiprecision::msb(q);
  if (p < (q << e)) --e;
  Bounds result = reduced_log(p, q << e, bits);
  if (e) {
    const Bounds two = reduced_log(2, 1, bits);
    result.lo += e*two.lo;
    result.hi += e*two.hi;
  }
  return result;
}

// Sum the exact score's reciprocal terms with a balanced product tree.
// Only a sign is needed, so retain the common denominator unreduced.
struct Ratio { Int num, den; };

inline Ratio harmonic(const std::vector<std::size_t>& tail, const Int& p, const Int& q,
                      std::size_t begin, std::size_t end) {
  if (end-begin == 1) return {tail[begin]*q, p + begin*q};
  const auto mid = (begin+end)/2;
  const auto a = harmonic(tail, p, q, begin, mid);
  const auto b = harmonic(tail, p, q, mid, end);
  return {a.num*b.den + b.num*a.den, a.den*b.den};
}

struct LogWork { unsigned bits = 0, retries = 0; };

// tail[j] counts observations > j and is nonempty on the interior branch.
inline std::optional<int> size_sign(const std::vector<std::size_t>& tail,
                                    std::size_t n, const Rat& mean, const Rat& cut,
                                    LogWork* work = nullptr) {
  if (cut <= 0) return 1;
  const Ratio sum = harmonic(tail, numerator(cut), denominator(cut), 0, tail.size());
  const Rat x = 1 + mean/cut;
  const Int weight = n*sum.den;
  for (unsigned bits = 96; bits <= 3072; bits *= 2) {
    if (work) {
      if (bits > work->bits) work->bits = bits;
      if (bits > 96) ++work->retries;
    }
    const Bounds log = log_bounds(x, bits);
    const Int scaled = sum.num << bits;
    if (scaled > weight*log.hi) return 1;
    if (scaled < weight*log.lo) return -1;
  }
  return std::nullopt;
}
}  // namespace certified64::counts::nb
