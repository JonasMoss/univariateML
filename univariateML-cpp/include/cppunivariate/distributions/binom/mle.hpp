// Binomial MLE.
//
// If `size_or_nan` is finite, treat it as a user-supplied total-trials
// value: size is fixed and prob is the closed-form mean(x)/size; the
// caller's responsibility to validate size >= max(x).
//
// Otherwise (size_or_nan is NaN) auto-fit with a bracketed integer profile
// search. Status
// enum surfaces SizeTooSmall, Underdispersed, IterationFailure, and
// InvalidInput for empty or negative samples and invalid held values.

#pragma once
#include "../../core/outcome.hpp"
#include "../../core/maximizer_set.hpp"
#include "../../core/work_budget.hpp"
#include "../../core/discrete_stop.hpp"
#include "../../core/precision.hpp"

#include "../../core/span.hpp"
#include "dpqr.hpp"
#include "../../special/special.hpp"

#include <algorithm>
#include <array>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <map>
#include <numeric>
#include <string>
#include <vector>

namespace cppunivariate {

enum class BinomStatus {
  Ok = 0,
  SizeTooSmall,
  Underdispersed,
  IterationFailure,
  InvalidInput
};

struct BinomResult {
  double size;
  double prob;
  double logLik;
  int iterations;
  BinomStatus status;
  StopDetail stop_detail{};

  bool unique = true;
  bool evaluation_failure = false;
  MaximizerSet maximizers{};
  bool singleton_proved = false;
  bool certified = true;
};

inline double binom_lchoose(double n, double k) {
  return cppunivariate::special::lgamma(n + 1.0) - cppunivariate::special::lgamma(k + 1.0) -
         cppunivariate::special::lgamma(n - k + 1.0);
}

namespace binom_detail {
// For a positive constant x, the adjacent ratio crosses one at p*(n+1)=x.
// FMA checks equality of the represented p times the exact integer n+1.
inline double constant_tie_size(int x, double p, double limit) {
  if (x <= 0 || !(p > 0 && p < 1)) return NAN;
  const double crossing = std::round(x / p);
  if (crossing > x && crossing <= limit && std::fma(p, crossing, -double(x)) == 0)
    return crossing - 1;
  return NAN;
}

enum class AdjacentSign { Negative, Zero, Positive, Unresolved };

// The checked products give an ordering for small samples even when
// the logarithms round to a tie. Digits are little-endian in base 2^32.
struct AdjacentProduct {
  std::array<std::uint32_t, 8> digits{{1}};

  bool multiply(std::uint64_t factor) {
    const auto old = digits;
    digits.fill(0);
    for (std::size_t shift = 0; factor != 0; ++shift, factor >>= 32) {
      const auto digit = static_cast<std::uint32_t>(factor);
      if (digit == 0) continue;
      std::uint64_t carry = 0;
      for (std::size_t i = 0; i + shift < digits.size(); ++i) {
        const std::uint64_t word = std::uint64_t(old[i]) * digit + digits[i + shift] + carry;
        digits[i + shift] = static_cast<std::uint32_t>(word);
        carry = word >> 32;
      }
      if (carry != 0 || (shift != 0 && old.back() != 0)) return false;
    }
    return true;
  }
};

inline AdjacentSign adjacent_product_sign(ispan x, std::uint64_t t, std::uint64_t complement,
                                          std::uint64_t denominator, std::int64_t& budget) {
  AdjacentProduct numerator, divisor;
  const auto common = std::gcd(t, denominator);
  denominator /= common;
  for (int v : x) {
    if (budget == 0) return AdjacentSign::Unresolved;
    --budget;
    if (!numerator.multiply(t / common) || !numerator.multiply(complement) ||
        !divisor.multiply(t - v) || !divisor.multiply(denominator))
      return AdjacentSign::Unresolved;
  }
  for (std::size_t i = numerator.digits.size(); i > 0; --i) {
    if (numerator.digits[i - 1] != divisor.digits[i - 1])
      return numerator.digits[i - 1] < divisor.digits[i - 1] ?
          AdjacentSign::Negative : AdjacentSign::Positive;
  }
  return AdjacentSign::Zero;
}

// Equality requires q*t to be an integer, since its nth power is the
// integer product of (t-x_i). Cancel its n copies against those factors.
inline bool adjacent_products_equal(ispan x, std::uint64_t t, std::uint64_t scaled_q,
                                    std::int64_t budget) {
  if (x.size() > static_cast<std::size_t>(budget)) return false;
  budget -= static_cast<std::int64_t>(x.size());
  std::vector<std::uint64_t> factors;
  factors.reserve(x.size());
  for (int v : x) factors.push_back(t - v);
  std::size_t first = 0;
  for (std::size_t i = 0; i < x.size(); ++i) {
    auto remaining = scaled_q;
    for (std::size_t j = first; j < factors.size() && remaining != 1; ++j) {
      if (budget == 0) return false;
      --budget;
      const auto g = std::gcd(factors[j], remaining);
      factors[j] /= g;
      remaining /= g;
      if (j == first && factors[j] == 1) ++first;
    }
    if (remaining != 1) return false;
  }
  return std::all_of(factors.begin() + first, factors.end(), [](auto v) { return v == 1; });
}

inline AdjacentSign held_adjacent_sign(ispan x, double k, double p, bool constant,
                                       std::int64_t budget) {
  if (k > maxset_count) return AdjacentSign::Unresolved;
  const double next = k + 1;
  if (constant) {
    const double difference = std::fma(-p, next, x[0]);
    if (difference == 0) return AdjacentSign::Zero;
    return difference < 0 ? AdjacentSign::Negative : AdjacentSign::Positive;
  }

  // p = odd / 2^shift exactly, including subnormals. Its complement has
  // the same reduced denominator. Never obtain that complement by 1-p.
  int exponent;
  const double fraction = std::frexp(p, &exponent);
  auto odd = static_cast<std::uint64_t>(std::ldexp(fraction, 53));
  int shift = 53 - exponent;
  while (odd % 2 == 0) {
    odd /= 2;
    --shift;
  }
  const auto t = static_cast<std::uint64_t>(next);
  if (shift < 64) {
    const std::uint64_t denominator = std::uint64_t{1} << shift;
    const auto complement = denominator - odd;
    const auto sign = adjacent_product_sign(x, t, complement, denominator, budget);
    if (sign != AdjacentSign::Unresolved) return sign;
    if (t % denominator == 0 &&
        adjacent_products_equal(x, t, complement * (t / denominator), budget))
      return AdjacentSign::Zero;
  }

  // t-x_i is an exact integer. Sum nonnegative log terms with
  // compensation, then compare to the magnitude of n*log(1-p).
  double sum = 0, correction = 0;
  for (int v : x) {
    const double term = std::log1p(v / (next - v)) - correction;
    const double updated = sum + term;
    correction = (updated - sum) - term;
    sum = updated;
  }
  const double loss = -static_cast<double>(x.size()) * std::log1p(-p);
  const double margin = 32 * std::numeric_limits<double>::epsilon() * std::max(sum, loss);
  if (sum - loss < -margin) return AdjacentSign::Negative;
  if (sum - loss > margin) return AdjacentSign::Positive;
  return AdjacentSign::Unresolved;
}

inline BinomResult held_size_tie(double lower, double p, int iterations) {
  BinomResult result{lower, p, 0, iterations, BinomStatus::Ok};
  result.unique = false;
  result.maximizers.dimension = 2;
  const std::array<Point, 2> points{{{{{lower, p}}, {}}, {{{lower + 1, p}}, {}}}};
  if (result.maximizers.add_points({points.data(), points.size()}) != MaxsetStatus::Ok)
    result.status = BinomStatus::IterationFailure;
  return result;
}

// Poisson-normalized profile: entropy gain minus the falling-factorial
// loss. Both terms decrease with size. Error allowances are documented in
// dev/research/evaluations/2026-11-29-binom-scan-report.md.
inline constexpr ExtendedReal scan_eps =
    std::max(std::numeric_limits<ExtendedReal>::epsilon(), ExtendedReal(0x1p-78));

struct ScanHeight {
  ExtendedReal value = 0;
  ExtendedReal error = 0;

  ExtendedReal lower() const { return value - error; }
  ExtendedReal upper() const { return value + error; }
};

inline ExtendedReal log_series(ExtendedReal r) {
  const ExtendedReal square = r * r;
  ExtendedReal sum = 0;
  for (int j = 23; j >= 0; --j) sum = 1 / ExtendedReal(2*j + 1) + square * sum;
  return 2 * r * sum;
}

// Compute -log(q), with t=1-q supplied separately to preserve small t.
inline ExtendedReal falling_log(ExtendedReal t, ExtendedReal q) {
  if (t <= 0.5) return log_series(t / (2 - t));
  int exponent;
  const ExtendedReal fraction = std::frexp(q, &exponent);
  constexpr ExtendedReal log_two = CPPUNIV_EXTENDED_LITERAL(
      0.693147180559945309417232121458176568, 0.693147180559945309417232121458176568L);
  return log_series((1 - fraction) / (1 + fraction)) - exponent * log_two;
}

inline ScanHeight entropy_remainder(ExtendedReal t, ExtendedReal q) {
  if (t <= 0.0625) {
    // h(t)=sum_{j>=2} t^j/[j(j-1)]. The relative omitted tail is below 2^-69.
    ExtendedReal sum = 0;
    for (int j = 18; j >= 2; --j) sum = 1 / ExtendedReal(j*(j - 1)) + t * sum;
    const ExtendedReal value = t * t * sum;
    return {value, value * (128 * scan_eps + std::ldexp(ExtendedReal(1), -69))};
  }
  const ExtendedReal loss = q * falling_log(t, q);
  return {t - loss, 128 * scan_eps * (t + loss)};
}

// Stirling correction to log(z!), for z >= 16. The first omitted term
// bounds the truncation error in absolute value.
inline ScanHeight stirling_correction(ExtendedReal z) {
  const ExtendedReal r = 1 / z, s = r * r;
  const ExtendedReal value = r * (1 / ExtendedReal(12) + s * (-1 / ExtendedReal(360) +
      s * (1 / ExtendedReal(1260) + s * (-1 / ExtendedReal(1680) + s / 1188))));
  const ExtendedReal remainder = (691 / ExtendedReal(360360)) * r * s*s*s*s*s;
  return {value, 128 * scan_eps * r + 2 * remainder};
}

inline ScanHeight falling_loss(ExtendedReal size, int count) {
  int start = 1;
  ScanHeight loss;
  if (count > 16) {
    const int k = static_cast<int>(std::min(ExtendedReal(count), size - 16));
    const ExtendedReal t = k / size, q = (size - k) / size;
    const auto h = entropy_remainder(t, q);
    const auto at_size = stirling_correction(size), at_end = stirling_correction(size - k);
    const ExtendedReal main = size * h.value;
    const ExtendedReal half_log = falling_log(t, q) / 2;
    loss.value = main - half_log - at_size.value + at_end.value;
    loss.error = size * h.error + at_size.error + at_end.error +
        128 * scan_eps * (std::abs(main) + half_log + at_size.value + at_end.value);
    start = k;
  }
  ExtendedReal extra = 0;
  for (int j = start; j < count; ++j)
    extra += falling_log(j / size, (size - j) / size);
  loss.error += 128 * scan_eps * (std::abs(loss.value) + extra);
  loss.value = std::max(ExtendedReal(0), loss.value + extra);
  return loss;
}

inline bool equal_profile(ispan values, ispan counts, std::uint64_t n, std::uint64_t sum,
                          std::uint64_t a, std::uint64_t b, std::int64_t& budget) {
  if (a > UINT64_MAX / n || b > UINT64_MAX / n) return false;
  const auto total_a = n*a, total_b = n*b;
  AdjacentProduct left, right;
  const auto multiply = [&](AdjacentProduct& product, std::uint64_t base, std::uint64_t power) {
    if (base == 1) return true;
    for (std::uint64_t j = 0; j < power; ++j) {
      if (budget == 0) return false;
      --budget;
      if (!product.multiply(base)) return false;
    }
    return true;
  };
  // The factors S^S and each x_i! cancel. Reduce the two failure
  // probabilities separately, then compare the resulting cross-products.
  const auto ga = std::gcd(total_a, sum), gb = std::gcd(total_b, sum);
  const auto size_gcd = std::gcd(a, b);
  if (!multiply(left, b / size_gcd, sum) || !multiply(right, a / size_gcd, sum) ||
      !multiply(left, (total_a - sum) / ga, total_a - sum) ||
      !multiply(right, total_a / ga, total_a - sum) ||
      !multiply(left, total_b / gb, total_b - sum) ||
      !multiply(right, (total_b - sum) / gb, total_b - sum)) return false;
  for (std::size_t i = 0; i < values.size(); ++i) {
    for (int j = 0; j < values[i]; ++j) {
      const auto g = std::gcd(a - j, b - j);
      if (budget == 0) return false;
      --budget;
      if (!multiply(left, (a - j) / g, counts[i]) ||
          !multiply(right, (b - j) / g, counts[i])) return false;
    }
  }
  return left.digits == right.digits;
}

struct ProfileScan {
  std::uint64_t size;
  MaximizerSet ties{};
  bool complete = false;
  std::int64_t evaluations = 0;
};

inline ProfileScan scan_profile(ispan values, ispan counts, std::uint64_t n,
                                std::uint64_t sum, std::uint64_t candidate,
                                std::int64_t budget) {
  ProfileScan scan{candidate};
  const auto entropy = [&](ExtendedReal size) {
    const ExtendedReal total = ExtendedReal(n) * size;
    const ExtendedReal p = ExtendedReal(sum) / total;
    const ExtendedReal q = std::fma(ExtendedReal(n), size, -ExtendedReal(sum)) / total;
    auto h = entropy_remainder(p, q);
    h.value *= total;
    h.error = h.error * total + 16 * scan_eps * std::abs(h.value);
    return h;
  };
  const auto loss = [&](ExtendedReal size) {
    ScanHeight result;
    for (std::size_t i = 0; i < values.size(); ++i) {
      const auto term = falling_loss(size, values[i]);
      result.value += counts[i] * term.value;
      result.error += counts[i] * term.error;
    }
    const ExtendedReal accumulation = 8 * scan_eps * (values.size() + 2);
    result.error = (1 + accumulation) * result.error + accumulation * std::abs(result.value);
    return result;
  };
  const auto bound = [&](std::uint64_t a, std::uint64_t b) {
    --budget;
    ++scan.evaluations;
    const auto gain = entropy(a), penalty = loss(b);
    return ScanHeight{gain.value - penalty.value, 2 * (gain.error + penalty.error) +
        16 * scan_eps * (std::abs(gain.value) + std::abs(penalty.value))};
  };
  if (budget == 0) return scan;
  auto best = bound(candidate, candidate);
  if (!(best.lower() > 0)) return scan;
  // The factor two safely rounds the cutoff upward for n*mean^2/best.lower().
  const auto cutoff = std::ceil(2 * ExtendedReal(sum) * sum / n / best.lower());
  if (!(cutoff <= maxset_count)) return scan;
  const auto high = std::max(candidate, static_cast<std::uint64_t>(cutoff));
  const auto low = static_cast<std::uint64_t>(values[values.size() - 1]);

  struct Range { std::uint64_t a, b; };
  std::array<Range, 64> pending{};
  std::size_t used = 0;
  if (candidate > low) pending[used++] = {low, candidate - 1};
  if (candidate < high) pending[used++] = {candidate + 1, high};
  ExtendedReal unresolved = -std::numeric_limits<ExtendedReal>::infinity();
  scan.ties.dimension = 2;
  const auto add_tie = [&](std::uint64_t k) {
    const double size = static_cast<double>(k);
    Point point{{{size, static_cast<double>(sum) / static_cast<double>(n) / size}}, {}};
    return scan.ties.add_points({&point, 1}) == MaxsetStatus::Ok;
  };
  bool tied = false;
  while (used != 0 && budget != 0) {
    const auto range = pending[--used];
    const auto height = bound(range.a, range.b);
    if (height.upper() < best.lower()) continue;
    if (range.a != range.b) {
      const auto mid = range.a + (range.b - range.a) / 2;
      pending[used++] = {mid + 1, range.b};
      pending[used++] = {range.a, mid};
    } else if (height.lower() > best.upper()) {
      scan.size = range.a;
      best = height;
      tied = false;
      scan.ties = {};
      scan.ties.dimension = 2;
    } else if (equal_profile(values, counts, n, sum, scan.size, range.a, budget)) {
      if ((!tied && !add_tie(scan.size)) || !add_tie(range.a)) return scan;
      tied = true;
    } else {
      unresolved = std::max(unresolved, height.upper());
    }
  }
  scan.complete = used == 0 && unresolved < best.lower();
  return scan;
}

// The Poisson limit holds iff mean <= population variance, that is
// delta = n S + S^2 - n Q <= 0 with S = sum x, Q = sum x^2 (integers; equality
// selects the limit). The binary64 ratio x_bar / var_pop misdecides exact ties
// (158/3 = 158/3 gives 1.0000000000000002) and near-ties for large samples, so
// the decision is made in unsigned 128-bit integers. With 0 <= x_i < 2^31 and
// n < 2^32: S < 2^63, nS < 2^95, S^2 < 2^126, nQ < 2^126, nS + S^2 < 2^127,
// so nothing overflows. Where the integer test cannot apply (a compiler
// without __int128, or n >= 2^32 observations) the binary64 ratio is kept;
// that path is not exact.
inline bool poisson_face(ispan x, double x_bar, double var_pop) {
#if defined(__SIZEOF_INT128__)
  if (static_cast<unsigned long long>(x.size()) < (1ULL << 32)) {
    using u128 = unsigned __int128;
    u128 sum = 0, squares = 0;
    for (int v : x) {
      const u128 value = static_cast<unsigned>(v);
      sum += value;
      squares += value * value;
    }
    const u128 n = static_cast<u128>(x.size());
    return n * sum + sum * sum <= n * squares;
  }
#endif
  return x_bar / var_pop <= 1.0;
}
}  // namespace binom_detail

inline BinomResult binom_mle(ispan x, double size_or_nan, double tol=1e-10,
                             int maxit=100, double held_prob = std::numeric_limits<double>::quiet_NaN()) {
  maxit = static_cast<int>(solver_budget(maxit));
  auto stopped = [&]() -> BinomResult {
  constexpr double kNaN = std::numeric_limits<double>::quiet_NaN();
  const std::size_t n = x.size();
  if (n == 0) return {0.0, 0.0, kNaN, 0, BinomStatus::InvalidInput};

  for (int v : x) if (v < 0)
    return {kNaN,kNaN,kNaN,0,BinomStatus::InvalidInput};
  if (!std::isnan(size_or_nan) &&
      !(std::isfinite(size_or_nan) && size_or_nan >= 0 && size_or_nan == std::floor(size_or_nan)))
    return {kNaN,kNaN,kNaN,0,BinomStatus::InvalidInput};

  double sum_x = 0.0, sum_x_sq = 0.0;
  int max_x = x[0];
  for (auto v : x) {
    sum_x += static_cast<double>(v);
    sum_x_sq += static_cast<double>(v) * static_cast<double>(v);
    if (v > max_x) max_x = v;
  }
  const double dn = static_cast<double>(n);
  const double x_bar = sum_x / dn;
  // Two-pass (deviations-from-mean) form, not sum_x_sq/dn - x_bar*x_bar:
  // the naive one-pass formula cancels catastrophically whenever the
  // dispersion gap x_bar - var_pop is small relative to x_bar*x_bar,
  // which is exactly the regime that produces a large free-size MLE
  // (see the "huge optimal size" test below). Getting the gap's sign
  // right is what the Underdispersed escape depends on.
  double var_pop = 0.0;
  for (auto v : x) {
    const double d = static_cast<double>(v) - x_bar;
    var_pop += d * d;
  }
  var_pop /= dn;

  if (!std::isnan(held_prob)) {
    const auto bad = [&]() { return BinomResult{kNaN,kNaN,kNaN,0,BinomStatus::InvalidInput}; };
    if (!(held_prob>=0 && held_prob<=1) || !std::isfinite(held_prob) || maxit<1 || !(tol>0) || !std::isfinite(tol)) return bad();
    for (int v:x) if (v<0) return bad();
    double size=size_or_nan;
    bool singleton_proved=std::isfinite(size) || held_prob==1;
    bool certified = true;
    int iterations=0;
    if (!std::isnan(size) && (!std::isfinite(size) || size<max_x || size!=std::floor(size))) return bad();
    if (std::isnan(size)) {
      if (held_prob==0) { if (max_x>0) return bad(); size=0; }
      else if (held_prob==1) { if (var_pop!=0) return bad(); size=max_x; }
      else {
        const bool constant = std::all_of(x.begin(),x.end(),[&](int v){return v==max_x;});
        if (constant) {
          const double tied = binom_detail::constant_tie_size(max_x, held_prob, 9007199254740992.);
          if (std::isfinite(tied)) return binom_detail::held_size_tie(tied, held_prob, 0);
        }
        // Adjacent log likelihood ratio decreases strictly in integer size.
        const auto delta=[&](double k) {
          double d=dn*std::log1p(-held_prob);
          for (int v:x) d-=std::log1p(-v/(k+1));
          return d;
        };
        double lo=max_x,hi=std::max(1.,lo);
        // When k+1 >= max(x)/p each term of the adjacent likelihood
        // ratio is nonpositive. Pad this ceiling by tol and verify its
        // computed sign before using it as an integer bracket endpoint.
        const double limit=4503599627370496.;
        const double tail=std::min(limit,std::ceil((max_x/held_prob)*(1+tol)));
        while (delta(hi)>0) {
          if (++iterations>=maxit || hi>=4503599627370496.) return BinomResult{kNaN,kNaN,kNaN,iterations,BinomStatus::IterationFailure};
          hi=hi<tail ? std::min(2*hi,tail) : 2*hi;
        }
        while (lo<hi) {
          if (++iterations>=maxit) return BinomResult{kNaN,kNaN,kNaN,iterations,BinomStatus::IterationFailure};
          const double mid=std::floor(lo+(hi-lo)/2);
          if (delta(mid)>0) lo=mid+1; else hi=mid;
        }
        size=lo;
        // A one-step repair reuses the sign that moves the candidate.
        const auto budget = certificate_budget(maxit) / 3;
        const auto sign = [&](double k) {
          return binom_detail::held_adjacent_sign(x, k, held_prob, constant, budget);
        };
        const auto incoming = [&]() {
          return size == max_x ? binom_detail::AdjacentSign::Positive : sign(size - 1);
        };
        auto left = incoming();
        auto right = sign(size);
        const bool refuted = left == binom_detail::AdjacentSign::Negative ||
            right == binom_detail::AdjacentSign::Positive;
        if (refuted) {
          if (left == binom_detail::AdjacentSign::Negative) {
            --size;
            right = left;
            left = incoming();
          } else {
            ++size;
            left = right;
            right = sign(size);
          }
        }
        if (left == binom_detail::AdjacentSign::Zero || right == binom_detail::AdjacentSign::Zero)
          return binom_detail::held_size_tie(
              left == binom_detail::AdjacentSign::Zero ? size - 1 : size, held_prob, iterations);
        singleton_proved = left == binom_detail::AdjacentSign::Positive &&
            right == binom_detail::AdjacentSign::Negative;
        if (refuted && !singleton_proved)
          return {kNaN,kNaN,kNaN,iterations,BinomStatus::IterationFailure};
        certified = singleton_proved;
      }
    }
    double ll=0;
    for (int v:x) {
      if ((held_prob==0 && v!=0) || (held_prob==1 && v!=size)) return bad();
      ll+=binom_lchoose(size,v);
      if (v>0) ll+=v*std::log(held_prob);
      if (size>v) ll+=(size-v)*std::log1p(-held_prob);
    }
    BinomResult result{size,held_prob,ll,iterations,BinomStatus::Ok};
    result.singleton_proved=singleton_proved;
    result.certified = certified;
    return result;
  }

  // Build sorted unique values + counts (replaces arma::unique + match).
  std::map<int, int> count_map;
  for (auto v : x) ++count_map[v];
  std::vector<int> uniq;
  std::vector<int> counts;
  uniq.reserve(count_map.size());
  counts.reserve(count_map.size());
  for (const auto &kv : count_map) {
    uniq.push_back(kv.first);
    counts.push_back(kv.second);
  }

  auto log_likelihood = [&](double size) {
    // Continuous extension x*log(x) = 0 at x = 0.
    if (x_bar == 0.0 || size == x_bar) return 0.0;
    if (static_cast<double>(max_x) / size < 1e-5) {
      // Poisson-scale form of the exact binomial likelihood. Expand only
      // sum_{j=0}^{x-1} log(1-j/size), with error O(x (x/size)^4).
      double ll = 0.0;
      for (std::size_t i = 0; i < uniq.size(); ++i) {
        const double k = static_cast<double>(uniq[i]);
        const double q = (k - 1.0) / size;
        const double correction = -0.5 * k * q -
            k * q * ((2.0 * k - 1.0) / size) / 12.0 -
            k * k / size * q * q / 12.0;
        ll += counts[i] * (k * std::log(x_bar) - std::lgamma(k + 1.0) +
                          (size - k) * std::log1p(-x_bar / size) + correction);
      }
      return ll;
    }
    // On double-width long double, the lgamma differences below can lose
    // many digits. For moderate counts sum the exact falling-factorial
    // correction after combining k*log(size) with k*log(p).
    if (std::numeric_limits<CPPUNIV_EXTENDED_REAL>::digits <=
            std::numeric_limits<double>::digits && max_x <= 100000) {
      double ll = 0.0;
      const double p = x_bar / size;
      std::vector<double> correction(static_cast<std::size_t>(max_x) + 1, 0.0);
      for (int j = 1; j <= max_x; ++j)
        correction[static_cast<std::size_t>(j)] = correction[static_cast<std::size_t>(j - 1)] +
            std::log1p(-(j - 1) / size);
      for (std::size_t i = 0; i < uniq.size(); ++i) {
        const int k = uniq[i];
        ll += counts[i] * (k * std::log(x_bar) - std::lgamma(k + 1.0) +
                           correction[static_cast<std::size_t>(k)] +
                           (size - k) * std::log1p(-p));
      }
      return ll;
    }
    // Long double throughout: this branch runs whenever max_x/size >=
    // 1e-5, i.e. size/max_x <= 1e5, and CPPUNIV_EXTENDED_REAL's ~19-digit lgamma
    // difference loses only about log10(size/max_x) <~ 5 digits there --
    // negligible. (Verified against an mpmath oracle: matches to >=10
    // significant digits at size/max_x up to 1e5; the double-precision
    // form this replaced was off by ~1e-3 in logLik at size ~3e7,
    // max_x ~1e4 -- exactly the regime the free-size search above now
    // reaches once its cap is gone.) Two further stability points:
    // - the "entropy" term uses p = x_bar/size directly, not
    //   (size - x_bar) via subtraction -- the same cancellation this
    //   file's `increment` comment above explains for the search itself
    //   applies verbatim to the old `size_m_x * log(size_m_x) -
    //   size * log(size)` form;
    // - lchoose uses std::lgammal (CPPUNIV_EXTENDED_REAL), matching the precedent
    //   of calling std:: math functions directly already used in the
    //   Poisson-scale branch above, not cppunivariate::special::lgamma
    //   (double-only, and out of scope to change here).
    const CPPUNIV_EXTENDED_REAL sizeL = size, x_barL = x_bar, pL = x_barL / sizeL;
    CPPUNIV_EXTENDED_REAL val = static_cast<CPPUNIV_EXTENDED_REAL>(dn) * x_barL * std::log(pL) +
                       static_cast<CPPUNIV_EXTENDED_REAL>(dn) * (sizeL - x_barL) * std::log1p(-pL);
    for (std::size_t i = 0; i < uniq.size(); ++i) {
      const CPPUNIV_EXTENDED_REAL k = static_cast<CPPUNIV_EXTENDED_REAL>(uniq[i]);
      val += static_cast<CPPUNIV_EXTENDED_REAL>(counts[i]) *
             (std::lgamma(sizeL + CPPUNIV_EXTENDED_LITERAL(1.0,1.0L)) - std::lgamma(k + CPPUNIV_EXTENDED_LITERAL(1.0,1.0L)) - std::lgamma(sizeL - k + CPPUNIV_EXTENDED_LITERAL(1.0,1.0L)));
    }
    return static_cast<double>(val);
  };

  // User-supplied size.
  if (std::isfinite(size_or_nan)) {
    if (size_or_nan < static_cast<double>(max_x)) {
      return {kNaN, kNaN, kNaN, 0, BinomStatus::SizeTooSmall};
    }
    const double prob = size_or_nan == 0.0 ? 0.0 : x_bar / size_or_nan;
    return {size_or_nan, prob, log_likelihood(size_or_nan), 0,
            BinomStatus::Ok};
  }

  // All-zero data: size is not identifiable; choose size=0, prob=0.
  if (x_bar == 0.0) return {0.0, 0.0, 0.0, 0, BinomStatus::Ok};

  if (uniq.size() == 1) {
    BinomResult result{static_cast<double>(max_x),1.0,0.0,0,BinomStatus::Ok};
    result.singleton_proved=true;
    return result;
  }

  if (binom_detail::poisson_face(x, x_bar, var_pop)) {
    return {kNaN, kNaN, kNaN, 0, BinomStatus::Underdispersed};
  }

  // Doubling and bisection propose a size from the adjacent profile
  // increment. The global claim comes from scan_profile, since the single
  // crossing used by the search remains unproved (Wang 1995, §5.3).
  //
  // The naive log1p rearrangement of the "entropy" part of the increment
  // (literally -m*log1p(1/z)+(z+1-m)*log1p(-m/(z+1))-(z-m)*log1p(-m/z))
  // cancels catastrophically once z grows past roughly max_x/eps: each of
  // its three terms is O(z) while the sum is the O(1/z^2) increment
  // itself, so CPPUNIV_EXTENDED_REAL's ~19 digits run out by z ~ 1e7-1e8 for
  // typical data (verified against an independent mpmath oracle at
  // dps=60: for a sample engineered to have its true maximizer near
  // 3.3e7, the naive form's sign flips 5e6 early, at 2.8e7). The fix uses
  // the exact identity g(y+1)-g(y) = log(y+1) + y*log1p(1/y) for
  // g(w)=w*log(w) (applied to y=z-m and y=z) to remove the first level of
  // cancellation, and then phi(w) := w*log1p(1/w) - 1 = sum_{j>=1}
  // (-1)^j/((j+1)*w^j) -- a directly convergent series, no subtraction
  // of near-equal O(1) numbers -- to remove the second level. Both
  // halves are then differences of independently-accurate small
  // quantities, not of large near-equal ones, and the formula tracks the
  // mpmath oracle to its last representable CPPUNIV_EXTENDED_REAL digit at every
  // scale tested, including sizes beyond 1e12 (see test.cpp/test.R).
  auto phi = [](CPPUNIV_EXTENDED_REAL w) {
    if (w < CPPUNIV_EXTENDED_LITERAL(1000.0,1000.0L)) return w*std::log1p(CPPUNIV_EXTENDED_LITERAL(1.0,1.0L)/w) - CPPUNIV_EXTENDED_LITERAL(1.0,1.0L);
    CPPUNIV_EXTENDED_REAL term = -CPPUNIV_EXTENDED_LITERAL(1.0,1.0L)/(CPPUNIV_EXTENDED_LITERAL(2.0,2.0L)*w), sum = term;
    for (int j = 1; j <= 40; ++j) {
      term *= -(static_cast<CPPUNIV_EXTENDED_REAL>(j+1)/(j+2))/w;
      sum += term;
      if (std::fabs(term) < std::fabs(sum)*CPPUNIV_EXTENDED_LITERAL(1e-25,1e-25L)) break;
    }
    return sum;
  };
  auto increment = [&](CPPUNIV_EXTENDED_REAL k) {
    const CPPUNIV_EXTENDED_REAL z=k, m=static_cast<CPPUNIV_EXTENDED_REAL>(sum_x)/n;
    CPPUNIV_EXTENDED_REAL d=0;
    for (std::size_t i=0;i<uniq.size();++i)
      d+=static_cast<CPPUNIV_EXTENDED_REAL>(counts[i])*std::log1p(
        static_cast<CPPUNIV_EXTENDED_REAL>(uniq[i])/(z+1-uniq[i]));
    d+=static_cast<CPPUNIV_EXTENDED_REAL>(n)*(std::log1p(-m/(z+1)) + phi(z-m) - phi(z));
    return d;
  };
  CPPUNIV_EXTENDED_REAL lo=max_x, hi=lo;
  int iterations=0;
  while(increment(hi)>0) {
    if (++iterations>=maxit || !std::isfinite(hi)) return {kNaN,kNaN,kNaN,iterations,BinomStatus::IterationFailure};
    lo=hi+1;
    hi=hi*2;
  }
  while(hi>lo) {
    if (++iterations>=maxit) return {kNaN,kNaN,kNaN,iterations,BinomStatus::IterationFailure};
    CPPUNIV_EXTENDED_REAL mid=lo+std::floor((hi-lo)/CPPUNIV_EXTENDED_LITERAL(2.0,2.0L));
    if (mid<lo) mid=lo;           // resolution guard at extreme magnitudes
    if (mid>=hi) mid=hi-1;        // guarantees progress every iteration
    if(increment(mid)>0) lo=mid+1; else hi=mid;
  }
  double best_size=static_cast<double>(hi);
  bool singleton_proved = false, certified = false;
  MaximizerSet ties;
  if (hi <= maxset_count && sum_x <= maxset_count && n <= std::numeric_limits<int>::max() &&
      std::numeric_limits<ExtendedReal>::is_iec559) {
    const auto scan = binom_detail::scan_profile(
        {uniq.data(), uniq.size()}, {counts.data(), counts.size()},
        n, static_cast<std::uint64_t>(sum_x), static_cast<std::uint64_t>(hi),
        certificate_budget(maxit));
    if (!scan.complete && scan.size != hi)
      return {kNaN,kNaN,kNaN,iterations,BinomStatus::IterationFailure};
    if (scan.complete) {
      best_size = static_cast<double>(scan.size);
      ties = scan.ties;
      certified = true;
      singleton_proved = ties.size == 0;
    }
  }
  BinomResult result{best_size,x_bar/best_size,log_likelihood(best_size),iterations,BinomStatus::Ok};
  result.certified = certified;
  result.singleton_proved=singleton_proved;
  result.unique = ties.size == 0;
  result.maximizers = ties;
  return result;

  }();
  if(stopped.status==BinomStatus::Underdispersed) {
    double m=0;for(int v:x)m+=v;m/=x.size();double ll=0;
    for(int v:x)ll+=v*std::log(m)-m-special::lgamma(v+1.);
    stopped.stop_detail=discrete_face(StopModel::Pois,{m},ll);
  }
  if(stopped.status==BinomStatus::Ok) {
    // Held size gives strict binomial concavity for positive size.
    if (size_or_nan>0) stopped.singleton_proved=true;
    double ll=0,correction=0;
    for(int v:x) {
      const double value=distributions::dbinom(v,stopped.size,stopped.prob,true)-correction;
      const double next=ll+value;correction=(next-ll)-value;ll=next;
    }
    // Preserve an already accurate ordinary likelihood payload. Only a
    // discrepancy beyond summation roundoff needs the public-PMF correction.
    const double roundoff=128*std::numeric_limits<double>::epsilon()*std::max(1.,std::abs(ll));
    if(!std::isnan(held_prob) || !std::isfinite(stopped.logLik) ||
        std::abs(ll-stopped.logLik)>roundoff)stopped.logLik=ll;
    if(!std::isfinite(ll) || !std::isfinite(stopped.size)) {stopped.status=BinomStatus::IterationFailure;stopped.evaluation_failure=true;}
  }
  if(stopped.status==BinomStatus::Ok && !x.empty() &&
     std::all_of(x.begin(),x.end(),[](int v){return v==0;})) {
    const bool fs=!std::isnan(size_or_nan),fp=!std::isnan(held_prob);
    stopped.unique=(fs || fp) && !((!fs && held_prob==0) || (!fp && size_or_nan==0));
    stopped.singleton_proved=stopped.unique;
    if (!stopped.unique) {
      auto& set = stopped.maximizers;
      set.dimension = 2;
      Box zero_size, zero_prob;
      zero_size.axes[0] = fixed(0, true);
      zero_size.axes[1] = interval(0, 1, true, true);
      zero_prob.axes[0] = interval(0, maxset_inf, true, false, true);
      zero_prob.axes[1] = fixed(0);
      std::array<std::optional<double>, maxset_dim> holds{};
      if (fs) holds[0] = size_or_nan;
      if (fp) holds[1] = held_prob;
      if (set.add_box(zero_size) != MaxsetStatus::Ok ||
          set.add_box(zero_prob) != MaxsetStatus::Ok || set.slice(holds) != MaxsetStatus::Ok)
        stopped.status = BinomStatus::IterationFailure;
    }
  }
  return stopped;
}

}  // namespace cppunivariate

namespace cppunivariate {
inline FitOutcome outcome(const BinomResult& r) {
  switch(r.status) {
    case BinomStatus::Ok: return !r.unique ? FitOutcome::estimate(true, false) :
        (r.singleton_proved ? FitOutcome::singleton(true) : FitOutcome::unknown_cardinality(r.certified));
    case BinomStatus::SizeTooSmall: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case BinomStatus::Underdispersed: return FitOutcome::limit(true);
    case BinomStatus::IterationFailure: return FitOutcome::failure(r.evaluation_failure?OutcomeReason::Evaluation:OutcomeReason::NoConvergence);
    case BinomStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
  }
  return {};
}
} // namespace cppunivariate
