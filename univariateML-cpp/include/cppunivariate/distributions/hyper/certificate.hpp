// Likelihood comparisons for the integer urn model. The search never uses
// an approximate sign when its enclosure contains zero.
#pragma once

#include <algorithm>
#include <array>
#include <cmath>
#include <cstdint>
#include <limits>
#include <map>
#include <numeric>
#include <tuple>
#include <vector>

namespace cppunivariate {
namespace hyper_cert {

constexpr std::uint64_t max_count = 9007199254740991;
constexpr int work_limit = 10000000; // no iterlim on hyper's integer fit
constexpr int undecided = 2;

struct Bounds {
  double lo = 0, hi = 0;
};

inline double down(double x) { return std::nextafter(x, -INFINITY); }
inline double up(double x) { return std::nextafter(x, INFINITY); }
inline Bounds exact(double x) { return {x, x}; }
inline Bounds add(Bounds a, Bounds b) { return {down(a.lo + b.lo), up(a.hi + b.hi)}; }
inline Bounds sub(Bounds a, Bounds b) { return {down(a.lo - b.hi), up(a.hi - b.lo)}; }
inline Bounds scale(Bounds a, double b) { return {down(a.lo * b), up(a.hi * b)}; } // b >= 0
inline Bounds product(Bounds a, Bounds b) { // nonnegative operands
  return {down(a.lo * b.lo), up(a.hi * b.hi)};
}
inline Bounds ratio(Bounds a, Bounds b) { // nonnegative numerator, positive denominator
  return {down(a.lo / b.hi), up(a.hi / b.lo)};
}
inline int order(Bounds a, Bounds b) {
  if (a.lo > b.hi) return 1;
  if (a.hi < b.lo) return -1;
  return undecided;
}

// Sum the positive atanh series at y=(z-1)/(z+1), 1 <= z <= 2.
// The omitted tail is at most 2*(1/3)^49/(49*(1-1/9)).
inline double log_series(double y) {
  const double yy = y * y;
  double series = 0;
  for (int j = 23; j >= 0; --j) series = 1.0 / (2 * j + 1) + yy * series;
  return 2 * y * series;
}

inline Bounds log_point(double z) {
  if (z == 1) return {};
  const double ln2 = 0x1.62e42fefa39efp-1;
  int exponent;
  const double fraction = 2 * std::frexp(z, &exponent);
  const double main = (exponent - 1) * ln2;
  const double part = log_series((fraction - 1) / (fraction + 1));
  const double value = main + part;
  const double error = 128 * std::numeric_limits<double>::epsilon() *
      (std::abs(main) + part) + 0x1p-77;
  return {down(value - error), up(value + error)};
}

inline Bounds log_bounds(Bounds z) {
  return {log_point(z.lo).lo, log_point(z.hi).hi};
}

struct Sample {
  std::vector<std::uint64_t> value, frequency;
  std::uint64_t n = 0, total = 0;
  bool exact_total = true;
  Sample(const std::vector<double>& values, const std::vector<double>& counts, double count)
      : value(values.begin(), values.end()), frequency(counts.begin(), counts.end()),
        n(static_cast<std::uint64_t>(count)) {
    for (std::size_t j = 0; j < value.size(); ++j) {
      if (value[j] && frequency[j] > (max_count - total) / value[j]) {
        exact_total = false;
        break;
      }
      total += value[j] * frequency[j];
    }
  }
};

struct Urn {
  std::uint64_t N = 0, m = 0, k = 0;
  bool operator<(const Urn& b) const { return std::tie(m, N, k) < std::tie(b.m, b.N, b.k); }
};

inline bool compatible(Urn u, std::uint64_t lo, std::uint64_t hi) {
  return hi <= std::min(u.m, u.k) && std::max(u.m, u.k) <= u.N &&
      u.m + u.k <= u.N + lo;
}

// Symmetry and sampling the omitted draws give the shortest falling factors.
inline bool short_draw(Urn& u) {
  if (u.k > u.m) std::swap(u.k, u.m);
  if (u.k <= u.N - u.m) return false;
  std::swap(u.k, u.m);
  u.k = u.N - u.k;
  return true;
}

template <typename Factor>
inline void mass_factors(Urn u, std::uint64_t observed, bool ordinary,
                         const Factor& factor) {
  const auto failures = u.N - u.m;
  const auto choices = ordinary ? std::min(observed, u.k - observed) : observed;
  for (std::uint64_t i = 0; i < choices; ++i)
    factor(u.k - i, ordinary ? i + 1 : 1);
  for (std::uint64_t i = 0; i < observed; ++i)
    factor(u.m - i, u.N - i);
  for (std::uint64_t i = observed; i < u.k; ++i)
    factor(failures - (i - observed), u.N - i);
}

// A height is an ordinary log likelihood on a held-population grid, or
// includes the common sum log(x!) when compared to a face.
// At an overlap the same height can be compared as a product of integers.
enum class Kind { Urn, Binomial, Poisson };
struct Height {
  Kind kind = Kind::Urn;
  Urn urn;
  Bounds log;
};

struct SliceEvidence {
  std::uint64_t profiled_through = 0;
  std::uint64_t below_face_through = 0;
  std::uint64_t tail_start = 0;
  bool earlier_below_face = false;
  Height prefix_face, tail_target;
};

struct Product {
  std::vector<std::uint32_t> digits{1};

  bool multiply(std::uint64_t v, int& work) {
    if (v == 1) return true;
    if (digits.size() > static_cast<std::size_t>((work_limit - work) / 2)) return false;
    work += 2 * static_cast<int>(digits.size());
    constexpr std::uint64_t mask = 0xffffffff;
    const std::uint64_t lo = v & mask, hi = v >> 32;
    std::uint64_t carry = 0, previous = 0;
    for (auto& digit : digits) {
      const auto original = digit;
      const auto a = lo * original + (carry & mask);
      const auto b = hi * previous + (a & mask);
      digit = static_cast<std::uint32_t>(b);
      carry = (carry >> 32) + (a >> 32) + (b >> 32);
      previous = original;
    }
    carry += hi * previous;
    digits.push_back(static_cast<std::uint32_t>(carry));
    if (carry >> 32) digits.push_back(static_cast<std::uint32_t>(carry >> 32));
    if (digits.back() == 0) digits.pop_back();
    return true;
  }

  int compare(const Product& b) const {
    if (digits.size() != b.digits.size()) return digits.size() < b.digits.size() ? -1 : 1;
    for (std::size_t i = digits.size(); i-- > 0;)
      if (digits[i] != b.digits[i]) return digits[i] < b.digits[i] ? -1 : 1;
    return 0;
  }
};

struct Scan {
  const Sample& x;
  int work = 0, adjacent_evaluations = 0;
  std::vector<Bounds> logs = std::vector<Bounds>(1024);
  std::vector<Urn> winners;
  Height best;
  bool have_best = false;
  bool capacity = false;
  bool exhausted = false;
  const bool ordinary;

  explicit Scan(const Sample& sample, bool ordinary_likelihood = false)
      : x(sample), ordinary(ordinary_likelihood) {}

  bool charge(std::uint64_t cost = 1) {
    if (cost > static_cast<std::uint64_t>(work_limit - work)) {
      work = work_limit;
      exhausted = true;
      return false;
    }
    work += static_cast<int>(cost);
    return true;
  }

  Bounds log_integer(std::uint64_t v) {
    if (v == 1) return {};
    if (v >= logs.size()) return log_point(static_cast<double>(v));
    auto& entry = logs[v];
    if (entry.hi == 0) entry = log_point(static_cast<double>(v));
    return entry;
  }

  // Only comparisons to a face need the observation factorial shift.
  template <typename Factor>
  bool urn_factors(Urn u, const Factor& factor) {
    const bool complement = short_draw(u);
    const bool shift = complement && !ordinary;
    for (std::size_t j = 0; j < x.value.size(); ++j) {
      const auto v = x.value[j];
      const auto w = x.frequency[j];
      if (!charge(u.k * 4 + (shift ? v : 0))) return false;
      mass_factors(u, complement ? u.m - v : v, ordinary || complement,
                   [&](std::uint64_t a, std::uint64_t b) { factor(a, b, w); });
      if (shift)
        for (std::uint64_t i = 2; i <= v; ++i) factor(i, 1, w);
    }
    return true;
  }

  template <typename Factor>
  bool face_factors(std::uint64_t s, const Factor& factor) {
    if (!x.exact_total || !x.n || s > max_count / x.n) return false;
    const auto q = x.n * s;
    const auto g = std::gcd(q, x.total);
    factor(x.total / g, x.total, 1);
    factor((q - x.total) / g, q - x.total, 1);
    factor(q / g, q, -1);
    for (std::size_t j = 0; j < x.value.size(); ++j) {
      if (!charge(x.value[j])) return false;
      for (std::uint64_t i = 0; i < x.value[j]; ++i) factor(s - i, x.frequency[j], 1);
    }
    return true;
  }

  bool height(Height& h) {
    const auto sum = [&](std::uint64_t base, std::uint64_t power, int side) {
      const auto term = scale(log_integer(base), static_cast<double>(power));
      h.log = side > 0 ? add(h.log, term) : sub(h.log, term);
    };
    if (h.kind == Kind::Urn) {
      return urn_factors(h.urn, [&](std::uint64_t a, std::uint64_t b, std::uint64_t power) {
        if (b == 1) sum(a, power, 1);
        else if (a != b) h.log = add(h.log, scale(log_fraction(a, b), static_cast<double>(power)));
      });
    }
    const auto size = h.urn.k;
    if (!x.exact_total || size > max_count / x.n) return false;
    const auto trials = size * x.n;
    const auto factor_ratio = [&](std::uint64_t count) {
      return scale(log_fraction(count, trials), static_cast<double>(count));
    };
    h.log = add(factor_ratio(x.total), factor_ratio(trials - x.total));
    for (std::size_t j = 0; j < x.value.size(); ++j) {
      if (!charge(x.value[j])) return false;
      for (std::uint64_t i = 0; i < x.value[j]; ++i)
        sum(size - i, x.frequency[j], 1);
    }
    return true;
  }

  template <typename Factors>
  int exact_sign(const Factors& factors) {
    std::map<std::uint64_t, std::int64_t> powers;
    bool valid = true;
    const auto collect = [&](std::uint64_t v, std::uint64_t power, int side) {
      if (v == 1 || !power || !valid) return;
      if (v == 0 || power > max_count) { valid = false; return; }
      const auto delta = side * static_cast<std::int64_t>(power);
      auto& count = powers[v];
      if (std::abs(count) > INT64_MAX - std::abs(delta)) { valid = false; return; }
      count += delta;
    };
    if (!factors(collect) || !valid) return undecided;
    std::int64_t common_power = 0;
    for (const auto& item : powers) common_power = std::gcd(common_power, item.second);
    if (!common_power) return 0;
    Product left, right;
    for (const auto& item : powers) {
      auto& result = item.second > 0 ? left : right;
      for (std::int64_t j = 0; j < std::abs(item.second) / common_power; ++j)
        if (!result.multiply(item.first, work)) {
          exhausted = true;
          return undecided;
        }
    }
    return left.compare(right);
  }

  int compare(const Height& a, const Height& b) {
    const int sign = order(a.log, b.log);
    if (sign != undecided || a.kind == Kind::Poisson || b.kind == Kind::Poisson) return sign;
    return exact_sign([&](const auto& factor) {
      const auto emit = [&](const Height& h, int direction) {
        const auto signed_factor = [&](std::uint64_t base, std::uint64_t power, int side) {
          factor(base, power, direction * side);
        };
        if (h.kind == Kind::Binomial) return face_factors(h.urn.k, signed_factor);
        return urn_factors(h.urn, [&](std::uint64_t a, std::uint64_t b, std::uint64_t power) {
          const auto g = std::gcd(a, b);
          signed_factor(a / g, power, 1);
          signed_factor(b / g, power, -1);
        });
      };
      return emit(a, 1) && emit(b, -1);
    });
  }

  Bounds log_fraction(std::uint64_t a, std::uint64_t b) {
    if (a == b) return {};
    const auto difference = a > b ? a - b : b - a;
    if (difference <= std::min(a, b)) {
      const double y = static_cast<double>(difference) / static_cast<double>(a + b);
      const double value = a > b ? log_series(y) : -log_series(y);
      const double error = std::abs(value) * (128 * std::numeric_limits<double>::epsilon() +
          0x1p-75);
      return {down(value - error), up(value + error)};
    }
    return log_bounds(ratio(exact(static_cast<double>(a)), exact(static_cast<double>(b))));
  }

  int adjacent(Urn u, bool population) {
    ++adjacent_evaluations;
    if (!charge(x.value.size())) return undecided;
    const auto factors = [&](const auto& pair) {
      for (std::size_t j = 0; j < x.value.size(); ++j) {
        const auto v = x.value[j];
        const auto failure = u.N - u.m;
        if (population) {
          pair(u.N - u.k, u.N, x.frequency[j]);
          pair(failure, failure - (u.k - v), x.frequency[j]);
        } else {
          pair(u.m, u.m - v, x.frequency[j]);
          pair(failure + 1 - (u.k - v), failure + 1, x.frequency[j]);
        }
      }
    };
    Bounds log;
    factors([&](std::uint64_t a, std::uint64_t b, std::uint64_t power) {
      if (a != b) log = add(log, scale(log_fraction(a, b),
                                       static_cast<double>(power)));
    });
    const int sign = order(log, {});
    if (sign != undecided) return sign;
    return exact_sign([&](const auto& factor) {
      factors([&](std::uint64_t a, std::uint64_t b, std::uint64_t power) {
        const auto g = std::gcd(a, b);
        factor(a / g, power, 1);
        factor(b / g, power, -1);
      });
      return true;
    });
  }

  // The search uses the first nonpositive adjacent ratio, including equality.
  bool peak(Urn& u, bool population, std::uint64_t lo, std::uint64_t hi,
            bool& tied) {
    const auto upper = hi;
    while (lo < hi) {
      const auto mid = lo + (hi - lo + 1) / 2;
      if (population) u.N = mid; else u.m = mid;
      const int sign = adjacent(u, population);
      if (sign == undecided) return false;
      if (sign > 0) lo = mid; else hi = mid - 1;
    }
    if (population) u.N = lo; else u.m = lo;
    tied = false;
    if (lo == upper) return true;
    auto next = u;
    if (population) ++next.N; else ++next.m;
    const int sign = adjacent(next, population);
    if (sign == undecided) return false;
    tied = sign == 0;
    return true;
  }

  bool consider(Urn u) {
    Height current{Kind::Urn, u, {}};
    if (!height(current)) return false;
    const int sign = have_best ? compare(current, best) : 1;
    if (sign == undecided) return false;
    if (sign < 0) return true;
    if (sign > 0) {
      best = current;
      have_best = true;
      winners.clear();
      capacity = false;
    }
    if (winners.size() < 12) winners.push_back(u);
    else capacity = true;
    return true;
  }

  bool profile(std::uint64_t N, std::uint64_t s, bool canonical) {
    if (!charge()) return false;
    const auto lo = canonical ? s : x.value.back();
    const auto hi = N - s + x.value.front();
    Urn u{N, lo, s};
    bool tied;
    if (!peak(u, false, lo, hi, tied) || !consider(u)) return false;
    if (tied) { ++u.m; return consider(u); }
    return true;
  }

  Height poisson() {
    const auto mu = ratio(exact(static_cast<double>(x.total)), exact(static_cast<double>(x.n)));
    const double total = static_cast<double>(x.total);
    return {Kind::Poisson, {}, sub(scale(log_bounds(mu), total), exact(total))};
  }
};

struct Tail {
  Bounds first;
  double remainder;
};

inline Tail population_tail(const Sample& x, std::uint64_t s) {
  const auto trials = x.n * s; // checked by the face evaluation
  const double h = static_cast<double>(x.n), size = static_cast<double>(s);
  const auto p = ratio(exact(static_cast<double>(x.total)), exact(static_cast<double>(trials)));
  const auto q = ratio(exact(static_cast<double>(trials - x.total)), exact(static_cast<double>(trials)));
  const auto pairs = [](double n) {
    return n < 2 ? Bounds{} : scale(product(exact(n), exact(n - 1)), 0.5);
  };
  Bounds first = scale(pairs(size), h);
  for (std::size_t j = 0; j < x.value.size(); ++j) {
    const double v = static_cast<double>(x.value[j]);
    const double w = static_cast<double>(x.frequency[j]);
    if (v >= 2) first = sub(first, scale(ratio(pairs(v), p), w));
    if (size - v >= 2) first = sub(first, scale(ratio(pairs(size - v), q), w));
  }
  // h/2 times sum of the squared denominator offsets.
  const auto twice_minus_one = sub(scale(exact(size), 2), exact(1));
  const auto squares = ratio(product(pairs(size), twice_minus_one), exact(3));
  return {first, scale(squares, h / 2).hi};
}

inline bool past_slice(const Height& face, const Height& target, const Tail& tail,
                       std::uint64_t N) {
  const double n = static_cast<double>(N), s = static_cast<double>(face.urn.k);
  if (n <= s) return false;
  const double remainder = up(tail.remainder / (n - s + 1));
  const double correction = up(tail.first.hi + remainder);
  if (correction < 0 && target.kind == Kind::Binomial && target.urn.k == face.urn.k)
    return true;
  // If the correction is negative, its supremum over the open tail is zero.
  return up(face.log.hi + up(std::max(0., correction) / n)) < target.log.lo;
}

inline bool slice(Scan& scan, const Height& face, const Height& other, bool canonical,
                  SliceEvidence& evidence) {
  const auto& x = scan.x;
  const auto s = face.urn.k;
  const Tail tail = population_tail(x, s);
  int comparison = undecided;
  if (scan.have_best) comparison = scan.compare(scan.best, other);
  if (comparison == -1) {
    evidence.earlier_below_face = true;
    evidence.prefix_face = other;
  }
  std::uint64_t N = s + (canonical ? s : x.value.back()) - x.value.front();
  while (N <= max_count) {
    const Height& target = comparison == 1 ? scan.best : other;
    if (scan.have_best && past_slice(face, target, tail, N)) {
      evidence.tail_start = N;
      evidence.tail_target = target;
      return true;
    }
    if (!scan.profile(N, s, canonical)) return false;
    evidence.profiled_through = N;
    // Once a finite urn is above the face, improvements are monotone.
    if (comparison != 1) comparison = scan.compare(scan.best, other);
    if (comparison == -1) {
      evidence.below_face_through = N;
      evidence.prefix_face = other;
    }
    if (comparison == undecided && scan.work == work_limit) return false;
    ++N;
  }
  return false;
}

inline bool slice(Scan& scan, const Height& face, const Height& other, bool canonical) {
  SliceEvidence evidence;
  return slice(scan, face, other, canonical, evidence);
}

// The all-free large-design bound applies at every population when both
// designs are at least s, because N is itself at least s.
inline bool past_designs(const Sample& x, const Height& poisson, const Height& target,
                         std::uint64_t s) {
  const auto M = x.value.back();
  if (s <= M) return false;
  const auto correction = log_bounds(ratio(exact(static_cast<double>(s)),
                                           exact(static_cast<double>(s - M))));
  return add(poisson.log, scale(scale(correction, static_cast<double>(x.total)), 3)).hi <
      target.log.lo;
}

// An empirical binomial histogram attains the saturated height on its
// face. A finite urn of that size has a strictly smaller variance at the
// same mean, and any other smaller design cannot have that support.
inline bool binomial_histogram(Scan& scan) {
  const auto& x = scan.x;
  const auto size = x.value.back();
  if (size < 2 || x.value.front() != 0 || x.value.size() != size + 1 ||
      size > max_count / x.n) return false;
  const auto failure = size * x.n - x.total;
  for (std::uint64_t j = 0; j < size; ++j) {
    if (!scan.charge() || scan.exact_sign([&](const auto& factor) {
      factor(x.frequency[j + 1], 1, 1);
      factor(j + 1, 1, 1);
      factor(failure, 1, 1);
      factor(x.frequency[j], 1, -1);
      factor(size - j, 1, -1);
      factor(x.total, 1, -1);
      return true;
    }) != 0) return false;
  }
  return true;
}

struct Corner {
  std::uint64_t size = 0;
  bool equidispersed = false;
};

// At and above Poisson dispersion, the signed growing-corner expansion
// supplies an alternative to finding a strict finite witness first.
inline Corner growing_corner(const Sample& x) {
  if (!x.exact_total || !x.total || !x.n) return {};
  const auto M = x.value.back();
  const double max = static_cast<double>(M), n = static_cast<double>(x.n);
  const auto mu = ratio(exact(static_cast<double>(x.total)), exact(n));
  Bounds f2;
  std::uint64_t integer_f2 = 0;
  bool valid_f2 = true;
  for (std::size_t j = 0; j < x.value.size(); ++j) {
    const auto v = x.value[j], freq = x.frequency[j];
    if (v < 2) continue;
    const double vd = static_cast<double>(v);
    f2 = add(f2, scale(product(exact(vd), exact(vd - 1)), static_cast<double>(freq)));
    if (valid_f2 && freq <= (UINT64_MAX - integer_f2) / v / (v - 1))
      integer_f2 += freq * v * (v - 1);
    else valid_f2 = false;
  }
  const auto mu_squared = product(mu, mu);
  const auto delta = sub(ratio(f2, exact(n)), mu_squared);
  // For s >= 8M the normalized Poisson envelope excludes rates r >= 4mu.
  const double U = std::max(1., up(4 * mu.hi));
  double threshold = std::max(8 * max, up(4 * U));
  bool equidispersed = false;
  if (delta.lo > 0) {
    // Bounding the quadratic and cubic by (3/8+mu)r^2 w^2 when rw <= 1/2
    // gives a sharper strict-dispersion cutoff than a constant U^4 bound.
    const double multiplier = up(1 + up(mu_squared.hi / delta.lo));
    threshold = std::max(threshold, up(up(4 * up(0.375 + mu.hi)) * multiplier));
  } else if (valid_f2 && integer_f2 <= UINT64_MAX / x.n &&
             x.total <= UINT64_MAX / x.total &&
             integer_f2 * x.n == x.total * x.total) {
    // The normalized quadratic coefficient is stationary at r = mu.
    // See the round 2 report for the resulting uniform cubic allowance.
    equidispersed = true;
    threshold = std::max(threshold, up(48 * up(U * up(0.5 + mu.hi))));
  } else return {};
  // At least one face is computed for every retained design, at cost >= M.
  if (!(threshold < std::min(static_cast<double>(max_count),
                             max + static_cast<double>(work_limit) / max)))
    return {0, equidispersed};
  return {static_cast<std::uint64_t>(threshold) + 1, equidispersed};
}

inline std::uint64_t poisson_corner(const Sample& x) {
  return growing_corner(x).size;
}

// If a single retained slice needs more work than the entire ledger can
// spend against Poisson, use the exploratory fit without starting the scan.
inline bool equidispersion_preflight(Scan& scan, std::uint64_t corner, const Height& poisson) {
  if (!corner) return false;
  const auto s = corner - 1;
  Height face{Kind::Binomial, {0, 0, s}, {}};
  if (!scan.height(face)) return false;
  // In a compatible canonical urn m <= N-s+min(x), so even
  // complementing the larger design uses at least s-min(x) draws.
  const auto cost = 4 * (s - scan.x.value.front()) * scan.x.value.size();
  const auto population = 2 * s + 1 + (work_limit - scan.work) / cost;
  return past_slice(face, poisson, population_tail(scan.x, s), population);
}

} // namespace hyper_cert
} // namespace cppunivariate
