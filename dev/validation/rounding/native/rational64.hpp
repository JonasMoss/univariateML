// Exact rational cut pilots. See rational64.md for the cleared formulas.
#pragma once
#include "exact64.hpp"
#include <vector>

namespace certified64 {
enum class StudentLaw { Ordinary, Standardized, Half };

namespace rational {
static_assert(std::numeric_limits<int>::digits>=31, "32-bit exponent required");
// After clearing denominators we need only signed dyadic +, -, *.
// The magnitude is a little-endian integer times 2^(32 * low).
// Sign 2 denotes an exhausted budget, never a numeric comparison.
struct Number {
  static constexpr int limit = 4096;
  static constexpr int exhausted = 2;
  int sign = 0;
  int low = 0;
  std::vector<std::uint32_t> limb;

  explicit Number(std::uint64_t x=0) {
    if (x) {
      sign = 1;
      limb.push_back(std::uint32_t(x));
      if (x>>32) limb.push_back(std::uint32_t(x>>32));
    }
  }

  static Number failed() {
    Number z;
    z.sign = exhausted;
    return z;
  }

  void trim() {
    while (!limb.empty() && !limb.back()) limb.pop_back();
    if (limb.empty()) {
      sign = low = 0;
      return;
    }
    int skip = 0;
    while (!limb[skip]) ++skip;
    low += skip;
    limb.erase(limb.begin(),limb.begin()+skip);
  }

  int high() const { return low+int(limb.size()); }
  std::uint64_t at(int i) const {
    return i<low || i>=high() ? 0 : limb[i-low];
  }
};

inline Number operator*(const Number& a, const Number& b) {
  if (a.sign==Number::exhausted || b.sign==Number::exhausted)
    return Number::failed();
  if (!a.sign || !b.sign) return Number{};
  const auto size = a.limb.size()+b.limb.size();
  if (size>Number::limit) return Number::failed();
  Number z;
  z.low = a.low+b.low;
  z.sign = a.sign*b.sign;
  z.limb.resize(size);
  for (std::size_t i=0; i<a.limb.size(); ++i) {
    if (!a.limb[i]) continue;
    std::uint64_t carry = 0;
    for (std::size_t j=0; j<b.limb.size(); ++j) {
      // (B-1)^2 + 2(B-1) = B^2-1, B = 2^32.
      carry += std::uint64_t(a.limb[i])*b.limb[j]+z.limb[i+j];
      z.limb[i+j] = std::uint32_t(carry);
      carry >>= 32;
    }
    z.limb[i+b.limb.size()] = std::uint32_t(carry);
  }
  z.trim();
  return z;
}

inline Number operator+(const Number& a, const Number& b) {
  if (a.sign==Number::exhausted || b.sign==Number::exhausted)
    return Number::failed();
  if (!a.sign) return b;
  if (!b.sign) return a;
  Number z;
  z.low = std::min(a.low,b.low);
  const int high = std::max(a.high(),b.high());
  if (high-z.low>=Number::limit) return Number::failed();
  z.sign = a.sign;
  if (a.sign!=b.sign) {
    int k = high-1;
    while (k>=z.low && a.at(k)==b.at(k)) --k;
    if (k<z.low) return Number{};
    if (a.at(k)<b.at(k)) return b+a;
  }
  std::uint64_t carry = 0;
  for (int i=z.low; i<high; ++i) {
    if (a.sign==b.sign) {
      carry += a.at(i)+b.at(i);
      z.limb.push_back(std::uint32_t(carry));
      carry >>= 32;
    } else {
      const auto sub = b.at(i)+carry;
      z.limb.push_back(std::uint32_t(a.at(i)-sub));
      carry = a.at(i)<sub;
    }
  }
  if (carry) z.limb.push_back(1);
  z.trim();
  return z;
}

inline Number operator-(const Number& a, Number b) {
  if (b.sign==Number::exhausted) return b;
  b.sign = -b.sign;
  return a+b;
}

inline Number pow2(int e) {
  const int shift = (e%32+32)%32;
  Number z(std::uint64_t(1)<<shift);
  z.low = (e-shift)/32;
  return z;
}

inline Number value(double x) {
  const auto d = exact::unpack(exact::bits(x));
  Number z = Number(d.mantissa)*pow2(int(d.shift)-1074);
  if (std::signbit(x)) z.sign = -z.sign;
  return z;
}

// Reuse the exact search, including parity and the overflow sentinel.
// An exhausted comparison invalidates the entire search.
template<class Compare>
inline Result<1> search(Compare compare) {
  bool failed = false;
  auto result = exact::nearest([&](const exact::UInt& cut) {
    if (failed) return 0;
    Number z;
    z.sign = 1;
    for (auto w : cut.word) {
      z.limb.push_back(std::uint32_t(w));
      z.limb.push_back(std::uint32_t(w>>32));
    }
    z.trim();
    const int sign = compare(z*pow2(-1075)).sign;
    failed = sign==Number::exhausted;
    return failed ? 0 : sign;
  });
  if (failed) return {Status::Unresolved};
  return exact::positive(result);
}

constexpr std::size_t max_n = 128;
}  // namespace rational

// Half laws require x >= center. Set nu=1 for either Cauchy law.
[[nodiscard]] inline Result<1> student_scale(cppunivariate::span x, double center,
    double nu, StudentLaw law=StudentLaw::Ordinary) {
  if (!supported_environment()) return {Status::Unresolved};
  if (!exact::valid(x) || !std::isfinite(center) || !std::isfinite(nu) || nu<=0 ||
      (law==StudentLaw::Standardized && nu<=2) ||
      (law!=StudentLaw::Ordinary && law!=StudentLaw::Half && law!=StudentLaw::Standardized))
    return {Status::Invalid};
  std::size_t k = 0;
  for (double v : x) {
    if (law==StudentLaw::Half && v<center) return {Status::Invalid};
    k += v==center;
  }
  const auto df = rational::value(nu);
  const auto exponent = df*rational::Number(x.size()-k)-rational::Number(k);
  if (exponent.sign<0) return {Status::Unbounded};
  if (!exponent.sign) return {Status::Unattained};
  if (x.size()>rational::max_n) return {Status::Unresolved};
  const auto B = law==StudentLaw::Standardized ? df-rational::Number(2) : df;
  std::vector<rational::Number> squares;
  const auto mu = rational::value(center);
  for (double v : x) {
    if (v==center) continue;
    const auto d = rational::value(v)-mu;
    squares.push_back(d*d);
  }
  return rational::search([&](const rational::Number& c) {
    const auto z = B*c*c;
    rational::Number p, q(1);
    for (const auto& r : squares) {
      const auto den = z+r;
      p = p*den + q*r;
      q = q*den;
    }
    return (df+rational::Number(1))*p-rational::Number(x.size())*q;
  });
}

// Free threshold at the minimum, then free scale with fixed nu.
[[nodiscard]] inline Result<2> half_student(cppunivariate::span x, double nu) {
  if (!supported_environment()) return {Status::Unresolved};
  if (!exact::valid(x)) return {Status::Invalid};
  const double mu = *std::min_element(x.begin(),x.end());
  const auto s = student_scale(x,mu,nu,StudentLaw::Half);
  if (!s.coefficients) return {s.status};
  return {s.status,std::array<double,2>{mu==0 ? 0. : mu,(*s.coefficients)[0]},s.in_domain};
}

// Joint Birnbaum–Saunders. Public order is shape, scale.
[[nodiscard]] inline Result<2> fatigue(cppunivariate::span x, double threshold=0.) {
  if (!supported_environment()) return {Status::Unresolved};
  if (!exact::valid(x) || !std::isfinite(threshold)) return {Status::Invalid};
  const auto range = std::minmax_element(x.begin(),x.end());
  if (*range.first<=threshold) return {Status::Invalid};
  if (*range.first==*range.second) return {Status::Unbounded};
  if (x.size()>rational::max_n) return {Status::Unresolved};

  std::vector<rational::Number> t;
  const auto mu = rational::value(threshold);
  const rational::Number n(x.size()), one(1), two(2);
  rational::Number T(1), S, total;
  for (double v : x) {
    const auto y = rational::value(v)-mu;
    t.push_back(y);
    total = total+y;
    S = S*y+T;
    T = T*y;
  }
  const auto N = n*T, K = total*T;  // H=N/S and AH=K/S
  const auto beta = rational::search([&](const rational::Number& b) {
    rational::Number p, q(1);
    for (const auto& y : t) {
      p = p*(y+b)+q;
      q = q*(y+b);
    }
    return (S*b*b-two*N*b+K)*p + n*(N-S*b)*q;
  });
  if (!beta.coefficients) return {beta.status};

  const auto half = rational::pow2(-1);
  const auto alpha = rational::search([&](const rational::Number& c) {
    const auto r = T*c*c;
    const auto M = N+n*r*half;
    const auto E = M*M-K*S;
    if (E.sign<0) return one;
    rational::Number a, b, j(1);
    for (const auto& y : t) {
      const auto z = S*y*y+two*M*y+K;
      a = a*z+y*j;
      b = b*z+j;
      j = j*z;
    }
    const auto u = r*(M*a+K*b-n*j*half);
    const auto w = r*a-j;
    return u*u-E*w*w;
  });
  if (!alpha.coefficients) return {alpha.status};
  return {Status::Certified,std::array<double,2>{(*alpha.coefficients)[0],(*beta.coefficients)[0]},
          alpha.in_domain && beta.in_domain};
}
}  // namespace certified64
