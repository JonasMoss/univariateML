// Fixed-width dyadic targets. See exact64.md for intermediate bounds.
#pragma once
#include "certification64.hpp"
#include "result64.hpp"
#include "cppunivariate/core/fixed_uint.hpp"
#include "cppunivariate/core/span.hpp"
#include <algorithm>

namespace certified64::exact {
static_assert(sizeof(std::size_t)<=8, "sample count must fit in 64 bits");
typedef cppunivariate::fixed_uint::Magnitude<72> UInt;
typedef std::uint64_t Word;

inline UInt integer(Word v, unsigned shift=0) {
  UInt out;
  out.deposit(v,shift);
  return out;
}

inline UInt shifted(const UInt& v, unsigned shift) {
  UInt out;
  for (unsigned i=0; i<v.word.size(); ++i)
    if (v.word[i]) out.deposit(v.word[i],64*i+shift);
  return out;
}

inline UInt plus(UInt a, const UInt& b) {
  for (unsigned i=0; i<b.word.size(); ++i) a.add(i,b.word[i]);
  return a;
}

inline Word bits(double v) {
  Word w;
  std::memcpy(&w,&v,sizeof w);
  return w;
}

struct Dyadic {
  Word mantissa;
  unsigned shift;
};

// Magnitude on the grid 2^-1074. Input is a finite binary64 word.
inline Dyadic unpack(Word w) {
  const unsigned e = (w>>52)&2047;
  const Word fraction = w & ((Word(1)<<52)-1);
  return {fraction + (e ? Word(1)<<52 : 0), e ? e-1 : 0};
}

struct Sum {
  UInt positive, negative;

  void add(double v, bool subtract=false) {
    const auto d = unpack(bits(v));
    (std::signbit(v)!=subtract ? negative : positive).deposit(d.mantissa,d.shift);
  }

  void product(double a, double b, bool subtract=false) {
    const auto x = unpack(bits(a)), y = unpack(bits(b));
    auto& dest = ((std::signbit(a)!=std::signbit(b))!=subtract) ? negative : positive;
    const auto parts = cppunivariate::fixed_uint::product(x.mantissa,y.mantissa);
    dest.deposit(parts[0],x.shift+y.shift);
    dest.deposit(parts[1],x.shift+y.shift+64);
  }

  bool below_zero() const { return compare(positive,negative)<0; }
  UInt magnitude() const {
    return below_zero() ? difference(negative,positive) : difference(positive,negative);
  }
};

// For lower word w, its upper midpoint is (2*mantissa+1)*2^(shift-1075).
// This includes the midpoint from +0 and the finite/infinite transition.
template<class Compare>
inline Result<1> nearest(Compare compare_cut, bool negative=false) {
  Word lo=0, hi=UINT64_C(0x7ff0000000000000);
  while (lo<hi) {
    const Word w = lo+(hi-lo)/2;
    const auto d = unpack(w);
    const int sign = compare_cut(integer(2*d.mantissa+1,d.shift));
    if (sign>0 || (sign==0 && (w&1))) lo=w+1;
    else hi=w;
  }
  if (lo==UINT64_C(0x7ff0000000000000)) return {Status::OutOfRange};
  if (negative) lo |= Word(1)<<63;
  double value;
  std::memcpy(&value,&lo,sizeof value);
  return {Status::Certified, std::array<double,1>{value}};
}

// numerator/denominator in units of 2^-scale, or its positive square root.
inline Result<1> ratio(const UInt& numerator, const UInt& denominator,
                       unsigned scale=0, bool root=false, bool negative=false) {
  const UInt lhs = shifted(numerator,(root ? 2150 : 1075)-scale);
  return nearest([&](const UInt& cut) {
    return compare(lhs,multiply(denominator,root ? multiply(cut,cut) : cut));
  },negative);
}

inline Result<1> positive(Result<1> result) {
  result.in_domain = result.coefficients && (*result.coefficients)[0]>0;
  return result;
}

inline Result<1> spread(const UInt& squares, const UInt& denominator) {
  if (compare(squares,UInt{})==0) return {Status::Unbounded};
  return positive(ratio(squares,denominator,2148,true));
}

inline bool valid(cppunivariate::span x) {
  return !x.empty() && std::all_of(x.begin(),x.end(),[](double v){return std::isfinite(v);});
}

inline Result<1> mean(const Sum& sum, const UInt& n) {
  return ratio(sum.magnitude(),n,1074,false,sum.below_zero());
}

inline Result<1> distance(cppunivariate::span x, double center, bool squared) {
  Sum total;
  for (double v : x) {
    if (squared) {
      total.product(v,v);
      total.product(center,center);
      total.product(v,center,true);
      total.product(v,center,true);
    } else {
      total.add(v,v<center);
      total.add(center,v>=center);
    }
  }
  const auto d = total.magnitude();
  if (squared) return spread(d,integer(x.size()));
  if (compare(d,UInt{})==0) return {Status::Unbounded};
  return positive(ratio(d,integer(x.size()),1074));
}

inline Result<2> normal(cppunivariate::span x, bool half) {
  if (!valid(x)) return {Status::Invalid};
  const UInt n = integer(x.size());
  Result<1> location{Status::Unresolved}, sigma{Status::Unresolved};
  if (half) {
    const double c = *std::min_element(x.begin(),x.end());
    location = {Status::Certified,std::array<double,1>{c==0 ? 0. : c}};
    sigma = distance(x,c,true);
  } else {
    Sum total, squares;
    for (double v : x) {
      total.add(v);
      squares.product(v,v);
    }
    const UInt s = total.magnitude();
    location = mean(total,n);
    // Profile the exact mean before rounding either coefficient.
    sigma = spread(difference(multiply(n,squares.positive),multiply(s,s)),multiply(n,n));
  }
  if (!location.coefficients) return {location.status};
  if (!sigma.coefficients) return {sigma.status};
  return {Status::Certified,std::array<double,2>{location.coefficients->front(),
                                                sigma.coefficients->front()},sigma.in_domain};
}

inline Result<1> held(cppunivariate::span x, Family family, Free free, double fixed) {
  if (!valid(x) || !std::isfinite(fixed)) return {Status::Invalid};
  const bool half = family==Family::HalfNormal;
  if (free==Free::Spread) {
    if (half && fixed>*std::min_element(x.begin(),x.end())) return {Status::Invalid};
    return distance(x,fixed,family!=Family::Laplace);
  }
  if (free!=Free::Center || fixed<=0 || family==Family::Laplace) return {Status::Invalid};
  if (half) {
    const double c = *std::min_element(x.begin(),x.end());
    return {Status::Certified,std::array<double,1>{c==0 ? 0. : c}};
  }
  Sum total;
  for (double v : x) total.add(v);
  return mean(total,integer(x.size()));
}
}  // namespace certified64::exact

namespace certified64 {
[[nodiscard]] inline Result<1> fit_exponential(cppunivariate::span x) {
  if (!supported_environment()) return {Status::Unresolved};
  if (x.empty()) return {Status::Invalid};
  exact::Sum sum;
  for (double v : x) {
    if (!std::isfinite(v) || v<0) return {Status::Invalid};
    sum.add(v);
  }
  if (!compare(sum.positive,exact::UInt{})) return {Status::Unbounded};
  return exact::positive(exact::ratio(exact::integer(x.size(),1074),sum.positive));
}

[[nodiscard]] inline Result<1> fit_rayleigh(cppunivariate::span x) {
  if (!supported_environment()) return {Status::Unresolved};
  if (x.empty()) return {Status::Invalid};
  exact::Sum squares;
  bool zero = false;
  for (double v : x) {
    if (!std::isfinite(v) || v<0) return {Status::Invalid};
    zero = zero || v==0;
    squares.product(v,v);
  }
  if (zero) return {Status::Multiple};
  return exact::spread(squares.positive,exact::integer(x.size(),1));
}

typedef cppunivariate::basic_span<std::int64_t> Counts;
enum class CountFamily { Poisson, Geometric };

[[nodiscard]] inline Result<1> fit_counts(Counts x, CountFamily family) {
  if (!supported_environment()) return {Status::Unresolved};
  if (x.empty()) return {Status::Invalid};
  exact::UInt total;
  for (auto v : x) {
    if (v<0) return {Status::Invalid};
    total.add(0,v);
  }
  const auto n = exact::integer(x.size());
  if (family==CountFamily::Poisson) return exact::ratio(total,n);
  if (family==CountFamily::Geometric) return exact::positive(exact::ratio(n,exact::plus(n,total)));
  return {Status::Invalid};
}

[[nodiscard]] inline Result<1> fit_binomial(Counts x, std::int64_t size) {
  if (!supported_environment()) return {Status::Unresolved};
  if (x.empty() || size<0) return {Status::Invalid};
  exact::UInt total;
  for (auto v : x) {
    if (v<0 || v>size) return {Status::Invalid};
    total.add(0,v);
  }
  if (!size) return {Status::Multiple};
  return exact::ratio(total,multiply(exact::integer(x.size()),exact::integer(size)));
}

[[nodiscard]] inline Result<1> fit_negative_binomial(Counts x, double size) {
  if (!supported_environment()) return {Status::Unresolved};
  if (x.empty() || !std::isfinite(size) || size<0) return {Status::Invalid};
  exact::UInt total;
  for (auto v : x) {
    if (v<0 || (size==0 && v)) return {Status::Invalid};
    total.deposit(v,1074);
  }
  if (size==0) return {Status::Multiple};
  const auto d = exact::unpack(exact::bits(size));
  const auto mass = multiply(exact::integer(d.mantissa,d.shift),exact::integer(x.size()));
  return exact::positive(exact::ratio(mass,exact::plus(mass,total)));
}

[[nodiscard]] inline Result<1> fit_discrete_laplace(Counts x, std::int64_t location) {
  if (!supported_environment()) return {Status::Unresolved};
  if (x.empty()) return {Status::Invalid};
  exact::UInt distance;
  for (auto v : x) {
    // Subtract modulo 2^64 after ordering. Even MAX - MIN fits unsigned.
    distance.add(0,exact::Word(std::max(v,location))-exact::Word(std::min(v,location)));
  }
  if (!compare(distance,exact::UInt{})) return {Status::Unattained};
  const auto one = exact::integer(1,1075);
  const auto lhs = exact::shifted(distance,2150);
  const auto twice_n = exact::integer(x.size(),1076);
  auto result = exact::nearest([&](const exact::UInt& cut) {
    if (compare(cut,one)>=0) return -1;
    return compare(lhs,multiply(cut,exact::plus(multiply(distance,cut),twice_n)));
  });
  result.in_domain = result.coefficients && result.coefficients->front()>0 &&
                     result.coefficients->front()<1;
  return result;
}
}  // namespace certified64
