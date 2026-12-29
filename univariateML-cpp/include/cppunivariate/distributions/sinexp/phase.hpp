// The density needs the fractional part of freq * exp(-x), even if
// neither a single nor a double-double product retains the units digit.
#pragma once
#include "../../special/compensated_log.hpp"
#include <array>
#include <cstdint>

namespace cppunivariate { namespace sinexp_detail {
namespace cl=special::compensated_log;
namespace tw=special::two_word;

// Rare large-frequency path. Unsigned fixed point with 1216 fraction
// bits. The largest binary64 frequency consumes at most 1024 of them.
// All operands are in [0,1]. Truncate only after forming a full product.
namespace precise {
constexpr int n=38;
typedef std::array<std::uint32_t,n+1> Fraction;
inline Fraction unit() {
  Fraction a{};
  a[n]=1;
  return a;
}
inline Fraction fraction(double x) {
  Fraction a{};
  for (int i=n-1;i>=0 && x>0;--i) {
    x=std::ldexp(x,32);
    a[i]=static_cast<std::uint32_t>(x);
    x-=a[i];
  }
  return a;
}
inline Fraction product(const Fraction& a,const Fraction& b) {
  std::array<std::uint32_t,2*n+2> wide{};
  for (int i=0;i<=n;++i) if (a[i]) {
    std::uint64_t carry=0;
    for (int j=0;j<=n;++j) {
      carry+=std::uint64_t(a[i])*b[j]+wide[i+j];
      wide[i+j]=static_cast<std::uint32_t>(carry);
      carry>>=32;
    }
    wide[i+n+1]=static_cast<std::uint32_t>(carry);
  }
  Fraction result{};
  for (int i=0;i<=n;++i) result[i]=wide[n+i];
  return result;
}
// 1 - a/k
inline Fraction complement(Fraction a,unsigned k) {
  std::uint64_t rem=0;
  for (int i=n;i>=0;--i) {
    const auto v=(rem<<32)+a[i];
    a[i]=static_cast<std::uint32_t>(v/k);
    rem=v%k;
  }
  auto result=unit();
  std::uint64_t borrow=0;
  for (int i=0;i<=n;++i) {
    const auto v=std::uint64_t(a[i])+borrow;
    borrow=result[i]<v;
    result[i]-=static_cast<std::uint32_t>(v);
  }
  return result;
}
inline double phase(double x,double freq) {
  // x <= 800. The first omitted Taylor term for x/32768
  // is below (1/32)^141 / 141! < 2^-1400.
  const auto r=fraction(std::ldexp(x,-15));
  auto a=unit();
  for (int k=140;k>=1;--k) a=complement(product(r,a),k);
  for (int k=0;k<15;++k) a=product(a,a);
  int e;
  const double m=std::frexp(freq,&e);
  a=product(a,fraction(m));
  // Reduce the shifted product to [-1/2,1/2], before rounding.
  const int bits=32*n-e;
  // Add the quarter-cycle shift before conversion. For these large
  // frequencies the half-frequency offset is an exact dyadic.
  const int shift=bits-32;
  const auto addend=static_cast<std::uint64_t>(std::ldexp(1.25-.5*std::remainder(freq,2.),32));
  std::uint64_t carry=addend<<(shift%32);
  for (int i=shift/32;i<=n && carry;++i) {
    carry+=a[i];
    a[i]=static_cast<std::uint32_t>(carry);
    carry>>=32;
  }
  const bool negative=(a[(bits-1)/32]>>((bits-1)%32))&1;
  if (negative) {
    // Two's complement modulo 2^bits.
    carry=1;
    for (auto& word:a) {
      carry+=static_cast<std::uint32_t>(~word);
      word=static_cast<std::uint32_t>(carry);
      carry>>=32;
    }
  }
  double result=0;
  for (int i=0;i*32<bits;++i) {
    auto word=a[i];
    if (bits-32*i<32) word&=(std::uint32_t(1)<<(bits-32*i))-1;
    result+=std::ldexp(double(word),32*i-bits);
  }
  return negative ? -result : result;
}
} // namespace precise

// Center before rounding, especially for x next to log(2).
inline double centered(double x) {
  if (x>40) return -.5;
  return cl::add(cl::exponential_negative({-x,0}),{-.5,0}).high;
}
inline double distance(double x,double freq) {
  const double offset=std::remainder(freq,2.)*.5;
  // For freq beyond 2^53 its half is integral.
  if (freq>=0x1p42 && x<=800 && x<std::log(freq)+32) {
    return precise::phase(x,freq);
  }
  if (x>680) {
    const double v=std::exp(std::log(freq)-x);
    return std::remainder(v+(.25-offset),1.);
  }
  if (x<.001) {
    // Keep 1-exp(-x) when the density vanishes at the origin.
    auto w=tw::expm1({-x,0});
    if (freq>=1e5 && x>1e-9) {
      const auto z=cl::add(cl::exponential_negative({-x,0}),{-1,0});
      w={z.high,z.low};
    }
    const auto prod=tw::multiply(w,{freq,0});
    const auto z=tw::add({std::remainder(prod.high,1.),prod.low},{offset+.25,0});
    return std::remainder(z.high,1.)+z.low;
  }
  const auto v=cl::exponential_negative({-x,0});
  const auto prod=cl::multiply(v,{freq,0});
  const auto z=cl::add({std::remainder(prod.high,1.),prod.low},{.25-offset,0});
  return std::remainder(z.high,1.)+z.low;
}
} } // namespace cppunivariate::sinexp_detail
