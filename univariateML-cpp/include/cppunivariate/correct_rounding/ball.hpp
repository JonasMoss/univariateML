// Midpoint-radius arithmetic on N 64-bit words, in integer operations only.
// Every rule below is proved in
// dev/research/evaluations/2026-12-22-rounded-dpqr.md, section "Balls".
#pragma once

#include "../core/fixed_uint.hpp"

#include <array>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <limits>

#if defined(__FAST_MATH__) || (defined(__FINITE_MATH_ONLY__) && __FINITE_MATH_ONLY__)
#error "correct_rounding reads infinities, NaN and subnormals: build without -ffast-math"
#endif

namespace cppunivariate {
namespace correct_rounding {

static_assert(std::numeric_limits<double>::is_iec559 && std::numeric_limits<double>::digits==53 &&
              sizeof(double)==sizeof(std::uint64_t), "binary64 required");

using Word = std::uint64_t;
struct Wide { Word low, high; };

inline Wide wide_product(Word a, Word b) {
#if defined(__SIZEOF_INT128__) && !defined(CPPUNIV_NO_INT128)
  __extension__ typedef unsigned __int128 Native;
  const Native p=static_cast<Native>(a)*b;
  return {static_cast<Word>(p),static_cast<Word>(p>>64)};
#else
  const auto p=fixed_uint::product(a,b);
  return {p[0],p[1]};
#endif
}

inline int leading_zeros(Word a) {
#if defined(__GNUC__) || defined(__clang__)
  return a ? __builtin_clzll(a) : 64;
#else
  int n=0;
  if (!a) return 64;
  while (!(a>>63)) { a<<=1; ++n; }
  return n;
#endif
}

// Least-significant word first.
template <std::size_t N> using Limbs = std::array<Word,N>;

template <std::size_t N> inline int bit_length(const Limbs<N> &a) {
  for (std::size_t i=N; i>0; --i)
    if (a[i-1]) return static_cast<int>(64*i)-leading_zeros(a[i-1]);
  return 0;
}

template <std::size_t N> inline Word add_limbs(Limbs<N> &a, const Limbs<N> &b) {
  Word carry=0;
  for (std::size_t i=0; i<N; ++i) {
    const Word s=a[i]+b[i], t=s+carry;
    carry=static_cast<Word>(s<a[i])+static_cast<Word>(t<s);
    a[i]=t;
  }
  return carry;
}

// a-b modulo 2^(64N); the returned borrow is one exactly when a<b.
template <std::size_t N> inline Word subtract_limbs(Limbs<N> &a, const Limbs<N> &b) {
  Word borrow=0;
  for (std::size_t i=0; i<N; ++i) {
    const Word s=a[i]-b[i], t=s-borrow;
    borrow=static_cast<Word>(a[i]<b[i])+static_cast<Word>(s<borrow);
    a[i]=t;
  }
  return borrow;
}

template <std::size_t N> inline Word add_word(Limbs<N> &a, Word b) {
  for (std::size_t i=0; b && i<N; ++i) { a[i]+=b; b=a[i]<b; }
  return b;
}

template <std::size_t N> inline void shift_left(Limbs<N> &a, int s) {
  if (s<=0) return;
  const std::size_t w=static_cast<std::size_t>(s)/64;
  const int b=s%64;
  for (std::size_t i=N; i>0; --i) {
    const std::size_t j=i-1;
    Word v=j>=w ? a[j-w]<<b : 0;
    if (b && j>=w+1) v|=a[j-w-1]>>(64-b);
    a[j]=v;
  }
}

// Floor of a/2^s. Returns whether a nonzero bit was dropped.
template <std::size_t N> inline bool shift_right(Limbs<N> &a, std::int64_t s) {
  if (s<=0) return false;
  bool lost=false;
  if (s>=static_cast<std::int64_t>(64*N)) {
    for (auto &v : a) { lost=lost || v; v=0; }
    return lost;
  }
  const std::size_t w=static_cast<std::size_t>(s)/64;
  const int b=static_cast<int>(s%64);
  for (std::size_t i=0; i<w; ++i) lost=lost || a[i];
  if (b) lost=lost || (a[w]<<(64-b));
  for (std::size_t i=0; i<N; ++i) {
    Word v=i+w<N ? a[i+w]>>b : 0;
    if (b && i+w+1<N) v|=a[i+w+1]<<(64-b);
    a[i]=v;
  }
  return lost;
}

template <std::size_t N>
inline std::array<Word,2*N> full_product(const Limbs<N> &a, const Limbs<N> &b) {
  std::array<Word,2*N> out{};
  for (std::size_t i=0; i<N; ++i) {
    if (!a[i]) continue;
    Word carry=0;
    for (std::size_t j=0; j<N; ++j) {
      const Wide p=wide_product(a[i],b[j]);
      const Word s=p.low+carry, t=out[i+j]+s;
      carry=p.high+static_cast<Word>(s<carry)+static_cast<Word>(t<s);
      out[i+j]=t;
    }
    out[i+N]=carry;
  }
  return out;
}

// Divide by 1 <= k < 2^32 in place; returns the remainder.
template <std::size_t N> inline Word divide_word(Limbs<N> &a, Word k) {
  Word rem=0;
  for (std::size_t i=N; i>0; --i) {
    const Word high=(rem<<32)|(a[i-1]>>32), qh=high/k;
    const Word low=((high%k)<<32)|(a[i-1]&0xffffffffu), ql=low/k;
    rem=low%k;
    a[i-1]=(qh<<32)|ql;
  }
  return rem;
}

// The real number v satisfies |v-c| <= radius*2^exponent, where
// c = (negative ? -1 : 1)*magnitude*2^exponent. If side is not zero, v also lies
// strictly on that side of c. With ok false nothing is known about v.
template <std::size_t N> struct Ball {
  Limbs<N> magnitude{};
  std::int64_t exponent=0;
  Word radius=0;
  int side=0;
  bool negative=false;
  bool ok=true;

  static constexpr Word max_radius=Word(1)<<60;

  bool exact() const { return ok && radius==0 && side==0; }
  bool exact_zero() const { return exact() && bit_length(magnitude)==0; }
  // The centre is farther from zero than the radius, so the sign is known.
  bool signed_nonzero() const {
    if (!ok) return false;
    for (std::size_t i=1; i<N; ++i) if (magnitude[i]) return true;
    return magnitude[0]>radius;
  }
};

template <std::size_t N> inline Ball<N> unknown() { Ball<N> a; a.ok=false; return a; }

// Shift the centre up as far as the radius stays below 2^radius_bits. An exact
// ball always gets its top bit set, unless it is zero.
template <std::size_t N> inline Ball<N> normalized(Ball<N> a, int radius_bits=16) {
  if (!a.ok) return a;
  if (a.radius>Ball<N>::max_radius) return unknown<N>();
  if (a.magnitude[N-1]>>63) return a;
  const int length=bit_length(a.magnitude);
  if (!length && !a.radius) { a.exponent=0; a.negative=false; return a; }
  int s=static_cast<int>(64*N)-length;
  if (a.radius) { const int room=leading_zeros(a.radius)-(64-radius_bits); if (room<s) s=room; }
  if (s>0) { shift_left(a.magnitude,s); if (a.radius) a.radius<<=s; a.exponent-=s; }
  return a;
}

template <std::size_t N>
inline Ball<N> from_integer(Word m, std::int64_t exponent=0, bool negative=false) {
  Ball<N> a;
  a.magnitude[0]=m; a.exponent=exponent; a.negative=negative;
  return normalized(a);
}

struct Decoded { Word integer; int exponent; bool negative; };
// |x| = integer*2^exponent for finite x, from the bits.
inline Decoded decode(double x) {
  Word bits;
  std::memcpy(&bits,&x,sizeof bits);
  const int biased=static_cast<int>((bits>>52)&0x7ff);
  const Word fraction=bits&((Word(1)<<52)-1);
  return {biased ? fraction|(Word(1)<<52) : fraction, biased ? biased-1075 : -1074, (bits>>63)!=0};
}

template <std::size_t N> inline Ball<N> from_double(double x) {
  const Decoded d=decode(x);
  return from_integer<N>(d.integer,d.exponent,d.negative);
}

template <std::size_t N> inline Ball<N> negate(Ball<N> a) {
  if (bit_length(a.magnitude)) a.negative=!a.negative;
  a.side=-a.side;
  return a;
}

template <std::size_t N> inline Ball<N> scale2(Ball<N> a, std::int64_t k) {
  if (!a.exact_zero()) a.exponent+=k;
  return a;
}

// |v| < 2^upper_exponent(a). Not for exact zero.
template <std::size_t N> inline std::int64_t upper_exponent(const Ball<N> &a) {
  const int m=bit_length(a.magnitude), r=64-leading_zeros(a.radius);
  return a.exponent+(a.radius ? (m>r ? m : r)+1 : m);
}
// |v| >= 2^lower_exponent(a), when the sign is known with a factor to spare.
template <std::size_t N> inline bool at_least(const Ball<N> &a, std::int64_t k) {
  if (!a.ok) return false;
  const int m=bit_length(a.magnitude), r=64-leading_zeros(a.radius);
  return m>r+1 && a.exponent+m-2>=k;
}

// Enclose v+t for every |t| <= 2^k. A centre much finer than 2^k is coarsened first.
template <std::size_t N> inline Ball<N> widen(Ball<N> a, std::int64_t k) {
  if (!a.ok) return a;
  if (a.exact_zero()) a.exponent=k;
  std::int64_t d=k-a.exponent;
  a.side=0;
  if (d>16) {
    const std::int64_t s=d-16;
    const bool lost=shift_right(a.magnitude,s);
    a.radius=(s>=64 ? static_cast<Word>(a.radius!=0)
        : (a.radius>>s)+static_cast<Word>((a.radius<<(64-s))!=0))+static_cast<Word>(lost);
    a.exponent+=s;
    d=16;
  }
  a.radius+=d>0 ? Word(1)<<d : 1;
  return a.radius>Ball<N>::max_radius ? unknown<N>() : a;
}

template <std::size_t N> inline Ball<N> multiply(const Ball<N> &a, const Ball<N> &b) {
  if (!a.ok || !b.ok) return unknown<N>();
  if (a.exact_zero() || b.exact_zero()) return Ball<N>{};
  const auto p=full_product(a.magnitude,b.magnitude);
  Ball<N> out;
  const int s=(p[2*N-1]>>63) ? 0 : 1;
  bool lost=s ? (p[N-1]<<1)!=0 : p[N-1]!=0;
  for (std::size_t i=0; i+1<N; ++i) lost=lost || p[i];
  for (std::size_t i=0; i<N; ++i)
    out.magnitude[i]=s ? (p[N+i]<<1)|(p[N+i-1]>>63) : p[N+i];
  if (s && (p[2*N-1]>>62)==0) {  // An unnormalized factor: keep every bit's weight.
    for (std::size_t i=0; i<N; ++i) out.magnitude[i]=p[N+i];
    lost=lost || p[N-1];
    out.exponent=a.exponent+b.exponent+static_cast<std::int64_t>(64*N);
    out.radius=a.radius+b.radius+static_cast<Word>(a.radius && b.radius)+static_cast<Word>(lost);
  } else {
    out.exponent=a.exponent+b.exponent+static_cast<std::int64_t>(64*N)-s;
    out.radius=((a.radius+b.radius+static_cast<Word>(a.radius && b.radius))<<s)+static_cast<Word>(lost);
  }
  out.negative=a.negative!=b.negative;
  return normalized(out);
}

template <std::size_t N> inline Ball<N> add(Ball<N> a, Ball<N> b) {
  if (!a.ok || !b.ok) return unknown<N>();
  if (a.exact_zero()) return b;
  if (b.exact_zero()) return a;
  if (a.exponent<b.exponent) { const Ball<N> t=a; a=b; b=t; }
  const std::int64_t d=a.exponent-b.exponent;
  // A nonzero term below one unit of an exact one leaves only its sign.
  const bool sided=a.exact() && b.signed_nonzero() && d>static_cast<std::int64_t>(64*N+1);
  const int side=b.negative ? -1 : 1;
  bool lost=shift_right(b.magnitude,d);
  if (d>=64) b.radius=b.radius ? 1 : 0;
  else if (d>0) b.radius=(b.radius>>d)+static_cast<Word>((b.radius<<(64-d))!=0);
  Ball<N> out=a;
  out.side=0;
  if (sided) { out.radius=1; out.side=side; return out; }
  out.radius=a.radius+b.radius+static_cast<Word>(lost);
  if (a.negative==b.negative) {
    if (add_limbs(out.magnitude,b.magnitude)) {
      const bool dropped=shift_right(out.magnitude,1);
      out.magnitude[N-1]|=Word(1)<<63;
      out.radius=(out.radius>>1)+(out.radius&1)+static_cast<Word>(dropped);
      ++out.exponent;
    }
  } else if (subtract_limbs(out.magnitude,b.magnitude)) {
    Limbs<N> zero{};
    subtract_limbs(zero,out.magnitude);
    out.magnitude=zero;
    out.negative=b.negative;
  }
  return normalized(out);
}

template <std::size_t N> inline Ball<N> subtract(const Ball<N> &a, const Ball<N> &b) {
  return add(a,negate(b));
}

// v + t for an unknown t of the given sign with 0 < |t| < 2^(-2^20). The
// exponents of the centres that reach this function exceed -2^19.
template <std::size_t N> inline Ball<N> add_tiny(Ball<N> a, int side) {
  if (!a.ok) return a;
  if (a.exact_zero()) a.exponent=-(std::int64_t(1)<<20);
  if (a.exact()) { a.side=side; a.radius=1; return a; }
  a.radius+=1;
  a.side=0;
  return a;
}

template <std::size_t N> inline Ball<N> divide_small(Ball<N> a, std::uint32_t k) {
  if (!a.ok || a.exact_zero()) return a;
  const bool lost=divide_word(a.magnitude,k)!=0;
  a.radius=a.radius/k+static_cast<Word>(a.radius%k!=0)+static_cast<Word>(lost);
  a.side=0;
  return normalized(a);
}

// floor(a*2^(64N)/b) and whether the remainder vanishes. Both arguments have
// their top bit set. Long division in base 2^32 (Knuth, algorithm D).
template <std::size_t N>
inline Limbs<N+1> quotient(const Limbs<N> &a, const Limbs<N> &b, bool &exact) {
  constexpr std::size_t n=2*N;
  std::array<std::uint32_t,4*N+1> u{};
  std::array<std::uint32_t,n> v{};
  for (std::size_t i=0; i<N; ++i) {
    u[n+2*i]=static_cast<std::uint32_t>(a[i]); u[n+2*i+1]=static_cast<std::uint32_t>(a[i]>>32);
    v[2*i]=static_cast<std::uint32_t>(b[i]); v[2*i+1]=static_cast<std::uint32_t>(b[i]>>32);
  }
  Limbs<N+1> q{};
  for (std::size_t j=n+1; j>0; --j) {
    const std::size_t k=j-1;
    const Word top=(static_cast<Word>(u[k+n])<<32)|u[k+n-1];
    Word guess=top/v[n-1], rest=top%v[n-1];
    while (guess>>32 || guess*v[n-2]>((rest<<32)|u[k+n-2])) {
      --guess;
      rest+=v[n-1];
      if (rest>>32) break;
    }
    Word borrow=0, carry=0;
    for (std::size_t i=0; i<n; ++i) {
      const Word p=guess*v[i]+carry;
      carry=p>>32;
      const Word t=static_cast<Word>(u[i+k])-(p&0xffffffffu)-borrow;
      u[i+k]=static_cast<std::uint32_t>(t);
      borrow=(t>>32)&1;
    }
    const Word t=static_cast<Word>(u[k+n])-carry-borrow;
    u[k+n]=static_cast<std::uint32_t>(t);
    if (t>>63) {
      --guess;
      Word c=0;
      for (std::size_t i=0; i<n; ++i) {
        const Word s=static_cast<Word>(u[i+k])+v[i]+c;
        u[i+k]=static_cast<std::uint32_t>(s);
        c=s>>32;
      }
      u[k+n]=static_cast<std::uint32_t>(u[k+n]+c);
    }
    q[k/2]|=guess<<(32*(k%2));
  }
  exact=true;
  for (std::size_t i=0; i<n; ++i) exact=exact && !u[i];
  return q;
}

template <std::size_t N> inline Ball<N> divide(Ball<N> a, Ball<N> b) {
  a=normalized(a,56); b=normalized(b,56);
  if (!a.ok || !b.ok || !(b.magnitude[N-1]>>63)) return unknown<N>();
  if (a.exact_zero()) return a;
  if (!(a.magnitude[N-1]>>63)) return unknown<N>();
  bool whole=false;
  auto q=quotient(a.magnitude,b.magnitude,whole);
  // 3r_a+5r_b in units of 2^(e_a-e_b-64N), before a possible halving.
  Ball<N> out;
  out.radius=3*a.radius+5*b.radius;
  out.exponent=a.exponent-b.exponent-static_cast<std::int64_t>(64*N);
  if (a.radius>Ball<N>::max_radius/8 || b.radius>Ball<N>::max_radius/8) return unknown<N>();
  bool lost=!whole;
  if (q[N]) {
    lost=shift_right(q,1) || lost;
    out.radius=(out.radius>>1)+(out.radius&1);
    ++out.exponent;
  }
  for (std::size_t i=0; i<N; ++i) out.magnitude[i]=q[i];
  out.radius+=static_cast<Word>(lost);
  out.negative=a.negative!=b.negative;
  return normalized(out);
}

// Not used in any bound: a double near the centre, for guesses only.
template <std::size_t N> inline double approximate(const Ball<N> &a) {
  const int length=bit_length(a.magnitude);
  if (!length) return 0;
  Limbs<N> m=a.magnitude;
  shift_left(m,static_cast<int>(64*N)-length);
  const std::int64_t e=a.exponent+length-64;
  const double v=static_cast<double>(m[N-1])*(e>1100 ? std::numeric_limits<double>::infinity()
      : e<-1200 ? 0.0 : std::ldexp(1.0,static_cast<int>(e)));
  return a.negative ? -v : v;
}

// Nearest-even word of (m+t)*2^exponent, m>0. The infinitesimal t has the sign
// of `nudge`, or is zero.
template <std::size_t N>
inline Word round_magnitude(const Limbs<N> &m, std::int64_t exponent, int nudge) {
  constexpr Word infinite=Word(0x7ff)<<52;
  const int length=bit_length(m);
  const std::int64_t top=length-1+exponent;
  if (top>=1024) return infinite;
  const bool subnormal=top<-1022;
  const std::int64_t unit=subnormal ? -1074 : top-52;
  const std::int64_t drop=unit-exponent;
  Limbs<N> kept=m;
  bool up=false;
  if (drop<=0) shift_left(kept,static_cast<int>(-drop));
  else {
    if (drop<=length) {
      const std::size_t h=static_cast<std::size_t>(drop-1);
      if ((m[h/64]>>(h%64))&1) {
        bool rest=(m[h/64]&((Word(1)<<(h%64))-1))!=0;
        for (std::size_t i=0; i<h/64; ++i) rest=rest || m[i];
        const bool odd=drop<length && ((m[(h+1)/64]>>((h+1)%64))&1);
        up=rest || nudge>0 || (nudge==0 && odd);
      }
    }
    shift_right(kept,drop);
  }
  const Word significand=kept[0]+static_cast<Word>(up);
  // A carry to 2^53 (or 2^52 from below) moves into the exponent field.
  return subnormal ? significand : (static_cast<Word>(top+1022)<<52)+significand;
}

// The common nearest-even word of the whole enclosure, if there is one.
template <std::size_t N> inline bool round_ball(const Ball<N> &a, double &value) {
  if (!a.ok) return false;
  Word word=0;
  bool negative=a.negative;
  if (!bit_length(a.magnitude)) {
    if (a.radius && (!a.side || round_magnitude(Limbs<1>{{a.radius}},a.exponent,0))) return false;
    negative=a.side<0;
  } else {
    if (!a.signed_nonzero()) return false;
    Limbs<N+1> low{}, high{};
    for (std::size_t i=0; i<N; ++i) low[i]=high[i]=a.magnitude[i];
    int low_nudge=0, high_nudge=0;
    const int outward=a.negative ? -a.side : a.side;
    if (outward>0) low_nudge=1;
    else { Limbs<N+1> r{}; r[0]=a.radius; subtract_limbs(low,r); }
    if (outward<0) high_nudge=-1;
    else add_word(high,a.radius);
    word=round_magnitude(low,a.exponent,low_nudge);
    if (a.radius && word!=round_magnitude(high,a.exponent,high_nudge)) return false;
  }
  if (negative) word|=Word(1)<<63;
  std::memcpy(&value,&word,sizeof value);
  return true;
}

}  // namespace correct_rounding
}  // namespace cppunivariate
