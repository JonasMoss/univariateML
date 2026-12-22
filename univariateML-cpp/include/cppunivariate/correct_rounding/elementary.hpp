// exp, expm1, log and log1p of balls. No bound rests on the math library: std::log
// and std::log1p only propose a point that ball arithmetic then checks.
// Proofs: dev/research/evaluations/2026-12-22-rounded-dpqr.md, "Elementary functions".
#pragma once

#include "ball.hpp"

namespace cppunivariate {
namespace correct_rounding {

// floor(2^4096 log 2), least-significant word first. The test recomputes it.
inline constexpr std::array<Word,64> log2_words{{
  0x175eb4afc8daadd8ull,0xf07afff3a892374eull,0x8f6826250dea891eull,0xcecb72f19c38339dull,
  0x5f6f7cebac9f45aeull,0x6c472096e76115c0ull,0x972cd18bfbbd9d42ull,0x0ab111bbbd67c724ull,
  0x473826fda0c238b9ull,0x61c1696dd24aaebdull,0x156e0c292413d5e3ull,0x95184460dc4e7487ull,
  0xd7622658901e646aull,0xef2f0ce2d7373958ull,0x2ac5b61cc4e9207cull,0x57339ba2beba7d05ull,
  0x0060e49908391a0cull,0x621363196af50302ull,0x05c128d53d0bd2f9ull,0x36e02b20cee886b9ull,
  0x0bbb16faf3d949f2ull,0x422183edc9942109ull,0x5e9222b88c66d3c5ull,0x61affd446b1ca3cfull,
  0x268a5c1f9538b982ull,0x8d6f5177fbcf0755ull,0xa17293d1228a4ef9ull,0x44a02554731cdc8eull,
  0x96d4e6d330af889bull,0x5570b6c68f969834ull,0x7598a1951ae273eeull,0x4d162db3b365853dull,
  0x5f50b5185064c18bull,0x078f735d1b2db31bull,0xae313cdb6c606cb1ull,0x955d5179b1e17b9dull,
  0x0c480a5417350d2cull,0x074db6015cfe7aa3ull,0x6a9c7f8a5e148e82ull,0x25669b333564a337ull,
  0x4c1a1e0bd1d6095dull,0xcccc4e659393514cull,0xc943e732b479cd33ull,0x17460775db8990e5ull,
  0x7d2e23de1400b396ull,0xee569d6dfc1efa15ull,0x610d30f88fe551a2ull,0x07f4ca11fb5bfb90ull,
  0xda2d97c50f3fd5c6ull,0x655fa1872f20e3a2ull,0xf5dfa6bd38303248ull,0x72ce87b19d6548caull,
  0x256fa0ec7657f74bull,0xb9ea9bc3b136603bull,0x1acbda11317c387eull,0x3e96ca16224ae8c5ull,
  0x27573b291169b825ull,0xed2eae35c1382144ull,0x559552fb4afa1b10ull,0xe7b876206debac98ull,
  0x8a0d175b8baafa2bull,0x40f343267298b62dull,0xc9e3b39803f2f6afull,0xb17217f7d1cf79abull}};

template <std::size_t N> inline Ball<N> log2_ball() {
  static_assert(N<=64, "extend log2_words");
  Ball<N> a;
  for (std::size_t i=0; i<N; ++i) a.magnitude[i]=log2_words[64-N+i];
  a.exponent=-static_cast<std::int64_t>(64*N);
  a.radius=1;
  return a;
}

// coefficient[k] = floor(2^127/(k+1)!), for (e^t-1)/t = sum t^k/(k+1)!. Only the
// 128-bit kernel uses them; wider ones divide by k as they go.
struct ReciprocalFactorials {
  Limbs<2> coefficient[32];
  constexpr ReciprocalFactorials() : coefficient{} {
    Word high=Word(1)<<63, low=0;
    for (Word k=0; k<32; ++k) {
      const Word d=k+1;
      const Word a=high>>32, b=high&0xffffffffu, c=low>>32, e=low&0xffffffffu;
      const Word qa=a/d, rb=((a%d)<<32)|b, qb=rb/d, rc=((rb%d)<<32)|c, qc=rc/d, qe=(((rc%d)<<32)|e)/d;
      high=(qa<<32)|qb; low=(qc<<32)|qe;
      coefficient[k][0]=low; coefficient[k][1]=high;
    }
  }
};
inline constexpr ReciprocalFactorials reciprocal_factorials{};

// expm1 on |centre| < 1. Halve J times, sum (e^t-1)/t in fixed point, then
// apply E(2t) = E(t)(2+E(t)). The result keeps relative accuracy near zero.
template <std::size_t N> inline Ball<N> expm1_small(const Ball<N> &x) {
  if (!x.ok) return x;
  constexpr int fraction=static_cast<int>(64*N)-1;
  constexpr int halvings=N<=2 ? 3 : N<=4 ? 8 : N<=8 ? 12 : N<=16 ? 18 : N<=32 ? 28 : 40;
  Ball<N> t=x;
  t.radius=0; t.side=0;
  t=normalized(t);  // exact now, so its top bit gets set
  Ball<N> e;
  if (bit_length(t.magnitude)) {
    const std::int64_t top=t.exponent+bit_length(t.magnitude);  // |t| < 2^top
    if (top>0) return unknown<N>();
    const std::int64_t twice=top+halvings>0 ? top+halvings : 0;
    t.exponent-=twice;
    const std::int64_t small=twice-top;  // |t| < 2^(-small), small >= halvings
    // Terms: 2^(-small*n)/(n+1)! <= 2^(-fraction-1).
    std::int64_t bits=0;
    std::uint32_t n=0;
    int log_factorial=0;
    do {
      ++n;
      bits+=small;
      log_factorial+=63-leading_zeros(static_cast<Word>(n)+1);
    } while (bits+log_factorial<fraction+1);
    Limbs<N> fixed=t.magnitude;
    shift_right(fixed,-(t.exponent+fraction));
    Limbs<N> u{};
    if constexpr (N==2) {
      const auto &c=reciprocal_factorials.coefficient;
      u=c[n-1];
      for (std::uint32_t j=n-1; j>0; --j) {
        const auto p=full_product(fixed,u);
        const Limbs<N> term{{(p[2]<<1)|(p[1]>>63),(p[3]<<1)|(p[2]>>63)}};
        u=c[j-1];
        if (t.negative) subtract_limbs(u,term); else add_limbs(u,term);
      }
    } else {
      u[N-1]=Word(1)<<63;
      for (std::uint32_t j=n; j>1; --j) {
        const auto p=full_product(fixed,u);
        Limbs<N> term;
        for (std::size_t i=0; i<N; ++i) term[i]=(p[N+i]<<1)|(p[N+i-1]>>63);
        divide_word(term,j);
        u=Limbs<N>{};
        u[N-1]=Word(1)<<63;
        if (t.negative) subtract_limbs(u,term); else add_limbs(u,term);
      }
    }
    Ball<N> phi;
    phi.magnitude=u; phi.exponent=-fraction; phi.radius=N==2 ? 8 : 4;
    e=multiply(t,normalized(phi));
    const auto two=from_integer<N>(2);
    for (std::int64_t i=0; i<twice; ++i) e=multiply(e,add(two,e));
  }
  if (x.radius) {
    // |expm1(c+d)-expm1(c)| <= e^|c| |d| e^|d| <= 4|d| for |c| < 1, |d| <= 2^-4.
    const std::int64_t k=x.exponent+64-leading_zeros(x.radius);
    if (k>-4) return unknown<N>();
    e=widen(e,k+2);
  }
  return e;
}

template <std::size_t N> inline Ball<N> one() { return from_integer<N>(1); }

// exp for |x| < 2^40.
template <std::size_t N> inline Ball<N> exp_ball(const Ball<N> &x) {
  if (!x.ok || upper_exponent(x)>40) return unknown<N>();
  if (upper_exponent(x)<0) return add(one<N>(),expm1_small(x));
  const double guess=std::floor(approximate(x)*1.4426950408889634+0.5);
  const std::int64_t k=static_cast<std::int64_t>(guess);
  if (!k) return add(one<N>(),expm1_small(x));
  const auto multiple=multiply(from_integer<N>(static_cast<Word>(k<0 ? -k : k),0,k<0),log2_ball<N>());
  return scale2(add(one<N>(),expm1_small(subtract(x,multiple))),k);
}

template <std::size_t N> inline Ball<N> expm1_ball(const Ball<N> &x) {
  if (!x.ok) return x;
  if (upper_exponent(x)<=0) return expm1_small(x);
  return subtract(exp_ball(x),one<N>());
}

// Alternating series; asks |u| < 2^-20.
template <std::size_t N> inline Ball<N> log1p_series(const Ball<N> &u) {
  if (!u.ok || u.exact_zero()) return u;
  const std::int64_t b=-upper_exponent(u);  // |u| < 2^-b
  if (b<20) return unknown<N>();
  Ball<N> power=u, sum=u;
  std::uint32_t k=1;
  std::int64_t bits=b;
  while (bits<static_cast<std::int64_t>(64*N)+2) {
    ++k;
    bits+=b;
    power=negate(multiply(power,u));
    sum=add(sum,divide_small(power,k));
  }
  // Omitted: at most |u|^(k+1)/((k+1)(1-|u|)) < 2^(-b(k+1)).
  return widen(sum,-b-bits);
}

// log(1+d) for d in about (-1/2, 1]. With L a double, log(1+d) = L+log(1+u) where
// u = (1+d)e^(-L)-1 = d+E+dE and E = expm1(-L).
template <std::size_t N> inline Ball<N> log1p_ball(const Ball<N> &d) {
  if (!d.ok || d.exact_zero()) return d;
  if (upper_exponent(d)<-40) return log1p_series(d);
  const double guess=std::log1p(approximate(d));
  if (!(guess>-0.99 && guess<0.99)) return unknown<N>();
  const auto L=from_double<N>(guess);
  const auto E=expm1_small(negate(L));
  return add(L,log1p_series(add(add(d,E),multiply(d,E))));
}

// log of a positive ball: y = 2^k m with m near [0.707, 1.414].
template <std::size_t N> inline Ball<N> log_ball(Ball<N> y) {
  y=normalized(y,56);
  if (!y.signed_nonzero() || y.negative || !(y.magnitude[N-1]>>63)) return unknown<N>();
  std::int64_t k=y.exponent+static_cast<std::int64_t>(64*N);
  if (y.magnitude[N-1]<0xb504f333f9de6484ull) --k;
  y.exponent-=k;
  const auto part=log1p_ball(subtract(y,one<N>()));
  if (!k) return part;
  return add(multiply(from_integer<N>(static_cast<Word>(k<0 ? -k : k),0,k<0),log2_ball<N>()),part);
}

}  // namespace correct_rounding
}  // namespace cppunivariate
