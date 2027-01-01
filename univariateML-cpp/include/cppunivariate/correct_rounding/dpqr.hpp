// Correctly rounded d/p/q for exp, weibull and logis: opt-in, never included by
// the package. A call returns the binary64 word nearest (ties to even) to the
// exact function of its exact binary64 arguments, or Status::Undecided.
// Formulas, exact cases and proofs:
// dev/research/evaluations/2026-12-22-rounded-dpqr.md.
//
// Parameters follow the family headers: exp(rate), weibull(shape, scale),
// logis(location, scale). Values that round to zero keep the sign of the exact
// value, and an exact zero is +0.
#pragma once

#include "../core/libm.hpp"
#include "elementary.hpp"

#include <type_traits>

namespace cppunivariate {
namespace correct_rounding {

enum class Status {
  Rounded,    // value is the nearest-even word
  Undecided,  // no enclosure up to 4096 bits settled the word; value is NaN
  Invalid     // outside the parameter or argument domain; value is NaN
};
struct Result {
  double value;
  Status status;
  int bits;  // working precision that decided, 0 for a boundary value
};

namespace detail {
constexpr double infinity=std::numeric_limits<double>::infinity();
inline Result invalid() { return {std::numeric_limits<double>::quiet_NaN(),Status::Invalid,0}; }
inline Result boundary(double value) { return {value,Status::Rounded,0}; }

template <std::size_t N> using Size=std::integral_constant<std::size_t,N>;

template <std::size_t N, typename Function>
inline Result refine(const Function &f) {
  double value=0;
  if (round_ball(f(Size<N>{}),value)) return {value,Status::Rounded,static_cast<int>(64*N)};
  if constexpr (N<64) return refine<2*N>(f);
  else return {std::numeric_limits<double>::quiet_NaN(),Status::Undecided,static_cast<int>(64*N)};
}

inline bool nan(double x) { return x!=x; }
inline bool positive(double x) { return x>0 && x<infinity; }
inline bool finite(double x) { return x>-infinity && x<infinity; }

// odd*2^exponent; zero has odd=0.
struct Dyadic { Word odd; std::int64_t exponent; };
inline Dyadic dyadic(double x) {
  const Decoded d=decode(x);
  Dyadic out{d.integer,d.exponent};
  while (out.odd && !(out.odd&1)) { out.odd>>=1; ++out.exponent; }
  return out;
}

// a^k if it is below 2^64, otherwise 0. Asks a >= 1.
inline Word integer_power(Word a, Word k) {
  if (a==1) return 1;
  if (k>64) return 0;
  Word out=1;
  for (Word i=0; i<k; ++i) {
    const Wide p=wide_product(out,a);
    if (p.high) return 0;
    out=p.low;
  }
  return out;
}

// The integer u with u^k = a, or 0 if there is none (or the guess missed it,
// which can only cost a decision, never change one).
inline Word integer_root(Word a, Word k) {
  if (a==1 || k==1) return a;
  if (k>64) return 0;
  const double g=std::floor(libm::pow(static_cast<double>(a),1.0/static_cast<double>(k))+0.5);
  if (!(g>=1 && g<4294967297.0)) return 0;
  const Word u=static_cast<Word>(g);
  for (Word c : {u,u+1,u-1}) if (c && integer_power(c,k)==a) return c;
  return 0;
}

// base^(power/root) for base = odd*2^exponent > 0, when it is a dyadic number
// whose odd part is below 2^64. With power/root in lowest terms a dyadic value
// forces base to be a perfect root-th power.
inline bool exact_power(Dyadic base, double exponent, bool inverse, Dyadic &out) {
  const Dyadic k=dyadic(exponent);  // positive
  if (base.odd==1 && base.exponent==0) { out=base; return true; }
  // Split the exponent as numerator*2^twos/denominator, all odd parts coprime.
  const std::int64_t twos=inverse ? -k.exponent : k.exponent;
  const Word numerator=inverse ? 1 : k.odd, denominator=inverse ? k.odd : 1;
  if (denominator>1) {
    const auto d=static_cast<std::int64_t>(denominator);
    if (base.exponent%d) return false;
    base.exponent/=d;
    base.odd=integer_root(base.odd,denominator);
    if (!base.odd) return false;
  }
  for (std::int64_t i=twos; i<0; ++i) {
    if (base.odd==1 && base.exponent==0) break;
    if (base.exponent%2) return false;
    base.exponent/=2;
    base.odd=integer_root(base.odd,2);
    if (!base.odd) return false;
  }
  if (base.odd==1 && base.exponent==0) { out=base; return true; }
  if (twos>12 || numerator>(Word(1)<<12)) return false;
  const Word power=numerator<<(twos>0 ? twos : 0);
  out.odd=integer_power(base.odd,power);
  out.exponent=base.exponent*static_cast<std::int64_t>(power);
  return out.odd!=0;
}

template <std::size_t N> inline Ball<N> ball(Dyadic a) { return from_integer<N>(a.odd,a.exponent); }

constexpr std::int64_t far=20;    // |hazard| or |z| beyond 2^20
constexpr std::int64_t wide=40;   // the range of exp_ball

// log(1-e^-h), h > 0. The second form has h >= 0.49.
template <std::size_t N> inline Ball<N> log_one_minus_exp(const Ball<N> &h) {
  if (upper_exponent(h)<=0) return log_ball(negate(expm1_ball(negate(h))));
  return log1p_ball(negate(exp_ball(negate(h))));
}

// The four probabilities of a cumulative hazard h > 0.
template <std::size_t N>
inline Ball<N> hazard_ball(const Ball<N> &h, bool lower, bool log) {
  if (log && !lower) return negate(h);
  if (at_least(h,far)) {
    if (log) return add_tiny(Ball<N>{},-1);
    return lower ? add_tiny(one<N>(),-1) : add_tiny(Ball<N>{},1);
  }
  if (log) return log_one_minus_exp(h);
  return lower ? negate(expm1_ball(negate(h))) : exp_ball(negate(h));
}

// a*e^-h with 0 < a < 2^4000. Small h leaves the sign of the correction to a.
template <std::size_t N> inline Ball<N> damped(const Ball<N> &a, const Ball<N> &h) {
  if (upper_exponent(h)<-10) return add(a,multiply(a,expm1_ball(negate(h))));
  return multiply(a,exp_ball(negate(h)));
}

// H = -log(1-F) at a natural or log probability strictly inside its range.
template <std::size_t N> inline Ball<N> cumulative_hazard(double p, bool lower, bool log) {
  const auto P=from_double<N>(p);
  if (log) return lower ? negate(log_one_minus_exp(negate(P))) : negate(P);
  if (!lower) return negate(log_ball(P));
  if (p<=0.5) return negate(log1p_ball(negate(P)));
  return negate(log_ball(subtract(one<N>(),P)));
}

// 0: interior. 1: the lower endpoint. 2: the upper endpoint. 3: invalid.
inline int probability_kind(double p, bool lower, bool log) {
  if (nan(p)) return 3;
  if (log) {
    if (p>0) return 3;
    if (p==0) return lower ? 2 : 1;
    return p==-infinity ? (lower ? 1 : 2) : 0;
  }
  if (!(p>=0 && p<=1)) return 3;
  if (p==0) return lower ? 1 : 2;
  if (p==1) return lower ? 2 : 1;
  return 0;
}
inline double empty_tail(bool log) { return log ? -infinity : 0.0; }
inline double full_tail(bool log) { return log ? 0.0 : 1.0; }
}  // namespace detail

// ---- exp(rate) ----

inline Result dexp(double x, double rate, bool log) {
  if (!detail::positive(rate) || detail::nan(x)) return detail::invalid();
  if (x<0 || x==detail::infinity) return detail::boundary(detail::empty_tail(log));
  return detail::refine<2>([=](auto size) {
    constexpr std::size_t N=decltype(size)::value;
    const auto r=from_double<N>(rate), h=multiply(r,from_double<N>(x));
    if (log) return subtract(log_ball(r),h);
    if (h.exact_zero()) return r;
    return at_least(h,detail::far) ? add_tiny(Ball<N>{},1) : detail::damped(r,h);
  });
}

inline Result pexp(double q, double rate, bool lower_tail, bool log_p) {
  if (!detail::positive(rate) || detail::nan(q)) return detail::invalid();
  if (q<=0) return detail::boundary(lower_tail ? detail::empty_tail(log_p) : detail::full_tail(log_p));
  if (q==detail::infinity) return detail::boundary(lower_tail ? detail::full_tail(log_p) : detail::empty_tail(log_p));
  return detail::refine<2>([=](auto size) {
    constexpr std::size_t N=decltype(size)::value;
    return detail::hazard_ball(multiply(from_double<N>(rate),from_double<N>(q)),lower_tail,log_p);
  });
}

inline Result qexp(double p, double rate, bool lower_tail, bool log_p) {
  if (!detail::positive(rate)) return detail::invalid();
  const int kind=detail::probability_kind(p,lower_tail,log_p);
  if (kind==3) return detail::invalid();
  if (kind) return detail::boundary(kind==1 ? 0.0 : detail::infinity);
  return detail::refine<2>([=](auto size) {
    constexpr std::size_t N=decltype(size)::value;
    if (log_p && lower_tail && p<-0x1p20) return add_tiny(Ball<N>{},1);
    return divide(detail::cumulative_hazard<N>(p,lower_tail,log_p),from_double<N>(rate));
  });
}

// ---- weibull(shape, scale) ----

namespace detail {
inline bool weibull_domain(double shape, double scale) { return positive(shape) && positive(scale); }

// (x/scale)^shape when that is dyadic with an odd part below 2^64.
inline bool exact_hazard(double x, double shape, double scale, Dyadic &h) {
  const Dyadic a=dyadic(x), b=dyadic(scale);
  if (a.odd%b.odd) return false;
  return exact_power({a.odd/b.odd,a.exponent-b.exponent},shape,false,h);
}

template <std::size_t N> inline Ball<N> log_ratio(double x, double scale) {
  const auto a=from_double<N>(x), b=from_double<N>(scale);
  if (x>0.75*scale && 0.75*x<scale) return log1p_ball(divide(subtract(a,b),b));
  return log_ball(divide(a,b));
}
}  // namespace detail

inline Result dweibull(double x, double shape, double scale, bool log) {
  if (!detail::weibull_domain(shape,scale) || detail::nan(x)) return detail::invalid();
  if (x<0 || x==detail::infinity) return detail::boundary(detail::empty_tail(log));
  if (x==0 && shape<1) return detail::boundary(detail::infinity);
  if (x==0 && shape>1) return detail::boundary(detail::empty_tail(log));
  detail::Dyadic known{0,0};
  const bool dyadic=x>0 && detail::exact_hazard(x,shape,scale,known);
  return detail::refine<2>([=](auto size) {
    constexpr std::size_t N=decltype(size)::value;
    if (x==0) {
      const auto s=from_double<N>(scale);
      return log ? negate(log_ball(s)) : divide(one<N>(),s);
    }
    const auto k=from_double<N>(shape), X=from_double<N>(x);
    if (dyadic) {
      // f = A e^-h with A = k h/x rational; A = 1 makes log f = -h dyadic.
      const auto h=detail::ball<N>(known), A=divide(multiply(k,h),X);
      if (log) return subtract(log_ball(A),h);
      return at_least(h,detail::far) ? add_tiny(Ball<N>{},1) : detail::damped(A,h);
    }
    const auto L=multiply(k,detail::log_ratio<N>(x,scale)), front=divide(k,X);
    if (upper_exponent(L)>detail::wide) {
      if (!at_least(L,detail::wide-4)) return unknown<N>();
      if (!log) return add_tiny(Ball<N>{},1);
      // log f = log(k/x)+L-e^L: below -2^1024, or L plus a small known part.
      return L.negative ? add_tiny(add(log_ball(front),L),-1) : from_integer<N>(1,2048,true);
    }
    const auto h=exp_ball(L);
    if (log) return subtract(add(log_ball(front),L),h);
    return at_least(h,detail::far) ? add_tiny(Ball<N>{},1) : detail::damped(multiply(front,h),h);
  });
}

inline Result pweibull(double q, double shape, double scale, bool lower_tail, bool log_p) {
  if (!detail::weibull_domain(shape,scale) || detail::nan(q)) return detail::invalid();
  if (q<=0) return detail::boundary(lower_tail ? detail::empty_tail(log_p) : detail::full_tail(log_p));
  if (q==detail::infinity) return detail::boundary(lower_tail ? detail::full_tail(log_p) : detail::empty_tail(log_p));
  detail::Dyadic known{0,0};
  const bool dyadic=detail::exact_hazard(q,shape,scale,known);
  return detail::refine<2>([=](auto size) {
    constexpr std::size_t N=decltype(size)::value;
    if (dyadic) return detail::hazard_ball(detail::ball<N>(known),lower_tail,log_p);
    const auto L=multiply(from_double<N>(shape),detail::log_ratio<N>(q,scale));
    if (upper_exponent(L)>detail::wide) {
      if (!at_least(L,detail::wide-4)) return unknown<N>();
      const auto zero=Ball<N>{};
      if (!L.negative) {  // h > 2^2048
        if (log_p) return lower_tail ? add_tiny(zero,-1) : from_integer<N>(1,2048,true);
        return lower_tail ? add_tiny(one<N>(),-1) : add_tiny(zero,1);
      }
      if (log_p) return lower_tail ? add_tiny(L,-1) : add_tiny(zero,-1);
      return lower_tail ? add_tiny(zero,1) : add_tiny(one<N>(),-1);
    }
    return detail::hazard_ball(exp_ball(L),lower_tail,log_p);
  });
}

inline Result qweibull(double p, double shape, double scale, bool lower_tail, bool log_p) {
  if (!detail::weibull_domain(shape,scale)) return detail::invalid();
  const int kind=detail::probability_kind(p,lower_tail,log_p);
  if (kind==3) return detail::invalid();
  if (kind) return detail::boundary(kind==1 ? 0.0 : detail::infinity);
  detail::Dyadic known{0,0};
  const bool dyadic=log_p && !lower_tail && detail::exact_power(detail::dyadic(p),shape,true,known);
  return detail::refine<2>([=](auto size) {
    constexpr std::size_t N=decltype(size)::value;
    const auto s=from_double<N>(scale);
    if (dyadic) return multiply(s,detail::ball<N>(known));
    // log H = p+log(-log(1-e^p)/e^p) = p+(a value in (0,e^p)) far in the tail.
    const auto log_hazard=log_p && lower_tail && p<-0x1p20
        ? add_tiny(from_double<N>(p),1)
        : log_ball(detail::cumulative_hazard<N>(p,lower_tail,log_p));
    const auto L=divide(log_hazard,from_double<N>(shape));
    if (upper_exponent(L)>detail::wide) {
      if (!at_least(L,detail::wide-4)) return unknown<N>();
      return L.negative ? add_tiny(Ball<N>{},1) : from_integer<N>(1,2048);
    }
    return multiply(s,exp_ball(L));
  });
}

// ---- logis(location, scale) ----

namespace detail {
inline bool logistic_domain(double location, double scale) { return finite(location) && positive(scale); }
// (x-location)/scale
template <std::size_t N> inline Ball<N> standardize(double x, double location, double scale) {
  return divide(subtract(from_double<N>(x),from_double<N>(location)),from_double<N>(scale));
}
}  // namespace detail

inline Result dlogis(double x, double location, double scale, bool log) {
  if (!detail::logistic_domain(location,scale) || detail::nan(x)) return detail::invalid();
  if (!detail::finite(x)) return detail::boundary(detail::empty_tail(log));
  return detail::refine<2>([=](auto size) {
    constexpr std::size_t N=decltype(size)::value;
    const auto s=from_double<N>(scale);
    const auto minus_log_4s=[&] { return negate(log_ball(scale2(s,2))); };
    if (x==location) return log ? minus_log_4s() : divide(one<N>(),scale2(s,2));
    auto a=detail::standardize<N>(x,location,scale);
    a.negative=true;  // -|z|
    if (at_least(a,detail::far)) {
      if (!log) return add_tiny(Ball<N>{},1);
      return scale==1 ? add_tiny(a,-1) : add(a,add_tiny(negate(log_ball(s)),-1));
    }
    if (upper_exponent(a)<=0) {
      // f = 1/(4s cosh(z/2)^2) and sinh(z/2)^2 = E^2/(4(1+E)), E = expm1(-|z|).
      const auto E=expm1_ball(a);
      const auto square=divide(multiply(E,E),scale2(add(one<N>(),E),2));
      if (log) return subtract(minus_log_4s(),log1p_ball(square));
      return divide(one<N>(),multiply(scale2(s,2),add(one<N>(),square)));
    }
    const auto w=exp_ball(a);
    if (!log) {
      const auto c=add(one<N>(),w);
      return divide(w,multiply(s,multiply(c,c)));
    }
    const auto twice=scale2(log1p_ball(w),1);
    return add(a,scale==1 ? negate(twice) : negate(add(log_ball(s),twice)));
  });
}

inline Result plogis(double q, double location, double scale, bool lower_tail, bool log_p) {
  if (!detail::logistic_domain(location,scale) || detail::nan(q)) return detail::invalid();
  const bool small=(q<=location)==lower_tail || q==location;  // the tail is at most 1/2
  if (!detail::finite(q))
    return detail::boundary(small ? detail::empty_tail(log_p) : detail::full_tail(log_p));
  return detail::refine<2>([=](auto size) {
    constexpr std::size_t N=decltype(size)::value;
    auto a=detail::standardize<N>(q,location,scale);
    if (!a.exact_zero()) a.negative=true;
    if (at_least(a,detail::far)) {
      if (small) return add_tiny(log_p ? a : Ball<N>{},log_p ? -1 : 1);
      return add_tiny(log_p ? Ball<N>{} : one<N>(),-1);
    }
    const auto w=exp_ball(a);
    if (log_p) {
      const auto correction=negate(log1p_ball(w));
      return small ? add(a,correction) : correction;
    }
    return divide(small ? w : one<N>(),add(one<N>(),w));
  });
}

inline Result qlogis(double p, double location, double scale, bool lower_tail, bool log_p) {
  if (!detail::logistic_domain(location,scale)) return detail::invalid();
  const int kind=detail::probability_kind(p,lower_tail,log_p);
  if (kind==3) return detail::invalid();
  if (kind) return detail::boundary(kind==1 ? -detail::infinity : detail::infinity);
  if (!log_p && p==0.5) return detail::boundary(location==0 ? 0.0 : location);
  return detail::refine<2>([=](auto size) {
    constexpr std::size_t N=decltype(size)::value;
    const auto m=from_double<N>(location), P=from_double<N>(p);
    // Q = m+s logit(tail), with s negative for the upper tail.
    const auto s=from_double<N>(lower_tail ? scale : -scale);
    if (log_p) {
      if (p>=-1) return add(m,multiply(s,subtract(P,log_ball(negate(expm1_ball(P))))));
      // logit = p-log(1-e^p): keep the exact part m+s p apart.
      const auto line=add(m,multiply(s,P));
      if (p<-0x1p20) return add_tiny(line,lower_tail ? 1 : -1);
      return add(line,negate(multiply(s,log1p_ball(negate(exp_ball(P))))));
    }
    const auto complement=subtract(one<N>(),P);
    const auto logit=p>0.4 && p<0.6
        ? log1p_ball(divide(subtract(scale2(P,1),one<N>()),complement))
        : log_ball(divide(P,complement));
    return add(m,multiply(s,logit));
  });
}

}  // namespace correct_rounding
}  // namespace cppunivariate
