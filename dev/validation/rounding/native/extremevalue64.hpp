// Conditional extreme-value pilots. See extremevalue64.md for scope.
#pragma once
#include "arb64.hpp"
#include <boost/multiprecision/cpp_int.hpp>
#include <algorithm>
#include <vector>

namespace certified64::extreme {
using Data = std::vector<double>;
namespace detail {
using Q = boost::multiprecision::cpp_rational;
using I = boost::multiprecision::cpp_int;
using Word = std::uint64_t;
using Sign = std::optional<int>;
using balls::Ball;

inline bool valid(const Data& x) {
  return !x.empty() && std::all_of(x.begin(),x.end(),[](double d){return std::isfinite(d);});
}
inline int sign(const Q& v) { return (v>0)-(v<0); }
inline double decode(Word w) {
  double d;
  std::memcpy(&d,&w,sizeof d);
  return d;
}

// Compare target minus cut. Search magnitude after resolving the sign,
// including the sign of a nonzero target rounding to zero.
template<class F>
Result<1> search(F compare, bool positive=false) {
  constexpr Word inf=Word(0x7ff)<<52;
  const Sign s=positive ? Sign(1) : compare(Q(0));
  if (!s) return {Status::Unresolved};
  if (!*s) return {Status::Certified,std::array<double,1>{0.}};
  Word lo=0, hi=inf;
  while (lo<hi) {
    const Word w=lo+(hi-lo)/2;
    const Q right=w+1==inf ? Q(I(1)<<1024) : Q(decode(w+1));
    const Q cut=*s*(Q(decode(w))+right)/2;
    const Sign v=compare(cut);
    if (!v) return {Status::Unresolved};
    if (*v * *s>0 || (!*v && (w&1))) lo=w+1;
    else hi=w;
  }
  if (lo==inf) return {Status::OutOfRange};
  return {Status::Certified,std::array<double,1>{*s<0 ? -decode(lo) : decode(lo)}};
}
inline Result<1> exact(const Q& y) {
  return search([&](const Q& c)->Sign {return sign(y-c);});
}
inline Result<2> pair(Result<1> m, Result<1> s) {
  if (!m.coefficients) return {m.status};
  if (!s.coefficients) return {s.status};
  return {Status::Certified,std::array<double,2>{m.coefficients->front(),s.coefficients->front()},
          m.in_domain && s.in_domain};
}
} // namespace detail

// Known threshold and shape. For a free threshold, use gpd_joint below.
inline Result<1> gpd_scale(const Data& x, double mu, double xi) {
  using namespace detail;
  if (!valid(x) || !std::isfinite(mu) || !std::isfinite(xi)) return {Status::Invalid};
  const auto [l,h]=std::minmax_element(x.begin(),x.end());
  if (*l<mu) return {Status::Invalid};
  if (*h==mu || xi < -1) return {Status::Unbounded};
  const Q k(xi), M=Q(*h)-mu;
  if (xi>0) {
    const auto zeros=std::count(x.begin(),x.end(),mu);
    const Q balance=Q(x.size())-(1+k)*zeros;
    if (balance<0) return {Status::Unbounded};
    if (!balance) return {Status::Unattained};
  }
  if (x.size()>128 && xi!=-1) return {Status::Unresolved};
  std::vector<Q> excess;
  if (xi!=-1) for (double v:x) if (v>mu) excess.emplace_back(Q(v)-mu);
  auto r=search([&](const Q& s)->Sign {
    if (xi==-1) return sign(M-s);
    if (s+k*M<=0) return 1;
    Q score=-Q(x.size());
    for (const Q& d:excess) score+=(1+k)*d/(s+k*d);
    return sign(score);
  },true);
  if (r.coefficients) {
    const Q s(r.coefficients->front());
    r.in_domain=s>0 && (xi==-1 ? s>=M : s+k*M>0);
  }
  return r;
}

inline Result<2> gpd_joint(const Data& x, double xi) {
  if (!detail::valid(x)) return {Status::Invalid};
  const double minimum=*std::min_element(x.begin(),x.end());
  const double m=minimum==0 ? 0.0 : minimum;  // Exact zero rounds to +0.
  return detail::pair({Status::Certified,std::array<double,1>{m}},gpd_scale(x,m,xi));
}

namespace detail {
// Search cuts have at most 54 significant binary digits. Reconstruct
// them exactly in Arb, including the half-subnormal and overflow cuts.
inline Ball dyadic(const Q& c) {
  if (!c) return 0;
  I a=numerator(c);
  const bool neg=a<0;
  if (neg) a=-a;
  const int j=lsb(a);
  const int e=j-static_cast<int>(msb(denominator(c)));
  Ball v=Ball((a>>j).convert_to<Word>())*balls::pow2(e);
  return neg ? -v : v;
}
inline Sign location_sign(const Data& x, double sigma, double xi, const Q& c) {
  const Q k(xi), s(sigma);
  for (double v:x)
    if (s+k*(Q(v)-c)<=0) return xi>0 ? -1 : 1;
  for (int bits:{160,384,1280,4608,9216}) {
    balls::Precision guard(bits);
    const Ball b=Ball::binary(xi), scale=Ball::binary(sigma), m=dyadic(c);
    Ball score;
    for (double v:x) {
      const Ball z=(Ball::binary(v)-m)/scale;
      if (!xi) score-=balls::expm1(-z);
      else {
        const Ball u=b*z;
        score+=(b-balls::expm1(-balls::log1p(u)/b))/(1+u);
      }
    }
    if (score>0) return 1;
    if (score<0) return -1;
    if (arb_is_zero(score.raw())) return 0;
    // Small reciprocal integer shapes have a rational score even at ties.
    if (bits==384 && xi && numerator(k)==sign(k) && denominator(k)<=8) {
      const int power=(-1/k).convert_to<int>();
      Q total=0;
      for (double v:x) {
        const Q t=1+k*(Q(v)-c)/s;
        Q y=1;
        for (int j=0;j<std::abs(power);++j) y*=power>0 ? t : 1/t;
        total+=(1+k-y)/t;
      }
      return sign(total);
    }
  }
  return {};
}
} // namespace detail

inline Result<1> gev_location(const Data& x, double sigma, double xi) {
  using namespace detail;
  if (!valid(x) || !std::isfinite(sigma) || sigma<=0 || !std::isfinite(xi))
    return {Status::Invalid};
  if (xi < -1) return {Status::Unbounded};
  const auto [l,h]=std::minmax_element(x.begin(),x.end());
  if (x.size()>128 && xi!=-1) return {Status::Unresolved};
  auto r=xi==-1 ? exact(Q(*h)-sigma) :
      search([&](const Q& c){return location_sign(x,sigma,xi,c);});
  if (r.coefficients) {
    const Q gap=Q(sigma)+Q(xi)*(Q(xi>0 ? *l : *h)-r.coefficients->front());
    r.in_domain=xi==-1 ? gap>=0 : gap>0;
  }
  return r;
}

// Reverse exponential (xi = -1).
inline Result<1> reverse_scale(const Data& x, double mu) {
  using namespace detail;
  if (!valid(x) || !std::isfinite(mu)) return {Status::Invalid};
  Q sum=0;
  for (double v:x) sum+=Q(mu)-v;
  const Q bound=Q(*std::max_element(x.begin(),x.end()))-mu;
  const Q s=std::max(bound,Q(sum/x.size()));
  if (!s) return {Status::Unbounded};
  auto r=exact(s);
  if (r.coefficients) r.in_domain=r.coefficients->front()>0 && Q(r.coefficients->front())>=bound;
  return r;
}
inline Result<2> reverse_joint(const Data& x) {
  using namespace detail;
  if (!valid(x)) return {Status::Invalid};
  const Q M(*std::max_element(x.begin(),x.end()));
  Q sum=0;
  for (double v:x) sum+=M-v;
  if (!sum) return {Status::Unbounded};
  const Q s=sum/x.size();
  auto r=pair(exact(M-s),exact(s));
  if (r.coefficients) {
    const auto [m,d]=*r.coefficients;
    r.in_domain=d>0 && Q(m)+d>=M;
  }
  return r;
}

// All three coordinates free in the fitted shape range [-1,1].
inline Result<3> gev_two_point(const Data& x) {
  if (!detail::valid(x)) return {Status::Invalid};
  const auto [l,h]=std::minmax_element(x.begin(),x.end());
  const auto n=static_cast<std::size_t>(std::count(x.begin(),x.end(),*l));
  if (n>x.size()-n) return {Status::Unbounded};
  for (double v:x) if (v!=*l && v!=*h) return {Status::Unresolved};
  const auto r=reverse_joint(x);
  if (!r.coefficients) return {r.status};
  const auto [m,s]=*r.coefficients;
  return {Status::Certified,std::array<double,3>{m,s,-1},r.in_domain};
}
} // namespace certified64::extreme
