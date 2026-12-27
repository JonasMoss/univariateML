// Standardized Fernandez-Steel fits with fixed skew. See skewged64.md.
#pragma once
#include "ged64.hpp"

namespace certified64::skewged {
using ged::Fit;
using Data=std::vector<double>;

namespace detail {
using namespace balls;
using ged::detail::power;
using ged::detail::gamma;
using Word=std::uint64_t;

struct Model {
  Ball p, xi, k, offset, spread;
  Model(double shape,double skew) : p(Ball::binary(shape)), xi(Ball::binary(skew)) {
    Ball m;
    if (shape==2 || shape==1) {
      k=shape==2 ? sqrt(Ball(1)/2) : sqrt(Ball(2));
      m=shape==2 ? sqrt(2/pi()) : 1/k;
    } else {
      const Ball g1=gamma(1/p), g3=gamma(3/p);
      k=sqrt(g3/g1);
      m=gamma(2/p)/sqrt(g1*g3);
    }
    const Ball d=xi-1/xi;
    offset=m*d;
    spread=sqrt(1+(1-m*m)*d*d);
  }

  // Loss at the raw mode, before the common scale multiplier.
  Ball loss(const Data& xs,const Ball& mode) const {
    Ball sum;
    for (double x:xs) {
      const Ball v=Ball::binary(x)-mode;
      if (v>0) sum+=power(v/xi,p);
      else if (v<0) sum+=power(-v*xi,p);
      else if (!arb_is_zero(v.raw()))
        sum+=error(power(v.abs_upper()*(xi+1/xi),p).abs_upper());
    }
    return sum;
  }

  // Minimize asymmetric power loss. A pair gives median interval endpoints.
  std::optional<std::pair<Ball,Ball>> modes(const Data& xs) const {
    Ball l=Ball::binary(xs.front()), r=Ball::binary(xs.back());
    if (xs.front()==xs.back()) return std::make_pair(l,l);
    if (arb_equal_si(p.raw(),1)) {
      for (std::size_t j=1;j<=xs.size();++j) {
        const Ball d=j*xi*xi-(xs.size()-j);
        if (d<0) continue;
        if (!(d>0 || arb_is_zero(d.raw()))) return {};
        return std::make_pair(Ball::binary(xs[j-1]),Ball::binary(xs[d>0 ? j-1 : j]));
      }
      return {};
    }
    if (p<1) {
      // Between knots the loss is strictly concave.
      std::vector<std::pair<Ball,Ball>> candidates;
      for (std::size_t i=0;i<xs.size();++i) if (!i || xs[i]!=xs[i-1]) {
        const Ball a=Ball::binary(xs[i]);
        candidates.emplace_back(a,loss(xs,a));
      }
      for (const auto& a:candidates) {
        bool best=true;
        for (const auto& b:candidates)
          if (&a!=&b && !(a.second<b.second)) {best=false; break;}
        if (best) return std::make_pair(a.first,a.first);
      }
      return {};
    }
    for (slong i=0;i<prec-8;++i) {
      const Ball m=((l+r)/2).mid();
      if (!(l<m && m<r)) break;
      Ball score;
      for (double x:xs) {
        const Ball d=m-Ball::binary(x);
        if (d>0) score+=xi*power(d*xi,p-1);
        else if (d<0) score-=power(-d/xi,p-1)/xi;
        else if (!arb_is_zero(d.raw())) return {};
      }
      if (score>0) r=m;
      else if (score<0) l=m;
      else if (arb_is_zero(score.raw())) return std::make_pair(m,m);
      else break;
    }
    Ball hull;
    arb_union(hull.raw(),l.raw(),r.raw(),prec);
    return std::make_pair(hull,hull);
  }

  // Sign of optimal public SD minus cut. Use the score in inverse SD.
  std::optional<int> compare(const Data& xs,double mean,const Ball& cut) const {
    Ball score=-Ball(xs.size());
    for (double x:xs) {
      const Ball d=k*spread*(Ball::binary(x)-Ball::binary(mean))/cut;
      if (arb_is_zero(d.raw())) continue;
      const Ball z=d+k*offset;
      if (z>0) score+=p*d*power(z/xi,p-1)/xi;
      else if (z<0) score-=p*d*xi*power(-z*xi,p-1);
      else if (p>1 && arb_is_zero(z.raw())) continue;
      else return {};
    }
    if (score>0) return 1;
    if (score<0) return -1;
    if (arb_is_zero(score.raw())) return 0;
    return {};
  }
};

inline double decode(Word w) {
  double d;
  std::memcpy(&d,&w,sizeof d);
  return d;
}

inline Fit scale(const Data& xs,double mean,const Model& model) {
  constexpr Word inf=Word(0x7ff)<<52;
  Word lo=0, hi=inf;
  while (lo<hi) {
    const Word w=lo+(hi-lo)/2;
    const Ball next=w+1==inf ? pow2(1024) : Ball::binary(decode(w+1));
    const auto sign=model.compare(xs,mean,(Ball::binary(decode(w))+next)/2);
    if (!sign) return {Status::Unresolved};
    if (*sign>0 || (*sign==0 && (w&1))) lo=w+1;
    else hi=w;
  }
  if (lo==inf) return {Status::OutOfRange};
  Fit out{Status::Certified};
  out.sd=decode(lo);
  out.in_domain=lo!=0;
  return out;
}
inline bool overflow(const Ball& x) {
  return arb_ge(abs(x).raw(),(pow2(1024)-pow2(970)).raw());
}
} // namespace detail

inline Fit sged(Data xs,double shape,double skew,std::optional<double> mean={},
                std::optional<double> sd={}) {
  using namespace detail;
  if (!(skew>0) || !std::isfinite(skew)) return {Status::Invalid};
  if (skew==1) return ged::fit(std::move(xs),shape,mean,sd);
  if (xs.empty() || !(shape>0) || !std::isfinite(shape) || (mean && sd) ||
      (mean && !std::isfinite(*mean)) || (sd && (!std::isfinite(*sd) || !(*sd>0))))
    return {Status::Invalid};
  for (double x:xs) if (!std::isfinite(x)) return {Status::Invalid};
  if (!sd && std::all_of(xs.begin(),xs.end(),[&](double x){return x==mean.value_or(xs.front());}))
    return {Status::Unbounded};
  if (xs.size()>128 || (shape<1 && (mean || xs.size()>32))) return {Status::Unresolved};
  std::sort(xs.begin(),xs.end());
  for (int bits:{160,384,1280,2560,4608}) {
    Precision guard(bits);
    const Model model(shape,skew);
    if (!(model.k>0 && model.spread>0)) continue;
    if (mean) {
      const Fit result=scale(xs,*mean,model);
      if (result.status!=Status::Unresolved) return result;
      continue;
    }
    const auto modes=model.modes(xs);
    if (!modes) continue;
    const auto& [l,r]=*modes;
    const bool interval=l<r;
    Fit out{interval ? Status::Multiple : Status::Certified};
    Ball shift;
    if (sd) shift=model.offset*Ball::binary(*sd)/model.spread;
    else {
      const Ball total=model.loss(xs,l), loss=total/xs.size();
      if (!(loss>0)) continue;
      const Ball raw=shape==2 ? sqrt(loss) : power(model.p*loss,1/model.p)*model.k;
      const Ball sigma=model.spread*raw;
      if (overflow(sigma)) return {Status::OutOfRange};
      out.sd=rounded(sigma);
      if (!out.sd) continue;
      // Multiply before division so an exact dyadic shift can survive
      // cancellation of odd factors of the sample size at a midpoint.
      shift=shape==1 ? (model.xi-1/model.xi)*total/xs.size() : model.offset*raw;
    }
    if (overflow(l+shift) || overflow(r+shift)) return {Status::OutOfRange};
    const auto a=rounded(l+shift), b=rounded(r+shift);
    if (!a || !b) continue;
    if (interval) {
      out.locations={*a,*b};
      out.interval=true;
    } else out.mean=*a;
    out.in_domain=!out.sd || *out.sd>0;
    return out;
  }
  return {Status::Unresolved};
}

inline Fit snorm(Data xs,double skew,std::optional<double> mean={},std::optional<double> sd={}) {
  return sged(std::move(xs),2,skew,mean,sd);
}
} // namespace certified64::skewged
