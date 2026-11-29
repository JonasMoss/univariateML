#pragma once
#include "../../core/outcome.hpp"
#include "../../core/maximizer_set.hpp"
#include "tbinom_face_certificate.hpp"
#include "../../core/discrete_stop.hpp"
#include "../pois/tpois_profile.hpp"
#include "../pois/ztpois_mle.hpp"
#include "../binom/dpqr.hpp"
#include "../binom/mle.hpp"
#include "../binom/truncation.hpp"
#include <map>
#include "tbinom_accuracy.hpp"
namespace cppunivariate {
inline truncated_detail::Result tbinom_mle(ispan x, double a, double b, double size, double held=std::numeric_limits<double>::quiet_NaN()) {
  if(x.size()==0)return {0,0,0,truncated_detail::Status::InvalidInput};
  int xmin=x[0],xmax=x[0];for(int v:x){xmin=std::min(xmin,v);xmax=std::max(xmax,v);}
  if(std::isnan(a))a=double(xmin)-1;
  if(std::isnan(b))b=xmax;
  if(!std::isfinite(size)||size<0||size!=std::floor(size)) return {0,0,0,truncated_detail::Status::InvalidInput};
  if(!std::isnan(held)) {
    auto r=truncated_detail::fit(x,a,b,size);
    if(r.status==truncated_detail::Status::InvalidInput)return r;
    if(held<0 || !std::isfinite(held) || held>1)return {0,0,0,truncated_detail::Status::InvalidInput};
    const double lo=std::max(0.,std::floor(a)+1),hi=std::min(std::floor(b),size);
    if(held==0 || held==1) {
      const double point=held==0?0:size;
      if(point<lo||point>hi)return {0,0,0,truncated_detail::Status::InvalidInput};
      for(int v:x)if(v!=point)return {0,0,0,truncated_detail::Status::InvalidInput};
      return {held,0,0,truncated_detail::Status::Ok};
    }
    const double t=std::log(held)-std::log1p(-held);
    auto z=truncated_detail::mass(t,lo,hi,size);
    if(!z.ok)return {0,0,0,truncated_detail::Status::NumericalFailure};
    double ll=0;for(int v:x)ll+=truncated_detail::kernel(v,t,size)-z.logz;
    return {held,ll,0,truncated_detail::Status::Ok};
  }
  // The private fixed-size entry point retains its absolute-kernel
  // evaluation domain. The controlled route evaluates relative masses.
  if(!std::isfinite(special::lgamma(size+1)))
    return {0,0,0,truncated_detail::Status::NumericalFailure};
  auto result=truncated_detail::fit(x,a,b,size);
  if(result.status==truncated_detail::Status::Unidentified)return {.5,0,0,truncated_detail::Status::Ok,{},false};
  return result;
}
// Extends truncated_detail::Status with the one new free-size-and-prob
// escape (the truncated-Poisson face); tpois/profile.hpp is shared with
// other families and is not touched here, so the new value lives in a
// tbinom-local enum instead of truncated_detail::Status itself.
enum class TbinomStatus {
  Ok, InvalidInput, LowerPointMass, UpperPointMass, Unidentified, NumericalFailure, TpoisLimit
};
namespace tbinom_detail {
#ifdef CPPUNIV_SIZE_SEARCH_DIAGNOSTICS
struct SizeSearchDiagnostic { bool certified; double cutoff; double work; };
inline thread_local SizeSearchDiagnostic size_search_diagnostic{false,0,0};
#endif
// Poisson-scale coordinates: eta = log(size * prob / (1-prob)).
// Removing size^x from the combinatorial factor leaves only log1p(-j/size)
// corrections. Unlike lgamma(size-x+1)-lgamma(size+1), this remains accurate
// in the limit size -> infinity. size < 0 denotes the exact Poisson face.
inline double kernel(double k, double eta, double size,int maxit=512) {
  if(k>enumeration_budget(maxit))return std::numeric_limits<double>::quiet_NaN();
  double value=k*eta-special::lgamma(k+1);
  if(size>0)for(std::int64_t j=1;j<k;++j)value+=std::log1p(-j/size);
  return value;
}
// Conditional likelihoods only need kernel ratios to one support atom.
// Cancelling the common factorial/product first makes the cost depend on
// distance from the normalizer's mode, rather than the absolute count.
inline double anchored_kernel(double k,double eta,double size,double anchor,int maxit=512) {
  if(!std::isfinite(k) || !std::isfinite(anchor) || std::abs(k-anchor)>enumeration_budget(maxit))return NAN;
  const double lo=std::min(k,anchor),hi=std::max(k,anchor);
  double value=(hi-lo)*eta;
  for(double j=lo;j<hi;++j) {
    value-=std::log(j+1);
    if(size>0)value+=j<size/2?std::log1p(-j/size):std::log((size-j)/size);
  }
  return k>=anchor?value:-value;
}
struct ProfileMass {double logz,mean;bool ok;double anchor=0,offset=0;};
inline ProfileMass mass(double eta,double lo,double hi,double size,std::int64_t& remaining) {
  const double lambda=std::exp(eta);
  double mode=size<0 ? lambda : lambda/(1+lambda/size)*(1+1/size);
  mode=std::floor(std::max(lo,std::min(hi,mode)));
  if(!std::isfinite(mode))return {0,0,false};
  if(remaining==0)return {0,0,false};
  --remaining;
  double total=1,offset=0;
  for(int direction : {-1,1}) {
    double k=mode,w=1;
    while(true) {
      if((direction<0 && k<=lo)||(direction>0 && k>=hi))break;
      if(remaining==0)return {0,0,false};
      --remaining;
      const double correction=size<0 ? 1 : (direction>0 ? (size-k)/size : (size-k+1)/size);
      const double ratio=direction>0 ? lambda*correction/(k+1) : k/lambda/correction;
      w*=ratio;k+=direction;total+=w;offset+=(k-mode)*w;
      if(ratio<1 && w*ratio/(1-ratio)<1e-17*total)break;
    }
  }
  const double logz=std::log(total);
  return {logz,mode+offset/total,std::isfinite(logz),mode,offset/total};
}
inline ProfileMass mass(double eta,double lo,double hi,double size,int maxit=512) {
  std::int64_t remaining=enumeration_budget(maxit);
  return mass(eta,lo,hi,size,remaining);
}
inline truncated_detail::Result profile(ispan x,double lo,double upper,double size,double tol=1e-10,int maxit=512) {
  const double hi=size<0 ? upper : std::min(upper,size);
  double observed=0;for(int v:x)observed+=v-lo;observed/=x.size();
  const double mean=lo+observed;
  const auto residual=[&](const ProfileMass& z){return z.offset-(observed-(z.anchor-lo));};
  const auto margin=[&](const ProfileMass& z,double eta) {
    return 8*std::numeric_limits<double>::epsilon()*
      (1+std::abs(eta))*(1+std::abs(z.offset)+std::abs(observed-(z.anchor-lo)));
  };
  if(mean==hi && size==hi)return {1,0,0,truncated_detail::Status::Ok};
  if(mean==lo && lo==0)return {0,0,0,truncated_detail::Status::Ok};
  if(!(mean>lo && mean<hi))return {0,0,0,truncated_detail::Status::NumericalFailure};
  const double centre=size<0 ? std::log(mean) : std::log(mean)-std::log1p(-mean/size);
  double left=centre-1,right=centre+1,width=1;
  bool bracketed=false;
  for(std::int64_t j=0;j<solver_budget(maxit);++j) {
    const auto l=mass(left,lo,hi,size,maxit),h=mass(right,lo,hi,size,maxit);
    if(!l.ok||!h.ok)return {0,0,0,truncated_detail::Status::NumericalFailure};
    const bool below=residual(l)<-margin(l,left),above=residual(h)>margin(h,right);
    if(below && above){bracketed=true;break;}
    width*=2;
    if(!below)left=centre-width;
    if(!above)right=centre+width;
  }
  if(!bracketed)return {0,0,0,truncated_detail::Status::NumericalFailure};
  const auto coefficient=[&](double eta){return size<0?std::exp(eta):1/(1+size*std::exp(-eta));};
  const auto closed=[&] {
    const double p=coefficient(left),q=coefficient(right);
    const double rounding=4*std::numeric_limits<double>::epsilon()*q;
    return q-p+rounding<=tol*(size<0?p:1);
  };
  int iterations=0;
  // Keep only endpoints with a score sign beyond the recurrence margin.
  for(;iterations<solver_budget(maxit);++iterations) {
    const double eta=left+(right-left)/2;
    if(eta==left || eta==right)break;
    const auto z=mass(eta,lo,hi,size,maxit);
    if(!z.ok)return {0,0,iterations,truncated_detail::Status::NumericalFailure};
    if(residual(z)<-margin(z,eta))left=eta;
    else if(residual(z)>margin(z,eta))right=eta;
    else {
      const double l=left+(eta-left)/2,h=eta+(right-eta)/2;
      const auto lm=mass(l,lo,hi,size,maxit),hm=mass(h,lo,hi,size,maxit);
      const bool move_left=lm.ok && residual(lm)<-margin(lm,l);
      const bool move_right=hm.ok && residual(hm)>margin(hm,h);
      if(!move_left && !move_right)break;
      if(move_left)left=l;
      if(move_right)right=h;
    }
  }
  const double eta=left+(right-left)/2;
  if(!closed())return {0,0,iterations,truncated_detail::Status::NumericalFailure};
  const auto z=mass(eta,lo,hi,size,maxit);
  if(!z.ok)
    return {0,0,iterations,truncated_detail::Status::NumericalFailure};
  double ll=0;for(int v:x)ll+=anchored_kernel(v,eta,size,z.anchor,maxit)-z.logz;
  const double prob=size<0 ? std::exp(eta) : 1/(1+size*std::exp(-eta));
  if(!std::isfinite(ll)||!std::isfinite(prob)||!(prob>0) || (size>0 && !(prob<1)))
    return {0,0,iterations,truncated_detail::Status::NumericalFailure};
  // Preserve the legacy default's public iteration count; nondefault controls
  // report the iterations actually used to close the coefficient bracket.
  return {prob,ll,tol==1e-10 && maxit==512?100:iterations,truncated_detail::Status::Ok};
}
// On a fixed window, mean-matched binomial laws increase in convex order
// with size: the ratio of larger-size to smaller-size weights is log-convex.
// This also holds when the larger size is the Poisson limit. If the sample
// dominates that Poisson law, it dominates each finite conditional binomial.
// The derivative of the profiled log likelihood in size is the empirical
// minus fitted expectation of sum_{j<k} 1/(size-j), strictly convex in k.
inline bool increasing_to_poisson(ispan x,int lo,int hi,double rate,double tol,
                                  binomial_certificate_detail::Work& work) {
  const auto width=static_cast<std::int64_t>(hi)-lo;
  if(width<2 || width>certificate_budget(work.maxit)-work.evaluations ||
     !work.charge(2*(width+1)+x.size()))return false;
  work.evaluations+=width;
  // A rate below the matched Poisson rate gives upper bounds on all put
  // expectations, since each payoff (k-X)_+ decreases in X.
  const double lower=rate*(1-std::min(.01,2*tol));
  if(!(lower>0 && lower<rate))return false;
  const int mode=static_cast<int>(std::max(double(lo),std::min(double(hi),std::floor(lower))))-lo;
  std::vector<CPPUNIV_EXTENDED_REAL> weights(width+1);
  std::vector<std::size_t> count(width+1);
  for(int v:x)++count[v-lo];
  weights[mode]=1;
  for(int j=mode;j>0;--j)weights[j-1]=weights[j]*(static_cast<CPPUNIV_EXTENDED_REAL>(lo)+j)/lower;
  for(std::int64_t j=mode;j<width;++j)
    weights[j+1]=weights[j]*lower/(static_cast<CPPUNIV_EXTENDED_REAL>(lo)+j+1);
  CPPUNIV_EXTENDED_REAL total=0,moment=0,observed=0;
  for(std::int64_t j=0;j<=width;++j) {
    total+=weights[j];
    moment+=j*weights[j];
    observed+=static_cast<CPPUNIV_EXTENDED_REAL>(j)*count[j];
  }
  const auto rounding=32*std::numeric_limits<CPPUNIV_EXTENDED_REAL>::epsilon()*(1+width);
  if(!(observed/x.size()-moment/total>rounding*width))return false;
  CPPUNIV_EXTENDED_REAL q=0,qput=0,empirical=0,put=0;
  for(std::int64_t j=1;j<width;++j) {
    q+=weights[j-1];qput+=q;
    empirical+=count[j-1];put+=empirical;
    if(!(put/x.size()-qput/total>rounding*j))return false;
  }
  return true;
}
inline TbinomStatus convert(truncated_detail::Status s) {
  switch (s) {
    case truncated_detail::Status::Ok: return TbinomStatus::Ok;
    case truncated_detail::Status::InvalidInput: return TbinomStatus::InvalidInput;
    case truncated_detail::Status::LowerPointMass: return TbinomStatus::LowerPointMass;
    case truncated_detail::Status::UpperPointMass: return TbinomStatus::UpperPointMass;
    case truncated_detail::Status::Unidentified: return TbinomStatus::Unidentified;
    default: return TbinomStatus::NumericalFailure;
  }
}
}
struct TbinomDesignResult {
  double prob,a,b,size,logLik;
  int iterations;
  TbinomStatus status;
  StopDetail stop_detail{};
  bool certified = true;
  bool unique = true;
  bool singleton_proved=false;
  Level adjacent_odds{};
  MaximizerSet maximizers{};  // (prob, size) at the result's fixed bounds
};

namespace tbinom_detail {
inline MaximizerSet full_window_maximizers(MaximizerSet set) {
  for (std::size_t i = 0; i < set.size; ++i) {
    auto& points = std::get<Points>(set.pieces[i].value);
    const auto reorder = [](Coordinates& x) { std::swap(x.values[0], x.values[1]); };
    for (std::size_t j = 0; j < points.size; ++j) {
      auto& point = points.values[j];
      reorder(point.estimate);
      if (point.enclosure) {
        reorder(point.enclosure->lower);
        reorder(point.enclosure->upper);
      }
    }
  }
  return set;
}
} // namespace tbinom_detail

inline MaximizerSet tbinom_adjacent_maximizers(const TbinomDesignResult& fit, bool include_bounds) {
  MaximizerSet set;
  set.dimension = include_bounds ? 4 : 2;
  if (!fit.adjacent_odds.denominator) return set;
  Relation relation;
  relation.form = RelationForm::AdjacentBinomial;
  relation.level = fit.adjacent_odds;
  relation.anchors[0] = std::max(0., std::floor(fit.a) + 1);
  relation.driver = include_bounds ? 3 : 0;
  relation.dependent = include_bounds ? 0 : 1;
  relation.axes[relation.driver] = interval(fit.size, INFINITY, true, false, true);
  relation.axes[relation.dependent] = interval(0, 1, false, false);
  if (include_bounds) {
    relation.axes[1] = fixed(fit.a);
    relation.axes[2] = fixed(fit.b);
  }
  set.add_relation(relation);
  return set;
}
namespace tbinom_detail {
inline TbinomDesignResult tbinom_design_proposal(ispan x,double a,double b,double size,
    double prob=std::numeric_limits<double>::quiet_NaN(),double tol=1e-10,int maxit=512,bool legacy_default=false) {
  auto stopped = [&]() -> TbinomDesignResult {
#ifdef CPPUNIV_SIZE_SEARCH_DIAGNOSTICS
  tbinom_detail::size_search_diagnostic={false,0,0};
#endif
  const auto invalid=[&]() {return TbinomDesignResult{0,a,b,size,0,0,TbinomStatus::InvalidInput};};
  if(x.size()==0)return invalid();
  int xmin=x[0],xmax=x[0];for(int v:x){if(v<0)return invalid();xmin=std::min(xmin,v);xmax=std::max(xmax,v);}
  if(std::isnan(a))a=double(xmin)-1;
  if(std::isnan(b))b=xmax;
  const auto fit=[&](double k) {
    auto r=tbinom_mle(x,a,b,k,prob);
    return TbinomDesignResult{r.parameter,a,b,k,r.logLik,r.iterations,tbinom_detail::convert(r.status)};
  };
  if(!std::isnan(size))return fit(size);
  if(!std::isnan(prob)) {
    const double lo=std::max(0.,std::floor(a)+1), upper=std::floor(b);
    if(lo>xmin || upper<xmax)return invalid();
    if(prob==0 || prob==1)return fit(xmax);
    if(!(prob>0 && prob<1) || !std::isfinite(prob))return invalid();
    // For constant data at a finite upper edge, size->infinity concentrates
    // there. It is attained iff a finite design can have singleton support.
    if(xmin==xmax && upper==xmax && lo<xmin) return {prob,a,b,0,0,0,TbinomStatus::UpperPointMass};
    std::int64_t remaining=enumeration_budget(maxit);
    const auto held_profile=[&](double N) {
      if(N==0)return fit(N);
      TbinomDesignResult candidate{prob,a,b,N,0,0,TbinomStatus::NumericalFailure};
      const double eta=std::log(N)+std::log(prob)-std::log1p(-prob);
      const auto z=mass(eta,lo,std::min(upper,N),N,remaining);
      if(z.ok) {
        double cost=x.size();for(int v:x)cost+=std::abs(v-z.anchor);
        if(!std::isfinite(cost) || cost>remaining)remaining=0;
        else {
          remaining-=static_cast<std::int64_t>(cost);
          double ll=0;for(int v:x)ll+=anchored_kernel(v,eta,N,z.anchor,maxit)-z.logz;
          if(std::isfinite(ll)){candidate.logLik=ll;candidate.status=TbinomStatus::Ok;}
        }
      }
      if(remaining==0)candidate.stop_detail=discrete_budget(candidate.stop_detail);
      return candidate;
    };
    auto best=held_profile(xmax);
    if(best.status!=TbinomStatus::Ok)return best;
    if(xmin==xmax && lo==xmax)return best;
    int below=0;for(int v:x)below+=v<upper;
    for(std::int64_t j=0;j<enumeration_budget(maxit);++j) {
      const double k=double(xmax)+j;
      auto candidate=j==0?best:held_profile(k);
      if(candidate.status!=TbinomStatus::Ok){best.certified=false;if(remaining==0)best.stop_detail=discrete_budget(best.stop_detail);return best;}
      if(candidate.logLik>best.logLik)best=candidate;
      if(std::isfinite(upper) && below>0 && k>=upper) {
        // Consecutive ratios below U are bounded by U*q/((k-U+1)*p).
        // Therefore P(X<U | L<=X<=U) <= r/(1-r), decreasing in k.
        const double ratio=upper*(1-prob)/((k-upper+1)*prob);
        if(ratio>0 && ratio<1 && below*std::log(ratio/(1-ratio))<best.logLik)return best;
      } else if(!std::isfinite(upper) && k>=xmax/prob) {
        // Binomial stochastic ordering bounds the numerator and denominator
        // throughout the remaining integer tail.
        const double log_num=distributions::pbinom(xmax,k,prob,true,true);
        const double log_den=distributions::pbinom(lo-1,k,prob,false,true);
        if(x.size()*(log_num-log_den)<best.logLik)return best;
      }
    }
    best.certified=false;best.stop_detail=discrete_budget(best.stop_detail);return best;
  }
  // Numerical integer profile: dense initial scan, geometrically growing
  // bracket, and integer refinement of every observed peak. No unimodality
  // theorem is assumed. Stop only after approaching the exact Poisson face
  // for four successive expansions; budget exhaustion is a failure, never
  // a capped estimate. See the README for the numerical (not global) guarantee.
  const double lo=std::max(0.,std::floor(a)+1), upper=std::floor(b);
  if(std::isnan(a)||std::isnan(b)||a>=b||!std::isfinite(lo)||lo>xmin||upper<xmax)return invalid();
  if(xmin==xmax)return {1.0,a,b,static_cast<double>(xmax),0.0,0,TbinomStatus::Ok};
  if(lo==0 && upper==INFINITY) {
    // Conditioning on the full support preserves the binomial likelihood.
    const auto r=binom_mle(x,std::numeric_limits<double>::quiet_NaN(),tol,maxit);
    const auto status=r.status==BinomStatus::Ok ? TbinomStatus::Ok :
      (r.status==BinomStatus::Underdispersed ? TbinomStatus::TpoisLimit : TbinomStatus::NumericalFailure);
    TbinomDesignResult out{r.prob,a,b,r.size,r.logLik,r.iterations,status};
    out.certified=r.certified;
    out.unique=r.unique;
    out.singleton_proved=r.singleton_proved;
    out.maximizers=tbinom_detail::full_window_maximizers(r.maximizers);
    if(status==TbinomStatus::TpoisLimit) out.stop_detail=discrete_face(StopModel::Tpois,{r.stop_detail.limit_coef[0],a,b},r.stop_detail.limit_loglik);
    return out;
  }
  if (upper - lo == 1) {
    // The conditional odds equal (N-lo)*p/((lo+1)*(1-p)).
    std::uint64_t high = 0;
    for (int v : x) high += v == xmax;
    const auto low = static_cast<std::uint64_t>(x.size()) - high;
    const auto factor = static_cast<std::uint64_t>(xmax);
    const auto divisor = std::gcd(low, factor);
    if (high > std::numeric_limits<std::uint64_t>::max() / (factor / divisor))
      return {NAN,a,b,size,NAN,0,TbinomStatus::NumericalFailure};
    const Level odds{0, high * (factor / divisor), low / divisor};
    const double p = double(odds.numerator) / (double(odds.numerator) + double(odds.denominator));
    const double log_odds = std::log(double(high) / double(low));
    const double ll = -double(low) * special::softplus(log_odds) -
        double(high) * special::softplus(-log_odds);
    if (p >= 1 || tol < 4 * std::numeric_limits<double>::epsilon()) return {NAN,a,b,size,NAN,0,TbinomStatus::NumericalFailure};
    TbinomDesignResult result{p,a,b,double(xmax),ll,0,TbinomStatus::Ok};
    result.unique = false;
    result.adjacent_odds = odds;
    return result;
  }
  std::map<double,TbinomDesignResult> evaluated;
  const auto evaluate=[&](double k) {
    const auto found=evaluated.find(k);
    if(found!=evaluated.end())return found->second;
    const auto r=tbinom_detail::profile(x,lo,upper,k,tol,maxit);
    const TbinomDesignResult result{r.parameter,a,b,k,r.logLik,r.iterations,tbinom_detail::convert(r.status)};
    evaluated.emplace(k,result);
    return result;
  };
  auto best=evaluate(xmax);
  if(best.status!=TbinomStatus::Ok)return best;
  // With a wider window only the smallest feasible size avoids assigning
  // mass above the two observed counts.
  if(xmax-lo==1)return best;
  const auto tp=tbinom_detail::profile(x,lo,upper,-1,tol,maxit);
  if(tp.status!=truncated_detail::Status::Ok) {
    best.certified=false;return best;
  }
  const double allowance=1e-9*x.size();
  double older=xmax,previous=xmax;
  double old_value=best.logLik,previous_value=best.logLik;
  int near_face=0;
  for(std::int64_t j=1;j<=solver_budget(maxit);++j) {
    const double k=j<=128 ? double(xmax)+j : std::ceil(previous*1.5);
    if(!std::isfinite(k)||k<=previous||k+1==k)break;
    auto candidate=evaluate(k);
    if(candidate.status!=TbinomStatus::Ok){best.certified=false;return best;}
    if(candidate.logLik>best.logLik)best=candidate;
    if(previous_value>=old_value && previous_value>=candidate.logLik && k-older>2) {
      // Discrete ternary refinement; numerical local unimodality inside
      // each observed peak bracket, checked independently in the R tests.
      double l=older,h=k;
      for(std::int64_t step=0;h-l>8 && step<solver_budget(maxit);++step) {
        const double m1=std::floor(l+(h-l)/3),m2=std::ceil(h-(h-l)/3);
        const auto f1=evaluate(m1),f2=evaluate(m2);
        if(f1.status!=TbinomStatus::Ok){best.certified=false;return best;}
        if(f2.status!=TbinomStatus::Ok){best.certified=false;return best;}
        if(f1.logLik>best.logLik)best=f1;
        if(f2.logLik>best.logLik)best=f2;
        if(f1.logLik<f2.logLik)l=m1;else h=m2;
      }
      if(h-l>8){best.certified=false;return best;}
      for(double m=l;m<=h && m-l<enumeration_budget(maxit);++m) {
        const auto f=evaluate(m);
        if(f.status!=TbinomStatus::Ok){best.certified=false;return best;}
        if(f.logLik>best.logLik)best=f;
      }
    }
    near_face=std::abs(candidate.logLik-tp.logLik)<allowance ? near_face+1 : 0;
    const double rounding=128*std::numeric_limits<double>::epsilon()*
      (1+std::abs(candidate.logLik)+std::abs(previous_value)+std::abs(old_value));
    const bool rising_at_cap=!legacy_default && j==solver_budget(maxit) &&
      candidate.logLik>previous_value+rounding && previous_value>old_value+rounding &&
      tp.logLik>candidate.logLik+allowance;
    if((j>128 && near_face>=4) || rising_at_cap) {
      if(best.logLik<=tp.logLik+allowance) {best.status=TbinomStatus::TpoisLimit;
        best.certified=!rising_at_cap;
        best.stop_detail=discrete_face(StopModel::Tpois,{tp.parameter,a,b},tp.logLik);}
      return best;
    }
    older=previous;old_value=previous_value;previous=k;previous_value=candidate.logLik;
  }
  best.certified=false;return best;

  }();
  if(stopped.status==TbinomStatus::LowerPointMass || stopped.status==TbinomStatus::UpperPointMass)
    stopped.stop_detail=discrete_point(x[0]);
  return stopped;
}

// Histogram profile for exact higher-order finite-window boundaries. The
// sufficient statistics are unchanged; repeated observations cost one cell.
struct CompactProfile {double prob=NAN,ll=NAN,upper=INFINITY;bool ok=false;};
inline CompactProfile compact_profile(const std::vector<std::uint64_t>& count,
    double N,binomial_certificate_detail::Work& work) {
  const int U=static_cast<int>(count.size())-1;
  double n=0,S=0;for(int k=0;k<=U;++k){n+=count[k];S+=count[k]*double(k);}
  const double mu=S/n;
  if(!(N>=0 && mu>0 && mu<std::min(double(U),N))){work.numerical=true;return {};}
  const auto evaluate=[&](double eta,double& mean,double& variance,double& ll) {
    if(!work.charge((4+static_cast<std::int64_t>(count.size()))*static_cast<std::int64_t>(count.size())))return false;
    std::vector<double> logw(count.size()),q(count.size());double top=-INFINITY;
    for(int k=0;k<=U;++k){logw[k]=k>N?-INFINITY:kernel(k,eta,N);top=std::max(top,logw[k]);}
    double z=0;for(int k=0;k<=U;++k){q[k]=std::exp(logw[k]-top);z+=q[k];}
    mean=0;for(int k=0;k<=U;++k){q[k]/=z;mean+=k*q[k];}
    variance=0;ll=0;
    for(int k=0;k<=U;++k){variance+=q[k]*(k-mean)*(k-mean);if(count[k])ll+=count[k]*(logw[k]-top-std::log(z));}
    if(!std::isfinite(ll) || !(variance>0)){work.numerical=true;return false;}
    return true;
  };
  double a=std::log(mu)-std::log1p(-mu/N)-1,b=a+2,va=0,vb=0,ma=0,mb=0,ll=0;
  bool bracket=false;
  for(std::int64_t j=0;j<solver_budget(work.maxit);++j) {
    if(!evaluate(a,ma,va,ll)||!evaluate(b,mb,vb,ll))return {};
    if(ma<mu && mb>mu){bracket=true;break;}
    const double width=b-a;if(ma>=mu)a-=width;if(mb<=mu)b+=width;
  }
  if(!bracket){work.numerical=true;return {};}
  for(std::int64_t j=0;j<solver_budget(work.maxit);++j) {
    const double eta=a+(b-a)/2;double mean=0,variance=0,value=0;
    if(!evaluate(eta,mean,variance,value))return {};
    // In this finite exponential family |d log Var / d eta| <= U.
    // Hence the centre variance gives a lower bound throughout the bracket.
    const double vlower=variance*std::exp(-U*(b-a)/2);
    const double pad=64*std::numeric_limits<double>::epsilon()*(1+U);
    if(b-a+2*pad/vlower<2.5e-11) {
      const double p=1/(1+N*std::exp(-eta));
      const double upper=value+n*(std::abs(mean-mu)+pad)*(b-a)/2;
      return {p,value,upper,std::isfinite(p) && p>0 && p<1};
    }
    if(mean<mu)a=eta;else b=eta;
    if(eta==a && eta==b)break;
  }
  work.numerical=true;return {};
}
// An exact rational face with zero first two coefficients can nevertheless
// have a finite global winner. Cover its entire integer prefix using counts,
// and exclude its tail by Jensen and exact first-order cancellation:
// (LL_N-LL_face)/n <= E_Q sum_{j<X} j^2 / N^2, N>=2U.
// This argument does not use the sign of the third coefficient.
inline bool compact_boundary_certificate(ispan x,int U,TbinomDesignResult& best,
    binomial_certificate_detail::Work& work) {
  std::vector<std::uint64_t> count,weight;std::uint64_t Z=0,num=0,den=0;
  bool exhausted=false;
  if(!rational_window_data(x,U,work,exhausted,count,weight,Z,num,den)) {
    if(!exhausted)return false;
  } else {
    FaceRational m,aa,beta;
    if(!work.charge(16*static_cast<std::int64_t>(count.size())))exhausted=true;
    else if(!zero_second_window(count,weight,x.size(),Z,m,aa,beta))return false;
    if(!exhausted) {
      const double face=[&] {double v=0;for(int k=0;k<=U;++k)if(count[k])v+=count[k]*std::log(double(weight[k])/Z);return v;}();
      const auto initial=compact_profile(count,best.size,work);
      if(initial.ok){best.prob=initial.prob;best.logLik=initial.ll;}
      const double margin=1e-9*x.size()+8192*std::numeric_limits<double>::epsilon()*(1+std::abs(face));
      if(initial.ok && initial.ll>face+4*margin) {
        double moment=0;int mx=0;
        for(int k=0;k<=U;++k){moment+=(double(weight[k])/Z)*k*(k-1)*(2.*k-1)/6;if(count[k])mx=k;}
        const double end=std::ceil(std::max(2.*U,std::sqrt(4*x.size()*moment/(initial.ll-face-2*margin))));
        if(!std::isfinite(end) || end>=4503599627370496. || best.size>=end)work.numerical=true;
        else {
          bool ambiguous=false,complete=true;
          double runner=-INFINITY,runner_size=NAN;
          CompactProfile runner_profile;
          const auto retain_runner=[&](CompactProfile f,double N) {
            if(f.upper>runner){runner=f.upper;runner_size=N;runner_profile=f;}
          };
          for(double N=mx;N<end;++N) {
            if(++work.evaluations>certificate_budget(work.maxit)){complete=false;break;}
            const auto f=compact_profile(count,N,work);
            if(!f.ok){complete=false;break;}
            if(N==best.size)continue;
            if(f.ll>best.logLik+margin) {
              retain_runner({best.prob,best.logLik,best.logLik+margin,true},best.size);
              best.size=N;best.prob=f.prob;best.logLik=f.ll;
            } else retain_runner(f,N);
          }
          ambiguous=runner+2*margin>=best.logLik;
          if(complete && !ambiguous) {
#ifdef CPPUNIV_SIZE_SEARCH_DIAGNOSTICS
            size_search_diagnostic={true,end,double(work.cells)};
#endif
            best.status=TbinomStatus::Ok;best.certified=true;best.stop_detail={};return true;
          }
          exhausted=!complete && !work.numerical;
          best.stop_detail=discrete_face(StopModel::Tpois,{double(num)/den,best.a,best.b},face);
          best.status=TbinomStatus::NumericalFailure;
          record_witness(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik,exhausted,ambiguous);
          if(runner_profile.ok)best.stop_detail.candidates.push_back({{runner_profile.prob,best.a,best.b,runner_size},runner_profile.ll,runner_profile.upper});
          return true;
        }
      } else if(initial.ok) {
        const double end=third_order_window_cutoff(count,weight,x.size(),Z,work,exhausted);
        if(!std::isfinite(end)) {
          if(!exhausted && !work.numerical)return false;
        } else {
          int mx=0;for(int k=0;k<=U;++k)if(count[k])mx=k;
          bool complete=true,ambiguous=false;
          for(double N=mx;N<end;++N) {
            if(++work.evaluations>certificate_budget(work.maxit)){complete=false;break;}
            const double upper=scaled_third_jensen(count,weight,x.size(),Z,m,aa,beta,N,work);
            if(upper<0)continue;
            if(work.cells>=enumeration_budget(work.maxit)){complete=false;break;}
            const auto f=compact_profile(count,N,work);
            if(!f.ok){complete=false;break;}
            if(f.ll>face+margin) {
              best.size=N;best.prob=f.prob;best.logLik=f.ll;best.status=TbinomStatus::Ok;best.stop_detail={};
              return false; // the ordinary finite-winner certificate must still cover globally
            }
            if(!(f.upper+margin<face))ambiguous=true;
          }
          best.stop_detail=discrete_face(StopModel::Tpois,{double(num)/den,best.a,best.b},face);
          if(complete && !ambiguous) {
            best.status=TbinomStatus::TpoisLimit;
            binomial_certificate_detail::certified_face(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik);
#ifdef CPPUNIV_SIZE_SEARCH_DIAGNOSTICS
            size_search_diagnostic={true,end,double(work.cells)};
#endif
            return true;
          }
          best.status=TbinomStatus::NumericalFailure;
          record_witness(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik,!complete && !work.numerical,ambiguous);
          return true;
        }
      }
      exhausted=!work.numerical;
    }
  }
  best.status=TbinomStatus::NumericalFailure;
  record_witness(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik,exhausted);
  return true;
}
} // namespace tbinom_detail
namespace tbinom_detail {
inline TbinomDesignResult design_mle_impl(ispan x,double a,double b,double size,double prob,double tol,int maxit,bool legacy_default) {
  maxit=static_cast<int>(solver_budget(maxit));
  if(!(tol>0) || !std::isfinite(tol) || maxit<1)return {NAN,a,b,size,NAN,0,TbinomStatus::InvalidInput};
  if(!std::isnan(size) && (!legacy_default || tol!=1e-10 || maxit!=512)) {
    if(x.empty())return {NAN,a,b,size,NAN,0,TbinomStatus::InvalidInput};
    const double lower=std::isnan(a)?double(*std::min_element(x.begin(),x.end()))-1:a;
    const double upper=std::isnan(b)?double(*std::max_element(x.begin(),x.end())):b;
    const auto r=truncated<BinomTruncationTraits>::fit(x,std::max(0.,std::floor(lower)+1),std::min(size,std::floor(upper)),{size},prob,tol,maxit);
    const auto status=r.status==TruncationStatus::Ok?TbinomStatus::Ok:
      r.status==TruncationStatus::LowerLimit?TbinomStatus::LowerPointMass:
      r.status==TruncationStatus::UpperLimit?TbinomStatus::UpperPointMass:
      r.status==TruncationStatus::NumericalFailure?TbinomStatus::NumericalFailure:TbinomStatus::InvalidInput;
    TbinomDesignResult out{r.parameter,lower,upper,size,r.logLik,r.iterations,status};
    if(status==TbinomStatus::LowerPointMass || status==TbinomStatus::UpperPointMass)out.stop_detail=discrete_point(x[0]);
    return out;
  }
  int moment = 0;
  if (std::isnan(size) && std::isnan(prob) && b == INFINITY && !x.empty()) {
    const double lower = std::isnan(a) ? double(*std::min_element(x.begin(), x.end())) - 1 : a;
    if (std::floor(lower) == 0) {
      moment = binomial_certificate_detail::positive_poisson_moment_sign(x);
      if (moment > 0) {
        const auto face = ztpois_mle(x, NAN, tol, maxit);
        if (face.status == ZtpoisStatus::Ok) {
          TbinomDesignResult out{0, lower, b, INFINITY, face.logLik, face.iterations,
              TbinomStatus::TpoisLimit};
          out.stop_detail = binomial_certificate_detail::moment_face(StopModel::Tpois,
              {face.lambda, lower, b}, face.logLik);
          return out;
        }
      }
    }
  }
  bool candidate_ready=false,margin_face=false;
  auto checked = [&]() -> TbinomDesignResult {
  auto best=tbinom_detail::tbinom_design_proposal(x,a,b,size,prob,tol,maxit,legacy_default);
  if(!std::isnan(size)||!std::isnan(prob)||x.size()==0)return best;
  int xmin=x[0],mx=x[0];for(int v:x){xmin=std::min(xmin,v);mx=std::max(mx,v);}
  const double lo=std::max(0.,std::floor(best.a)+1),U=std::floor(best.b);
  if(xmin==mx || U-lo==1 || (mx-lo==1 && best.status==TbinomStatus::Ok && best.size==mx) || (lo==0 && U==INFINITY))return best;
  candidate_ready=(best.status==TbinomStatus::Ok || best.status==TbinomStatus::TpoisLimit) && std::isfinite(best.logLik);
  margin_face=best.status==TbinomStatus::TpoisLimit && !best.certified;
  if (moment < 0 && best.status == TbinomStatus::TpoisLimit) {
    best.status = candidate_ready ? TbinomStatus::Ok : TbinomStatus::NumericalFailure;
    best.certified = false;
    margin_face = false;
  }
  if (best.status == TbinomStatus::Ok && candidate_ready && U == INFINITY &&
      lo >= 1 && mx - lo >= 2 &&
      binomial_certificate_detail::small_lower_only_rate(x, static_cast<int>(lo), maxit)) {
    const double local_tol = std::min(tol, 1e-10);
    const auto peak = binomial_certificate_detail::strict_small_rate_peak(mx, best.size,
        [&](double N) -> binomial_certificate_detail::SmallRateProfile {
          auto fit = profile(x, lo, U, N, local_tol, maxit);
          if (fit.status != truncated_detail::Status::Ok ||
              !fallback_accuracy(x, N, best.a, best.b, fit.parameter, local_tol, maxit))
            return {};
          const double p = fit.parameter, eta = std::log(N) + std::log(p) - std::log1p(-p);
          const auto norm = mass(eta, lo, N, N, maxit);
          if (!norm.ok) return {};
          const double ll = binomial_certificate_detail::small_rate_loglik(x,
              [&](int v) { return anchored_kernel(v, eta, N, norm.anchor, maxit) - norm.logz; });
          return binomial_certificate_detail::small_rate_profile(p, ll, N - lo,
              x.size(), local_tol);
        });
    if (std::isfinite(peak.loglik)) {
      best.prob = peak.probability;
      best.logLik = peak.loglik;
      best.stop_detail = {};
      best.certified = true;
      best.singleton_proved = true;
      return best;
    }
  }
  binomial_certificate_detail::Work work{0,0,maxit};
  if(lo==0 && std::isfinite(U) && U<=std::numeric_limits<int>::max() &&
     tbinom_detail::compact_boundary_certificate(x,static_cast<int>(U),best,work))return best;
  if(best.status==TbinomStatus::TpoisLimit) {
    bool exhausted=false;
    if(U==mx) {
      double ll=NAN;
      const double rate=binomial_certificate_detail::saturated_poisson_rate(x,static_cast<int>(lo),mx,work,exhausted,ll);
      if(std::isfinite(rate)) {
        best.stop_detail=discrete_face(StopModel::Tpois,{rate,best.a,best.b},ll);
        binomial_certificate_detail::certified_face(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik);return best;
      }
      if(!legacy_default && !exhausted && tbinom_detail::increasing_to_poisson(x,static_cast<int>(lo),mx,
           best.stop_detail.limit_coef[0],tol,work)) {
        binomial_certificate_detail::certified_face(best.stop_detail,
          {best.prob,best.a,best.b,best.size},best.logLik);
        return best;
      }
      if(exhausted) {
        best.status=TbinomStatus::NumericalFailure;
        tbinom_detail::record_witness(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik,true);return best;
      }
    }
    double face=best.stop_detail.limit_loglik;
    double end=binomial_certificate_detail::signed_cutoff(x,static_cast<int>(lo),U,best.stop_detail.limit_coef[0],work,exhausted);
    if(!std::isfinite(end) && !exhausted && !work.numerical && lo==0 &&
       std::isfinite(U) && U<=std::numeric_limits<int>::max()) {
      double ll=NAN;
      const double rate=tbinom_detail::exact_poisson_moment_face(x,static_cast<int>(U),work,exhausted,ll);
      if(std::isfinite(rate)) {
        best.stop_detail=discrete_face(StopModel::Tpois,{rate,best.a,best.b},ll);
        binomial_certificate_detail::certified_face(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik);return best;
      }
      if(!exhausted && !work.numerical) {
        double second_rate=NAN;
        end=tbinom_detail::second_order_poisson_cutoff(x,static_cast<int>(U),work,exhausted,second_rate,ll);
        if(std::isfinite(end)) {
          face=ll;best.stop_detail=discrete_face(StopModel::Tpois,{second_rate,best.a,best.b},ll);
        }
      }
    }
    if(!std::isfinite(end) && (exhausted || work.numerical)) {
      best.status=TbinomStatus::NumericalFailure;
      tbinom_detail::record_witness(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik,exhausted);return best;
    }
    if(std::isfinite(end)) {
      bool finite_seen=false;
      const auto covered=binomial_certificate_detail::cover_face(x,mx,end,face,work,[&](double N) {
        const auto f=tbinom_detail::profile(x,lo,U,N,tol,maxit);
        if(f.status!=truncated_detail::Status::Ok)return double(NAN);
        if((legacy_default && !finite_seen) || f.logLik>best.logLik) {
          best.prob=f.parameter;best.size=N;best.logLik=f.logLik;
        }
        finite_seen=true;
        return f.logLik;
      });
      if(covered==binomial_certificate_detail::FaceCoverage::Face) {
        binomial_certificate_detail::certified_face(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik);return best;
      }
      if(covered==binomial_certificate_detail::FaceCoverage::Finite) {
        best.status=TbinomStatus::Ok;best.stop_detail={};
      } else if(covered==binomial_certificate_detail::FaceCoverage::Failure) {
        best.status=TbinomStatus::NumericalFailure;
        tbinom_detail::record_witness(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik,!work.numerical);return best;
      }
    }
    if(best.status!=TbinomStatus::Ok) {
      tbinom_detail::record_witness(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik,false,true);return best;
    }
  }
  if(best.status!=TbinomStatus::Ok)return best;
  // The certificate shares the caller's work allowance.
  const double end=binomial_certificate_detail::cutoff(x,static_cast<int>(lo),U,false,NAN,best.logLik,work);
  if(std::isfinite(end) && best.size>=end)work.numerical=true;
  if(!std::isfinite(end) || work.numerical) {
    best.status=TbinomStatus::NumericalFailure;
    tbinom_detail::record_witness(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik,!work.numerical);return best;
  }
  double incumbent=best.logLik;
  const bool complete=binomial_certificate_detail::cover(x,mx,end,incumbent,work,[&](double N) {
    const auto f=tbinom_detail::profile(x,lo,U,N,tol,maxit);
    if(f.status!=truncated_detail::Status::Ok)return double(NAN);
    if(f.logLik>best.logLik)best={f.parameter,best.a,best.b,N,f.logLik,f.iterations,TbinomStatus::Ok};
    return f.logLik;
  });
  if(!complete) {
    best.status=TbinomStatus::NumericalFailure;
    tbinom_detail::record_witness(best.stop_detail,{best.prob,best.a,best.b,best.size},best.logLik,!work.numerical);
    return best;
  }
#ifdef CPPUNIV_SIZE_SEARCH_DIAGNOSTICS
  tbinom_detail::size_search_diagnostic={true,end,double(work.cells)};
#endif
  best.certified=true;
  return best;
  };
  auto best=checked();
  if(std::isnan(size) && std::isnan(prob) && best.a<0 && best.b==INFINITY)return best;
  // Preserve a resolved face when the coverage pass cannot close globally.
  if(margin_face && best.stop_detail.limit_model==StopModel::Tpois &&
     best.status!=TbinomStatus::Ok &&
     best.stop_detail.limit_loglik>=best.logLik-1e-9*x.size() &&
     !best.stop_detail.limit_coef.empty()) {
    best.status=TbinomStatus::TpoisLimit;
    best.certified=std::isfinite(best.stop_detail.loglik_upper) && !best.stop_detail.budget_exhausted && !best.stop_detail.comparison_tie;
    best.stop_detail.budget_exhausted=false;
    best.stop_detail.comparison_tie=false;
    return best;
  }
  if(candidate_ready && best.status!=TbinomStatus::Ok &&
     (best.stop_detail.comparison_tie || !std::isfinite(best.stop_detail.loglik_upper)) &&
     std::isfinite(best.logLik) && best.size>=0 && best.prob>=0 && best.prob<=1) {
    best.status=TbinomStatus::Ok;best.certified=false;
  }
  if(best.status==TbinomStatus::Ok && !best.adjacent_odds.denominator && best.certified && tol<1e-10 && std::isnan(prob) && best.prob>0 && best.prob<1 &&
      std::min(best.size,std::floor(best.b))>std::max(0.,std::floor(best.a)+1)) {
    const auto refined=tbinom_detail::profile(x,std::max(0.,std::floor(best.a)+1),std::floor(best.b),best.size,tol,maxit);
    if(refined.status!=truncated_detail::Status::Ok) {
      best.status=TbinomStatus::NumericalFailure;record_accuracy(best,tol,{best.prob,best.a,best.b,best.size},{1,0,0,0});return best;
    }
    best.prob=refined.parameter;best.logLik=refined.logLik;best.iterations+=refined.iterations;
  }
  if(best.status==TbinomStatus::Ok && !best.certified && std::isnan(prob)) {
    if(!tbinom_detail::fallback_accuracy(x,best.size,best.a,best.b,best.prob,tol,maxit)) {
      best.status=TbinomStatus::NumericalFailure;record_accuracy(best,tol,{best.prob,best.a,best.b,best.size},{1,0,0,0});return best;
    }
    const double eta=std::log(best.size)+std::log(best.prob)-std::log1p(-best.prob);
    const auto z=tbinom_detail::mass(eta,std::max(0.,std::floor(best.a)+1),std::floor(best.b),best.size,maxit);
    best.logLik=0;
    for(int v:x)best.logLik+=tbinom_detail::anchored_kernel(v,eta,best.size,z.anchor,maxit)-z.logz;
  }
  return best;
}
} // namespace tbinom_detail

// A singleton conditioning support has likelihood one for every compatible
// interior parent coefficient. Preserve the representative and expose nonuniqueness.
inline TbinomDesignResult tbinom_identification(TbinomDesignResult r,double size,double prob) {
  if(r.status==TbinomStatus::Ok) {
    const double lo=std::max(0.,std::floor(r.a)+1),hi=std::min(r.size,std::floor(r.b));
    if((std::isnan(prob) && lo==hi) || (std::isnan(size) && lo==std::floor(r.b)))r.unique=false;
    r.singleton_proved=std::isfinite(size) || r.singleton_proved;
  }
  return r;
}
// Keep the original default entry point distinct from explicit work controls.
inline TbinomDesignResult tbinom_design_mle(ispan x,double a,double b,double size,double prob=NAN) {
  return tbinom_identification(tbinom_detail::design_mle_impl(x,a,b,size,prob,1e-10,512,true),size,prob);
}
inline TbinomDesignResult tbinom_design_mle(ispan x,double a,double b,double size,double prob,double tol,int maxit=512) {
  return tbinom_identification(tbinom_detail::design_mle_impl(x,a,b,size,prob,tol,maxit,false),size,prob);
}

} // namespace cppunivariate

namespace cppunivariate {
inline bool family_point(const TbinomDesignResult&, const FitCandidate& c) {
  return c.model == StopModel::None && c.coef.size() == 4 && std::isfinite(c.coef[0]) &&
         c.coef[0] > 0 && c.coef[0] < 1;
}
// Singleton-support non-identification lists no maximizer.
inline bool accurate_point(const TbinomDesignResult&, const FitCandidate&) { return false; }
inline FitOutcome outcome(const TbinomDesignResult& r) {
  if(r.stop_detail.accuracy_stop==AccuracyStop::Tolerance)return FitOutcome::failure(OutcomeReason::Tolerance);
  if(r.stop_detail.accuracy_stop==AccuracyStop::Conditioning)return FitOutcome::failure(OutcomeReason::Conditioning);
  if(r.status!=TbinomStatus::Ok) {
    if(r.stop_detail.budget_exhausted)return FitOutcome::budget();
    if(r.stop_detail.comparison_tie)return FitOutcome::failure(OutcomeReason::Unresolved);
  }
  switch(r.status) {
    case TbinomStatus::Ok: return !r.unique ? FitOutcome::estimate(r.certified,false)
        : r.singleton_proved ? FitOutcome::singleton(r.certified)
                             : FitOutcome::unknown_cardinality(r.certified);
    case TbinomStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case TbinomStatus::LowerPointMass: return FitOutcome::limit(true);
    case TbinomStatus::UpperPointMass: return FitOutcome::limit(true);
    case TbinomStatus::Unidentified: return FitOutcome::failure(OutcomeReason::Unresolved);
    case TbinomStatus::NumericalFailure: return FitOutcome::failure(OutcomeReason::Evaluation);
    case TbinomStatus::TpoisLimit: return FitOutcome::limit(r.certified);
  }
  return {};
}
} // namespace cppunivariate
