// Profile the free exponent by strict concavity and compare the finite
// stationary points found in log(1+v) with both endpoint profiles.
#pragma once
#include "dpqr.hpp"
#include "../powbend/exponent.hpp"
#include "../../core/span.hpp"
#include "../../core/outcome.hpp"
#include "../../core/work_budget.hpp"
#include "../../core/discrete_stop.hpp"
#include "../../core/maximizer_set.hpp"
#include <map>

namespace cppunivariate {

enum class ZipfmandStatus { Ok, PointMass, InvalidInput, Budget, Numerical, Accuracy,
                            FaceUnresolved };
struct ZipfmandResult {
  double N=NAN, s=NAN, v=NAN, logLik=NAN;
  int iterations=0;
  ZipfmandStatus status=ZipfmandStatus::InvalidInput;
  bool certified=false;
  StopDetail stop_detail{};
  MaximizerSet maximizers{};
};

namespace zipfmand_detail {
typedef power_lattice::Real Real;

// Maximum log likelihood per observation over truncated geometric
// laws on 0,...,m. Reflect first so that the fitted rate is nonnegative.
inline Real geometric(int m, Real average) {
  const Real target=std::min(average,m-average), n=Real(m)+1;
  if (target<=0) return 0;
  if (2*target>=m) return -std::log(n);
  const auto mean=[&](Real r) {
    if (n*r<.01) {
      const auto remainder=[](Real t) { return t*(1/Real(12)-t*t*(1/Real(720)-t*t/30240)); };
      return Real(m)/2+remainder(r)-n*remainder(n*r);
    }
    return 1/std::expm1(r)-n/std::expm1(n*r);
  };
  Real lo=0, hi=std::log1p(1/target);
  for (int i=0; i<90; ++i) {
    const Real mid=(lo+hi)/2;
    if (mean(mid)>target) lo=mid; else hi=mid;
  }
  return -hi*target+std::log(-std::expm1(-hi))-std::log(-std::expm1(-n*hi));
}

struct Data {
  int top=0;
  std::size_t size=0;
  std::map<int,std::size_t> freq;
  Real mean=0;
  std::size_t ones() const { return freq.count(1) ? freq.at(1) : 0; }
  bool uniform() const {
    if (freq.size()!=static_cast<std::size_t>(top)) return false;
    for (const auto& p:freq) if (p.second!=ones()) return false;
    return true;
  }
};

struct Profile {
  Real u=NAN, s=NAN, ll=NAN, score=NAN, info=NAN, ds=NAN, noise=NAN;
  bool exhausted=false;
  int steps=0;
};

struct Search {
  const Data& x;
  double held;
  Real tol;
  int maxit;

  Profile evaluate(Real v) const {
    const Real d=1+v, L=std::log1p((x.top-Real(1))/d);
    Real t=0, a=0, aa=0;
    for (const auto& p:x.freq) {
      const Real r=p.first-1, y=r/(d+r);
      t+=p.second*std::log1p(r/d);
      a+=p.second*y; aa+=p.second*y*y;
    }
    t/=x.size; a/=x.size; aa/=x.size;
    const bool free=std::isnan(held);
    Profile z;
    z.u=std::log(d);
    power_lattice::Moments m;
    if (free) {
      const auto e=power_lattice::solve_s<power_lattice::Need::Shift>(
          {0,0,v},x.top,1,t,tol,maxit);
      z.steps=e.steps; z.exhausted=e.exhausted;
      if (!std::isfinite(e.s)) return z;
      z.s=e.s;
      m=e.at;
    } else {
      z.s=held;
      m=power_lattice::sum<power_lattice::Need::Shift>({held,0,v},1,x.top);
    }
    z.ll=-z.s*(z.s<0 ? t-L : t)-m.logZ;
    // a=(k-1)/(k+v), da/du=a^2-a. Profile curvature subtracts
    // the nuisance coefficient's information by a Schur complement.
    const Real var=m.log2-m.logx*m.logx, cov=m.cross-m.logx*m.y;
    const Real mixed=a-m.y+z.s*cov;
    z.ds=free ? mixed/var : Real(0);
    z.score=z.s*(a-m.y);
    z.info=z.s*(a-aa-m.y+m.y2+z.s*(m.y2-m.y*m.y))-z.ds*mixed;
    z.noise=32*std::numeric_limits<Real>::epsilon()*
      (std::abs(z.s)*(a+m.y)+std::abs(z.ds)*std::abs(t));
    return z;
  }

  // d -> 0. Finite s<0 excludes the first rank. A vanishing s can
  // instead select any first-rank mass, with uniform remainder.
  Real lower_face() const {
    const Real inf=std::numeric_limits<Real>::infinity();
    if (x.ones()) {
      if (!std::isnan(held)) return -inf;
      const Real p=Real(x.ones())/x.size;
      return p*std::log(p)+(1-p)*std::log((1-p)/(x.top-1));
    }
    if (held>0) return -inf;
    Real t=0;
    for (const auto& p:x.freq) t+=p.second*std::log(Real(p.first-1));
    t/=x.size;
    const Real n=x.top-1;
    if (n==1) return 0;
    Real s=held;
    if (std::isnan(held)) {
      const auto u=power_lattice::sum<power_lattice::Need::Shift>({0,0,0},1,n);
      if (u.logx>=t) return -std::log(n);
      s=power_lattice::solve_s<power_lattice::Need::Shift>({0,0,0},n,1,t,tol,maxit).s;
      if (!std::isfinite(s)) return NAN;
    }
    return -s*(t-std::log(n))-power_lattice::sum({s,0,0},1,n).logZ;
  }
};

inline ZipfmandResult fit(ispan sample, double N, double tol, int maxit,
                          double s, double v) {
  ZipfmandResult r;
  const bool fs=std::isnan(s), fv=std::isnan(v);
  if (sample.empty() || !(tol>0) || !std::isfinite(tol) || maxit<1 ||
      (!fs && !std::isfinite(s)) || (!fv && (!std::isfinite(v) || v<=-1))) return r;
  if (std::isnan(N)) N=*std::max_element(sample.begin(),sample.end());
  if (!valid(N,0,0)) return r;
  r.N=N;
  Data x;
  x.size=sample.size(); x.top=static_cast<int>(N);
  for (int k:sample) {
    if (k<1 || k>N) return r;
    ++x.freq[k]; x.mean+=k-1;
  }
  x.mean/=x.size;
  const auto stop=[&](ZipfmandStatus status) {
    r.status=status;
    if (status==ZipfmandStatus::Budget) r.stop_detail=discrete_budget({});
    return r;
  };
  const auto finish=[&](Real shape, Real shift, bool certified) {
    r.s=static_cast<double>(shape); r.v=static_cast<double>(shift);
    r.certified=certified;
    if (!valid(N,r.s,r.v)) return stop(ZipfmandStatus::Numerical);
    const power_lattice::Law law{r.s,0,r.v};
    const Real mode=law.peak(1,N);
    Real ll=0;
    for (const auto& p:x.freq) ll+=p.second*law.relative(p.first,mode);
    r.logLik=static_cast<double>(ll-x.size*power_lattice::sum(law,1,N).logZ);
    if (!std::isfinite(r.logLik) || r.logLik>0) return stop(ZipfmandStatus::Numerical);
    const std::vector<double> scales{0,fs ? std::max(1.,std::abs(r.s)) : 0,
                                      fv ? std::max(1.,std::abs(r.v)) : 0};
    if (coefficient_spacing(r.s,scales[1])>tol || coefficient_spacing(r.v,scales[2])>tol) {
      record_accuracy(r,tol,{N,r.s,r.v},scales);
      return stop(ZipfmandStatus::Accuracy);
    }
    r.status=ZipfmandStatus::Ok;
    return r;
  };
  if (!fs && !fv) return finish(s,v,true);
  if (N==1 || (fv && (s==0 || (fs && x.uniform())))) {
    const double chosen_s=fs ? 0 : s;
    Box box;
    box.axes[0]=fixed(N,true);
    box.axes[1]=N==1 && fs ? interval(-INFINITY,INFINITY,false,false) : fixed(chosen_s);
    box.axes[2]=fv ? interval(-1,INFINITY,false,false) : fixed(v);
    r.maximizers.dimension=3;
    if (r.maximizers.add_box(box)!=MaxsetStatus::Ok) return stop(ZipfmandStatus::Numerical);
    return finish(chosen_s,fv ? 0 : v,true);
  }
  const bool first=x.ones()==x.size, last=x.mean==N-1;
  if ((fs && (first || last)) || (first && fv && s>0)) {
    r.stop_detail=discrete_point(first ? 1 : N);
    return stop(ZipfmandStatus::PointMass);
  }
  const Real acc=std::min(tol,1e-10);
  const Search search{x,s,acc,maxit};
  if (!fv) {
    const Profile z=search.evaluate(v);
    r.iterations=z.steps;
    if (z.exhausted) return stop(ZipfmandStatus::Budget);
    return finish(z.s,v,true);
  }
  if (N==2 && fs) {
    // Every shift has a unique exponent with the empirical odds.
    // Keep the count ratio exact and report v=0 as a representative.
    Relation curve;
    curve.form=RelationForm::TwoRankOdds;
    curve.driver=2;
    curve.dependent=1;
    curve.axes[0]=fixed(2,true);
    curve.axes[1]=interval(-INFINITY,INFINITY,false,false);
    curve.axes[2]=interval(-1,INFINITY,false,false);
    curve.level={0,x.ones(),x.size-x.ones()};
    r.maximizers.dimension=3;
    if (r.maximizers.add_relation(curve)!=MaxsetStatus::Ok)
      return stop(ZipfmandStatus::Numerical);
    return finish(relation_solve(curve,0),0,true);
  }
  if (N==2 && s<0 && last) {
    r.stop_detail=discrete_point(2);
    return stop(ZipfmandStatus::PointMass);
  }
  if (N==2 && !first && !last) {
    const Real odds=std::log(Real(x.ones())/(x.size-x.ones()));
    if (odds/s>0) return finish(s,1/std::expm1(odds/s)-1,true);
  }

  const Real face0=search.lower_face();
  const Real face1=fs ? geometric(x.top-1,x.mean) : -std::log(Real(N));
  if (std::isnan(face0)) return stop(ZipfmandStatus::Numerical);
  const Real face=std::max(face0,face1);
  const Real margin=128*std::numeric_limits<double>::epsilon()*(1+std::abs(face));
  // Equal steps in log(1+v) resolve the scale of each rank. The scan
  // detects sign-changing maxima only, so never grants a global flag.
  // Avoid treating either finite grid endpoint as a maximizer.
  const Real end=std::log(Real(N))+19;
  const int cells=static_cast<int>(std::ceil((end+26)*2));
  if (maxit<cells) return stop(ZipfmandStatus::Budget);
  Profile previous, best;
  Real highest=face;
  bool bracket=false;
  for (int j=0; j<=cells; ++j) {
    const Real u=-26+(end+26)*j/cells;
    Profile current=search.evaluate(std::expm1(u));
    r.iterations=j;
    if (current.exhausted) return stop(ZipfmandStatus::Budget);
    if (!std::isfinite(current.ll)) { previous={}; continue; }
    highest=std::max(highest,current.ll);
    if (previous.score>0 && current.score<=0) {
      bracket=true;
      Profile left=previous, right=current, z;
      bool resolved=false;
      for (int it=1; it<=maxit; ++it) {
        const Real mid=(left.u+right.u)/2;
        z=search.evaluate(std::expm1(mid));
        if (z.exhausted) return stop(ZipfmandStatus::Budget);
        if (!std::isfinite(z.score)) break;
        const Real scale=std::max(Real(1),std::abs(z.s));
        const Real width=acc*std::min(Real(1),scale/(1+std::abs(z.ds)))/8;
        if (right.u-left.u<=width && z.info>0 && std::abs(z.score)+z.noise<z.info*width) {
          resolved=true;
          break;
        }
        if (mid==left.u || mid==right.u) break;
        if (z.score>0) left=z; else right=z;
      }
      if (resolved && (!std::isfinite(best.ll) || z.ll>best.ll)) best=z;
    }
    previous=current;
  }
  if (std::isfinite(best.ll) && best.ll>face+margin && best.ll>=highest-margin)
    return finish(best.s,std::expm1(best.u),false);
  if (bracket && highest>face+margin) return stop(ZipfmandStatus::Numerical);
  return stop(ZipfmandStatus::FaceUnresolved);
}
} // namespace zipfmand_detail

inline ZipfmandResult zipfmand_mle(ispan x, double N, double tol=1e-10,
                                    int maxit=200, double s=NAN, double v=NAN) {
  return zipfmand_detail::fit(x,N,tol,static_cast<int>(solver_budget(maxit)),s,v);
}

inline FitOutcome outcome(const ZipfmandResult& r) {
  switch (r.status) {
    case ZipfmandStatus::Ok:
      if (r.maximizers.size) return FitOutcome::estimate(true,false);
      return r.certified ? FitOutcome::singleton(true) : FitOutcome::undetermined();
    case ZipfmandStatus::PointMass: return FitOutcome::limit();
    case ZipfmandStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case ZipfmandStatus::Budget: return FitOutcome::budget();
    case ZipfmandStatus::Accuracy: return FitOutcome::failure(OutcomeReason::Tolerance);
    case ZipfmandStatus::FaceUnresolved: return FitOutcome::failure(OutcomeReason::Unresolved);
    case ZipfmandStatus::Numerical: return FitOutcome::failure(OutcomeReason::Evaluation);
  }
  return {};
}
} // namespace cppunivariate
