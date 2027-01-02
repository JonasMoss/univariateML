#pragma once
#include "../../core/libm.hpp"
#include "dpqr.hpp"
#include "likelihood.hpp"
#include "../norm/mle.hpp"
#include "../cauchy/mle.hpp"
#include "../../core/likelihood_polish.hpp"

namespace cppunivariate {
enum class Pearson4Status {
  Ok, InvalidArgument, InvalidInput, Unbounded, Unattained,
  Unresolved, IterationFailure, NumericalFailure, UnsupportedSample
};
struct Pearson4Result {
  double location=NAN,scale=NAN,m=NAN,nu=NAN,logLik=NAN;
  int iterations=0;
  bool restricted=false;
  Pearson4Status status=Pearson4Status::NumericalFailure;
  FitOutcome decision=FitOutcome::failure(OutcomeReason::Evaluation);
  StopDetail stop_detail;
  MaximizerSet maximizers;
};
inline FitOutcome outcome(const Pearson4Result& r) { return r.decision; }

inline Pearson4Result pearson4_mle(span x,double location=NAN,double scale=NAN,
                                  double m=NAN,double nu=NAN,double tol=1e-10,int maxit=200) {
  namespace p=pearson4_detail;
  Pearson4Result r;
  const auto fail=[&](Pearson4Status status,OutcomeReason reason) {
    r.status=status;
    if (reason==OutcomeReason::Unbounded || reason==OutcomeReason::Unattained)
      r.decision=FitOutcome::nonexistence(reason);
    else if (status==Pearson4Status::IterationFailure) {
      r.stop_detail.budget_exhausted=true;
      r.decision=FitOutcome::budget();
    } else r.decision=FitOutcome::failure(reason);
    return r;
  };
  const auto unbounded=[&]() {return fail(Pearson4Status::Unbounded,OutcomeReason::Unbounded);};
  const auto unattained=[&]() {return fail(Pearson4Status::Unattained,OutcomeReason::Unattained);};
  const auto undecided=[&]() {return fail(Pearson4Status::Unresolved,OutcomeReason::Unresolved);};
  const p::Mask free{{std::isnan(location),std::isnan(scale),std::isnan(m),std::isnan(nu)}};
  const bool any=free[0] || free[1] || free[2] || free[3];
  if (std::isinf(location) || std::isinf(scale) || std::isinf(m) || std::isinf(nu)
      || scale<=0 || m<=.5 || (any && !(tol>0 && std::isfinite(tol) && maxit>0)))
    return fail(Pearson4Status::InvalidArgument,OutcomeReason::InvalidArgument);
  if (x.empty() || !std::all_of(x.begin(),x.end(),[](double v){return std::isfinite(v);}))
    return fail(Pearson4Status::InvalidInput,OutcomeReason::InvalidInput);

  // The Cauchy subfamily includes a semicircle of global maximizers for
  // balanced pairs. Lift the entire set into the four public coordinates.
  if (m==1 && nu==0 && any) {
    const auto c=fit_cauchy(x,tol,maxit,location,scale);
    r.iterations=c.iterations;
    r.stop_detail=c.stop_detail;
    const auto decision=outcome(c);
    if (decision.kind!=OutcomeKind::Estimate) {
      if (decision.reason==OutcomeReason::Unbounded) return unbounded();
      if (decision.reason==OutcomeReason::Unattained) return unattained();
      if (decision.kind==OutcomeKind::Budget || c.status==CauchyStatus::IterationFailure)
        return fail(Pearson4Status::IterationFailure,OutcomeReason::NoConvergence);
      return undecided();
    }
    if (c.maximizers.size) {
      r.maximizers.dimension=4;
      r.maximizers.arbitrary_choice=c.maximizers.arbitrary_choice;
      for (unsigned i=0;i<c.maximizers.size;++i) {
        const auto &part=c.maximizers.pieces[i].value;
        if (std::holds_alternative<Relation>(part)) {
          auto rel=std::get<Relation>(part);
          rel.axes[2]=fixed(1);
          rel.axes[3]=fixed(0);
          if (r.maximizers.add_relation(rel)!=MaxsetStatus::Ok) return undecided();
        } else if (std::holds_alternative<Points>(part)) {
          auto points=std::get<Points>(part);
          for (unsigned j=0;j<points.size;++j) {
            auto& pt=points.values[j];
            pt.estimate.values[2]=1;
            pt.estimate.values[3]=0;
            if (pt.enclosure) {
              pt.enclosure->lower.values[2]=pt.enclosure->upper.values[2]=1;
              pt.enclosure->lower.values[3]=pt.enclosure->upper.values[3]=0;
            }
          }
          if (r.maximizers.add_points({points.values.data(),points.size})!=MaxsetStatus::Ok) return undecided();
        } else return undecided();
      }
    }
    r.location=c.mu; r.scale=c.scale; r.m=1; r.nu=0; r.logLik=c.logLik;
    if (!std::isfinite(r.logLik) || !p::valid(r.location,r.scale,m,nu)) return undecided();
    r.decision=decision;
    r.status=Pearson4Status::Ok;
    return r;
  }

  const auto bounds=std::minmax_element(x.begin(),x.end());
  const bool constant=*bounds.first==*bounds.second;
  if (constant && free[2] && (free[0] || free[3] || location==x[0])) return unbounded();
  // Attainment for two observations is settled only with the shape held at one.
  if (!constant && x.size()==2 && free[0] && free[1] && free[2] && free[3])
    return fail(Pearson4Status::UnsupportedSample,OutcomeReason::Unsupported);
  const bool shapes=!free[0] && !free[1];
  if (any) {
    std::vector<p::Real> y(x.begin(),x.end());
    std::sort(y.begin(),y.end());
    const std::size_t n=y.size();
    if (free[1]) {
      // Collapse exponent (2m-1)(n-k)-k at an observation of multiplicity k.
      for (std::size_t i=0,j;i<n;i=j) {
        j=i+1;
        while (j<n && y[j]==y[i]) ++j;
        if (!free[0] && location!=y[i]) continue;
        if (!free[0] && free[2]) return unbounded();
        const auto k=j-i;
        const p::Real a=free[2] ? 1 : 2*p::Real(m)-1;
        const p::Real exponent=libm::fma(a,p::Real(n-k),-p::Real(k));
        if (exponent<0) return unbounded();
        if (exponent==0) {
          if (!free[0] && !free[3] && ((nu>=0 && j==n) || (nu<=0 && i==0) || nu==0))
            return unattained();
          if (free[0] && m==1 && ((j==n && (free[3] || nu>0)) ||
                                  (i==0 && (free[3] || nu<0)))) return unattained();
          return undecided();
        }
      }
    }
    const auto moments=norm_detail::moments(x);
    const p::Real center=shapes ? location : moments.mean;
    const p::Real unit=shapes ? scale : constant ? (free[1] ? std::abs(center-location) : p::Real(scale)) : moments.sd;
    if (!(unit>0 && std::isfinite(unit) && std::isfinite(center))) return r;
    for (auto& v:y) v=(v-center)/unit;
    const std::size_t i=n-1;
    const auto med=(y[i/2]+y[n/2])/2, width=y[3*i/4]-y[i/4];
    const auto l=(p::Real(location)-center)/unit;
    const int cap=static_cast<int>(solver_budget(maxit));
    p::Search search;
    // Match sample centre and spread to mode and curvature, then compare
    // both orientations of the skew. These are proposals, not certificates.
    for (int j=0;j<5;++j) {
      const p::Real shape=free[2] ? (j==0 ? 2 : j==1 ? 1 : j==2 ? 5 : 1.5) : m;
      const p::Real skew=free[3] ? (j==3 ? 2 : j==4 ? -2 : 0) : nu;
      const p::Real z=skew/(2*shape);
      const auto w=(j==0 || width==0) ? 1 : width/p::Real(1.35);
      const p::Real b=free[1] ? w*std::sqrt(2*shape)/std::hypot(p::Real(1),z) : scale/unit;
      const p::Real loc=free[0] ? med+z*b : l;
      search.run(y,{{loc,std::log(b),shape,skew}},free,std::max(tol,1e-12),cap);
      if ((shapes && std::isfinite(search.value)) || (!free[2] && !free[3] && j==1)) break;
    }
    r.iterations=search.iterations;
    if (!std::isfinite(search.value)) {
      if (search.exhausted) return fail(Pearson4Status::IterationFailure,OutcomeReason::NoConvergence);
      return undecided();
    }
    const auto margin=1e-12*(1+std::abs(search.value));
    if (search.witness>search.value+margin) return undecided();
    // The normal mean remains free with held location when skew can grow.
    if (free[2] && (free[1] || (free[0] && free[3]))) {
      const auto c=(!free[0] && !free[3]) ? l : p::Real(0);
      p::Real ss=0;
      for (const auto v:y) ss+=(v-c)*(v-c);
      const auto normal=-(1+std::log(2*p::pi4*ss/n))/2;
      if (normal>=search.value-margin) return undecided();
    }
    // Each feasible inverse-gamma witness refutes a worse finite solution.
    if (free[1] && free[3]) for (int side:{-1,1}) {
      for (int j=-12;j<=16;++j) {
        const auto t=free[0] ? (side>0 ? y.front() : y.back())-side*std::ldexp(p::Real(1),j) : l;
        const auto face=p::inverse_gamma(y,t,side,free[2],2*p::Real(m)-1,free[0] ? 1 : 0);
        if (face>=search.value-margin) return undecided();
        if (!free[0]) break;
      }
    }
    if (free[0]) location=libm::fma(unit,search.best[0],center);
    if (free[1]) scale=unit*std::exp(search.best[1]);
    if (free[2]) m=search.best[2];
    if (free[3]) nu=search.best[3];
    r.restricted=free[0] && free[1] && free[2] && m==1;
    if (free[0] && std::abs((location-center)/unit-search.best[0])>
          tol*std::exp(search.best[1])/4) return fail(Pearson4Status::NumericalFailure,OutcomeReason::Tolerance);
  }
  if (!p::valid(location,scale,m,nu)) return r;
  r.location=location; r.scale=scale; r.m=m; r.nu=nu;
  const p::Kernel kernel(m,nu);
  p::Real sum=0;
  for (double v:x) sum+=kernel.logratio((p::Real(v)-location)/scale);
  r.logLik=sum+x.size()*(kernel.peak-std::log(p::Real(scale)));
  if (!std::isfinite(r.logLik)) return r;
  if (any) {
    r.stop_detail.accuracy_stop=AccuracyStop::Tolerance;
    r.stop_detail.attainable_tol=1e-12;
    record_accuracy(r,tol,{location,scale,m,nu},{free[0] ? scale : 0,free[1] ? scale : 0,
        free[2] ? m : 0,free[3] ? std::max(1.,std::abs(nu)) : 0});
    if (r.stop_detail.accuracy_stop!=AccuracyStop::None)
      return fail(Pearson4Status::NumericalFailure,OutcomeReason::Tolerance);
  }
  r.status=Pearson4Status::Ok;
  r.decision=shapes ? FitOutcome::singleton(true) : FitOutcome::undetermined();
  return r;
}

} // namespace cppunivariate
