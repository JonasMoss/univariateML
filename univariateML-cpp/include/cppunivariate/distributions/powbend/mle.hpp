// The closed natural parameter domain contains the zeta face. At every
// positive cutoff profile the exponent by a monotone moment equation.
#pragma once
#include "dpqr.hpp"
#include "exponent.hpp"
#include "centered.hpp"
#include "../../core/span.hpp"
#include "../../core/outcome.hpp"
#include "../../core/work_budget.hpp"
#include "../../core/discrete_stop.hpp"

namespace cppunivariate {

enum class PowbendStatus { Ok, PointMass, AdjacentLimit, InvalidInput, Budget,
                           Numerical, Accuracy, FaceUnresolved };
struct PowbendResult {
  double s=NAN, omega=NAN, logLik=NAN;
  int iterations=0;
  PowbendStatus status=PowbendStatus::InvalidInput;
  StopDetail stop_detail{};
};

namespace powbend_detail {
typedef power_lattice::Real Real;

inline PowbendResult finish(ispan x, Real s, Real omega, int steps, double tol,
                            bool free_s, bool free_w) {
  PowbendResult r;
  r.s=static_cast<double>(s); r.omega=static_cast<double>(omega); r.iterations=steps;
  r.status=PowbendStatus::Numerical;
  if (!valid(r.s,r.omega) || (omega>0 && r.omega==0)) return r;
  const power_lattice::Law law{r.s,r.omega,0};
  const Real mode=law.peak(1,INFINITY);
  const Real logz=omega==0 ? zeta_detail::logz(r.s) : power_lattice::sum(law,1,INFINITY).logZ;
  Real sum=0, err=0;
  for (int k:x) {
    const Real term=law.relative(k,mode)-err;
    const Real next=sum+term;
    err=(next-sum)-term; sum=next;
  }
  r.logLik=static_cast<double>(sum-x.size()*logz);
  if (!std::isfinite(r.logLik) || r.logLik>0) return r;
  const std::vector<double> scales{free_s ? std::max(1.,std::abs(r.s)) : 0,
                                   free_w ? std::max(1.,r.omega) : 0};
  if (coefficient_spacing(r.s,scales[0])>tol || coefficient_spacing(r.omega,scales[1])>tol) {
    r.status=PowbendStatus::Accuracy;
    record_accuracy(r,tol,{r.s,r.omega},scales);
  } else r.status=PowbendStatus::Ok;
  return r;
}

// The zeta expectation is computed as E[X-1] to avoid cancellation
// at large s. Compare both sides of the exponent bracket at the face.
inline Real zeta_excess(double s) {
  if (s<=2) return INFINITY;
  if (s<10) return special::zeta(s-1)/special::zeta(s)-1;
  Real num=0, den=1;
  for (int j=2; j<=1024; ++j) {
    const Real w=std::exp(-Real(s)*std::log(Real(j)));
    num+=(j-1)*w; den+=w;
    if (j*w<1e-24*num) break;
  }
  return num/den;
}

inline PowbendResult fit(ispan x, double tol, int maxit, double fixed_s, double fixed_w) {
  PowbendResult r;
  const bool fs=std::isnan(fixed_s), fw=std::isnan(fixed_w);
  if (x.empty() || !(tol>0) || !std::isfinite(tol) || maxit<1 ||
      (!fs && !std::isfinite(fixed_s)) ||
      (!fw && (!std::isfinite(fixed_w) || fixed_w<0 || (fixed_w==0 && !fs && fixed_s<=1)))) return r;
  int low=x[0], high=low;
  Real total=0;
  for (int k:x) {
    if (k<1) return r;
    low=std::min(low,k); high=std::max(high,k); total+=k;
  }
  if (!fs && !fw) return finish(x,fixed_s,fixed_w,0,tol,false,false);
  if (high==1 || (fs && fw && high-low<=1)) {
    r.status=high==low ? PowbendStatus::PointMass : PowbendStatus::AdjacentLimit;
    r.stop_detail=high==low ? discrete_point(low) : discrete_two_point(x,low,high);
    return r;
  }
  const Real b=total/x.size();
  Real logs=0, error=0;
  for (int k:x) {
    const Real term=(k>b/2 ? std::log1p((k-b)/b) : std::log(k/b))-error;
    const Real next=logs+term;
    error=(next-logs)-term; logs=next;
  }
  const Real target=logs/x.size();
  const Real eps=std::numeric_limits<Real>::epsilon();
  const Real acc=std::min(tol,1e-10);
  const auto stop=[&](bool exhausted) {
    r.status=exhausted ? PowbendStatus::Budget : PowbendStatus::Numerical;
    if (exhausted) r.stop_detail=discrete_budget({});
    return r;
  };

  if (fw || fixed_w==0) {
    double shape=fixed_s, uncertainty=0;
    if (fs) {
      const auto face=zeta_mle(x,std::max(4e-15,static_cast<double>(acc)/64),maxit);
      r.iterations=face.iterations;
      if (face.status!=ZetaStatus::Ok) return stop(face.status==ZetaStatus::IterationFailure);
      shape=face.s;
      uncertainty=std::max(8e-15,static_cast<double>(acc)/32)*shape;
      if (!fw) return finish(x,shape,0,r.iterations,tol,true,false);
    }
    if (shape>2) {
      const Real observed=b-1;
      const Real slack=128*std::numeric_limits<double>::epsilon()*std::max(Real(1),observed);
      if (zeta_excess(shape-uncertainty)<observed-slack)
        return finish(x,shape,0,r.iterations,tol,fs,true);
      if (!(zeta_excess(shape+uncertainty)>observed+slack)) {
        r.status=PowbendStatus::FaceUnresolved; return r;
      }
    }
    if (!fs && shape==0)
      return finish(x,0,std::log1p(1/(b-1)),0,tol,false,true);
  }

  if (fs && fw && high-low<=std::min(Real(256),b/8)) {
    const auto narrow=centered::solve(x,b,acc,maxit);
    if (std::isfinite(narrow.s)) return finish(x,narrow.s,narrow.w,narrow.steps,tol,true,true);
  }
  const auto profile=[&](Real w, Real accuracy) {
    if (fs) return power_lattice::solve_s<power_lattice::Need::Cutoff>(
        {0,w,0},INFINITY,b,target,accuracy,maxit);
    power_lattice::Exponent e;
    e.s=e.lo=e.hi=fixed_s;
    e.at=e.left=e.right=power_lattice::sum<power_lattice::Need::Cutoff>({fixed_s,w,0},1,INFINITY,b);
    return e;
  };
  if (!fw) {
    const auto e=profile(fixed_w,acc);
    r.iterations=e.steps;
    if (!std::isfinite(e.s)) return stop(e.exhausted);
    return finish(x,e.s,fixed_w,e.steps,tol,true,false);
  }

  // The derivative of E[X/b-1] along the profile is -b times a
  // Schur complement of the covariance matrix and is strictly negative.
  // Both E[X] and the conditional s decrease with omega. Enclosing s
  // at two cutoffs therefore brackets both public coefficients.
  Real lo=0, hi=INFINITY;
  Real w=(!fs && fixed_s<0 ? (1-Real(fixed_s)) : Real(1))/b;
  for (int it=1; it<=maxit; ++it) {
    r.iterations=it;
    const auto e=profile(w,acc/16);
    if (!std::isfinite(e.s)) return stop(e.exhausted);
    const auto m=e.at;
    const Real vl=m.log2-m.logx*m.logx, cov=m.cross-m.logx*m.y;
    const Real slope=fs ? b*cov/vl : 0;
    const Real info=b*(m.y2-m.y*m.y)-slope*cov;
    if (!std::isfinite(m.y)) return stop(false);
    const Real delta=info>0 ? m.y/info : Real(NAN);
    const Real ws=std::max(Real(1),w), ss=std::max(Real(1),std::abs(e.s));
    const Real width=acc*std::min(ws,slope>0 ? ss/slope : ws)/4;
    const Real margin=16*eps*std::max(Real(1),std::sqrt(std::abs(m.y2)));
    if (std::abs(delta)<width/4 && w>0) {
      const Real a=std::max(w-width,w/4), c=w+width;
      for (Real inner:{acc/16,acc/256,acc/4096}) {
        const auto left=profile(a,inner), right=profile(c,inner);
        if (left.exhausted || right.exhausted) return stop(true);
        if (left.right.y>margin && right.left.y < -margin &&
            left.hi-e.s<=ss*acc && e.s-right.lo<=ss*acc &&
            std::isfinite(left.s) && std::isfinite(right.s))
          return finish(x,e.s,w,it,tol,fs,true);
      }
    }
    if (m.y>0) lo=w; else hi=w;
    const Real next=w+delta;
    if (next>lo && next<hi && next!=w && next>=w/8 && next<=w*8)
      w=next;
    else if (std::isfinite(hi)) w=lo+(hi-lo)/2;
    else w*=2;
    if (!(w>lo && w<hi)) return stop(false);
  }
  return stop(true);
}
} // namespace powbend_detail

inline PowbendResult powbend_mle(ispan x, double tol=1e-10, int maxit=200,
                                 double s=NAN, double omega=NAN) {
  return powbend_detail::fit(x,tol,static_cast<int>(solver_budget(maxit)),s,omega);
}

inline FitOutcome outcome(const PowbendResult& r) {
  switch (r.status) {
    case PowbendStatus::Ok: return FitOutcome::singleton(true);
    case PowbendStatus::PointMass:
    case PowbendStatus::AdjacentLimit: return FitOutcome::limit();
    case PowbendStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case PowbendStatus::Budget: return FitOutcome::budget();
    case PowbendStatus::Accuracy: return FitOutcome::failure(OutcomeReason::Tolerance);
    case PowbendStatus::FaceUnresolved: return FitOutcome::failure(OutcomeReason::Unresolved);
    case PowbendStatus::Numerical: return FitOutcome::failure(OutcomeReason::Evaluation);
  }
  return {};
}
} // namespace cppunivariate
