#pragma once
#include <cppunivariate/distributions/fkml/holds.hpp>
#include "search.hpp"
#include "joint_certificate.hpp"
#include "contact_certificate.hpp"
#include "global_corner.hpp"

namespace cppunivariate {
namespace fkml {
namespace restricted_detail {

inline double sum_error(double x, double y, double sum) {
  const double v=sum-x;
  return (x-(sum-v))+(y-v);
}

// At fixed scale every factor is <= 1/(2 sigma). On a nonconstant
// sample, equality at every observation forces the uniform corner.
inline FitResult uniform_fit(span x, const Holds& h, double left, double right) {
  FitResult result;
  result.a=result.b=1;
  result.sigma=*h.sigma;
  result.status=FitStatus::exact_uniform;
  if (h.mu) result.mu=*h.mu;
  else {
    const double lo=right-*h.sigma, hi=left+*h.sigma;
    if (!std::isfinite(lo) || !std::isfinite(hi)) return {FitStatus::failed};
    const double elo=sum_error(right,-*h.sigma,lo), ehi=sum_error(left,*h.sigma,hi);
    if (lo!=hi || elo!=ehi) {
      result.status=FitStatus::uniform_interval;
      result.mu_lower=lo;
      result.mu_upper=hi;
      result.mu_lower_error=elo;
      result.mu_upper_error=ehi;
    }
    // Pick a feasible binary64 representative. The exact continuum
    // remains available even when its endpoints round inwards.
    result.mu=static_cast<double>((static_cast<long double>(left)+right)/2);
    if (!holds_detail::within(left,result.mu,*h.sigma,1))
      result.mu=std::nextafter(result.mu,-INFINITY);
    else if (!holds_detail::within(-right,-result.mu,*h.sigma,1))
      result.mu=std::nextafter(result.mu,INFINITY);
  }
  if (!holds_detail::within(left,result.mu,*h.sigma,1) ||
      !holds_detail::within(-right,-result.mu,*h.sigma,1)) return {FitStatus::failed};
  result.loglik=fit_detail::uniform_loglik(x.size(),*h.sigma);
  return result;
}

struct Candidate {
  double z, a, b;
  double mu=NAN, sigma=NAN, ll=-INFINITY;
};

struct Poll {
  span x;
  const Holds& h;
  long double left, right, unit;
  int limit, used=0;
  bool stopped=false;

  // Only one nuisance coordinate can move. For free scale, z is slack
  // above the supporting radius in sample units. For free location,
  // move through the feasible interval, accounting for open edges.
  void evaluate(Candidate& p) {
    p.ll=-INFINITY;
    if (used==limit) { stopped=true; return; }
    ++used;
    if (h.mu) {
      p.mu=*h.mu;
      if (h.sigma) p.sigma=*h.sigma;
      else {
        if (p.z<0) return;
        const long double floor=std::max({0.L, std::max(0.,p.a)*(p.mu-left),
                                        std::max(0.,p.b)*(right-p.mu)});
        p.sigma=floor+unit*p.z;
        if (p.sigma<floor) p.sigma=std::nextafter(p.sigma,INFINITY);
      }
    } else {
      p.sigma=*h.sigma;
      const long double lo=p.b>0 ? right-static_cast<long double>(p.sigma)/p.b : -INFINITY;
      const long double hi=p.a>0 ? left+static_cast<long double>(p.sigma)/p.a : INFINITY;
      if (lo>hi) return;
      if (p.a==1) {
        p.mu=hi;
        if (std::isfinite(p.mu) && !holds_detail::within(left,p.mu,p.sigma,1))
          p.mu=std::nextafter(p.mu,-INFINITY);
      } else if (p.b==1) {
        p.mu=lo;
        if (std::isfinite(p.mu) && !holds_detail::within(-right,-p.mu,p.sigma,1))
          p.mu=std::nextafter(p.mu,INFINITY);
      } else {
        const long double step=std::min(unit,(hi-lo)/4);
        const long double centre=std::clamp((left+right)/2,lo+step/16,hi-step/16);
        p.mu=centre+p.z*step;
      }
    }
    if (!fkml_detail::valid(p.mu,p.sigma,p.a,p.b)) return;
    long double value=0;
    for (double y : x) {
      const double ld=fit_detail::trial_log_density(y,p.mu,p.sigma,p.a,p.b);
      if (!std::isfinite(ld)) return;
      value+=ld;
    }
    if (std::isfinite(static_cast<double>(value))) p.ll=value;
  }

  // Search each endpoint/contact face separately. A local poll only
  // bounds the final mesh size. It cannot establish global optimality.
  Candidate solve(double a, double b, double tol) {
    const bool move=(!h.sigma || (!h.mu && a!=1 && b!=1));
    Candidate best{0,0,0};
    const auto grid=[](double shape) {
      if (std::isnan(shape)) return std::vector<double>{-.6,0,.5};
      return std::vector<double>{shape};
    };
    for (double l : grid(a)) for (double r : grid(b)) {
      for (double z : {0., .25, 1., -.5, .5}) {
        if ((!move && z!=0) || (!h.sigma && z<0)) continue;
        Candidate p{z,l,r};
        evaluate(p);
        if (p.ll>best.ll) best=p;
      }
    }
    if (!std::isfinite(best.ll)) return best;
    double mesh=.25;
    while (!stopped && mesh>tol) {
      const Candidate before=best;
      for (int axis=0;axis<3;++axis) {
        if ((axis==0 && !move) || (axis==1 && !std::isnan(a)) ||
            (axis==2 && !std::isnan(b))) continue;
        const Candidate base=best;
        for (double sign : {-1.,1.}) {
          Candidate p=base;
          double& u=axis==0 ? p.z : axis==1 ? p.a : p.b;
          u+=sign*mesh;
          if (axis && std::abs(u)>=1) continue;
          evaluate(p);
          if (p.ll>best.ll) best=p;
        }
      }
      if (best.ll==before.ll) mesh*=.5;
      else {
        // Extrapolate successful moves along narrow support ridges.
        const Candidate delta{best.z-before.z,best.a-before.a,best.b-before.b};
        for (double factor=1;factor<=256 && !stopped;factor*=2) {
          Candidate p{best.z+factor*delta.z,best.a+factor*delta.a,best.b+factor*delta.b};
          if ((std::isnan(a) && std::abs(p.a)>=1) ||
              (std::isnan(b) && std::abs(p.b)>=1)) break;
          evaluate(p);
          if (p.ll<=best.ll) break;
          best=p;
        }
      }
    }
    return best;
  }
};

}  // namespace restricted_detail

// This is the search stage. An uncertified proposal still needs a
// coefficient accuracy check before a public fitter can return it.
inline FitResult fit_restricted(span x, const Holds& h, double tol=1e-10, int maxit=5000) {
  if (!(tol>0 && tol<1) || maxit<1) return {FitStatus::invalid};
  const auto decision=classify_holds(x,h);
  if (decision.kind==HoldCase::invalid) return {FitStatus::invalid};
  if (decision.kind==HoldCase::infeasible) return {FitStatus::infeasible};
  if (decision.kind==HoldCase::unbounded) return {FitStatus::unbounded};
  if (decision.kind==HoldCase::needs_comparison && (h.mu || h.sigma))
    return {FitStatus::unresolved};  // Free location and scale are handled by fit below.
  if (!h.mu && !h.sigma) {
    const auto corner=global_corner::check(x,h,tol,maxit);
    if (corner && corner->status==FitStatus::certified) return *corner;
    const int used=corner ? corner->evaluations : 0;
    if (used>=maxit) return {FitStatus::budget,NAN,NAN,NAN,NAN,NAN,used};
    auto result=search_free_affine(x,tol,maxit-used,h.a.value_or(NAN),h.b.value_or(NAN));
    result.evaluations+=used;
    if (!h.a || !h.b) return result;
    if (*h.a==1 || *h.b==1) return contact_certificate::check(x,result,tol,maxit);
    return joint_certificate::check(x,result,tol,maxit);
  }

  const auto extrema=std::minmax_element(x.begin(),x.end());
  const long double left=*extrema.first, right=*extrema.second;
  if (h.sigma) {
    // On a constant sample a feasible unit-shape contact can leave the
    // entire opposite shape free, including when the uniform cannot fit.
    if (left==right && ((!h.b && h.a.value_or(1)==1 &&
          (!h.mu || fit_detail::exact_sum(*h.mu,-*h.sigma,left))) ||
        (!h.a && h.b.value_or(1)==1 &&
          (!h.mu || fit_detail::exact_sum(*h.mu,*h.sigma,left)))))
      return {FitStatus::unresolved};
    if (h.a.value_or(1)==1 && h.b.value_or(1)==1 &&
        holds_detail::feasible(left,right,{h.mu,h.sigma,1,1}))
      return restricted_detail::uniform_fit(x,h,left,right);
  }
  if (!h.sigma && h.a==1 && h.b==1) {
    // Held centre, free radius. Use the exact uniform classification
    // only if the minimum required radius is exactly representable.
    const double radius=std::max(*h.mu-left,right-*h.mu);
    if (std::isfinite(radius) &&
        (fit_detail::exact_sum(*h.mu,-radius,left) ||
         fit_detail::exact_sum(*h.mu,radius,right)) &&
        holds_detail::within(left,*h.mu,radius,1) &&
        holds_detail::within(-right,-*h.mu,radius,1))
      return restricted_detail::uniform_fit(x,{h.mu,radius,1,1},left,right);
  }
  const long double unit=h.sigma ? std::max<long double>(*h.sigma,(right-left)/8)
                                 : std::max(std::abs(left-*h.mu),std::abs(right-*h.mu));
  restricted_detail::Poll poll{x,h,left,right,unit,maxit};
  restricted_detail::Candidate best{0,0,0};
  const auto faces=[](std::optional<double> held) {
    if (held) return std::vector<double>{*held};
    return std::vector<double>{1,-1,NAN};
  };
  for (double a : faces(h.a)) for (double b : faces(h.b)) {
    auto p=poll.solve(a,b,tol);
    if (poll.stopped) {
      FitResult error{FitStatus::budget};
      error.evaluations=poll.used;
      return error;
    }
    if (!std::isfinite(p.ll)) continue;
    if (poll.used>=maxit) {
      FitResult error{FitStatus::budget};
      error.evaluations=poll.used;
      return error;
    }
    ++poll.used;
    long double replay=0;
    for (double y : x)
      replay+=distributions::dfkml(y,p.mu,p.sigma,p.a,p.b,true);
    p.ll=static_cast<double>(replay);
    if (!std::isfinite(p.ll)) return {FitStatus::failed};
    if (p.ll>best.ll) best=p;
  }
  if (!std::isfinite(best.ll) ||
      !holds_detail::within(left,best.mu,best.sigma,best.a) ||
      !holds_detail::within(-right,-best.mu,best.sigma,best.b)) {
    FitResult error{FitStatus::failed};
    error.evaluations=poll.used;
    return error;
  }
  const FitResult result{FitStatus::uncertified,best.mu,best.sigma,best.a,best.b,best.ll,poll.used};
  if (h.a && h.b && (!h.mu || !h.sigma))
    return scalar_certificate::check(x,left,right,result,!h.sigma,tol,maxit);
  return result;
}

}  // namespace fkml
}  // namespace cppunivariate
