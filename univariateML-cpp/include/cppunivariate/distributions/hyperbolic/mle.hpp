// Complete two-chart search for the unrestricted hyperbolic likelihood.
// Returns an estimate or a face only after excluding every competitor.
#pragma once
#include "../../core/libm.hpp"
#include "isolate.hpp"
#include "held.hpp"
#include <queue>

namespace cppunivariate { namespace hyperbolic_fit_detail {

// At exact reflection symmetry an affine perturbation of the normal
// supporting slopes removes the odd terms. Bound the fourth-order
// remainder uniformly in tilt (see the global likelihood note).
inline Real normal_radius(const Sample& data) {
  if (!data.symmetric) return 0;
  Sum fourth;
  Real M = 1;
  for (const auto& a : data.atoms) {
    const Real x = (a.x-data.mean)/data.sd;
    M = std::max(M,std::abs(x));
    fourth.add(a.weight*x*x*x*x);
  }
  const Real k = fourth.value(), margin = std::min(3-k,4*k-6)/8;
  if (!(margin > 1e-10)) return 0;
  return std::sqrt(margin/(2*(1+8192*libm::pow(M,6))));
}

enum class Solution { Normal, Laplace, Interior, Side };

struct Search {
  const Sample& data;
  const int cap;
  const Knot knot;
  const Real normal, normal_band;
  Solution kind;
  Real best;
  Region local;
  std::int64_t cells = 0;
  Real upper = INFINITY;
  bool exhausted = false;
  bool unresolved = false;

  explicit Search(const Sample& sample, int maxit)
      : data(sample), cap(static_cast<int>(solver_budget(maxit))), knot(laplace(data)),
        normal(height(true,0).value-std::log(data.sd)-Real(.5)),
        normal_band(normal_radius(data)),
        kind(normal > knot.value ? Solution::Normal : Solution::Laplace),
        best(std::max(normal,knot.value)) {}

  // Objective comparisons are conditional on floating-point evaluation.
  // Do not eliminate a cell on the basis of rounding-level separation.
  Real margin() const { return 2e-12*(1+std::abs(best)); }

  void consider(Fit p, bool side) {
    if (!p.converged) return;
    const auto opt = refine(data,p.far,p.q,side ? 3 : 4,cap);
    if (!opt.converged || !(opt.value > best+margin())) return;
    const auto region = isolate(data,opt,side,cap);
    if (!(region.radius > 0)) return;
    local = region;
    kind = side ? Solution::Side : Solution::Interior;
    best = opt.value;
  }

  bool covered(const Cell& b) const {
    if (b.upper < best-margin() || local.contains(b)) return true;
    if (b.far) return b.hi < normal_band;
    return laplace_dominates(data,b);
  }

  void run() {
    std::priority_queue<Cell> work;
    work.push({false,0,1,-1,1});
    work.push({true,0,1,-1,1});
    while (!work.empty()) {
      auto b = work.top();
      if (cells >= certificate_budget(cap)) {
        exhausted = true;
        upper = std::max(best,b.upper);
        return;
      }
      work.pop();
      ++cells;
      if (covered(b)) continue;
      const Real t = (b.lo+b.hi)/2, rho = (b.left+b.right)/2;
      const auto p = profile(data,b.far,t,rho,cap);
      const Real u = std::min(dual_upper(data,b,p),moving_upper(data,b,p));
      if (std::isfinite(u)) b.upper = std::min(b.upper,u);
      if (!b.far) {
        // At the same shape ratio the Laplace log density dominates
        // the hyperbolic apart from the common -log(z K1(z)).
        const Real bound = knot.value+b.hi+height(false,b.hi).value+std::log(Real(2));
        b.upper = std::min(b.upper,bound);
      }
      if (b.upper < best-margin()) continue;
      if (p.value > best+margin() || b.hi-b.lo >= .25) consider(p,false);
      if ((b.left == -1 || b.right == 1) && (b.hi-b.lo >= .125 || !local.side ||
          p.value > best+margin())) {
        for (Real r : {b.left,b.right}) {
          if (std::abs(r) != 1) continue;
          const auto edge = profile(data,b.far,t,r,cap);
          if (edge.value > best+margin() || b.hi-b.lo >= .125) consider(edge,true);
        }
      }
      if (b.upper < best-margin() || local.contains(b)) continue;
      if (excludes_stationary(data,b,p)) continue;
      Cell a = b;
      // At the normal end only t*rho affects the first-order tilt.
      const Real weight = b.far ? b.hi : 1;
      if (b.hi-b.lo >= weight*(b.right-b.left)) {
        if (!(b.lo < t && t < b.hi)) unresolved = true;
        a.hi = b.lo = t;
      } else {
        if (!(b.left < rho && rho < b.right)) unresolved = true;
        a.right = b.left = rho;
      }
      if (unresolved) {
        upper = std::max({best,b.upper,work.empty() ? best : work.top().upper});
        return;
      }
      work.push(a);
      work.push(b);
    }
    upper = best;
    if (!local.radius && std::abs(knot.value-normal) <= margin()) unresolved = true;
  }
};


inline HyperbolicStatus knot_limit(const Sample& data, const Knot& knot, double ll,
                                   StopDetail& detail) {
  const auto at = std::lower_bound(data.atoms.begin(),data.atoms.end(),knot.x,
      [](const Atom& a, Real x) { return a.x < x; });
  const auto index = at-data.atoms.begin();
  const double x = at->original;
  const auto& other = data.atoms[data.atoms.size()-1-index];
  const bool reflected = data.symmetric && other.original != x;
  const Real v = knot.v/data.unit;
  if (std::abs(knot.rho) == 1) {
    if (index != 0 && at+1 != data.atoms.end()) return HyperbolicStatus::NumericalFailure;
    const bool left = knot.rho > 0;
    const double rate = static_cast<double>(v/2);
    detail = limit_detail({x,rate},ll,left ? StopModel::TranslatedExp : StopModel::ReflectedExp);
    if (detail.candidates.empty()) return HyperbolicStatus::NumericalFailure;
    if (reflected) detail.candidates.push_back({{other.original,rate},ll,ll,
        left ? StopModel::ReflectedExp : StopModel::TranslatedExp});
    return HyperbolicStatus::ExponentialLimit;
  }
  if (knot.rho == 0 || (data.symmetric && !reflected)) {
    detail = limit_detail({x,static_cast<double>(1/v)},ll,StopModel::Laplace);
  } else {
    const double l = static_cast<double>(v/(1-knot.rho));
    const double r = static_cast<double>(v/(1+knot.rho));
    detail = limit_detail({x,l,r},ll,StopModel::AsymmetricLaplace);
    if (detail.candidates.empty()) return HyperbolicStatus::NumericalFailure;
    if (reflected) detail.candidates.push_back({{other.original,r,l},ll,ll,
                                               StopModel::AsymmetricLaplace});
  }
  return HyperbolicStatus::LaplaceLimit;
}

inline StopDetail gig_limit(const Sample& data, const Fit& f, double ll) {
  const auto [v,c,t,rho] = f.q;
  const Real k = f.far ? t : 1, L = f.far ? 1 : t;
  const double threshold = static_cast<double>(data.center+data.unit*((c-L*rho/k)/v));
  const double rate = static_cast<double>((v/k)/data.unit);
  const double z = static_cast<double>((L/k)/k);
  if (rho > 0 ? !(threshold < data.atoms.front().original)
              : !(threshold > data.atoms.back().original)) return {};
  return limit_detail({threshold,rate,z},ll,rho > 0 ? StopModel::TranslatedGigOne
                                                    : StopModel::ReflectedGigOne);
}

inline HyperbolicResult unrestricted(span x, double tol, int maxit) {
  HyperbolicResult r;
  const Sample data(x);
  if (!(data.sd > 0 && std::isfinite(data.sd))) return r;
  Search search(data,maxit);
  search.run();
  const Real n = x.size(), offset = std::log(data.unit);
  const double ll = static_cast<double>(n*(search.best-offset));
  if (!std::isfinite(ll)) return r;
  auto& detail = r.stop_detail;
  r.cells = search.cells;
  const auto& f = search.local.fit;
  r.iterations = f.iterations;
  switch (search.kind) {
    case Solution::Normal:
      detail = limit_detail({static_cast<double>(data.center+data.unit*data.mean),
                             static_cast<double>(data.unit*data.sd)},ll,StopModel::Norm);
      r.status = HyperbolicStatus::NormalLimit;
      break;
    case Solution::Laplace:
      r.status = knot_limit(data,search.knot,ll,detail);
      break;
    case Solution::Side:
      detail = gig_limit(data,f,ll);
      r.status = HyperbolicStatus::GigLimit;
      break;
    case Solution::Interior: {
      const Projection p = project(data,f,{});
      r.alpha = static_cast<double>(p.alpha.m);
      r.beta = static_cast<double>(p.beta.m);
      r.delta = static_cast<double>(p.delta.m);
      r.mu = static_cast<double>(p.mu.m);
      if (!(r.alpha > std::abs(r.beta) && r.delta > 0)) return r;
      Sum loglik;
      for (double xi : x)
        loglik.add(distributions::dhyperbolic(xi,r.alpha,r.beta,r.delta,r.mu,true));
      r.logLik = static_cast<double>(loglik.value());
      if (!std::isfinite(r.logLik) ||
          std::abs(r.logLik-ll) > 1e-10*std::max(1.,std::abs(ll))) return r;
      detail.accuracy_stop = AccuracyStop::Tolerance;
      detail.attainable_tol = 1e-13;
      record_accuracy(r,tol,{r.alpha,r.beta,r.delta,r.mu},
                      {r.alpha,r.alpha,r.delta,std::max(r.delta,std::abs(r.mu))});
      if (detail.accuracy_stop != AccuracyStop::None ||
          !accurate(data,f,tol,search.cap)) return r;
      r.status = HyperbolicStatus::Ok;
      break;
    }
  }
  if (detail.candidates.empty()) {
    r.status = HyperbolicStatus::NumericalFailure;
    return r;
  }
  detail.loglik_lower = ll;
  detail.loglik_upper = static_cast<double>(n*(search.upper-offset));
  if (search.exhausted) {
    r.status = HyperbolicStatus::Budget;
    detail.budget_exhausted = true;
  } else if (search.unresolved) {
    r.status = HyperbolicStatus::Unresolved;
  }
  return r;
}

} // namespace hyperbolic_fit_detail

// The public coefficient order matches NIG. A NaN marks a free coordinate.
// Use the conditional checks for invalid input, held coordinates, constant
// samples and endpoint medians before starting the unrestricted search.
inline HyperbolicResult hyperbolic_mle(span x, double alpha = NAN, double beta = NAN,
                                      double delta = NAN, double mu = NAN,
                                      double tol = 1e-10, int maxit = 200) {
  const auto r = hyperbolic_fit_detail::conditional_fit(x,alpha,beta,delta,mu,tol,maxit);
  if (r.status != HyperbolicStatus::Unsupported) return r;
  if (!std::isnan(alpha) || !std::isnan(beta) || !std::isnan(delta) || !std::isnan(mu))
    return hyperbolic_fit_detail::held_fit(x,{alpha,beta,delta,mu},tol,maxit);
  return hyperbolic_fit_detail::unrestricted(x,tol,maxit);
}

}  // namespace cppunivariate
