// Shape search on the restricted family. See the qgauss theory report.
#pragma once
#include "fixed.hpp"
#include "enclosure.hpp"
#include <queue>

namespace cppunivariate {
namespace qgauss_profile {

struct Search {
  span x;
  double mu, sigma, tol;
  int maxit;
  int evaluations = 0;
  double witness = -INFINITY, collapse = -INFINITY;
  QgaussResult best{};
  bool complete = true;

  bool charge() {
    if (evaluations >= certificate_budget(maxit)) return complete = false;
    ++evaluations;
    return true;
  }
  double level() const { return std::max(collapse, best.status == QgaussStatus::Ok ? best.logLik : -INFINITY); }
  double margin(double ll) const {
    return 512*std::numeric_limits<double>::epsilon()*(x.size()+std::abs(ll));
  }
  bool excluded(double upper) const {
    return std::isfinite(upper) && upper+margin(upper) < level();
  }
  void accept(const QgaussResult& p) {
    if (p.status == QgaussStatus::Ok && std::isfinite(p.logLik) &&
        (best.status != QgaussStatus::Ok || p.logLik > best.logLik)) best = p;
  }
  void propose(QgaussResult p) {
    if (p.status != QgaussStatus::Ok || !std::isfinite(p.logLik)) return;
    witness = std::max(witness, p.logLik);
    if (p.logLik >= level() && refine(x,mu,sigma,tol,maxit,p)) accept(p);
  }

  // Positive shapes with both nuisance coefficients free are exactly the
  // Student problem with df >= 1, including its normal and collapse faces.
  bool student() {
    const auto t = lst_mle(x,tol,maxit);
    evaluations += t.iterations;
    if (t.status == LstStatus::Ok) {
      QgaussResult p{t.mu,t.sigma,1/t.df,t.logLik,t.iterations,QgaussStatus::Ok};
      p.logLik = likelihood(x,p);
      if (std::isfinite(p.logLik)) {
        accept(p);
        if (t.certified) return true;
      }
    }
    if (t.status == LstStatus::NormalBoundary && t.certified) return true;
    if (t.status == LstStatus::ScaleBoundary && t.certified && std::isfinite(collapse)) return true;
    for (const auto& c : t.stop_detail.candidates) {
      if (c.model == StopModel::Lst && c.coef.size() == 3 && c.coef[2] >= 1)
        propose({c.coef[0],c.coef[1],1/c.coef[2],c.loglik_lower,0,QgaussStatus::Ok});
    }
    for (double e = 1; e > 0 && charge(); e /= 2) {
      const auto r = qgauss_fixed(x,e,mu,sigma,tol,maxit);
      if (r.status == QgaussStatus::Ok && e == 1) {
        t_cert_detail::System point;
        if (enclose(x,r.mu,r.sigma,0,0,1,true,true,point) && point.g[2].hi < 0)
          accept(r);
      }
      propose(r);
      if (e <= tol) break;
    }
    return false;
  }

  // The small-df bounds exclude the infinite eta tail for either hold.
  double tail() {
    const double n = x.size();
    double constant = -n*std::log(2.);
    if (std::isfinite(sigma)) constant -= n*std::log(sigma);
    else for (double v : x) constant -= special::log_abs_difference(v,mu);
    const double rate = std::isfinite(sigma) ? n/2 : n;
    double e = 1;
    for (int i = 0; i < maxit && charge(); ++i) {
      propose(qgauss_fixed(x,e,mu,sigma,tol,maxit));
      if (excluded(constant-rate*std::log(e))) return e;
      if (!std::isfinite(2*e)) break;
      e *= 2;
    }
    complete = false;
    return e;
  }

  // Bound a conditional optimum from a feasible point. For eta<=0 use
  // the quadratic minorant of the loss in z' = (1+a)z+b. Its curvature
  // is at least (1+eta) X'X. With mu held and eta>0 use a tangent in
  // log scale between the smallest and largest absolute residuals.
  double conditional_upper(const QgaussResult& r) const {
    const double e = r.eta;
    ExtendedReal sz = 0, ss = 0, ga = -static_cast<ExtendedReal>(x.size()), gb = 0;
    double radius = 0;
    for (double v : x) {
      const ExtendedReal z = (static_cast<ExtendedReal>(v)-r.mu)/r.sigma;
      const ExtendedReal w = (1+static_cast<ExtendedReal>(e))/(1+e*z*z);
      if (!(w > 0)) return INFINITY;
      gb += w*z;
      ga += w*z*z;
      sz += z;
      ss += z*z;
      if (e > 0) radius = std::max(radius,std::abs(special::log_abs_difference(v,mu)-std::log(r.sigma)));
    }
    const ExtendedReal n = x.size();
    if (e > 0) return r.logLik + static_cast<double>(std::abs(ga))*radius;
    const ExtendedReal lower = (1+e)*(std::isnan(mu) ? (n*ss-sz*sz)/(n+ss) : ss);
    if (std::isfinite(mu)) gb = 0;
    if (!(lower > 0)) return INFINITY;
    return r.logLik + static_cast<double>((gb*gb+ga*ga)/(2*lower));
  }

  struct Node { double eta, upper; };
  Node at(double e) {
    if (!charge()) return {e,INFINITY};
    auto r = qgauss_fixed(x,e,mu,sigma,tol,maxit);
    if (r.status != QgaussStatus::Ok) return {e,INFINITY};
    propose(r);
    return {e,conditional_upper(r)};
  }

  // With scale free the profile, minus its log normalizer in half-width
  // coordinates, is convex in m (bounded) or df (Student). Bound the
  // normalizer's negative second derivative by (1+m)^-2 or df^-2.
  // At zero use monotonicity of log1p(eta*q)/eta instead.
  double upper(Node a, Node b, double min_log_scale) const {
    const double n = x.size();
    if (b.eta == 0) {
      if (a.eta == -1) return INFINITY;
      return b.upper + n*(qgauss_log_mode(a.eta)-qgauss_log_mode(0)-.5*std::log1p(a.eta));
    }
    if (a.eta == 0) {
      const double weight = 1/(1+b.eta);
      return weight*b.upper + n*(qgauss_log_mode(0)-weight*qgauss_log_mode(b.eta)
                                -(1-weight)*min_log_scale);
    }
    const double ratio = (b.eta-a.eta)/(b.eta < 0 ? -b.eta*(1-a.eta) : a.eta);
    return std::max(a.upper,b.upper) + n*ratio*ratio/8;
  }

  void cover(Node left, Node right, double cusp, double min_log_scale) {
    struct Panel { Node a, b; double bound; };
    const auto before = [](const Panel& a, const Panel& b) { return a.bound < b.bound; };
    std::priority_queue<Panel,std::vector<Panel>,decltype(before)> todo(before);
    const auto add = [&](Node a, Node b) {
      if (a.eta == -1 && b.eta <= cusp) return;
      const double limit = upper(a,b,min_log_scale);
      if (!excluded(limit)) todo.push({a,b,limit});
    };
    add(left,right);
    while (!todo.empty() && charge()) {
      const auto p = todo.top();
      todo.pop();
      if (excluded(p.bound)) continue;
      const double a = p.a.eta, b = p.b.eta;
      if (best.status == QgaussStatus::Ok && covers_root(x,best,a,b,std::isnan(mu))) continue;
      const double mid = interval_midpoint(a,b);
      if (!(a < mid && mid < b) || b-a < 32*std::numeric_limits<double>::epsilon()*
                                            std::max(1.,std::abs(mid))) {
        complete = false;
        continue;
      }
      const auto point = at(mid);
      if (!std::isfinite(point.upper)) {
        complete = false;
        continue;
      }
      add(p.a,point);
      add(point,p.b);
    }
  }

  // Fixed sigma breaks both chord arguments. Cover location and eta
  // jointly, so a multimodal Student location problem cannot hide a peak.
  // C decreases with eta. Bound each kernel by the minimum squared
  // residual, the minimum prefactor and the minimum log1p ratio.
  struct Region { double low, high, a, b; };
  bool dominated(Region r) const {
    ExtendedReal bound = x.size()*(qgauss_log_mode(r.a)-std::log(sigma));
    for (double v : x) {
      const double z = special::scaled_difference(v,std::clamp(v,r.low,r.high),sigma);
      const double u = (r.b*z)*z;
      if (u < -1-1e-12) return true;
      if (!(u > -1) || !std::isfinite(u)) return false;
      bound -= .5*(1+r.a)*z*z*(u == 0 ? 1 : std::log1p(u)/u);
    }
    return excluded(static_cast<double>(bound));
  }

  bool isolated(Region r) const {
    namespace tc = t_cert_detail;
    const bool location = std::isnan(mu);
    tc::System box, point;
    const tc::I shapes(r.a,r.b);
    const double center = interval_midpoint(r.low,r.high);
    const auto offset = (tc::I(r.low,r.high)-center)/sigma;
    if (!enclose(x,center,sigma,offset,0,shapes,location,false,box)) return false;
    for (int i : {0,2})
      if (box.g[i].lo > 0 || box.g[i].hi < 0) return true;
    if (best.status != QgaussStatus::Ok) return false;
    const auto m = (tc::I(std::min(r.low,best.mu),std::max(r.high,best.mu))-best.mu)/sigma;
    const tc::I e(std::min(r.a,best.eta),std::max(r.b,best.eta));
    return enclose(x,best.mu,sigma,m,0,e,location,false,box) &&
           enclose(x,best.mu,sigma,0,0,best.eta,location,false,point) &&
           tc::positive(box,point);
  }

  void cover_scale(double lo, double hi, double end) {
    if (std::isfinite(mu)) lo = hi = mu;
    std::queue<Region> todo;
    todo.push({lo,hi,-1,0});
    todo.push({lo,hi,0,end});
    while (!todo.empty() && charge()) {
      const auto r = todo.front();
      todo.pop();
      if (dominated(r) || isolated(r)) continue;
      const double m = interval_midpoint(r.low,r.high), e = interval_midpoint(r.a,r.b);
      const double dm = special::scaled_difference(r.high,r.low,sigma);
      const double de = (r.b-r.a)/std::max(1.,std::abs(e));
      if (std::max(dm,de) < 1e-11) {
        complete = false;
        continue;
      }
      propose(qgauss_fixed_detail::evaluate(x,m,sigma,e));
      if (dm > de && r.low < m && m < r.high) {
        todo.push({r.low,m,r.a,r.b});
        todo.push({m,r.high,r.a,r.b});
      } else if (r.a < e && e < r.b) {
        todo.push({r.low,r.high,r.a,e});
        todo.push({r.low,r.high,e,r.b});
      } else complete = false;
    }
  }
};

}  // namespace qgauss_profile
}  // namespace cppunivariate
