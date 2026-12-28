// Numerical held fits after the direct solves in conditional.hpp.
// Profile proposals optimize all free shapes at fixed delta and mu.
// Acceptance requires a full Newton check in the requested submodel.
#pragma once
#include "held_limits.hpp"
#include "../../core/likelihood_polish.hpp"
#include "../../core/bfgs.hpp"

namespace cppunivariate { namespace hyperbolic_fit_detail {

typedef accuracy_detail::Jet Jet;
typedef std::array<Jet,3> Variables;
typedef std::array<double,3> Coordinates;

inline Jet positive_sqrt(const Jet& x) {
  const Real s = std::sqrt(x.v);
  return accuracy_detail::compose(x,s,Real(.5)/s,-Real(.25)/(s*x.v));
}

// With two free shapes the two log tail rates are independent. With
// one free shape use the positive gap or the log ratio of tail rates.
struct HeldObjective {
  const HeldData& data;
  int dimension = 0;
  std::array<bool,3> active{};

  explicit HeldObjective(const HeldData& d) : data(d) {
    for (bool free : d.free) if (free) active[dimension++] = true;
  }

  std::array<Jet,4> coefficients(const Variables& q) const {
    const auto& f = data.free;
    int i = 0;
    Jet a(data.fixed[0]), b(data.fixed[1]);
    if (f[0] && f[1]) {
      const Jet l = accuracy_detail::exp(q[i++]), r = accuracy_detail::exp(q[i++]);
      a = (l+r)*Jet(.5);
      b = (l-r)*Jet(.5);
    } else if (f[0]) {
      a = accuracy_detail::exp(q[i++])+Jet(std::abs(b.v));
    } else if (f[1]) {
      const Jet ratio = accuracy_detail::exp(q[i++]);
      b = a*(ratio-Jet(1))/(ratio+Jet(1));
    }
    const Jet d = f[2] ? accuracy_detail::exp(q[i++]) : Jet(data.fixed[2]);
    const Jet m = f[3] ? q[i] : Jet(data.fixed[3]);
    return {a,b,d,m};
  }

  Coordinates encode(Real a, Real b, Real d, Real m) const {
    const auto& f = data.free;
    Coordinates q{};
    int i = 0;
    if (f[0] && f[1]) {
      q[i++] = std::log(a+b);
      q[i++] = std::log(a-b);
    } else if (f[0]) q[i++] = std::log(a-std::abs(b));
    else if (f[1]) q[i++] = std::log(a+b)-std::log(a-b);
    if (f[2]) q[i++] = std::log(d);
    if (f[3]) q[i] = m;
    return q;
  }

  Jet operator()(const Variables& q) const {
    const auto [a,b,d,m] = coefficients(q);
    if (!(a.v > std::abs(b.v) && d.v > 0)) return Jet(NAN);
    const Jet g2 = (a-b)*(a+b), z = d*positive_sqrt(g2), rho = b/a;
    const bool far = z.v > 1;
    const Jet k = far ? Jet(1)/positive_sqrt(z) : Jet(1);
    const Jet v = k*g2/a, c = v*m+k*z*rho;
    const std::array<Jet,4> map{{v,c,far ? k : z,rho}};
    Point point{};
    for (int i = 0; i < 4; ++i) {
      point[i] = map[i].v;
      if (!std::isfinite(point[i])) return Jet(NAN);
    }
    const auto at = evaluate(data.sample,far,point,4);
    if (!std::isfinite(at.value)) return Jet(NAN);
    // evaluate() stores derivatives of the negative log likelihood.
    Jet ll(at.value);
    for (int i = 0; i < 4; ++i) {
      for (int j = 0; j < dimension; ++j) {
        ll.g[j] -= at.grad[i]*map[i].g[j];
        for (int l = 0; l < dimension; ++l) {
          ll.h[j][l] -= at.grad[i]*map[i].h[j][l];
          for (int h = 0; h < 4; ++h)
            ll.h[j][l] -= at.h[i][h]*map[i].g[j]*map[h].g[l];
        }
      }
    }
    return ll;
  }
};

struct Section {
  Real value = -INFINITY;
  Real a = NAN, b = NAN, d = NAN, m = NAN;
  Real scale_score = NAN, location_score = NAN;
};

inline Section section(const HeldData& data, Real d, Real m, int cap) {
  if (!(d > 0 && std::isfinite(d) && std::isfinite(m))) return {};
  const auto& f = data.free;
  Real a = data.fixed[0], b = data.fixed[1];
  if (f[0] || f[1]) {
    const auto v = moments(data.view(),m,d);
    int iterations = 0;
    if (f[0] && f[1]) {
      a = both_shapes(v,d,1e-10,cap,iterations);
      b = a*(v.y/(v.radius+1/a));
    } else if (f[0]) a = alpha_only(v,b,d,1e-10,cap,iterations);
    else b = beta_only(v,a,d,1e-10,cap,iterations);
  }
  if (!(std::isfinite(a) && a > std::abs(b))) return {};
  const Real rho = b/a, s = std::sqrt(((a-std::abs(b))/a)*(1+std::abs(rho)));
  const Real z = a*s*d;
  if (!(z > 0 && std::isfinite(z))) return {};
  // Near the Laplace limit the leading O(z) terms cancel. Use K0/K1
  // directly there, retaining the score's sign even for small delta.
  const Real slope = z >= 1 ? s : z < 1e-12 ? s*z*(-std::log(z)+Real(.11593151565841245))
      : s*special::bessel_k01_unscaled(0,z)/special::bessel_k01_unscaled(1,z);
  Sum loss, scale, location;
  for (const auto& atom : data.sample.atoms) {
    const Real y = atom.x-m, R = std::hypot(d,y), dot = d*s+y*rho;
    const Real cross = s*y-rho*d;
    loss.add(atom.weight*(dot < 0 ? R-dot : cross*(cross/(R+dot))));
    scale.add(atom.weight*(slope-d/R));
    location.add(atom.weight*(y/R-rho));
  }
  const Real ll = std::log(a*s*s/2)-special::bessel_k1_log_factor(
      static_cast<double>(std::log(z)))-a*loss.value();
  const Real score = (z < 1 ? 0 : radial(z)-1)+d*a*scale.value();
  return {ll,a,b,d,m,score,a*location.value()};
}

// On a fixed-(delta,mu) section strict concavity determines the unique
// shapes. The envelope theorem gives both remaining derivatives without
// differentiating through a root finder.
struct ProfileCost {
  const HeldData& data;
  int cap;
  int dim() const { return int(data.free[2])+int(data.free[3]); }

  Coordinates encode(Real d, Real m) const {
    Coordinates q{};
    if (data.free[2]) q[0] = std::log(d);
    if (data.free[3]) q[data.free[2]] = (m-data.sample.mean)/data.spread;
    return q;
  }
  template<class Input>
  Section at(Input q) const {
    const Real d = data.free[2] ? std::exp(Real(q[0])) : data.fixed[2];
    const Real m = data.free[3] ? data.sample.mean+data.spread*q[data.free[2]] : data.fixed[3];
    return section(data,d,m,cap);
  }
  template<class Input>
  double operator()(Input q) const { return static_cast<double>(-at(q).value); }
  template<class Input, class Output>
  void gradient(Input q, Output g) const {
    const auto p = at(q);
    if (data.free[2]) g[0] = -p.scale_score;
    if (data.free[3]) g[data.free[2]] = -data.spread*p.location_score;
  }
};

// Scan the scale and location profile, retaining its sampled local
// peaks. Include the best Laplace knot and the limiting normal center.
// When both shapes are held the conditional location root is exact.
inline std::vector<Section> peaks(const HeldData& data, const HeldFace& laplace,
                                  int cap, HyperbolicResult& result) {
  const auto& f = data.free;
  const auto& s = data.sample;
  const Real width = f[3] ? data.spread : std::hypot(s.sd,s.mean-data.fixed[3]);
  std::vector<Real> scales, centers;
  if (f[2]) {
    for (int i = -18; i <= 18; i += 2) scales.push_back(std::ldexp(width,i));
  } else scales.push_back(data.fixed[2]);
  const bool solve_m = f[3] && !f[1] && (!f[0] || data.fixed[1] == 0);
  if (!f[3]) centers.push_back(data.fixed[3]);
  else if (solve_m) centers.push_back(s.mean);
  else {
    centers.push_back(s.mean);
    if (!laplace.coef.empty()) centers.push_back((laplace.coef[0]-s.center)/s.unit);
    if (!f[1]) centers.push_back(s.mean-data.fixed[1]*s.sd*s.sd);
    for (int i : {-2,-1,0,1,2,4,8,12}) {
      centers.push_back(s.mean-std::ldexp(width,i));
      centers.push_back(s.mean+std::ldexp(width,i));
    }
    std::sort(centers.begin(),centers.end());
    centers.erase(std::unique(centers.begin(),centers.end()),centers.end());
  }

  std::vector<Section> grid, points;
  for (Real d : scales) {
    for (Real m : centers) {
      if (++result.cells > certificate_budget(cap)) {
        result.status = HyperbolicStatus::Budget;
        result.stop_detail.budget_exhausted = true;
        return {};
      }
      if (solve_m) {
        int it = 0;
        m = location(data.view(),f[0] ? 1 : data.fixed[0],data.fixed[1],d,1e-10,cap,it);
      }
      grid.push_back(section(data,d,m,cap));
    }
  }
  const std::size_t n = centers.size();
  // Bracket every observed downcrossing in one-dimensional sections.
  // This also catches narrow peaks whose likelihood rounds to that of
  // the neighbouring knot or boundary. Bisection only seeds refinement.
  if (f[2] != f[3]) {
    const auto score = [&](const Section& p) {
      return f[2] ? p.scale_score : p.location_score;
    };
    for (std::size_t i = 1; i < grid.size(); ++i) {
      auto l = grid[i-1], u = grid[i];
      if (!(score(l) > 0 && score(u) <= 0)) continue;
      for (int j = 0; j < std::min(20,cap); ++j) {
        const Real d = f[2] ? std::exp((std::log(l.d)+std::log(u.d))/2) : l.d;
        const auto p = section(data,d,l.m/2+u.m/2,cap);
        if (!std::isfinite(p.value)) break;
        if (score(p) > 0) l = p;
        else u = p;
      }
      points.push_back(l.value > u.value ? l : u);
    }
  }
  for (std::size_t i = 0; i < grid.size(); ++i) {
    const auto& p = grid[i];
    if (!std::isfinite(p.value) || (i % n && grid[i-1].value > p.value) ||
        (i % n + 1 < n && grid[i+1].value > p.value) ||
        (i >= n && grid[i-n].value > p.value) ||
        (i+n < grid.size() && grid[i+n].value > p.value)) continue;
    points.push_back(p);
  }
  return points;
}

inline HyperbolicResult check_held(span x, const HeldData& data, const Section& at,
                                    double tol, int cap) {
  HyperbolicResult r;
  r.certified = false;
  const HeldObjective objective(data);
  auto q = objective.encode(at.a,at.b,at.d,at.m);
  const auto& s = data.sample;
  const auto& f = data.free;
  const Real unit = f[3] ? std::min(Real(1),std::max(at.d,std::abs(at.m+s.center/s.unit))) : 1;
  const bool polished = accuracy_detail::polish(q,objective.active,tol*unit,cap,objective,r.stop_detail);
  const auto c = objective.coefficients({q[0],q[1],q[2]});
  r.alpha = f[0] ? c[0].v/s.unit : data.original[0];
  r.beta = f[1] ? c[1].v/s.unit : data.original[1];
  r.delta = f[2] ? c[2].v*s.unit : data.original[2];
  r.mu = f[3] ? c[3].v*s.unit+s.center : data.original[3];
  if (!(r.alpha > std::abs(r.beta) && r.delta > 0 && std::isfinite(r.alpha) &&
        std::isfinite(r.delta) && std::isfinite(r.mu))) return r;
  Sum ll;
  for (double xi : x) ll.add(distributions::dhyperbolic(xi,r.alpha,r.beta,r.delta,r.mu,true));
  r.logLik = ll.value();
  if (!std::isfinite(r.logLik)) return r;
  record_accuracy(r,tol,{r.alpha,r.beta,r.delta,r.mu},
      {f[0] ? r.alpha : 0,f[1] ? r.alpha : 0,f[2] ? r.delta : 0,
       f[3] ? std::max(r.delta,std::abs(r.mu)) : 0});
  if (!polished || r.stop_detail.accuracy_stop != AccuracyStop::None) return r;
  const Real normalized = ll.value()/x.size()+std::log(s.unit);
  if (!(std::abs(normalized-objective({q[0],q[1],q[2]}).v) <= 1e-10)) return r;
  r.status = HyperbolicStatus::Ok;
  return r;
}

inline HyperbolicResult held_fit(span x, Point held, double tol, int maxit) {
  HyperbolicResult r;
  const int cap = static_cast<int>(solver_budget(maxit));
  const HeldData data(x,held);
  if (data.values.empty()) return r;
  const auto& f = data.free;
  const auto& s = data.sample;
  const bool constant = s.atoms.size() == 1;
  if (constant && !f[2] && f[1] && f[3])
    return conditional_fit(x,held[0],0,held[2],x[0],tol,maxit);

  HeldFace face;
  const auto limit = [&](bool certified) {
    r.certified = certified;
    r.stop_detail = limit_detail(face.coef,x.size()*(face.value-std::log(s.unit)),face.model);
    if (!r.stop_detail.candidates.empty()) r.status = face.status;
    return r;
  };
  if (f[0] && f[2] && (data.equal_radii ||
      (f[3] && held[1] == 0 && s.symmetric && s.atoms.size() == 2))) {
    normal_face(data,face);
    return limit(true);
  }
  if (!laplace_face(data,face,cap)) {
    r.status = HyperbolicStatus::IterationFailure;
    return r;
  }
  if (constant && f[2] && (f[3] || held[3] == x[0])) return limit(true);
  const auto starts = peaks(data,face,cap,r);
  if (starts.empty()) {
    if (r.status != HyperbolicStatus::Budget && cap < 64)
      r.status = HyperbolicStatus::IterationFailure;
    return r;
  }
  normal_face(data,face);
  if (!gig_face(data,face,cap)) {
    r.status = HyperbolicStatus::IterationFailure;
    return r;
  }
  const bool unique_scale = data.equal_radii && !f[0] && !f[1];
  const bool knot = f[3] || std::find(x.begin(),x.end(),held[3]) != x.end();
  ProfileCost profile{data,cap};
  BfgsControl ctl;
  ctl.maxit = cap;
  ctl.grad_tol = 1e-7;
  ctl.reltol = 1e-15;
  const Real margin = 1e-11;
  Real witness = -INFINITY, best = -INFINITY;
  HyperbolicResult winner;
  for (const auto& start : starts) {
    witness = std::max(witness,start.value);
    auto key = profile.encode(start.d,start.m);
    const auto trial = bfgs_minimize(profile,key.data(),ctl);
    r.iterations = std::max(r.iterations,trial.iterations);
    const auto at = profile.at(trial.theta);
    if (!std::isfinite(at.value)) continue;
    witness = std::max(witness,at.value);
    if (at.value+margin < std::max(face.value,best)) continue;
    auto candidate = check_held(x,data,at,tol,cap);
    if (candidate.status != HyperbolicStatus::Ok) {
      if (at.value+margin >= witness) r.stop_detail = std::move(candidate.stop_detail);
      continue;
    }
    const Real ll = Real(candidate.logLik)/x.size()+std::log(s.unit);
    if (ll > best) {
      best = ll;
      winner = std::move(candidate);
    }
  }
  if (std::isfinite(best) && best+margin >= witness &&
      (best > face.value+margin || (best+margin >= face.value &&
       (unique_scale || (!knot && face.status == HyperbolicStatus::LaplaceLimit))))) {
    winner.certified = unique_scale;
    winner.cells = r.cells;
    winner.iterations = r.iterations;
    return winner;
  }
  if (std::isfinite(face.value) && face.value >= witness-margin &&
      (!std::isfinite(best) || face.value > best+margin)) {
    // Off a knot the Laplace trace is strictly improvable. On strict
    // one-sided support the fitted GIG improves the exponential even
    // when the gain is too small to distinguish in floating point.
    if (!knot && (face.status == HyperbolicStatus::LaplaceLimit ||
                  face.status == HyperbolicStatus::ExponentialLimit)) {
      r.status = HyperbolicStatus::Unresolved;
      return r;
    }
    return limit(false);
  }
  if (std::isfinite(best)) r.status = HyperbolicStatus::Unresolved;
  else if (r.iterations >= cap) r.status = HyperbolicStatus::IterationFailure;
  return r;
}

} }  // namespace cppunivariate::hyperbolic_fit_detail
