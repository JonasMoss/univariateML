// Location and scale profile on two closed shape rectangles. See
// dev/research/evaluations/2026-12-28-hyperbolic-global.md.
#pragma once

#include "conditional.hpp"
#include <array>
#include <vector>

namespace cppunivariate { namespace hyperbolic_fit_detail {

typedef ExtendedReal Real;
typedef std::array<Real,4> Point;
struct Atom { Real x, weight; double original; };

// Compress exact ties before repeated evaluations. Centering by the range
// midpoint keeps extreme samples representable even with binary64 arithmetic.
struct Sample {
  std::vector<Atom> atoms;
  Real center = 0, unit = 0, mean = 0, sd = 0;
  bool symmetric = true;
  explicit Sample(span x) {
    std::vector<double> sorted(x.begin(),x.end());
    std::sort(sorted.begin(),sorted.end());
    // Equal rounded sums alone do not imply zero third central moment.
    const auto pair_sum = [](Real a, Real b) {
      const Real h = a+b, u = h-a;
      return std::array<Real,2>{{h,(a-(h-u))+(b-u)}};
    };
    const auto total = pair_sum(sorted.front(),sorted.back());
    for (std::size_t i = 0; i <= (x.size()-1)/2; ++i)
      if (pair_sum(sorted[i],sorted[x.size()-1-i]) != total) symmetric = false;
    const Real lo = sorted.front(), hi = sorted.back();
    center = lo/2 + hi/2;
    unit = std::max(hi-center,center-lo);
    if (!(unit > 0 && std::isfinite(unit))) return;
    Sum first, second;
    for (std::size_t i = 0; i < x.size();) {
      std::size_t j = i+1;
      while (j < x.size() && sorted[i] == sorted[j]) ++j;
      const Real u = (sorted[i]-center)/unit, w = Real(j-i)/x.size();
      if (!atoms.empty() && !(atoms.back().x < u)) return;
      atoms.push_back({u,w,sorted[i]});
      first.add(w*u);
      i = j;
    }
    mean = first.value();
    for (const auto& a : atoms) second.add(a.weight*(a.x-mean)*(a.x-mean));
    sd = std::sqrt(second.value());
  }
};

// The radial coordinate t is z in the first chart and 1/sqrt(z) in
// the second. C is the log height apart from the fitted inverse scale.
struct Height {
  Real value, first, second;
  Real d1 = 0, d2 = 0; // derivatives in t^2, second chart only
};

inline Height height(bool far, Real t) {
  const Real pi = std::acos(Real(-1));
  if (!far && t == 0) return {-std::log(Real(2)),-1,INFINITY};
  if (far && t*t <= Real(1)/32) {
    // Differentiate the scaled expansion in p=t^2 before rounding.
    const Real p = t*t;
    Real a = 1, b = 0, c = 0, term = 1, u = 1;
    for (int i = 1; i <= 24; ++i) {
      term *= (4-(2*i-1)*(2*i-1))/Real(8*i);
      if (i > 1) c += i*(i-1)*term*u;
      if (i > 1) u *= p;
      b += i*term*u;
      a += term*u*p;
    }
    const Real d1 = -b/a, d2 = d1*d1-c/a;
    return {-std::log(2*pi)/2-std::log(a),2*t*d1,2*d1+4*p*d2,d1,d2};
  }
  const Real z = far ? 1/(t*t) : t;
  const Real k1 = special::bessel_k01_unscaled(1,z);
  const Real r = special::bessel_k01_unscaled(0,z)/k1;
  const Real c = -std::log(2*z*k1)-z, first = r-1, second = r*r-1+r/z;
  if (!far) return {c,first,second};
  const Real d1 = -z*(Real(.5)+z*first);
  const Real d2 = z*z*(Real(.5)+2*z*first+z*z*second);
  return {c-std::log(t),2*t*d1,2*d1+4*t*t*d2,d1,d2};
}

struct Geometry {
  Real L, k, theta, residual;
  Geometry(bool far, Real t, Real rho) : L(far ? 1 : t), k(far ? t : 1),
      theta(k*rho), residual(k*k*(1-rho)*(1+rho)) {}
  // (y-theta*g)^2 = 2*L*g + k^2*g^2. D is the positive root.
  bool penalty(Real y, Real& g, Real& D) const {
    const Real b = L+theta*y;
    D = std::sqrt(b*b+residual*y*y);
    if (!(D > 0) || (b <= 0 && residual <= 0)) return false;
    g = b >= 0 ? y*(y/(D+b)) : (D-b)/residual;
    return std::isfinite(g);
  }
};

template<class T>
struct Derivatives {
  std::array<T,4> grad{};
  std::array<std::array<T,4>,4> h{};
};

// Differentiate the implicit penalty equation. For the inner problem
// the first two coordinates suffice. Intervals use the same expressions.
template<class T>
inline Derivatives<T> derivatives(Real x, bool far, T t, T rho, T y, T g, T D) {
  const T k = far ? t : T(1), b = k*k, theta = k*rho, h = y-theta*g;
  const std::array<T,4> dy{{x,-1,0,0}}, dt{{0,0,far ? rho : T(0),k}};
  const T radial_term = far ? t*g : T(1);
  Derivatives<T> out;
  std::array<T,4> dh;
  for (int i = 0; i < 4; ++i) {
    out.grad[i] = (h*(dy[i]-dt[i]*g)-(i == 2 ? radial_term*g : T(0)))/D;
    dh[i] = dy[i]-dt[i]*g-theta*out.grad[i];
  }
  for (int i = 0; i < 4; ++i) {
    const T u = out.grad[i];
    for (int j = 0; j <= i; ++j) {
      const T v = out.grad[j];
      T w = dh[i]*dh[j]-h*(dt[i]*v+dt[j]*u)-b*u*v;
      if (far && i == 3 && j == 2) w = w-h*g;
      if (far && i == 2 && j == 2) w = w-g*g;
      const T f = far ? T(2)*radial_term : radial_term;
      if (i == 2) w = w-f*v;
      if (j == 2) w = w-f*u;
      out.h[i][j] = out.h[j][i] = w/D;
    }
  }
  return out;
}

struct Evaluation : Derivatives<Real> {
  Real value = -INFINITY;
};

// q = (inverse scale, inverse scale * mode, radial coordinate, tilt).
// Minimize mean penalty minus log height. Store the log likelihood itself.
inline Evaluation evaluate(const Sample& data, bool far, Point q, int dim) {
  const auto [v,c,t,rho] = q;
  if (!(v > 0 && t > 0 && t <= 2 && std::abs(rho) <= 1)) return {};
  const Geometry shape(far,t,rho);
  const auto norm = height(far,t);
  Sum loss;
  std::array<Sum,4> gradient;
  std::array<std::array<Sum,4>,4> info;
  for (const auto& a : data.atoms) {
    const Real y = v*a.x-c;
    Real g, D;
    if (!shape.penalty(y,g,D)) return {};
    loss.add(a.weight*g);
    if (dim == 0) continue;
    if (dim == 2) {
      const Real u = (y-shape.theta*g)/D, w = a.weight*(shape.L/D)*(shape.L/D)/D;
      gradient[0].add(a.weight*a.x*u);
      gradient[1].add(-a.weight*u);
      info[0][0].add(w*a.x*a.x);
      info[1][0].add(-w*a.x);
      info[1][1].add(w);
    } else {
      const auto part = derivatives(a.x,far,t,rho,y,g,D);
      for (int i = 0; i < 4; ++i) {
        gradient[i].add(a.weight*part.grad[i]);
        for (int j = 0; j <= i; ++j) info[i][j].add(a.weight*part.h[i][j]);
      }
    }
  }
  Evaluation out;
  out.value = norm.value+std::log(v)-loss.value();
  for (int i = 0; i < dim; ++i) {
    out.grad[i] = gradient[i].value();
    for (int j = 0; j <= i; ++j) out.h[i][j] = out.h[j][i] = info[i][j].value();
  }
  out.grad[0] -= 1/v;
  out.h[0][0] += 1/(v*v);
  if (dim > 2) {
    out.grad[2] -= norm.first;
    out.h[2][2] -= norm.second;
  }
  return out;
}

// Symmetric elimination also verifies positive definiteness.
inline bool newton_step(Evaluation e, int dim, Point& step) {
  for (int i = 0; i < dim; ++i) {
    if (!(e.h[i][i] > 0 && std::isfinite(e.h[i][i]))) return false;
    for (int j = i+1; j < dim; ++j) {
      const Real m = e.h[j][i]/e.h[i][i];
      for (int k = i+1; k < dim; ++k) e.h[j][k] -= m*e.h[i][k];
      e.grad[j] -= m*e.grad[i];
    }
  }
  for (int i = dim-1; i >= 0; --i) {
    Real w = -e.grad[i];
    for (int j = i+1; j < dim; ++j) w -= e.h[i][j]*step[j];
    step[i] = w/e.h[i][i];
    if (!std::isfinite(step[i])) return false;
  }
  return true;
}

struct Fit {
  bool far = false;
  Point q{};
  Real value = -INFINITY;
  bool converged = false;
  int iterations = 0;
};

inline Fit refine(const Sample& data, bool far, Point q, int dim, int cap) {
  Fit out{far,q};
  const Real eps = std::numeric_limits<Real>::epsilon();
  for (int iter = 0; iter < cap; ++iter) {
    const auto e = evaluate(data,far,q,dim);
    out = {far,q,e.value,false,iter+1};
    Point step{};
    if (!std::isfinite(e.value) || !newton_step(e,dim,step)) break;
    Real error = 0, gain = 0;
    for (int j = 0; j < dim; ++j) {
      const Real scale = j == 1 ? 1+std::abs(q[1]) : j == 3 ? 1 : q[j];
      error = std::max(error,std::abs(step[j])/scale);
      gain -= e.grad[j]*step[j];
    }
    if (error < (dim == 2 ? Real(1e-9) : std::max(Real(1e-15),128*eps))) {
      out.converged = true;
      break;
    }
    Real fraction = 1;
    bool advanced = false;
    for (int j = 0; j < cap && fraction > eps; ++j, fraction /= 2) {
      Point next = q;
      for (int i = 0; i < dim; ++i) next[i] += fraction*step[i];
      if (dim == 4 && std::abs(next[3]) >= 1) continue;
      const Real candidate = evaluate(data,far,next,0).value;
      if (candidate >= e.value+fraction*gain/8-64*eps*(1+std::abs(e.value))) {
        q = next;
        advanced = true;
        break;
      }
    }
    if (!advanced) break;
  }
  return out;
}

inline Fit profile(const Sample& data, bool far, Real t, Real rho, int cap) {
  // Start on the normal orbit. Move a one-sided starting mode into
  // its support by making every transformed distance at least L/2.
  Real v = 1/data.sd, c = v*data.mean;
  if (std::abs(rho) == 1) {
    const Real base = v*(rho > 0 ? data.atoms.front().x : data.atoms.back().x);
    const Real offset = (far ? 1/t : t)/2;
    if (rho*(c-base) > offset) c = base+rho*offset;
  }
  return refine(data,far,{v,c,t,rho},2,cap);
}

} }  // namespace cppunivariate::hyperbolic_fit_detail
