// Global upper bounds for the two-dimensional likelihood profile.
#pragma once
#include "profile.hpp"

namespace cppunivariate { namespace hyperbolic_fit_detail {

struct Cell {
  bool far;
  Real lo, hi, left, right;
  Real upper = INFINITY;
  bool operator<(const Cell& other) const { return upper < other.upper; }
};

struct Knot {
  Real x = 0, v = 0, rho = 0, value = -INFINITY;
};

// Optimize the folded-linear penalty over all knots in two passes.
inline Knot laplace(const Sample& data) {
  const auto& a = data.atoms;
  std::vector<Real> P(a.size());
  Sum weight, distance;
  for (std::size_t i = a.size()-1; i > 0; --i) {
    weight.add(a[i].weight);
    distance.add(weight.value()*(a[i].x-a[i-1].x));
    P[i-1] = distance.value();
  }
  Sum mass, minus;
  Knot best;
  for (std::size_t i = 0; i < a.size(); ++i) {
    if (i) minus.add(mass.value()*(a[i].x-a[i-1].x));
    mass.add(a[i].weight);
    const Real p = std::sqrt(P[i]), m = std::sqrt(minus.value());
    const Real value = -1-2*std::log(p+m);
    if (value > best.value) best = {a[i].x,2/((p+m)*(p+m)),(p-m)/(p+m),value};
  }
  return best;
}

// At a weighted quantile the subgradient at the knot can be chosen to
// make the mean zero. This gives a strict loss at z>0 near the Laplace
// edge. Each factor of eta^2 is monotone in rho on a quantile interval.
inline Real knot_slack(const Sample& data, const Cell& cell) {
  Sum mass;
  for (const auto& a : data.atoms) {
    const Real high = 1-2*mass.value();
    mass.add(a.weight);
    const Real low = a.x == data.atoms.back().x ? -1 : 1-2*mass.value();
    if (low <= cell.left && cell.right <= high) {
      const Real r = high == 1 ? 1 : (high-cell.right)/(1-cell.right);
      const Real l = low == -1 ? 1 : (cell.left-low)/(1+cell.left);
      return std::sqrt(l*r);
    }
  }
  return 0;
}

inline bool laplace_dominates(const Sample& data, const Cell& cell) {
  if (cell.far || cell.hi >= 1) return false;
  const Real eta = knot_slack(data,cell);
  if (eta <= 0) return false;
  // 1-log J(z)/z is the average of increasing K0/K1 over [0,z].
  const Real x = cell.hi;
  return eta > special::bessel_k01_unscaled(0,x)/special::bessel_k01_unscaled(1,x)
               +1e-13;
}

// A tangent g(y) >= u*y - L*phi(u) is valid throughout a rectangle if
// 1-theta*u >= k*abs(u) throughout. See the proof of the corner bound.
inline Real conjugate(Real u, Real k, Real rho) {
  const Real a = 1-k*rho*u, b = k*std::abs(u);
  if (!(a >= b)) return INFINITY;
  return u*u/(a+std::sqrt((a-b)*(a+b)));
}

inline Real dual_upper(const Sample& data, const Cell& cell, const Fit& at) {
  const auto [v,c,t,rho] = at.q;
  const Geometry shape(cell.far,t,rho);
  const Real upper_k = cell.far ? cell.hi : 1;
  const Real pad = 1-32*std::numeric_limits<Real>::epsilon();
  const Real lower = -pad/(upper_k*(1-cell.left));
  const Real upper = pad/(upper_k*(1+cell.right));
  std::vector<Real> slopes;
  slopes.reserve(data.atoms.size());
  Sum pos, neg;
  for (const auto& a : data.atoms) {
    Real g, D;
    const Real y = v*a.x-c;
    if (!shape.penalty(y,g,D)) return INFINITY;
    const Real slope = std::clamp((y-shape.theta*g)/D,lower,upper);
    slopes.push_back(slope);
    if (slope > 0) pos.add(a.weight*slope);
    else neg.add(-a.weight*slope);
  }
  if (!(pos.value() > 0 && neg.value() > 0)) return INFINITY;
  const Real sp = std::min(Real(1),neg.value()/pos.value());
  const Real sn = std::min(Real(1),pos.value()/neg.value());
  Sum mean, moment;
  std::array<Sum,4> phi;
  for (std::size_t i = 0; i < slopes.size(); ++i) {
    const auto& a = data.atoms[i];
    const Real u = slopes[i]*(slopes[i] > 0 ? sp : sn);
    mean.add(a.weight*u);
    moment.add(a.weight*u*a.x);
    for (int j = 0; j < (cell.far ? 4 : 2); ++j) {
      const Real k = cell.far ? (j < 2 ? cell.lo : cell.hi) : 1;
      const Real p = conjugate(u,k,j%2 ? cell.right : cell.left);
      if (!std::isfinite(p)) return INFINITY;
      phi[j].add(a.weight*p);
    }
  }
  // The optimal mode lies in the sample hull. Keep the small residual
  // instead of assuming that floating-point centering was exact.
  const Real b = moment.value()-std::max(mean.value()*data.atoms.back().x,
                                         mean.value()*data.atoms.front().x);
  if (!(b > 0)) return INFINITY;
  Real best = -INFINITY;
  for (int i = 0; i < 2; ++i) {
    const Real x = i ? cell.hi : cell.lo;
    const int j = cell.far ? 2*i : 0;
    const Real top = std::max(phi[j].value(),phi[j+1].value());
    best = std::max(best,height(cell.far,x).value+(cell.far ? 1 : x)*top);
  }
  const Real width = cell.hi-cell.lo;
  if (cell.far) best += Real(3)/32*width*width;
  return best-1-std::log(b);
}


// Interpolate support directions of sqrt(delta^2 + y^2) in tilt.
// Their second coordinates need only a chord by concavity. This avoids
// the diverging curvature of the fixed-slope bound for distant data.
inline Real moving_upper(const Sample& data, const Cell& cell, const Fit& at) {
  if (cell.left <= -1 || cell.right >= 1 || (cell.far && cell.lo < .02)) return INFINITY;
  const auto [v,c,t,r] = at.q;
  const Geometry shape(cell.far,t,r);
  const Real half = (cell.right-cell.left)/2, s2 = 1-r*r, s = std::sqrt(s2);
  std::vector<Real> w;
  w.reserve(data.atoms.size());
  Sum freedom;
  for (const auto& a : data.atoms) {
    const Real y = v*a.x-c;
    Real g, D;
    if (!shape.penalty(y,g,D)) return INFINITY;
    const Real p = (shape.k*y+r*shape.L)/D;
    w.push_back(p);
    freedom.add(a.weight*(1-p*p));
  }
  if (!(freedom.value() > 0)) return INFINITY;
  Real H[2]{}, B[2]{}, slack = 0;
  for (int j = 0; j < 2; ++j) {
    const Real tilt = j ? cell.right : cell.left;
    Sum h, moment, mean;
    for (std::size_t i = 0; i < w.size(); ++i) {
      const auto& a = data.atoms[i];
      const Real p = w[i]+(tilt-r)*(1-w[i]*w[i])/freedom.value();
      if (!(std::abs(p) <= 1)) return INFINITY;
      h.add(a.weight*std::sqrt((1-p)*(1+p)));
      moment.add(a.weight*(p-tilt)*a.x);
      mean.add(a.weight*(p-tilt));
    }
    H[j] = h.value();
    const Real err = std::abs(mean.value());
    if (!(moment.value() > err)) return INFINITY;
    B[j] = -std::log(moment.value()-err);
    slack = std::max(slack,err);
  }
  const Real m = std::max(std::abs(cell.left),std::abs(cell.right));
  const Real h0 = (H[0]+H[1])/2, dh = (H[1]-H[0])/2;
  const Real slope = half*r/(s2*s);
  Real best = -INFINITY;
  for (Real x : {cell.lo,cell.hi}) {
    const Real z = cell.far ? 1/(x*x) : x;
    // In u=(rho-r)/half, majorize log(1-rho^2) by a quadratic,
    // -log(moment) by a chord, and 1/s by its lower tangent.
    const Real a = -half*half-z*dh*slope;
    const Real b = -2*half*r/s2+(B[1]-B[0])/2-z*(dh/s+h0*slope);
    const Real constant = std::log(s2)-1+(B[0]+B[1])/2+(cell.far ? height(true,x).value+std::log(x) : height(false,z).value)
                          +z*(1-h0/s+slack/(1-m*m));
    const Real peak = a < 0 && std::abs(b) < -2*a ? -b*b/(4*a) : a+std::abs(b);
    best = std::max(best,constant+peak);
  }
  return best;
}
} }  // namespace cppunivariate::hyperbolic_fit_detail
