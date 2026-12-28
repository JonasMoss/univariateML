// Local uniqueness and the mapping from profile coordinates to public
// coefficients. Interval expressions are conditional on computed signs,
// as are the global support-line comparisons in envelope.hpp.
#pragma once
#include "envelope.hpp"

namespace cppunivariate { namespace hyperbolic_fit_detail {

struct Ball {
  Real m, r;
  Ball(Real mid = 0, Real radius = 0) : m(mid), r(radius) {}
  Real size() const { return std::abs(m)+r; }
  bool positive() const { return m > r && std::isfinite(size()); }
};
inline Ball operator+(Ball a, Ball b) { return {a.m+b.m,a.r+b.r}; }
inline Ball operator-(Ball a, Ball b) { return {a.m-b.m,a.r+b.r}; }
inline Ball operator*(Ball a, Ball b) {
  return {a.m*b.m,a.size()*b.r+a.r*std::abs(b.m)};
}
inline Ball operator/(Ball a, Ball b) {
  if (!b.positive()) return {0,INFINITY};
  const Real m = a.m/b.m;
  return {m,(a.r+std::abs(m)*b.r)/(b.m-b.r)};
}
inline Ball square_root(Ball a) {
  if (!a.positive()) return {0,INFINITY};
  const Real m = std::sqrt(a.m);
  return {m,a.r/(m+std::sqrt(a.m-a.r))};
}

// J(z) is increasing with alternating derivatives. The same holds
// for t*J(1/t^2) as a function of t^2. Hence the second derivative
// of either negative log in its natural argument is decreasing.
inline Ball curvature(bool far, Ball t) {
  const Height a = height(far,t.m-t.r), b = height(far,t.m+t.r);
  Real lo = b.second, hi = a.second;
  if (far) {
    lo = 2*a.d1+4*(t.m-t.r)*(t.m-t.r)*b.d2;
    hi = 2*b.d1+4*(t.m+t.r)*(t.m+t.r)*a.d2;
  }
  // Allow for cancellation in the Bessel differential equation.
  const Real pad = 1e-7*(1+std::max(std::abs(hi),std::abs(lo)));
  return {(hi+lo)/2,std::abs(hi-lo)/2+pad};
}

inline bool enclose(const Sample& data, const Fit& f, const Point& width,
                    bool side, Derivatives<Ball>& box) {
  const Ball v(f.q[0],width[0]), c(f.q[1],width[1]), t(f.q[2],width[2]);
  // A boundary candidate has a one-sided neighborhood in tilt.
  const Ball rho(side ? f.q[3]*(1-width[3]/2) : f.q[3],
                 side ? width[3]/2 : width[3]);
  if (!v.positive() || !t.positive() || t.size() > 2 ||
      (!side && rho.size() > 1)) return false;
  const Ball L = f.far ? Ball(1) : t, k = f.far ? t : Ball(1);
  const Ball theta = k*rho, residual = k*k*(1-rho)*(1+rho);
  for (const auto& a : data.atoms) {
    const Ball y = v*a.x-c, b = L+theta*y;
    const Ball D = square_root(b*b+residual*y*y);
    if (!D.positive()) return false;
    const Ball g = b.m >= 0 ? y*y/(D+b) : (D-b)/residual;
    if (!std::isfinite(g.size())) return false;
    const auto part = derivatives(a.x,f.far,t,rho,y,g,D);
    box.grad[3] = box.grad[3]+a.weight*part.grad[3];
    for (int i = 0; i < 4; ++i)
      for (int j = 0; j < 4; ++j)
        box.h[i][j] = box.h[i][j]+a.weight*part.h[i][j];
  }
  box.h[0][0] = box.h[0][0]+1/(v*v);
  box.h[2][2] = box.h[2][2]-curvature(f.far,t);
  return true;
}

// Bound the preconditioned score map q -> q - H(center)^(-1) grad(q).
// For a profile proof the first two rows include shape uncertainty,
// but for a root proof the remaining coordinates are fixed.
inline bool contracts(const Evaluation& e, const Derivatives<Ball>& box,
                      const Point& width, int dim, bool varying_shape) {
  for (int i = 0; i < dim; ++i) {
    Evaluation system = e;
    system.grad.fill(0);
    system.grad[i] = -1;
    Point inverse{};
    if (!newton_step(system,dim,inverse)) return false;
    Real step = 0;
    for (int j = 0; j < dim; ++j) step += inverse[j]*e.grad[j];
    Real size = std::abs(step);
    for (int j = 0; j < (varying_shape ? 4 : dim); ++j) {
      Ball q(i == j ? 1 : 0);
      for (int k = 0; k < dim; ++k) q = q-inverse[k]*box.h[k][j];
      size += q.size()*width[j];
    }
    if (!(size < Real(.875)*width[i])) return false;
  }
  return true;
}

struct Region {
  Fit fit;
  Real radius = 0;
  bool side = false;
  bool contains(const Cell& b) const {
    if (!(radius > 0)) return false;
    Real lo = b.lo, hi = b.hi;
    if (b.far != fit.far) {
      if (lo == 0) return false;
      lo = b.far ? 1/(b.hi*b.hi) : 1/std::sqrt(b.hi);
      hi = b.far ? 1/(b.lo*b.lo) : 1/std::sqrt(b.lo);
    }
    return lo > fit.q[2]-radius && hi < fit.q[2]+radius &&
           b.left > fit.q[3]-radius && b.right < fit.q[3]+radius;
  }
};

inline Region isolate(const Sample& data, const Fit& fit, bool side, int cap) {
  if (!fit.converged) return {};
  const Evaluation e = evaluate(data,fit.far,fit.q,4);
  if (side && !(fit.q[3]*e.grad[3] < 0)) return {};
  // Use implicit sensitivities to size the location/scale rectangle.
  Real a = 1, b = 1;
  for (int j : {2,3}) {
    Evaluation system = e;
    for (int i : {0,1}) system.grad[i] = e.h[i][j];
    Point change{};
    if (!newton_step(system,2,change)) return {};
    a += 2*std::abs(change[0]);
    b += 2*std::abs(change[1]);
  }
  Real r = std::min(Real(.125),fit.q[2]/4);
  for (int i = 0; i < cap && r > 1e-12; ++i, r /= 2) {
    const Point width{{a*r,b*r,r,r}};
    Derivatives<Ball> box;
    if (!enclose(data,fit,width,side,box)) continue;
    if (side && !(box.grad[3].m*fit.q[3]+box.grad[3].r < 0)) continue;
    if (contracts(e,box,width,2,true) && contracts(e,box,width,side ? 3 : 4,false))
      return {fit,r,side};
  }
  return {};
}

// Exclude a possible maximum by score signs when the objective gap
// is smaller than the pruning margin. Enclose the nuisance solution
// for the whole cell. Then eliminate its displacement in the two
// shape equations by the Schur complement of the mean Hessian.
inline bool excludes_stationary(const Sample& data, const Cell& cell, const Fit& p) {
  const Real dt = (cell.hi-cell.lo)/2, dr = (cell.right-cell.left)/2;
  if (!p.converged || cell.lo == 0 || std::max(dt,dr) > .001) return false;
  const auto e = evaluate(data,p.far,p.q,4);
  Point width{{0,0,dt,dr}}, correction{};
  if (!newton_step(e,2,correction)) return false;
  for (int i : {0,1}) width[i] = 2*std::abs(correction[i])+dt+dr;
  for (int j : {2,3}) {
    Evaluation system = e;
    for (int i : {0,1}) system.grad[i] = e.h[i][j];
    Point change{};
    if (!newton_step(system,2,change)) return false;
    for (int i : {0,1}) width[i] += 2*std::abs(change[i])*width[j];
  }
  Derivatives<Ball> box;
  if (!enclose(data,p,width,false,box) || !contracts(e,box,width,2,true)) return false;
  const auto& h = box.h;
  const Ball det = h[0][0]*h[1][1]-h[0][1]*h[1][0];
  if (!det.positive()) return false;
  for (int i : {2,3}) {
    const Ball a = (h[i][0]*h[1][1]-h[i][1]*h[1][0])/det;
    const Ball b = (h[i][1]*h[0][0]-h[i][0]*h[0][1])/det;
    Ball score = e.grad[i]-a*e.grad[0]-b*e.grad[1];
    for (int j : {2,3})
      score.r += (h[i][j]-a*h[0][j]-b*h[1][j]).size()*width[j];
    const Real pad = 1e-12*(1+a.size()+b.size());
    if (score.m > score.r+pad && (i == 2 || cell.left > -1)) return true;
    if (score.m < -score.r-pad && (i == 2 || cell.right < 1)) return true;
  }
  return false;
}

struct Projection {
  Ball alpha, beta, delta, mu;
};

inline Projection project(const Sample& data, const Fit& f, const Point& width) {
  const Ball v(f.q[0],width[0]), c(f.q[1],width[1]), t(f.q[2],width[2]);
  const Ball rho(f.q[3],width[3]), s2 = (1-rho)*(1+rho);
  const Ball k = f.far ? t : Ball(1), L = f.far ? Ball(1) : t;
  const Ball alpha = v/(k*s2*data.unit);
  return {alpha,alpha*rho,L*square_root(s2)/(k*v)*data.unit,
          data.center+((c-L*rho/k)/v)*data.unit};
}

// A second contraction at the requested public accuracy. Enclose the
// image of the root box after reversing both changes of coordinates.
inline bool accurate(const Sample& data, const Fit& f, double tol, int cap) {
  const auto e = evaluate(data,f.far,f.q,4);
  Real r = std::min(Real(1e-5),Real(tol));
  for (int i = 0; i < cap && r > 0; ++i, r /= 2) {
    const Point w{{r*f.q[0],r*(1+std::abs(f.q[1])),r*f.q[2],r}};
    const auto p = project(data,f,w);
    if (!p.alpha.positive() || !p.delta.positive() ||
        !(p.alpha.r < tol*p.alpha.m/2 && p.beta.r < tol*p.alpha.m/2 &&
          p.mu.r < tol*std::max(std::abs(p.mu.m),p.delta.m)/2 &&
          p.delta.r < tol*p.delta.m/2)) continue;
    Derivatives<Ball> box;
    if (!enclose(data,f,w,false,box)) continue;
    if (contracts(e,box,w,4,false)) return true;
    if (r < std::numeric_limits<Real>::epsilon()) break;
  }
  return false;
}

} }  // namespace cppunivariate::hyperbolic_fit_detail
