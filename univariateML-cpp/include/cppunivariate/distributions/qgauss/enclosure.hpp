// Practical binary64 enclosures, on the same basis as lst/certificate.hpp.
#pragma once

#include "refine.hpp"
#include "../lst/shape_certificate.hpp"

namespace cppunivariate {
namespace qgauss_profile {

// Integral_0^1 t^(p-1)/(1+u*t)^p dt for p=2,3. It decreases in u.
// The binomial series also covers small negative arguments.
inline t_cert_detail::I moment(double u, int p) {
  if (!(u > -1)) return t_cert_detail::bad();
  if (std::abs(u) <= .125) {
    double term = 1./p, sum = term;
    for (int k = 1; k <= 22; ++k) {
      term *= -u*(p+k-1.)/k*(p+k-1.)/(p+k);
      sum += term;
    }
    return t_cert_detail::pad(sum-std::abs(term), sum+std::abs(term));
  }
  const t_cert_detail::I a(u), z = a/(1+a);
  auto remainder = t_cert_detail::log1p(a)-z;
  if (p == 3) remainder = (remainder-z*z*.5)/a;
  return remainder/(a*a);
}

// c = -log C. The gamma correction is odd in eta. For e=|eta|,
// 0 <= c'(e) <= 1/4 and -e/4 <= c''(e) <= 0 (Student seam bound).
inline t_cert_detail::I mode_slope(double e) {
  if (e < 1e-6) return t_cert_detail::pad(.25-e*e/8, .25);
  const t_cert_detail::I v(1/e);
  return t_shape_detail::gamma(v.lo, 3)*v*v;
}

inline t_cert_detail::I mode_curvature(t_cert_detail::I e) {
  const double l = std::max({0., e.lo, -e.hi}), h = e.mag();
  t_cert_detail::I c(-std::max(0.,e.hi)/4, -std::min(0.,e.lo)/4);
  if (l > .025) {
    const auto v = t_cert_detail::pad(1/h, 1/l);
    auto d = (v*t_shape_detail::derivative(v, 4)-2*t_shape_detail::derivative(v, 3))*v*v*v;
    if (e.hi < 0) d = -d;
    if (d.valid()) c = {std::max(c.lo, d.lo), std::min(c.hi, d.hi)};
  }
  return c;
}

// Gradient and Hessian of the negative likelihood in units of the
// candidate scale, log relative scale and eta. Held rows are replaced by
// independent quadratics for the common positive-definiteness test.
inline bool enclose(span x, double center, double unit, t_cert_detail::I m,
                    t_cert_detail::I s, t_cert_detail::I e, bool free_mu, bool free_scale,
                    t_cert_detail::System& out) {
  namespace tc = t_cert_detail;
  const auto scale = tc::exp(s), a = 1+e;
  tc::Sum gm, gs, ge, mm, ms, ss, me, se, ee;
  for (double v : x) {
    const auto z = ((tc::I(v)-center)/unit-m)/scale, q = sq(z), u = e*q;
    const auto den = 1+u, d2 = sq(den);
    if (!den.valid() || den.lo <= 0) return false;
    const tc::I i2(moment(u.hi,2).lo, moment(u.lo,2).hi);
    const tc::I i3(moment(u.hi,3).lo, moment(u.lo,3).hi);
    gm.add(-a*z/(scale*den));
    gs.add(1-a*q/den);
    ge.add((q/den-sq(q)*i2)*.5);
    mm.add(a*(1-u)/(sq(scale)*d2));
    ms.add(2*a*z/(scale*d2));
    ss.add(2*a*q/d2);
    me.add(-z*(1-q)/(scale*d2));
    se.add(-q*(1-q)/d2);
    ee.add(q*sq(q)*i3-sq(q/den)*.5);
  }
  const tc::I slope(mode_slope(e.mag()).lo, mode_slope(std::max({0.,e.lo,-e.hi})).hi);
  out.g = {{gm.get(), gs.get(), ge.get()+slope*x.size()}};
  out.h = {{{{mm.get(),ms.get(),me.get()}}, {{ms.get(),ss.get(),se.get()}},
            {{me.get(),se.get(),ee.get()+mode_curvature(e)*x.size()}}}};
  for (int j = 0; j < 3; ++j) {
    if ((j==0 && !free_mu) || (j==1 && !free_scale)) {
      out.g[j] = 0;
      for (int k = 0; k < 3; ++k) out.h[j][k] = out.h[k][j] = j == k ? x.size() : 0;
    }
    if (!out.g[j].valid()) return false;
    for (const auto& entry : out.h[j]) if (!entry.valid()) return false;
  }
  return true;
}

// At fixed shape the bounded fit has a unique stationary point in
// inverse-affine coordinates. With location held, log scale alone has
// a unique root on either branch. Prove those roots stay inside a ball
// by a positive outward derivative, then use joint strict convexity.
inline bool resolved_panel(span x, const QgaussResult& r, double lo, double hi,
                           bool free_mu, bool incumbent) {
  namespace tc = t_cert_detail;
  if (!(r.eta > -1 && (r.eta <= 0 || !free_mu))) return false;
  const double width = std::max(std::abs(lo-r.eta), std::abs(hi-r.eta));
  if (width > .1) return false;
  tc::System point, box;
  if (!enclose(x,r.mu,r.sigma,0,0,r.eta,free_mu,true,point)) return false;
  const auto shapes = tc::pad(std::min(lo,r.eta),std::max(hi,r.eta));
  const double lower = tc::nuisance_lower(point);
  if (!(lower > 0)) return false;
  const double cross = std::hypot(point.h[0][2].mag(),point.h[1][2].mag());
  const double radius = std::max(1e-9, 3*(cross/lower+.1)*width);
  const tc::I ball(-radius,radius);
  if (!enclose(x,r.mu,r.sigma,free_mu ? ball : tc::I(0),ball,shapes,free_mu,true,box))
    return false;
  const double force = std::hypot(point.g[0].mag(),point.g[1].mag()) +
                       width*std::hypot(box.h[0][2].mag(),box.h[1][2].mag());
  if (!(tc::nuisance_lower(box)*radius > force)) return false;
  if (incumbent) return tc::positive(box,point);

  // At an arbitrary conditional fit, rule out a stationary shape instead.
  // Taylor-expand the joint gradient with the mean Hessian along the
  // segment to the conditional root. Eliminate both nuisance increments
  // before bounding the shape score, retaining their cancellation.
  const auto& h = box.h;
  const auto det = h[0][0]*h[1][1]-sq(h[0][1]);
  if (!(det.lo > 0)) return false;
  const auto u = (h[1][1]*h[0][2]-h[0][1]*h[1][2])/det;
  const auto v = (h[0][0]*h[1][2]-h[0][1]*h[0][2])/det;
  const auto score = point.g[2]-u*point.g[0]-v*point.g[1] +
                     (shapes-r.eta)*(h[2][2]-u*h[0][2]-v*h[1][2]);
  return score.valid() && (score.lo > 0 || score.hi < 0);
}

}  // namespace qgauss_profile
}  // namespace cppunivariate
