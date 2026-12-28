// Profile enclosures in the affine log-data chart. Arithmetic uses the
// Student fitter's practical binary64 margins, without directed rounding.
#pragma once
#include "conditional.hpp"
#include "../lst/certificate.hpp"

namespace cppunivariate {
namespace pgw_detail {

namespace tc = t_cert_detail;

struct Profile {
  Point x;
  Info f;
  double score = NAN, curvature = NAN, upper = INFINITY;
  double move_m = 0, move_s = 0;
  double err_m = 0, err_s = 0, err_g = 0;

  Profile(const Data& data, Point point) : x(point) {
    if (!x.ok) return;
    f = evaluate(data,x);
    const double det = f.det();
    if (!(det > 0)) { x.ok = false; return; }
    // Sensitivities of z_max and relative b to log c.
    move_m = static_cast<double>((f.ms*f.sg-f.ss*f.mg)/det);
    move_s = static_cast<double>((f.ms*f.mg-f.mm*f.sg)/det);
    curvature = f.profile_info();
    score = static_cast<double>(f.g-f.mg*f.dm()-f.sg*f.ds());

    const double d = x.b*(data.free_a() ? data.width :
        std::max(std::abs(distributions::pgw_log_ratio(data.hi,data.a)),
                 std::abs(distributions::pgw_log_ratio(data.lo,data.a))));
    const double eps = 128*std::numeric_limits<double>::epsilon();
    err_m = data.free_a() ? eps*(data.n()+std::abs(f.m)) : 0;
    err_s = data.free_b() ? eps*(data.n()*(1+2*d)+std::abs(f.s)) : 0;
    err_g = eps*(2*data.n()+std::abs(f.g));
    // Local lower curvature in the conditional variables. On this ball
    // |delta z| <= .001/(1+u_max). The logs of q, 1-q, t and u have
    // slopes bounded by one. Thus each positive curvature term retains
    // more than half its value, as does the log-shape curvature.
    const double y = data.free_a() ? 0 : distributions::pgw_log_ratio(data.hi,data.a);
    const double w = data.free_a() ? x.w : x.p+x.b*y;
    const double u = term(w,data.free_a() ? w-x.p : x.b*y,x.p).u;
    // Measure the gradient in the dual Hessian norm. In the primal
    // ball, coordinate j moves by at most radius*sqrt(inv(H)[j,j]).
    // A single Euclidean radius is very loose when b grows like 1/c.
    const double sm = data.free_a() ? std::sqrt(f.ss/det) : 0;
    const double ss = data.free_b() ? std::sqrt(f.mm/det) : 0;
    const double radius = .001/((sm+(1+d)*ss)*(1+u));
    const double force = (std::abs(f.m)+err_m)*sm + (std::abs(f.s)+err_s)*ss;
    if (2*force < radius)
      upper = x.ll+force*force+eps*(data.n()+std::abs(x.ll));
  }
};

struct Bounds {
  tc::I score = tc::bad(), curvature = tc::bad();
};

// Enclose the unique conditional root throughout a panel. Near the Gompertz
// endpoint use h=1/c and w=log c+z. Else use p=log c at fixed z.
// This changes the cross derivatives, but leaves the conditional Hessian
// unchanged. The endpoint needs a signed derivative only.
inline Bounds enclose(const Data& data, const Profile& center, double left, double right,
                      bool reciprocal=false) {
  const auto& x = center.x;
  const auto& f = center.f;
  const bool face = reciprocal || std::isinf(x.p);
  if (!x.ok || !std::isfinite(center.upper)) return {};
  const double width = face ? right-left : std::max(std::abs(left-x.p),std::abs(right-x.p));
  if (width > .25) return {};
  const double det = f.det(), a = f.ss/det, b = -f.ms/det, c = f.mm/det;
  const double base_m = std::abs(f.dm())+a*center.err_m+std::abs(b)*center.err_s;
  const double base_s = std::abs(f.ds())+c*center.err_s+std::abs(b)*center.err_m;
  const double speed = face ? 1 : std::abs(center.move_m)+std::abs(center.move_s);
  const double radius = 4*(base_m+base_s+width*(.1+speed)+1e-13);
  const double rm = data.free_a() ? radius : 0, rs = data.free_b() ? radius : 0;
  if (!(rs < .75 && rm < 4)) return {};
  tc::Sum mm, ms, ss, mg, sg, gg, derivative;
  for (double y : data.y) {
    const double d = x.b*y;
    const double spread = rm+rs*std::abs(d);
    const auto z = tc::pad((face ? x.w : data.free_a() ? x.w-x.p : 0)+d-spread,
                           (face ? x.w : data.free_a() ? x.w-x.p : 0)+d+spread);
    tc::I t,u,q,r,J;
    if (face) {
      const auto v = tc::exp(z);
      t = tc::pad(v.lo/(1+right*v.lo),v.hi/(1+left*v.hi));
      u = tc::pad(std::log1p(right*v.lo)/right,left>0 ? std::log1p(left*v.hi)/left : v.hi);
      q = tc::pad(left*v.lo/(1+left*v.lo),right*v.hi/(1+right*v.hi));
      r = tc::pad(1/(1+right*v.hi),1/(1+left*v.lo));
      // -du/dh = integral_0^v s/(1+h*s)^2 ds lies between
      // t^2/2 and v^2/2.
      J = tc::pad(.5*t.lo*t.lo,.5*v.hi*v.hi);
    } else {
      const auto lo = term(z.lo+left,z.lo,left);
      const auto hi = term(z.hi+right,z.hi,right);
      t = tc::pad(lo.t,hi.t);
      u = tc::pad(lo.u,hi.u);
      q = tc::pad(lo.q,hi.q);
      r = tc::pad(hi.r,lo.r);
    }
    if (!u.valid() || u.hi>700) return {};
    const auto e = tc::pad(std::expm1(u.lo),std::expm1(u.hi));
    const auto A = (q+t*e)*r+sq(t)*(1+e);
    mm.add(A);
    ms.add(A*d);
    ss.add(A*(d*d));
    if (face) {
      derivative.add(-t+J*e);
      // Negative derivative of Q = r-t*e at fixed w.
      const auto cross = t*r-sq(t)*e-t*(1+e)*J;
      mg.add(cross);
      sg.add(cross*d);
    } else {
      const auto C = e+u*(1+e);
      mg.add(t*C);
      sg.add(t*C*d);
      gg.add(u*C);
    }
  }
  const auto A = data.free_a() ? mm.get() : tc::I(1);
  const auto B = data.free_a() && data.free_b() ? ms.get() : tc::I(0);
  const auto C = data.free_b() ? ss.get()+data.n()/sq(tc::I(1-rs,1+rs)) : tc::I(1);
  const auto M = data.free_a() ? mg.get() : tc::I(0);
  const auto S = data.free_b() ? sg.get() : tc::I(0);
  // The preconditioned score map sends the nuisance box into itself.
  // Existence follows by continuity, uniqueness by conditional concavity.
  const double im = base_m+(1-a*A-b*B).mag()*rm+(a*B+b*C).mag()*rs+(a*M+b*S).mag()*width;
  const double is = base_s+(b*A+c*B).mag()*rm+(1-b*B-c*C).mag()*rs+(b*M+c*S).mag()*width;
  if ((data.free_a() && !(im < rm)) || (data.free_b() && !(is < rs))) return {};
  if (face) return {derivative.get(),tc::bad()};
  // Eliminate nuisance displacements from the integral mean Hessian.
  const auto determinant = A*C-sq(B);
  if (!(determinant.lo > 0)) return {};
  const auto v = (C*M-B*S)/determinant, w = (A*S-B*M)/determinant;
  const auto curvature = gg.get()-v*M-w*S;
  const auto score = tc::pad(f.g-center.err_g,f.g+center.err_g)
                   - v*tc::pad(f.m-center.err_m,f.m+center.err_m)
                   - w*tc::pad(f.s-center.err_s,f.s+center.err_s)
                   - curvature*tc::pad(left-x.p,right-x.p);
  return {score,curvature};
}

}  // namespace pgw_detail
}  // namespace cppunivariate
