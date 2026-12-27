// Joint discretized gamma, nearest binary64 shape and rate. See dgamma64.md.
#pragma once
#include "arb64.hpp"
#include "result64.hpp"
#include <cstdint>
#include <map>
#include <vector>

namespace certified64::dgamma {
namespace detail {
typedef balls::Ball Ball;
typedef std::map<std::uint64_t, std::size_t> Counts;
constexpr int max_terms = 2048;

typedef balls::Derivatives Score;

struct Jet {
  Ball f, fa, fb, faa, fab, fbb;
};

// P(a,z) and partials weighted by powers of a,b, with z=b*k.
inline std::optional<Jet> endpoint(const Ball& a, const Ball& z, const Ball& lg,
                                   const Ball& psi, const Ball& tri) {
  Ball t = 1, s = 1, dt = 0, ddt = 0, ds = 0, dds = 0;
  const Ball eps = balls::pow2(-balls::prec);
  for (int j = 1; j <= max_terms; ++j) {
    const Ball inv = 1/(a+j);
    t = t*z*inv;
    dt = (dt*z-t)*inv;
    ddt = (ddt*z-2*dt)*inv;
    s = s+t;
    ds = ds+dt;
    dds = dds+ddt;
    if (t < s*eps && 2*z < a+j+1) {
      // t[j+n] <= t[j]*2^-n. Derivative multipliers are bounded by
      // j+n and 2*(j+n)^2. Sum each geometric moment from n=1.
      const Ball err = balls::error(t.abs_upper());
      s = s+err;
      ds = ds+(j+2)*err;
      dds = dds+2*(j*j+4*j+6)*err;
      const Ball lz = log(z), f = exp(a*lz-z-lg), u = lz-psi;
      return Jet{f*s, a*f*(ds+u*s), a*f,
                 a*a*f*(dds+2*u*ds+(u*u-tri)*s), a*f*(1+a*u), a*f*(a-1-z)};
    }
  }
  return {};
}

// For large counts a narrow cell has nearly constant density. Integrate
// the linear term exactly under constant weight and enclose the remainder.
// Conditional covariance of the complete scores gives the Hessian correction.
inline std::optional<Score> narrow(const Counts& xs, const Ball& a, const Ball& b,
                                    const Ball& psi, const Ball& tri) {
  const Ball half = balls::pow2(-1), v = balls::error(half);
  Score j{};
  for (const auto& [x, w] : xs) {
    const Ball c = Ball(x)+half, u = v/c;
    const Ball ell = log1p(u);
    const Ball delta = expm1((a-1)*ell-b*v);
    if (!(1+delta > 0)) return {};
    const Ball ev = v*delta/(1+delta);
    // Taylor remainder of log(1+u) is bounded by |u|^2 on |u| <= 1/2.
    const Ball el = ev/c+balls::error((u*u).abs_upper());
    j.g = j.g+w*a*(log(b*c)-psi+el);
    j.h = j.h+w*(a-b*(c+ev));
    j.p = j.p+w*a*a*(tri-(ell*ell-el*el));
    j.q = j.q+w*(a*b*(ell*v-el*ev)-a);
    j.r = j.r+w*(a-b*b*(v*v-ev*ev));
  }
  return j;
}

inline std::optional<Score> derivatives(const Counts& xs, const Ball& a, const Ball& b) {
  if (!(a > 0 && b > 0)) return {};
  const bool tiny_cells = xs.begin()->first >= (std::uint64_t(1)<<32);
  if (!tiny_cells && !(2*b*(xs.rbegin()->first+1) < a+max_terms+1)) return {};
  const Ball arg = tiny_cells ? a : a+1, two = 2;
  Ball psi, tri;
  arb_digamma(psi.raw(), arg.raw(), balls::prec);
  arb_hurwitz_zeta(tri.raw(), two.raw(), arg.raw(), balls::prec);
  if (tiny_cells) return narrow(xs, a, b, psi, tri);
  Ball lg;
  arb_lgamma(lg.raw(), arg.raw(), balls::prec);
  Score j{};
  Jet left{};
  std::uint64_t previous = 0;
  for (const auto& [x, w] : xs) {
    if (x != previous) {
      auto lower = endpoint(a, b*x, lg, psi, tri);
      if (!lower) return {};
      left = *lower;
    }
    auto right = endpoint(a, b*(x+1), lg, psi, tri);
    if (!right) return {};
    const Ball f = right->f-left.f;
    if (!(f > 0)) return {};
    const Ball m = (right->fa-left.fa)/f, n = (right->fb-left.fb)/f;
    j.g = j.g+w*m;
    j.h = j.h+w*n;
    j.p = j.p+w*(m*m-(right->faa-left.faa)/f);
    j.q = j.q+w*(m*n-(right->fab-left.fab)/f);
    j.r = j.r+w*(n*n-(right->fbb-left.fbb)/f);
    left = *right;
    previous = x+1;
  }
  return j;
}

// For each step use the chart (u, v) -> (a*u, v) with u initially 1.
// Divide out the varying factors. The shared checker handles relative rate.
inline Result<2> solve(const Counts& xs, Ball a, Ball b) {
  for (int iter = 0; iter < 48; ++iter) {
    const auto chart = [&](const Ball& u, const Ball& v) -> std::optional<Score> {
      auto j = derivatives(xs, a*u, v);
      if (!j) return {};
      return Score{j->g/u, j->h/v, j->p/(u*u), j->q/(u*v), j->r/(v*v)};
    };
    Ball u = 1;
    std::optional<std::pair<Ball, Ball>> box;
    const bool retry = balls::step(chart, u, b, box);
    if (box) {
      const auto shape = balls::rounded(a*box->first), rate = balls::rounded(box->second);
      if (shape && rate)
        return {Status::Certified, std::array<double,2>{*shape,*rate},
                *shape > 0 && *rate > 0};
    }
    if (!retry) break;
    a = (a*u).mid();
  }
  return {Status::Unresolved};
}
}  // namespace detail

inline Result<2> fit(const std::vector<std::int64_t>& xs) {
  if (xs.empty()) return {Status::Invalid};
  detail::Counts counts;
  for (auto x : xs) {
    if (x < 0) return {Status::Invalid};
    if (counts.size() <= 256) ++counts[x];
  }
  if (counts.rbegin()->first-counts.begin()->first < 2) return {Status::Unattained};
  if (counts.size() > 256) return {Status::Unresolved};
  for (int bits : {128, 256, 512}) {
    balls::Precision guard(bits);
    const balls::Ball half = balls::pow2(-1);
    balls::Ball mean = 0, var = 0;
    for (const auto& [x, w] : counts) mean = mean+balls::Ball(x)*w;
    mean = mean/xs.size()+half;
    for (const auto& [x, w] : counts) {
      const balls::Ball v = balls::Ball(x)+half-mean;
      var = var+w*v*v;
    }
    var = var/xs.size();
    if (!(var > 0)) continue;
    for (const auto& initial : {mean*mean/var, balls::Ball(1)}) {
      auto fit = detail::solve(counts, initial.mid(), (initial/mean).mid());
      if (fit.status == Status::Certified) return fit;
    }
  }
  return {Status::Unresolved};
}
}  // namespace certified64::dgamma
