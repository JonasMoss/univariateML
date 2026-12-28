// Compatible boundary models for nonempty proper sets of holds.
// Derivations in dev/research/evaluations/2026-12-28-hyperbolic-theory.md.
#pragma once
#include "profile.hpp"

namespace cppunivariate { namespace hyperbolic_fit_detail {

struct HeldFace {
  Real value = -INFINITY;
  HyperbolicStatus status = HyperbolicStatus::NumericalFailure;
  StopModel model = StopModel::None;
  std::vector<double> coef;

  void offer(Real ll, HyperbolicStatus s, StopModel m, std::vector<double> p) {
    if (ll > value) {
      value = ll;
      status = s;
      model = m;
      coef = std::move(p);
    }
  }
};

// Unit coordinates for comparing the faces and the interior. An exact
// constant can remain after the unbounded cases have been handled.
struct HeldData {
  Sample sample;
  std::vector<double> values;
  Point original, fixed;
  std::array<bool,4> free{};
  Real spread = 0;
  bool equal_radii = false;
  HeldData(span x, Point held) : sample(x), original(held), fixed(held) {
    for (int i = 0; i < 4; ++i) free[i] = std::isnan(fixed[i]);
    if (sample.unit == 0) {
      sample.center = x[0];
      sample.unit = !free[3] && held[3] != x[0] ? std::abs(held[3]-x[0]) : 1;
      sample.atoms = {{0,1,x[0]}};
    } else if (!(sample.sd > 0)) return;
    fixed[0] *= sample.unit;
    fixed[1] *= sample.unit;
    fixed[2] /= sample.unit;
    fixed[3] = (fixed[3]-sample.center)/sample.unit;
    for (int i = 0; i < 4; ++i)
      if (!free[i] && !std::isfinite(fixed[i])) return;
    if (!free[3]) {
      // Compare exact displacements, including a possible rounding tail.
      const auto difference = [](Real a, Real b) {
        const Real h = a-b, u = h-a;
        return std::array<Real,2>{{h,(a-(h-u))-(b+u)}};
      };
      equal_radii = sample.atoms.size() == 1 || (sample.atoms.size() == 2 &&
          difference(held[3],sample.atoms.front().original) ==
          difference(sample.atoms.back().original,held[3]));
    }
    spread = sample.sd > 0 ? sample.sd : 1;
    for (double xi : x) values.push_back(static_cast<double>((xi-sample.center)/sample.unit));
  }
  span view() const { return {values.data(),values.size()}; }
};

inline void normal_face(const HeldData& data, HeldFace& winner) {
  const auto& sample = data.sample;
  const auto& f = data.free;
  if (!f[0] || (!f[2] && !(f[1] && f[3]))) return;
  Real m = sample.mean, h = sample.sd;
  if (!f[1] && !f[3]) {
    const Real b = data.fixed[1], t = std::hypot(sample.sd,sample.mean-data.fixed[3]);
    h = t*std::sqrt(2/(1+std::hypot(Real(1),2*b*t)));
    m = data.fixed[3]+b*h*h;
  }
  if (!(h > 0)) return;
  const Real u = (sample.mean-m)/h, v = sample.sd/h;
  const Real ll = height(true,0).value-std::log(h)-(u*u+v*v)/2;
  winner.offer(ll,HyperbolicStatus::NormalLimit,StopModel::Norm,
               {static_cast<double>(sample.center+sample.unit*m),
                static_cast<double>(sample.unit*h)});
}

// With b held, the Laplace a score decreases strictly on a > |b|.
// Parameterize by the positive gap to keep the short rate accurate.
inline Real laplace_gap(Real D, Real b, int cap) {
  if (b == 0) return 1/D;
  const auto score = [&](Real w) {
    const Real ratio = w/(w+b*D);
    return 1-ratio+ratio/(2-ratio)-w;
  };
  int iterations = 0;
  return root(score,0,1,1,1e-12,cap,iterations)/D;
}

// Compare each distinct location knot in linear time after sorting.
// At held location P and M are computed directly without subtraction.
inline bool laplace_face(const HeldData& data, HeldFace& winner, int cap) {
  if (!data.free[2]) return true;
  const Sample& s = data.sample;
  const auto& atoms = s.atoms;
  const auto offer = [&](Real P, Real M, double location) {
    Real l = 0, r = 0;
    const Real a = data.fixed[0], b = data.fixed[1];
    if (data.free[0] && data.free[1]) {
      if (P == 0 || M == 0) {
        const Real rate = 1/(P+M);
        winner.offer(std::log(rate)-1,HyperbolicStatus::ExponentialLimit,
                     P == 0 ? StopModel::ReflectedExp : StopModel::TranslatedExp,
                     {location,static_cast<double>(rate/s.unit)});
        return true;
      }
      const Real u = std::sqrt(P), v = std::sqrt(M);
      r = 1/(u*(u+v));
      l = 1/(v*(u+v));
    } else if (data.free[0]) {
      const Real gap = laplace_gap(P+M,std::abs(b),cap);
      if (!(gap > 0)) return false;
      l = gap+2*std::max(Real(0),b);
      r = gap+2*std::max(Real(0),-b);
    } else if (data.free[1]) {
      const Real u = a*(P-M);
      const Real short_rate = a*(1+1/(std::hypot(Real(1),u)+std::abs(u)))/
                              (1+std::hypot(Real(1),u));
      l = u >= 0 ? 2*a-short_rate : short_rate;
      r = u >= 0 ? short_rate : 2*a-short_rate;
    } else {
      l = a+b;
      r = a-b;
    }
    const Real ll = std::log(std::min(l,r))-std::log1p(std::min(l,r)/std::max(l,r))-r*P-l*M;
    if (!std::isfinite(ll)) return false;
    if (l == r)
      winner.offer(ll,HyperbolicStatus::LaplaceLimit,StopModel::Laplace,
                   {location,static_cast<double>(s.unit/l)});
    else
      winner.offer(ll,HyperbolicStatus::LaplaceLimit,StopModel::AsymmetricLaplace,
                   {location,static_cast<double>(l/s.unit),static_cast<double>(r/s.unit)});
    return true;
  };
  if (!data.free[3]) {
    Sum P, M;
    for (const auto& t : atoms) {
      const Real y = t.x-data.fixed[3];
      if (y > 0) P.add(t.weight*y);
      else M.add(-t.weight*y);
    }
    return offer(P.value(),M.value(),static_cast<double>(data.original[3]));
  }
  std::vector<Real> P(atoms.size());
  Sum right, mass, left, distance;
  for (std::size_t i = atoms.size()-1; i > 0; --i) {
    mass.add(atoms[i].weight);
    right.add(mass.value()*(atoms[i].x-atoms[i-1].x));
    P[i-1] = right.value();
  }
  for (std::size_t i = 0; i < atoms.size(); ++i) {
    if (i) distance.add(left.value()*(atoms[i].x-atoms[i-1].x));
    if (!offer(P[i],distance.value(),atoms[i].original)) return false;
    left.add(atoms[i].weight);
  }
  return true;
}

// Only a held threshold can leave both one-sided GIG shapes free
// outside the unrestricted problem. At the optimal v the remaining
// equation is r(z)^2+2*r(z)/z = mean(Y)*mean(1/Y).
inline bool gig_face(const HeldData& data, HeldFace& winner, int cap) {
  if (!(data.free[0] && data.free[1] && data.free[2] && !data.free[3])) return true;
  const auto& s = data.sample;
  const Real m = data.fixed[3];
  if (m >= s.atoms.front().x && m <= s.atoms.back().x) return true;
  const Real U = std::abs(s.mean-m);
  Sum sum;
  for (const auto& a : s.atoms) {
    const Real d = a.x-s.mean;
    sum.add(a.weight*(d/U)*(d/std::abs(a.x-m)));
  }
  const Real excess = sum.value();
  if (!(excess > 0 && std::isfinite(excess))) return false;
  const auto score = [&](Real logz) {
    const Real z = std::exp(logz);
    if (z < 1e-12) return 2*(-logz+Real(.11593151565841244881))-1-excess;
    if (z < 2) {
      const Real r = special::bessel_k01_unscaled(0,z)/special::bessel_k01_unscaled(1,z);
      return r*r+2*r/z-1-excess;
    }
    const Real k = radial(z);
    return (2*k+(k*k-1)/z)/z-excess;
  };
  // An exponentially small optimum cannot be separated from its
  // exponential trace at binary64 resolution.
  if (score(-350) <= 0) return true;
  int iterations = 0;
  const Real hi = std::max(Real(1),std::log(Real(2))-std::log(excess));
  const Real z = std::exp(root(score,-350,hi,1,1e-11,cap,iterations));
  const Real w = 1+std::hypot(Real(1),z*std::sqrt(1+excess));
  const Real v = w/U;
  const Real ll = std::log(v)-std::log(Real(2))-special::bessel_k1_log_factor(
      static_cast<double>(std::log(z)))-((w-z)*(w-z)+z*(z*excess))/(2*w);
  if (!std::isfinite(ll)) return false;
  winner.offer(ll,HyperbolicStatus::GigLimit,
      m < s.mean ? StopModel::TranslatedGigOne : StopModel::ReflectedGigOne,
      {static_cast<double>(data.original[3]),static_cast<double>(v/s.unit),
       static_cast<double>(z)});
  return true;
}

} }  // namespace cppunivariate::hyperbolic_fit_detail
