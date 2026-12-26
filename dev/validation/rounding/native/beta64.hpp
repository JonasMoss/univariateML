// Two-corner beta certificates. See beta64.md and BetaRectangle.lean.
#pragma once
#include "gamma64.hpp"
#include <boost/multiprecision/cpp_bin_float.hpp>
#include <boost/math/special_functions/digamma.hpp>
#include <boost/math/special_functions/trigamma.hpp>

namespace certified64::beta {
enum class Hold { Neither, First, Second };
using gamma::Rat;
struct Fit {
  Result<2> pair;
  Rat l = 0, v = 0, h = 0, w = 0;
};

namespace detail {
using gamma::detail::Int;
using gamma::detail::rational;
using gamma::detail::rounded;
using gamma::detail::valid;
using gamma::detail::logarithm;
using counts::nb::Bounds;
using Real = boost::multiprecision::number<boost::multiprecision::cpp_bin_float<90>>;
constexpr unsigned bits = 256, shift = 256;

struct Data {
  Bounds x{0,0}, y{0,0};
  Int n;
  void add(const Rat& z) {
    auto u = logarithm(z,bits), v = logarithm(1-z,bits);
    x.lo += u.lo;
    x.hi += u.hi;
    y.lo += v.lo;
    y.hi += v.hi;
  }

  bool corner(const Rat& a, const Rat& b, Hold hold, bool lower) const {
    const auto sum = digamma::enclose(a+b,shift,bits)->psi;
    auto inward = [&](const Rat& t, const Bounds& logs) {
      const auto p = digamma::enclose(t,shift,bits)->psi;
      return lower ? logs.lo + n*(sum.lo-p.hi) > 0
                   : logs.hi + n*(sum.hi-p.lo) < 0;
    };
    return (hold == Hold::First || inward(a,x)) &&
           (hold == Hold::Second || inward(b,y));
  }
};

// All floating calculations below are proposals only.
inline Fit propose(const Data& data, Hold hold, const Rat& fixed) {
  using boost::math::digamma;
  using boost::math::trigamma;
  const Real den = Real(data.n << (bits+1));
  const Real u = Real(data.x.lo+data.x.hi)/den, v = Real(data.y.lo+data.y.hi)/den;
  const Real p = exp(u), q = exp(v);
  Real a, b;
  if (hold == Hold::First) {
    a = Real(fixed);
    b = a*q/(1-q);
  } else if (hold == Hold::Second) {
    b = Real(fixed);
    a = b*p/(1-p);
  } else {
    const Real gap = 1-p-q;
    if (gap <= 0) return {{Status::Unresolved}};
    a = p/(2*gap);
    b = q/(2*gap);
  }
  // A tiny geometric mean can put the seed many doublings from the root.
  if (hold != Hold::First && a < -1/u/2) a = -1/u/2;
  if (hold != Hold::Second && b < -1/v/2) b = -1/v/2;
  for (unsigned it = 0; it < 80; ++it) {
    if (!(a > 0 && b > 0 && a < 1e45 && b < 1e45)) break;
    const Real z = digamma(a+b), f = z-digamma(a)+u, g = z-digamma(b)+v;
    const Real A = trigamma(a), B = trigamma(b), C = trigamma(a+b);
    Real da = 0, db = 0;
    if (hold == Hold::First) db = g/(B-C);
    else if (hold == Hold::Second) da = f/(A-C);
    else {
      const Real det = A*B-C*(A+B);
      if (det <= 0) break;
      da = ((B-C)*f+C*g)/det;
      db = ((A-C)*g+C*f)/det;
    }
    if (abs(da) < a*1e-42 && abs(db) < b*1e-42) {
      // Widths proportional to reciprocal trigamma make the two score
      // changes equal to first order in the joint fit.
      const Real scale = hold == Hold::First ? b*B :
                         hold == Hold::Second ? a*A : std::min(a*A,b*B);
      for (int k : {60, 68, 76, 84, 112, 120}) {
        const Real step = ldexp(scale,-k);
        const Rat l = hold == Hold::First ? fixed : Rat(a-step/A);
        const Rat h = hold == Hold::First ? fixed : Rat(a+step/A);
        const Rat v0 = hold == Hold::Second ? fixed : Rat(b-step/B);
        const Rat w = hold == Hold::Second ? fixed : Rat(b+step/B);
        if (l <= 0 || v0 <= 0 || l > h || v0 > w) continue;
        const auto i = rounded(l), j = rounded(v0);
        if (i != rounded(h) || j != rounded(w) ||
            !data.corner(l,v0,hold,true) || !data.corner(h,w,hold,false)) continue;
        using kumar::detail::value;
        if (i == kumar::detail::infinity || j == kumar::detail::infinity)
          return {{Status::OutOfRange},l,v0,h,w};
        return {{Status::Certified,std::array<double,2>{value(i),value(j)},i && j},
                l,v0,h,w};
      }
      break;
    }
    const Real damping = std::max(Real(1),std::max(-2*da/a,-2*db/b));
    a += da/damping;
    b += db/damping;
  }
  return {{Status::Unresolved}};
}
}  // namespace detail

inline Fit fit(cppunivariate::span xs, Hold hold = Hold::Neither, double fixed = 0.) {
  using namespace detail;
  if (xs.empty() || (hold != Hold::Neither && !valid(fixed))) return {{Status::Invalid}};
  bool constant = true;
  for (double x : xs) {
    if (!valid(x) || exact::bits(x) >= kumar::detail::one) return {{Status::Invalid}};
    constant &= exact::bits(x) == exact::bits(xs[0]);
  }
  if (constant && hold == Hold::Neither) return {{Status::Unbounded}};
  if (xs.size() > 4096) return {{Status::Unresolved}};
  Data data;
  data.n = xs.size();
  for (double x : xs) data.add(rational(x));
  try {
    return propose(data,hold,hold == Hold::Neither ? Rat(0) : rational(fixed));
  } catch (const std::domain_error&) {
    return {{Status::Unresolved}};
  } catch (const std::overflow_error&) {
    return {{Status::Unresolved}};
  }
}
}  // namespace certified64::beta
