// Untruncated Zeta. See zeta64.md for the Euler–Maclaurin remainder.
#pragma once
#include "kumar64.hpp"
#include <vector>

namespace certified64::zeta {
namespace detail {
using counts::nb::Int;
using counts::nb::Rat;
using counts::nb::Bounds;
using kumar::detail::Grid;
using exact::Word;
constexpr unsigned N = 48;
constexpr unsigned bits = 160;

inline const std::array<Rat,12>& bernoulli() {
  static const std::array<Rat,12> b = {
    Rat(1,6), Rat(-1,30), Rat(1,42), Rat(-1,30), Rat(5,66), Rat(-691,2730),
    Rat(7,6), Rat(-3617,510), Rat(43867,798), Rat(-174611,330),
    Rat(854513,138), Rat(-236364091,2730)};
  return b;
}

struct Interval { Rat lo, hi; };

inline Interval multiply(const Interval& x, const Interval& y) {
  // x is nonnegative. The second factor may have either sign.
  return {(y.lo < 0 ? x.hi : x.lo)*y.lo, (y.hi < 0 ? x.lo : x.hi)*y.hi};
}

struct Score {
  Grid grid{bits};
  Bounds sample{0,0};
  std::array<Bounds,N+1> logs{};
  explicit Score(const std::vector<std::int64_t>& xs) {
    for (unsigned k=2; k<=N; ++k) logs[k] = counts::nb::log_bounds(Rat(k),bits);
    for (auto x : xs) {
      if (x == 1) continue;
      const auto z = x <= N ? logs[x] : counts::nb::log_bounds(Rat(x),bits);
      sample.lo += z.lo;
      sample.hi += z.hi;
    }
  }

  Bounds weight(const Rat& s, unsigned k) const {
    const Int den = denominator(s), num = numerator(s);
    return {grid.exponential((logs[k].hi*num+den-1)/den).lo,
            grid.exponential(logs[k].lo*num/den).hi};
  }

  int sign(const Rat& s, const Int& n) const {
    const Int& u = grid.unit;
    Bounds z{u,u}, g{0,0};
    for (unsigned k=2; k<N; ++k) {
      const Bounds w = weight(s,k);
      z.lo += w.lo;
      z.hi += w.hi;
      g.lo += w.lo*logs[k].lo;
      g.hi += w.hi*logs[k].hi;
    }
    // Tail starts at N. q and dq omit N^(-s) and its derivative.
    Rat q = N/(s-1)+Rat(1,2), dq = -Rat(N)/((s-1)*(s-1));
    Rat term = 1, dt = 0, err = 0;
    for (unsigned i=1; i<=23; ++i) {
      const Rat factor = (s+(i-1))/(N*(i+1));
      dt = dt*factor + term/(N*(i+1));
      term *= factor;
      if (i%2) {
        const auto& b = bernoulli()[i/2];
        q += b*term;
        dq += b*dt;
        if (i == 23) err = abs(b*term);
      }
    }
    const Interval logN{Rat(logs[N].lo,u),Rat(logs[N].hi,u)};
    // Sum of 24 reciprocal factors < 24, plus 1/(s+23) < 1.
    const Rat errG = err*(logN.hi+25);
    const Bounds w = weight(s,N);
    const Interval wn{Rat(w.lo,u),Rat(w.hi,u)};
    const auto tz = multiply(wn,{q-err,q+err});
    const auto h = multiply(logN,{q,q});
    const auto tg = multiply(wn,{h.lo-dq-errG,h.hi-dq+errG});
    if (n*(Rat(g.lo,u*u)+tg.lo) > Rat(sample.hi,u)*(Rat(z.hi,u)+tz.hi)) return 1;
    if (n*(Rat(g.hi,u*u)+tg.hi) < Rat(sample.lo,u)*(Rat(z.lo,u)+tz.lo)) return -1;
    return 0;
  }
};
}  // namespace detail

inline Result<1> fit(const std::vector<std::int64_t>& xs) {
  using namespace detail;
  if (xs.empty()) return {Status::Invalid};
  bool varied = false;
  for (auto x : xs) {
    if (x < 1) return {Status::Invalid};
    varied |= x > 1;
  }
  if (!varied) return {Status::Unattained};
  if (xs.size() > 1048576) return {Status::Unresolved};
  const Score score(xs);
  Word i = kumar::detail::one, j = exact::bits(64.);
  if (score.sign(Rat(64),xs.size()) != -1) return {Status::Unresolved};
  while (i < j) {
    const Word w = i+(j-i)/2;
    const auto d = exact::unpack(w);
    const Rat c(Int(2*d.mantissa+1) << d.shift, Int(1) << 1075);
    const int sign = score.sign(c,xs.size());
    if (!sign) return {Status::Unresolved};
    if (sign > 0) i = w+1;
    else j = w;
  }
  return {Status::Certified,std::array<double,1>{kumar::detail::value(i)},
          i > kumar::detail::one};
}
}  // namespace certified64::zeta
