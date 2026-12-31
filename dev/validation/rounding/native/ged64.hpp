// Fixed-shape generalized error distribution. See ged64.md.
#pragma once
#include "arb64.hpp"
#include <algorithm>
#include <vector>

namespace certified64::ged {
struct Fit {
  Status status;
  // Only free coefficients are returned. Multiple uses locations for the
  // whole discrete set, or the two ends of a closed median interval.
  std::optional<double> mean{}, sd{};
  std::vector<double> locations{};
  bool interval = false;
  bool in_domain = false;
};

namespace detail {
using namespace balls;
using Sample = std::vector<double>;

inline Ball power(const Ball& x, const Ball& p) {
  Ball y;
  arb_pow(y.raw(),x.raw(),p.raw(),prec);
  return y;
}

inline Ball gamma(const Ball& x) {
  Ball y;
  arb_gamma(y.raw(),x.raw(),prec);
  return y;
}

inline Ball loss(const Sample& xs, const Ball& m, const Ball& p) {
  Ball sum;
  for (double x : xs) {
    const Ball d = abs(Ball::binary(x)-m);
    if (d > 0) sum += power(d,p);
    else if (!arb_is_zero(d.raw())) sum += error(power(d.abs_upper(),p).abs_upper());
  }
  return sum;
}

inline bool symmetric(const Sample& xs, const Ball& twice) {
  for (std::size_t i=0; i<=xs.size()/2; ++i)
    if (!arb_equal_si((Ball::binary(xs[i])+Ball::binary(xs[xs.size()-1-i])-twice).raw(),0))
      return false;
  return true;
}

// Strictly increasing derivative of the loss for shape above one.
inline std::optional<Ball> center(const Sample& xs, const Ball& p) {
  if (arb_equal_si(p.raw(),2)) {
    Ball sum;
    for (double x : xs) sum+=Ball::binary(x);
    return sum/xs.size();
  }
  Ball l=Ball::binary(xs.front()), r=Ball::binary(xs.back());
  if (symmetric(xs,l+r)) return (l+r)/2;
  for (slong i=0; i<prec-16; ++i) {
    const Ball m=((l+r)/2).mid();
    if (!(l < m && m < r)) break;
    Ball score;
    for (double x : xs) {
      const Ball d=m-Ball::binary(x);
      if (d > 0) score += power(d,p-1);
      else if (d < 0) score -= power(-d,p-1);
      else if (!arb_is_zero(d.raw())) return {};
    }
    if (score > 0) r=m;
    else if (score < 0) l=m;
    else if (arb_is_zero(score.raw())) return m;
    else break;
    if (i >= prec-64 && (r-l) < pow2(64-prec)*abs(m)) break;
  }
  Ball bracket;
  arb_union(bracket.raw(),l.raw(),r.raw(),prec);
  return bracket;
}

// The minimum occurs at observations for 0 < p < 1. Exact reflection
// certifies equal losses, including when transcendental evaluations overlap.
inline bool discrete(const Sample& xs, const Ball& p, std::vector<double>& winners) {
  std::vector<std::pair<double,Ball>> cases;
  for (double x : xs)
    if (cases.empty() || x!=cases.back().first)
      cases.emplace_back(x,loss(xs,Ball::binary(x),p));
  Ball bound=cases.front().second.upper();
  for (const auto& c : cases)
    if (c.second.upper()<bound) bound=c.second.upper();
  for (const auto& [x,v] : cases)
    if (!(v>bound)) winners.push_back(x);
  if (winners.size()==1) return true;
  if (winners.empty()) return false;
  const auto find = [&](double x) -> const Ball& {
    return std::find_if(cases.begin(),cases.end(),[x](const auto& c){return c.first==x;})->second;
  };
  for (double x : winners) {
    if (x==winners.front()) continue;
    if (arb_is_zero((find(x)-find(winners.front())).raw())) continue;
    if (!symmetric(xs,Ball::binary(x)+Ball::binary(winners.front()))) return false;
  }
  return true;
}
}  // namespace detail

inline Fit fit(std::vector<double> xs, double shape, std::optional<double> mean={},
               std::optional<double> sd={}) {
  using namespace detail;
  if (xs.empty() || !(shape>0) || !std::isfinite(shape) || (mean && sd) ||
      (mean && !std::isfinite(*mean)) || (sd && (!std::isfinite(*sd) || !(*sd>0))))
    return {Status::Invalid};
  for (double& x : xs) {
    if (!std::isfinite(x)) return {Status::Invalid};
    if (x==0) x=0;
  }
  const auto [lo,hi]=std::minmax_element(xs.begin(),xs.end());
  if (!sd && *lo==*hi && (!mean || *lo==*mean)) return {Status::Unbounded};
  if (xs.size()>512 || (!mean && shape<1 && xs.size()>64)) return {Status::Unresolved};
  if (!mean) std::sort(xs.begin(),xs.end());
  const Ball p=Ball::binary(shape);
  for (slong bits : {160,384,1280,2560}) {
    Precision guard(bits);
    Fit out{Status::Certified};
    Ball m;
    if (mean) m=Ball::binary(*mean);
    else if (shape>1) {
      const auto z=center(xs,p);
      if (!z) continue;
      m=*z;
      out.mean=rounded(m);
      if (!out.mean) continue;
    } else {
      auto& w=out.locations;
      if (shape==1) {
        w.push_back(xs[(xs.size()-1)/2]);
        if (xs[xs.size()/2]!=w.front()) {
          w.push_back(xs[xs.size()/2]);
          out.interval=true;
        }
      } else if (!discrete(xs,p,w)) continue;
      m=Ball::binary(w.front());
      if (w.size()==1) {
        out.mean=w.front();
        w.clear();
      } else out.status=Status::Multiple;
    }
    if (!sd) {
      const Ball d=loss(xs,m,p)/xs.size();
      if (!(d>0)) continue;
      const Ball s=shape==2 ? sqrt(d) : power(p*d,1/p)*sqrt(gamma(3/p)/gamma(1/p));
      if (arb_ge(s.raw(),(pow2(1024)-pow2(970)).raw())) return {Status::OutOfRange};
      out.sd=rounded(s);
      if (!out.sd) continue;
    }
    out.in_domain=!out.sd || *out.sd>0;
    return out;
  }
  return {Status::Unresolved};
}
}  // namespace certified64::ged
