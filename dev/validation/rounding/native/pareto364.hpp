// Pareto III with fixed minimum. Order (shape, scale) for a joint fit.
#pragma once
#include "arb64.hpp"
#include <cppunivariate/core/span.hpp>
#include <algorithm>
#include <vector>

namespace certified64::pareto3 {
enum class Hold { Shape, Scale };

namespace detail {
using balls::Ball;
using balls::Precision;
using Word = std::uint64_t;
constexpr Word infinity = 0x7ff0000000000000ULL;

inline double value(Word w) {
  double d;
  std::memcpy(&d, &w, sizeof d);
  return d;
}

inline Ball tangent(const Ball& z) {
  Ball out;
  arb_tanh(out.raw(), (z/2).raw(), balls::prec);
  return out;
}

inline bool overflow(const Ball& x) {
  return arb_ge(x.raw(), (balls::pow2(1024)-balls::pow2(970)).raw());
}

inline bool valid(cppunivariate::span xs, double mu) {
  if (xs.empty() || !std::isfinite(mu)) return false;
  for (double x : xs) if (!std::isfinite(x) || !(x > mu)) return false;
  return true;
}

struct Sample {
  std::vector<Ball> y;
  std::optional<Ball> symmetric_scale;
  explicit Sample(cppunivariate::span xs, double mu) {
    // In units of 2^-1074 a difference takes at most 2099 bits.
    Precision exact(4200);
    std::vector<double> sorted(xs.begin(), xs.end());
    std::sort(sorted.begin(), sorted.end());
    for (double x : sorted) y.push_back(Ball::binary(x)-Ball::binary(mu));
    const auto product = y.front()*y.back();
    for (std::size_t i = 1; i < (y.size()+1)/2; ++i)
      if (!arb_equal(product.raw(), (y[i]*y[y.size()-1-i]).raw())) return;
    symmetric_scale = sqrt(product);
  }
};

// log(y/c), using the exact numerator of the relative difference near 1.
inline Ball log_ratio(const Ball& y, const Ball& c) {
  if (y > c/2 && y < c*2) return log1p((y-c)/c);
  return log(y/c);
}

inline Result<1> held(const Sample& data, Hold mode, const Ball& fixed) {
  const bool scale = mode == Hold::Scale;
  std::vector<Ball> v;
  for (const auto& y : data.y) v.push_back(scale ? log_ratio(y,fixed) : log(y));
  Word lo = 0, hi = infinity;
  while (lo < hi) {
    const Word w = lo+(hi-lo)/2;
    const Ball right = w+1 == infinity ? balls::pow2(1024) : Ball::binary(value(w+1));
    const Ball cut = (Ball::binary(value(w))+right)/2;
    const Ball offset = scale ? Ball(0) : log(cut);
    Ball score = scale ? Ball(v.size()) : Ball(0);
    for (const auto& a : v) {
      if (scale) score -= (cut*a)*tangent(cut*a);
      else score += tangent(fixed*(a-offset));
    }
    if (score > 0 || (arb_is_zero(score.raw()) && (w&1))) lo = w+1;
    else if (score < 0 || arb_is_zero(score.raw())) hi = w;
    else return {Status::Unresolved};
  }
  if (lo == infinity) return {Status::OutOfRange};
  return {Status::Certified,std::array<double,1>{value(lo)},lo != 0};
}

inline Result<2> joint(const Sample& data) {
  // Relative to the least excess, even the tiniest log spacing survives.
  const auto& base = data.y.front();
  std::vector<Ball> v;
  Ball mean;
  for (const auto& y : data.y) {
    v.push_back(log_ratio(y,base));
    mean += v.back();
  }
  const Ball n(v.size());
  mean /= n;
  Ball var;
  for (const auto& x : v) var += (x-mean)*(x-mean);
  if (!(var > 0)) return {Status::Unresolved};
  Ball b = (1/sqrt(var/n)).mid(), u = (b*mean).mid();
  const auto score = [&](const Ball& a, const Ball& beta) -> std::optional<balls::Derivatives> {
    if (!(beta > 0)) return {};
    balls::Derivatives z{0,n/beta,0,0,n/(beta*beta)};
    for (const auto& x : v) {
      const Ball t = tangent(beta*x-a), d = (1-t*t)/2;
      z.g += t;
      z.h -= x*t;
      z.p += d;
      z.q -= d*x;
      z.r += d*x*x;
    }
    return z;
  };
  for (int i=0; i<96; ++i) {
    std::optional<std::pair<Ball,Ball>> box;
    const bool retry = balls::step(score,u,b,box);
    if (box && box->second > 0) {
      const Ball s = data.symmetric_scale ? *data.symmetric_scale
                                          : base*exp(box->first/box->second);
      if (overflow(box->second) || overflow(s)) return {Status::OutOfRange};
      const auto shape = balls::rounded(box->second), scale = balls::rounded(s);
      if (shape && scale)
        return {Status::Certified,std::array<double,2>{*shape,*scale},*shape>0 && *scale>0};
    }
    if (!retry) break;
  }
  return {Status::Unresolved};
}
}  // namespace detail

inline Result<2> fit(cppunivariate::span xs, double mu) {
  if (!detail::valid(xs,mu)) return {Status::Invalid};
  if (*std::min_element(xs.begin(),xs.end()) == *std::max_element(xs.begin(),xs.end()))
    return {Status::Unbounded};
  if (xs.size() > 4096) return {Status::Unresolved};
  const detail::Sample data(xs,mu);
  for (int bits : {128,256,512}) {
    balls::Precision guard(bits);
    const auto result = detail::joint(data);
    if (result.status != Status::Unresolved) return result;
  }
  return {Status::Unresolved};
}

inline Result<1> fit(cppunivariate::span xs, double mu, Hold mode, double fixed) {
  if (!detail::valid(xs,mu) || !std::isfinite(fixed) || !(fixed > 0))
    return {Status::Invalid};
  if (xs.size() > 4096) return {Status::Unresolved};
  const detail::Sample data(xs,mu);
  const auto h = balls::Ball::binary(fixed);
  if (mode == Hold::Scale && arb_equal(data.y.front().raw(),h.raw()) &&
      arb_equal(data.y.back().raw(),h.raw())) return {Status::Unbounded};
  if (mode == Hold::Shape && data.symmetric_scale) {
    balls::Precision guard(128);
    if (detail::overflow(*data.symmetric_scale)) return {Status::OutOfRange};
    if (auto s = balls::rounded(*data.symmetric_scale))
      return {Status::Certified,std::array<double,1>{*s},*s>0};
    return {Status::Unresolved};
  }
  for (int bits : {128,256,512}) {
    balls::Precision guard(bits);
    const auto result = detail::held(data, mode, h);
    if (result.status != Status::Unresolved) return result;
  }
  return {Status::Unresolved};
}
}  // namespace certified64::pareto3
