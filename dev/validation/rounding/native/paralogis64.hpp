// Paralogistic and inverse paralogistic use opposite signs on log data.
#pragma once
#include "arb64.hpp"
#include "cppunivariate/core/span.hpp"
#include <algorithm>
#include <vector>

namespace certified64::paralogis {
enum class Model { Direct, Inverse };

namespace detail {
using namespace balls;
using Word = std::uint64_t;
constexpr Word infinity = Word(0x7ff) << 52;

inline double value(Word w) {
  double x;
  std::memcpy(&x,&w,sizeof x);
  return x;
}

inline Ball cut(Word w) {
  const Ball next = w+1 == infinity ? pow2(1024) : Ball::binary(value(w+1));
  return (Ball::binary(value(w))+next)/2;
}

inline bool valid(double x) { return std::isfinite(x) && x > 0; }

inline std::vector<Ball> logs(cppunivariate::span xs, Model model) {
  std::vector<Ball> y;
  for (double x : xs) {
    const Ball v = log(Ball::binary(x));
    y.push_back(model == Model::Direct ? v : -v);
  }
  return y;
}

// z = u + b*y, where y is a centered signed log observation.
// The log density up to data constants is 2 log b + z - (1+b) softplus(z).
inline std::optional<Derivatives> derivatives(const std::vector<Ball>& ys,
                                             const Ball& u, const Ball& b) {
  if (!(b > 0)) return {};
  Derivatives d{};
  for (const auto& y : ys) {
    const Ball z = u+b*y;
    const Ball t = exp(-abs(z));
    const Ball p = z > 0 ? 1/(1+t) : z < 0 ? t/(1+t) : 1/(1+exp(-z));
    const Ball h = z > 0 ? z+log1p(t) : z < 0 ? log1p(t) : log1p(exp(z));
    const Ball g = 1-(1+b)*p, curvature = (1+b)*t/((1+t)*(1+t));
    d.g += g;
    d.h += 2/b+g*y-h;
    d.p += curvature;
    d.q += p+curvature*y;
    d.r += 2/(b*b)+2*p*y+curvature*y*y;
  }
  return d;
}

inline Result<2> solve(cppunivariate::span xs, Model model) {
  auto ys = logs(xs,model);
  Ball total;
  for (const auto& y : ys) total += y;
  const Ball mean = total/xs.size(), center = mean.mid();
  Ball spread, variance;
  for (auto& y : ys) {
    spread += abs(y-mean);
    y -= center;
    variance += y*y;
  }
  // The spread theorem excludes nonnegative profile curvature at a root.
  if (!(variance > 0)) return {Status::Unresolved};
  if (!(spread < 11*xs.size())) {
    const auto bounds = std::minmax_element(xs.begin(),xs.end());
    const Ball range = log(Ball::binary(*bounds.second)/Ball::binary(*bounds.first));
    if (!(range < 60)) return {Status::Unresolved};
  }
  auto evaluate = [&](const Ball& u, const Ball& b) { return derivatives(ys,u,b); };
  const Ball sd = sqrt(variance/xs.size());
  for (const Ball& start : {1/sd, 1/(2*sd), Ball(1)}) {
    Ball b = start.mid(), u = (-log(b)).mid();
    for (int i=0; i<72; ++i) {
      std::optional<std::pair<Ball,Ball>> box;
      const bool more = step(evaluate,u,b,box);
      if (box && box->second > 0) {
        const auto a = rounded(box->second);
        const Ball location = center-box->first/box->second;
        const Ball scale = exp(model == Model::Direct ? location : -location);
        const auto s = rounded(scale);
        if (a && s)
          return {Status::Certified,std::array<double,2>{*a,*s},*a > 0 && *s > 0};
        if (scale > pow2(1024)-pow2(970)) return {Status::OutOfRange};
      }
      if (!more) break;
    }
  }
  return {Status::Unresolved};
}
}  // namespace detail

// Free coefficients in public order (shape, scale).
inline Result<2> fit(cppunivariate::span xs, Model model) {
  if (xs.empty()) return {Status::Invalid};
  bool varied = false;
  for (double x : xs) {
    if (!detail::valid(x)) return {Status::Invalid};
    varied |= x != xs[0];
  }
  if (!varied) return {Status::Unbounded};
  if (xs.size() > 4096) return {Status::Unresolved};
  for (int bits : {160,320,640}) {
    balls::Precision guard(bits);
    auto r = detail::solve(xs,model);
    if (r.status != Status::Unresolved) return r;
  }
  return {Status::Unresolved};
}

// Compare at midpoints of the public scale, including inverse models.
inline Result<1> held_shape(cppunivariate::span xs, Model model, double shape) {
  using namespace detail;
  if (xs.empty() || !valid(shape)) return {Status::Invalid};
  for (double x : xs) if (!valid(x)) return {Status::Invalid};
  if (xs.size() > 4096) return {Status::Unresolved};
  // The constant-data solution is x times a^(1/a) (divide for inverse).
  // At a=1/2 or 1 the multiplier is exactly dyadic, even at a zero tie.
  if ((shape == 0.5 || shape == 1) &&
      std::all_of(xs.begin(), xs.end(), [&](double x) { return x == xs[0]; })) {
    Precision guard(160);
    const Ball scale = Ball::binary(xs[0])*pow2(shape == 1 ? 0 : model == Model::Direct ? -2 : 2);
    if (scale > pow2(1024)-pow2(970)) return {Status::OutOfRange};
    if (auto s = rounded(scale))
      return {Status::Certified,std::array<double,1>{*s},*s != 0};
    return {Status::Unresolved};
  }
  const Ball a = Ball::binary(shape);
  for (int bits : {160,320,640,1280}) {
    Precision guard(bits);
    const auto ys = logs(xs,model);
    Word lo = 0, hi = infinity;
    while (lo < hi) {
      const Word w = lo+(hi-lo)/2;
      const Ball c = log(cut(w));
      const Ball theta = model == Model::Direct ? c : -c;
      Ball score;
      for (const auto& y : ys) {
        const Ball z = a*(y-theta);
        // (a+1) sigmoid(z) - 1, avoiding cancellation in the upper tail.
        if (z > 0) {
          const Ball t = exp(-z);
          score += (a-t)/(1+t);
        } else {
          const Ball t = exp(z);
          score += (a*t-1)/(1+t);
        }
      }
      if (model == Model::Inverse) score = -score;
      if (score > 0) lo = w+1;
      else if (score < 0) hi = w;
      else break;
    }
    if (lo == hi) {
      if (lo == infinity) return {Status::OutOfRange};
      return {Status::Certified,std::array<double,1>{value(lo)},lo != 0};
    }
  }
  return {Status::Unresolved};
}
}  // namespace certified64::paralogis
