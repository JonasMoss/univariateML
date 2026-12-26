// Held-scale paralogistic shapes, with a global cover of all possible peaks.
#pragma once
#include "arb64.hpp"
#include <cppunivariate/core/span.hpp>
#include <vector>

namespace certified64::paralogis_shape {
enum class Model { Direct, Inverse };

namespace detail {
using balls::Ball;
using Word = std::uint64_t;

inline double value(Word w) {
  double x;
  std::memcpy(&x,&w,sizeof x);
  return x;
}

inline Ball interval(const Ball& left, const Ball& right) {
  Ball result;
  arb_union(result.raw(),left.raw(),right.raw(),balls::prec);
  return result;
}

// For y = signed log(x/scale), use the bounded exponential exp(-a |y|).
// Collect the sums of positive and negative parts of y once.
struct Data {
  std::vector<Ball> d;
  Ball pos, neg;

  Data(cppunivariate::span xs, Model model, double scale) {
    const Ball s = Ball::binary(scale);
    for (double x : xs) {
      const bool above = x > scale;
      const Ball t = Ball::binary(x);
      d.push_back(balls::log(above ? t/s : s/t));
      if (above == (model == Model::Direct)) pos += d.back();
      else neg += d.back();
    }
  }

  Ball height(const Ball& a) const {
    Ball h;
    for (const auto& t : d) h += log1p(exp(-a*t));
    return (2*d.size())*log(a)-a*(a*pos+neg)-(a+1)*h;
  }

  // Score with optional second derivative on the entire argument interval.
  Ball score(const Ball& a, Ball* curvature = nullptr) const {
    Ball h, g, v;
    for (const auto& t : d) {
      const Ball z = exp(-a*t), p = z/(1+z);
      h += log1p(z);
      g += t*p;
      if (curvature) v += t*t*z/((1+z)*(1+z));
    }
    if (curvature) *curvature = -(Ball(2)*d.size())/(a*a)-2*pos+2*g-(a+1)*v;
    return (2*d.size())/a-2*a*pos-neg-h+(a+1)*g;
  }
};

struct Peak { Word w; Ball height; };

struct Cover {
  const Data& data;
  std::vector<Peak> peaks;
  std::size_t remaining;

  // Strictly decreasing score with opposite endpoint signs. Compare the
  // unique root to the cuts separating adjacent words.
  bool peak(Word lo, Word hi) {
    Ball left = Ball::binary(value(lo)), right = Ball::binary(value(hi));
    while (lo < hi) {
      const Word w = lo+(hi-lo)/2;
      const Ball cut = (Ball::binary(value(w))+Ball::binary(value(w+1)))/2;
      const Ball g = data.score(cut);
      if (g > 0) { lo = w+1; left = cut; }
      else if (g < 0) { hi = w; right = cut; }
      else return false;
    }
    peaks.push_back({lo,data.height(interval(left,right))});
    return true;
  }

  bool panel(Word lo, Word hi) {
    if (!remaining) return false;
    --remaining;
    const Ball l = Ball::binary(value(lo)), r = Ball::binary(value(hi));
    Ball curvature;
    const Ball g = data.score(interval(l,r),&curvature);
    if (g > 0 || g < 0 || curvature > 0) return true;
    if (curvature < 0) {
      const Ball gl = data.score(l), gr = data.score(r);
      if (gl < 0 || gr > 0) return true;
      if (gl > 0 && gr < 0) return peak(lo,hi);
      return false;
    }
    if (hi-lo == 1) return false;
    const Word mid = lo+(hi-lo)/2;
    return panel(lo,mid) && panel(mid,hi);
  }
};

inline Result<1> solve(const Data& data) {
  // At most 4096 observations. See paralogis_shape64.md for the outer bounds.
  Cover cover{data,{},2048};
  for (int k=-16; k<80; ++k) {
    const Word w = Word(1023+k) << 52;
    if (!cover.panel(w,w+(Word(1)<<52))) return {Status::Unresolved};
  }
  for (const auto& p : cover.peaks) {
    bool wins = true;
    for (const auto& q : cover.peaks) {
      if (&p != &q && !(p.height > q.height)) { wins = false; break; }
    }
    if (wins) return {Status::Certified,std::array<double,1>{value(p.w)}};
  }
  return {Status::Unresolved};
}
}  // namespace detail

inline Result<1> fit(cppunivariate::span xs, Model model, double scale) {
  if (xs.empty() || !std::isfinite(scale) || !(scale > 0)) return {Status::Invalid};
  for (double x : xs) if (!std::isfinite(x) || !(x > 0)) return {Status::Invalid};
  if (xs.size() > 4096) return {Status::Unresolved};
  for (int bits : {160,320}) {
    balls::Precision guard(bits);
    auto r = detail::solve(detail::Data(xs,model,scale));
    if (r.status == Status::Certified) return r;
  }
  return {Status::Unresolved};
}
}  // namespace certified64::paralogis_shape
