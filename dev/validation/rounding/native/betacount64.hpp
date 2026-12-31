// Conditional beta-binomial and beta-negative-binomial fits. See betacount64.md.
#pragma once
#include "arb64.hpp"
#include <boost/multiprecision/cpp_int.hpp>
#include <algorithm>
#include <limits>
#include <map>
#include <vector>

namespace certified64::betacount {
using Count = std::int64_t;
using Data = std::vector<Count>;
enum class Shape { Alpha, Beta };

namespace detail {
using balls::Ball;
using Int = boost::multiprecision::cpp_int;
using Rat = boost::multiprecision::cpp_rational;
using Word = std::uint64_t;
constexpr Word infinity = Word(0x7ff) << 52;
using Histogram = std::map<Count,Count>;

inline bool valid(double x) { return std::isfinite(x) && x > 0; }

inline double value(Word w) {
  double x;
  std::memcpy(&x,&w,sizeof x);
  return x;
}

inline Ball psi(const Ball& x) {
  Ball y;
  arb_digamma(y.raw(),x.raw(),balls::prec);
  return y;
}

// Each observation contributes D(u,l)-D(u+shift,h), where D is the
// digamma increment. Integral lengths allow exact rational comparisons.
enum class Mode { Binomial, NegativeSize, NegativeAlpha };
struct Scalar {
  Histogram counts;
  Mode mode;
  double shift, length;
  Count trials;

  Ball score(const Ball& u) const {
    const Ball v = u + Ball::binary(shift);
    const Ball d = Ball::binary(length);
    const Ball base = psi(v)-psi(u);
    Ball result;
    for (const auto& [x,w] : counts) {
      const Ball l = mode == Mode::NegativeAlpha ? d : Ball(x);
      const Ball h = mode == Mode::Binomial ? Ball(trials) : d+x;
      result += w*(base+psi(u+l)-psi(v+h));
    }
    return result;
  }

  std::optional<int> exact(Word w) const {
    if (length > 256 || std::floor(length) != length || counts.rbegin()->first > 256 ||
        trials > 256 || counts.size() > 32) return {};
    const Rat next = w+1 == infinity ? Rat(Int(1)<<1024) : Rat(value(w+1));
    const Rat u = (Rat(value(w))+next)/2, v = u+Rat(shift);
    Rat total = 0;
    const Count d = static_cast<Count>(length);
    for (const auto& [x,frequency] : counts) {
      const Count l = mode == Mode::NegativeAlpha ? d : x;
      const Count h = mode == Mode::Binomial ? trials : d+x;
      for (Count i=0; i<l; ++i) total += frequency/(u+i);
      for (Count i=0; i<h; ++i) total -= frequency/(v+i);
    }
    return (total > 0)-(total < 0);
  }

  Result<1> fit() const {
    Word lo=0, hi=infinity;
    while (lo < hi) {
      const Word w = lo+(hi-lo)/2;
      std::optional<int> sign;
      for (int bits : {160,384,1280,2688,4608}) {
        balls::Precision guard(bits);
        const Ball next = w+1 == infinity ? balls::pow2(1024) : Ball::binary(value(w+1));
        const Ball z = score((Ball::binary(value(w))+next)/2);
        if (z > 0) sign = 1;
        else if (z < 0) sign = -1;
        else if (bits == 384) sign = exact(w);
        if (sign) break;
      }
      if (!sign) return {Status::Unresolved};
      if (*sign > 0 || (*sign == 0 && (w & 1))) lo = w+1;
      else hi = w;
    }
    if (lo == infinity) return {Status::OutOfRange};
    return {Status::Certified,std::array<double,1>{value(lo)},lo != 0};
  }
};
}  // namespace detail

// Free alpha or beta, trials and opposite shape held.
inline Result<1> binomial(const Data& xs, Count trials, Shape free, double held) {
  if (xs.empty() || trials < 0 || !detail::valid(held)) return {Status::Invalid};
  detail::Scalar s{{},detail::Mode::Binomial,held,0,trials};
  for (auto x : xs) {
    if (x < 0 || x > trials) return {Status::Invalid};
    if (s.counts.size() <= 128) ++s.counts[free == Shape::Alpha ? x : trials-x];
  }
  if (trials == 0) return {Status::Multiple};
  if (s.counts.size() > 128) return {Status::Unresolved};
  if (s.counts.begin()->first == trials || s.counts.rbegin()->first == 0)
    return {Status::Unattained};
  return s.fit();
}

enum class Free { Size, Alpha, Beta };
// Held values follow public order (size, alpha, beta) skipping the free one.
inline Result<1> negative(const Data& xs, Free free, double first, double second) {
  using detail::Mode;
  if (xs.empty() || !detail::valid(first) || !detail::valid(second)) return {Status::Invalid};
  detail::Scalar s{{},free == Free::Alpha ? Mode::NegativeAlpha : Mode::NegativeSize,
                   free == Free::Size ? first : second, free == Free::Size ? second : first,0};
  for (auto x : xs) {
    if (x < 0) return {Status::Invalid};
    if (s.counts.size() <= 128) ++s.counts[x];
  }
  if (s.counts.size() > 128) return {Status::Unresolved};
  if (s.counts.rbegin()->first == 0) return {Status::Unattained};
  return s.fit();
}

struct Sizes {
  Status status;
  Data winners{};
};

// Compare consecutive likelihoods exactly, keeping every tie. Starting
// likelihood is the unit of comparison, so no gamma calls are needed.
inline Sizes sizes(const Data& xs, double alpha, double beta) {
  using namespace detail;
  if (xs.empty() || !valid(alpha) || !valid(beta)) return {Status::Invalid};
  const auto [lo,hi] = std::minmax_element(xs.begin(),xs.end());
  if (*lo < 0) return {Status::Invalid};
  if (*hi == 0) return {Status::Certified,{0}};
  const Rat a(alpha), b(beta);
  // From size j to j+1, every factor decreases once
  // alpha*(j+1) > max(x)*(alpha+beta-1) when alpha+beta >= 1.
  const Rat cutoff = *hi*(a+b-1)/a;
  if (cutoff < Rat(*hi)+1) return {Status::Certified,{*hi}};
  if (*lo == *hi) {
    const Int top = numerator(cutoff)/denominator(cutoff);
    if (top > std::numeric_limits<Count>::max()) return {Status::OutOfRange,{}};
    const auto k = top.convert_to<Count>();
    if (denominator(cutoff)==1) return {Status::Multiple,{k-1,k}};
    return {Status::Certified,{k}};
  }
  if (cutoff > 4096 || xs.size() > 64) return {Status::Unresolved};
  Rat relative = 1;
  Data best{*hi};
  for (Count j=*hi; Rat(j+1)<=cutoff; ++j) {
    for (Count x : xs) {
      relative *= (j+1)*(j-x+b)/((j+1-x)*(j+a+b));
      if (msb(numerator(relative)) > 65536 || msb(denominator(relative)) > 65536)
        return {Status::Unresolved};
    }
    if (relative >= 1) {
      if (relative > 1) best.clear();
      best.push_back(j+1);
      relative = 1;
    }
  }
  return {best.size()==1 ? Status::Certified : Status::Multiple,std::move(best)};
}

namespace detail {
// Fixed-size joint beta-binomial score, using rising factorial derivatives.
// tail[j] counts observations for which factor (shape+j) occurs.
struct Joint {
  std::vector<Count> left, right;
  Count n;

  std::optional<balls::Derivatives> operator()(const Ball& a, const Ball& b) const {
    if (!(a > 0 && b > 0)) return {};
    balls::Derivatives z{};
    for (std::size_t j=0; j<left.size(); ++j) {
      const Ball u=1/(a+j), v=1/(b+j), t=1/(a+b+j);
      const Ball common=n*t*t;
      z.g += left[j]*u-n*t;
      z.h += right[j]*v-n*t;
      z.p += left[j]*u*u-common;
      z.q -= common;
      z.r += right[j]*v*v-common;
    }
    return z;
  }
};
}  // namespace detail

inline Result<2> joint(const Data& xs, Count trials) {
  using namespace detail;
  if (xs.empty() || trials < 0) return {Status::Invalid};
  bool interior = false;
  Int total=0, squares=0;
  for (auto x : xs) {
    if (x < 0 || x > trials) return {Status::Invalid};
    interior |= x > 0 && x < trials;
    total += x;
    squares += Int(x)*x;
  }
  const Int n = xs.size(), capacity = n*trials;
  if (!trials || (trials == 1 && total > 0 && total < n)) return {Status::Multiple};
  const Int v = trials*(n*squares-total*total), base = total*(capacity-total);
  if (!interior || v <= base) return {Status::Unattained};
  if (trials > 512 || xs.size() > 4096) return {Status::Unresolved};
  Joint j{Data(trials),Data(trials),static_cast<Count>(xs.size())};
  for (auto x : xs) {
    if (x) ++j.left[x-1];
    if (x<trials) ++j.right[trials-x-1];
  }
  for (Count k=trials-1; k>0; --k) {
    j.left[k-1] += j.left[k];
    j.right[k-1] += j.right[k];
  }
  for (int bits : {160,320,640}) {
    balls::Precision guard(bits);
    const Ball p = Ball(total.convert_to<Count>())/capacity.convert_to<Count>();
    const Ball concentration = Ball((trials*base-v).convert_to<Count>())/
                               (v-base).convert_to<Count>();
    for (const Ball& start : {concentration, Ball(1), concentration/4}) {
      Ball a = (p*start).mid(), b = ((1-p)*start).mid();
      for (int iter=0; iter<80; ++iter) {
        Ball u = 1;
        const auto chart = [&](const Ball& t, const Ball& r) {
          auto z = j(a*t,r);
          if (z) {
            z->g *= a;
            z->p *= a*a;
            z->q *= a;
          }
          return z;
        };
        std::optional<std::pair<Ball,Ball>> box;
        const bool more = balls::step(chart,u,b,box);
        if (box && box->first > 0 && box->second > 0) {
          const auto l = balls::rounded(a*box->first), r = balls::rounded(box->second);
          if (l && r) return {Status::Certified,std::array<double,2>{*l,*r},*l > 0 && *r > 0};
        }
        if (!more) break;
        a = (a*u).mid();
      }
    }
  }
  return {Status::Unresolved};
}
}  // namespace certified64::betacount
