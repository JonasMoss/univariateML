// Exact integer comparisons for each single-free triangular fit. See triang64.md.
#pragma once
#include "result64.hpp"
#include <boost/multiprecision/cpp_int.hpp>
#include <algorithm>
#include <cstdint>
#include <cstring>
#include <vector>
#include <utility>

namespace certified64::triang {
using Data = std::vector<double>;
struct Modes {
  Status status;
  Data winners{};
};
enum class Free { Lower, Upper };

namespace detail {
using Int = boost::multiprecision::cpp_int;
using Word = std::uint64_t;
constexpr Word sign = Word(1)<<63;
constexpr Word infinity = UINT64_C(0x7ff0000000000000);

inline Word bits(double x) {
  Word w;
  std::memcpy(&w,&x,sizeof w);
  return w;
}
inline double value(Word w) {
  double x;
  std::memcpy(&x,&w,sizeof x);
  return x;
}
inline bool finite(double x) { return (bits(x)&~sign) < infinity; }

// Integer coordinates in units 2^-1075, including exact upper midpoints
// of nonnegative words (with virtual successor 2^1024 for max finite).
inline Int grid(Word w, bool midpoint = false) {
  const unsigned e = (w>>52)&2047;
  const Word m = (w & ((Word(1)<<52)-1)) + (e ? Word(1)<<52 : 0);
  Int z = 0;
  bit_set(z,e ? e-1 : 0);
  z *= 2*m + midpoint;
  return (w&sign) ? -z : z;
}
inline Int grid(double x) { return grid(bits(x)); }
}  // namespace detail

inline Modes mode(const Data& xs, double lower, double upper) {
  using namespace detail;
  if (xs.empty() || !detail::finite(lower) || !detail::finite(upper))
    return {Status::Invalid};
  const Int a=grid(lower), b=grid(upper);
  if (a>=b) return {Status::Invalid};
  if (xs.size()>64) return {Status::Unresolved};
  std::vector<std::pair<Int,Word>> points;
  for (double x : xs) {
    if (!detail::finite(x)) return {Status::Invalid};
    const Int u=grid(x);
    if (u<a || u>b) return {Status::Invalid};
    points.emplace_back(u,u==0 ? 0 : bits(x));
  }
  std::sort(points.begin(),points.end());
  if (points.front().first==a && points.back().first==b) return {Status::Invalid};

  Int num=0, den=1;
  Data best;
  for (std::size_t j=0; j<points.size(); ++j) {
    const auto& [c,w] = points[j];
    if (j && c==points[j-1].first) continue;
    Int p=1, q=1;
    for (const auto& point : points) {
      const Int& x=point.first;
      if (x<c) { p*=x-a; q*=c-a; }
      if (x>c) { p*=b-x; q*=b-c; }
    }
    const Int delta=p*den-q*num;
    if (delta>0) {
      num=p;
      den=q;
      best.clear();
    }
    if (delta>=0 && p>0) best.push_back(value(w));
  }
  return {best.size()==1 ? Status::Certified : Status::Multiple, std::move(best)};
}

// Reflect lower-endpoint requests to the upper-endpoint problem.
inline Result<1> endpoint(const Data& xs, Free free, double held, double mode) {
  using namespace detail;
  if (xs.empty() || !detail::finite(held) || !detail::finite(mode)) return {Status::Invalid};
  const int orient = free==Free::Upper ? 1 : -1;
  const Int a=orient*grid(held), c=orient*grid(mode);
  if (a>c) return {Status::Invalid};
  if (xs.size()>64) return {Status::Unresolved};
  std::vector<Int> right;
  for (double x : xs) {
    if (!detail::finite(x)) return {Status::Invalid};
    const Int u=orient*grid(x);
    if (u<a || (u==a && a<c)) return {Status::Invalid};
    if (u>c) right.push_back(u);
  }
  if (right.empty()) {
    if (a==c) return {Status::Unbounded};
    return {Status::Certified,std::array<double,1>{c==0 ? 0.0 : mode}};
  }

  // Compare the real maximizer with a cut in the original coordinates.
  auto compare = [&](const Int& cut) {
    const Int b=orient*cut;
    Int p=0, q=1;
    for (const Int& x : right) {
      if (b<=x) return orient;
      p=p*(b-x)+q*(x-c);
      q*=b-x;
    }
    const Int delta=p*(b-a)-q*xs.size()*(b-c);
    return orient*((delta>0)-(delta<0));
  };
  const bool negative = compare(0)<0;
  Word lo=0, hi=infinity;
  while (lo<hi) {
    const Word w=lo+(hi-lo)/2;
    const Int cut=grid(w,true);
    const int side=negative ? -compare(-cut) : compare(cut);
    if (side>0 || (side==0 && (w&1))) lo=w+1;
    else hi=w;
  }
  if (lo==infinity) return {Status::OutOfRange};
  const double rounded=value(lo|(negative ? sign : 0));
  const bool supported=orient*grid(rounded)>*std::max_element(right.begin(),right.end());
  return {Status::Certified,std::array<double,1>{rounded},supported};
}
}  // namespace certified64::triang
