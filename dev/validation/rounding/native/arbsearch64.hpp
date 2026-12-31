// Shared signed midpoint search for Arb score comparisons.
#pragma once
#include "arb64.hpp"

namespace certified64::arbsearch {
using namespace balls;
using Word=std::uint64_t;
constexpr Word inf=Word(0x7ff)<<52;

inline double decode(Word w) {
  double d;
  std::memcpy(&d,&w,sizeof d);
  return d;
}
// Return the rounded target using score signs at signed cuts.
template<class F>
Result<1> search(bool positive,F score) {
  auto compare=[&](const Ball& c)->std::optional<int> {
    for (int bits:{160,384,1280,4608}) {
      Precision guard(bits);
      const Ball s=score(c);
      if (s>0) return 1;
      if (s<0) return -1;
      if (arb_is_zero(s.raw())) return 0;
    }
    return {};
  };
  const auto side=positive ? std::optional<int>(1) : compare(0);
  if (!side) return {Status::Unresolved};
  if (!*side) return {Status::Certified,std::array<double,1>{0.}};
  Word lo=0,hi=inf;
  Precision cuts(80);
  while (lo<hi) {
    const Word w=lo+(hi-lo)/2;
    const Ball next=w+1==inf ? pow2(1024) : Ball::binary(decode(w+1));
    const auto sign=compare(*side*(Ball::binary(decode(w))+next)/2);
    if (!sign) return {Status::Unresolved};
    if (*side * *sign>0 || (!*sign && (w&1))) lo=w+1;
    else hi=w;
  }
  if (lo==inf) return {Status::OutOfRange};
  return {Status::Certified,std::array<double,1>{*side<0 ? -decode(lo) : decode(lo)},!positive || lo!=0};
}

} // namespace certified64::arbsearch
