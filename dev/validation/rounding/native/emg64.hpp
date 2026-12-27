// Exponentially modified Gaussian. Statistical arguments in emg64.md.
#pragma once
#include "sn64.hpp"

namespace certified64::emg {
using Data=std::vector<double>;
enum class Free { Mu, Sigma, Lambda };

namespace detail {
using namespace balls;
using sn::detail::mills;

// B(s)=s+phi(s)/Phi(s) and V=B'. Both are increasing in s.
// Bound the rate score and its derivative over [l,r] using endpoints.
struct Rate {
  std::vector<Ball> z;
  int budget=2048;

  bool cover(const Ball& l,const Ball& r,int depth=0) {
    if (--budget<0 || depth>24) return false;
    Ball low=z.size()/r, high=z.size()/l, slope=-Ball(z.size())/(r*r);
    for (const Ball& v:z) {
      const Ball a=v-l, b=v-r, ma=mills(a);
      low-=a+ma;
      high-=b+mills(b);
      slope+=1-ma*(a+ma);
    }
    if (low>0 || high<0 || slope<0) return true;
    const Ball mid=(l+r)/2;
    return cover(l,mid,depth+1) && cover(mid,r,depth+1);
  }

  bool unique(const Data& xs,const Ball& mu,const Ball& sigma,const Ball& sum) {
    Precision guard(192);
    for (double x:xs) z.push_back((Ball::binary(x)-mu)/sigma);
    // Strictly decreasing below one. Jensen controls the right tail.
    Ball l=1;
    for (int i=0;i<32;++i) {
      if (l*sum>2*z.size()*sigma) return true;
      if (!cover(l,2*l)) return false;
      l*=2;
    }
    return false;
  }
};
} // namespace detail

// The two holds are in public order (mu, sigma, lambda), skipping free.
inline Result<1> fit(Free free,const Data& xs,double first,double second) {
  using namespace detail;
  if (!sn::detail::valid(xs) || !std::isfinite(first) || !std::isfinite(second)
      || second<=0 || (free==Free::Mu && first<=0)) return {Status::Invalid};
  if (xs.size()>128) return {Status::Unresolved};
  const Ball a=Ball::binary(first), b=Ball::binary(second);
  if (free==Free::Mu) {
    return sn::detail::search(false,[&](const Ball& m) {
      const Ball k=a*b;
      Ball score;
      for (double x:xs) score+=k-mills((Ball::binary(x)-m)/a-k);
      return score;
    });
  }
  const auto [l,h]=std::minmax_element(xs.begin(),xs.end());
  if (free==Free::Sigma) {
    if (*h>first) return {Status::Unresolved};
    if (*l==first) return {Status::Unattained};
    return sn::detail::search(true,[&](const Ball& s) {
      const Ball k=b*s;
      Ball score;
      for (double x:xs) {
        const Ball u=(a-Ball::binary(x))/s, y=k+u;
        score+=u*u-(k-u)*(mills(-y)-y);
      }
      return score;
    });
  }
  if (*h<=first) return {Status::Unattained};
  Precision exact(4608);
  Ball sum;
  for (double x:xs) sum+=Ball::binary(x)-a;
  if (!(sum>0)) {
    if (arb_le((Ball::binary(*h)-Ball::binary(*l)).raw(),(2*b).raw()))
      return {Status::Unattained};
    return {Status::Unresolved};
  }
  if (*l!=*h && !Rate{}.unique(xs,a,b,sum)) return {Status::Unresolved};
  return sn::detail::search(true,[&](const Ball& rate) {
    const Ball k=b*rate;
    if (rate*sum>2*xs.size()) return Ball(-1);
    Ball score=xs.size()/k;
    for (double x:xs) {
      const Ball v=(Ball::binary(x)-a)/b-k;
      score-=v+mills(v);
    }
    return score;
  });
}
} // namespace certified64::emg
