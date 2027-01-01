// Free trial count with one shape held. See the size-profile proof in
// dev/research/evaluations/2026-12-29-bbinom-size.md.
#pragma once
#include "../../core/libm.hpp"
#include "explore.hpp"
#include "../../core/work_budget.hpp"

namespace cppunivariate {
namespace bbinom_detail {

// psi(z+d)-psi(z). Shift both arguments together, then difference each
// term of the digamma expansion before rounding. The first omitted term
// at z >= 16 contributes less than 2e-17 relative to the log difference.
inline double psi_increment(double z, double d) {
  double sum = 0;
  while (z < 16) {
    sum += (d / (z + d)) / z;
    z += 1;
  }
  const double p = 1/z, q = 1/(z+d), t = p*p, u = q*q;
  const double first = (d / (z+d)) * p;
  double poly = -691./32760, divided = poly;
  for (double c : {1./132, -1./240, 1./252, -1./120, 1./12}) {
    poly = c + u*poly;
    divided = poly + t*divided;
  }
  return sum + std::log1p(d/z) + first*(.5 + (p+q)*divided);
}

class SizeProfile {
  struct Slice {
    double n, lo, hi; // size and a bracket for the free shape
    double middle() const { return lo + (hi-lo)/2; }
  };
  static constexpr double eps = std::numeric_limits<double>::epsilon();
  static constexpr double largest = 0x1p52;
  const ispan x_;
  const double a_, b_, tol_;
  const bool free_a_;
  const int maxit_;
  std::int64_t cells_, intervals_;
  double mu_ = 0, top_ = 0, positive_ = 0, pairs_ = 0;
  int previous_ = 1;

  template<class Term>
  double mean(Term term) {
    if (cells_ < static_cast<std::int64_t>(x_.size())) return NAN;
    cells_ -= x_.size();
    double sum = 0, carry = 0;
    for (int v : x_) {
      const double y = term(double(v)) - carry;
      const double next = sum + y;
      carry = (next-sum)-y;
      sum = next;
    }
    return sum / x_.size();
  }

  // The conditional score crosses zero once, from above. With alpha
  // held, subtract D_a at the two ends to retain the small size score.
  int score(double n, double shape) {
    double plus, minus;
    if (free_a_) {
      plus = mean([&](double x){ return psi_increment(shape,x); });
      minus = psi_increment(shape+b_,n);
    } else if (shape < 1 || a_ > n) {
      plus = mean([&](double x){ return psi_increment(shape,n-x); });
      minus = psi_increment(shape+a_,n);
    } else {
      plus = psi_increment(shape,a_);
      minus = psi_increment(n+shape,a_) +
              mean([&](double x){ return psi_increment(shape+(n-x),x); });
    }
    const double error = 48*eps*(plus+minus);
    return plus-minus > error ? 1 : minus-plus > error ? -1 : 0;
  }

  bool bracket(double n, Slice& s) {
    s = {n,0,INFINITY};
    const double guess = free_a_ ? b_*(mu_/(n-mu_)) : a_*((n-mu_)/mu_);
    const double goal = std::min(tol_/2, 1e-11);
    double mid = guess;
    for (int j=0; j<maxit_; ++j) {
      if (!(mid > 0 && mid < 1e100)) return false;
      const int sign = score(n,mid);
      if (sign > 0) s.lo = mid;
      else if (sign < 0) s.hi = mid;
      else {
        // An indeterminate sign never moves an endpoint.
        // Keep close integer comparisons sharp, but allow more of the
        // requested tolerance when the shape score is ill-conditioned.
        for (double radius : {goal/4, std::min(tol_/4,2.5e-11)}) {
          const double l=mid*(1-radius), r=mid*(1+radius);
          if (l<mid && mid<r && score(n,l)>0 && score(n,r)<0) {
            s.lo=l; s.hi=r;
            return s.hi-s.lo<=tol_*s.lo;
          }
        }
        return false;
      }
      if (s.lo > 0 && s.hi-s.lo <= goal*s.lo) return true;
      if (!std::isfinite(s.hi)) mid *= 2;
      else mid = s.middle();
    }
    return false;
  }

  // beta held. The harmonic bound applies at *every* subsequent integer.
  bool decreasing(double n) const {
    return b_<=1 || positive_*(n+1-top_) >
      (1+128*eps)*top_*(b_-1)*(1/b_ + std::log1p(n/b_));
  }

  // At a=1 and E[X(X-1)]/2=mu^2 the first tail coefficient vanishes.
  // Check the equality in integers before cancelling the linear terms.
  double second_moment() {
    if (a_!=1 || x_.size()*top_>2e9 || cells_<static_cast<std::int64_t>(x_.size()))
      return NAN;
    cells_-=x_.size();
    std::uint64_t sum=0, falling=0;
    for (std::uint64_t x:x_) {
      sum+=x;
      if (x>0) falling+=x*(x-1);
    }
    if (falling*x_.size()!=2*sum*sum) return NAN;
    return mean([](double x){ return x*(x-1)*(2*x-1)/6; });
  }

  // With D_1(b)=1/b, sign the size score by testing S_b at b=N/R(N).
  // The bounds below are for T S_b divided by (1/N)^2.
  int second_order_tail(double n, double squares) const {
    const double d=1-(top_-1)/n, f=pairs_/2, g=f+mu_;
    const double r=mu_+f/(n*d), q=mu_/(1+mu_), p=r/(1+r);
    const double shifted=squares+2*f+mu_;
    const double lower=squares-g*f/(d*(1+mu_)*(1+mu_))-
                       shifted*p*p/(1-top_*p/n);
    const double upper=squares/d-g*f/((1+mu_)*(1+r))-shifted*q*q;
    const double margin=256*eps*(1+squares/d+shifted);
    return lower>margin ? 1 : upper < -margin ? -1 : 0;
  }

  // alpha held. Trap c = beta/N around a/mu for all N >= n, then
  // bound N^2 times the optimized size score, including its sign at infinity.
  int tail(double n) const {
    const double a = a_, c = a/mu_, f = pairs_/2, g = f+mu_;
    for (double width=.5; width>64*eps; width/=2) {
      const double l=c*(1-width), r=c*(1+width), z=l*n;
      // lo <= y (y D_a(y) - a) <= hi for every y >= z.
      const double lo = -a*a/2 + a/(2*(1+a/z));
      const double hi = -a*a/2 + a/2 + a*a*a/(3*z) + a/(6*z);
      const double size = std::max(std::abs(lo),std::abs(hi));
      const double gap = 1+l-top_/n;
      const double error = size*((1+1/l)/z + 1/((1+l)*n)) + g/(n*gap);
      if (!(error + 128*eps*mu_ < mu_*width/(1+width))) break;
      const double lower = f - g/gap + lo/(lo<0?l:r) - hi/(1+(hi>0?l:r));
      const double upper = f/(1-(top_-1)/n) - g/(1+r) +
                           hi/(hi>0?l:r) - lo/(1+(lo<0?l:r));
      const double margin = 256*eps*(1+f+g/gap+(a*a+a+size)/l);
      if (lower > margin) return 1;
      if (upper < -margin) return -1;
    }
    return 0;
  }

  // Bound the derivative of the optimized mean log likelihood times N.
  // R(N) and P(T) here include the multipliers N and T respectively.
  double R(double n) {
    return n*mean([&](double x){ return psi_increment((n-x)+1,x); });
  }
  double P(double n, double b) {
    return (n+b)*mean([&](double x){ return psi_increment(b+(n-x),x); });
  }
  // N (R-P) is a sum of (jc-1)/[(1-j/N)(1+c-(j+1)/N)].
  // Freeze c at one endpoint, then split by sign before varying N.
  // Each partial sum costs two digamma differences, even at large counts.
  double paired(double c, double negative, double positive) {
    const auto sum = [c](double n, double x) {
      return n*(n*psi_increment(n-x+1,x) -
                (n+c*n)*psi_increment(c*n+(n-x),x));
    };
    return mean([&](double x) {
      const double cut = std::min(x,std::ceil(1/c));
      return sum(negative,cut) + (sum(positive,x)-sum(positive,cut));
    });
  }
  int direction(const Slice& left, const Slice& right) {
    const double l=left.n, r=right.n;
    const double rl=R(l), rr=R(r);
    double lower, upper, scale;
    if (!free_a_) {
      // b(N) increases. z D_a(z) is monotone in z with direction
      // determined by a-1. N S_N + b S_b avoids first-order cancellation.
      const double u=left.lo, v=right.hi;
      const auto A = [&](double z){ return z*psi_increment(z,a_); };
      const double bl=A(u), br=A(v), tl=A(l+u), tr=A(r+v);
      const double low=std::min(bl,br)-std::max(tl,tr);
      const double high=std::max(bl,br)-std::min(tl,tr);
      lower = paired(u/r,l,r) + low*(low<0?r:l);
      upper = paired(v/l,r,l) + high*(high>0?r:l);
      scale = r*(3*(rl+P(l,l*(u/r)))+bl+br+tl+tr);
    } else {
      // a(N) decreases. Bound the increasing factor N/(N+b)
      // separately from the decreasing P(N+b).
      const double u=right.lo, v=left.hi;
      const double pl=l/(l+b_)*P(r,b_), pr=r/(r+b_)*P(l,b_);
      const double high = r*psi_increment(l+b_,v);
      lower = rr-pr-high;
      upper = rl-pl-l*psi_increment(r+b_,u);
      scale = rl+pr+high;
      if (b_ > r && b_ > v) {
        // N S_N - a S_a. Bound the difference of the two average
        // trigammas using 1/z^2 < -psi''(z) < 1/z^2 + 2/z^3.
        const double small = (u/(r+b_+v))*(l/(r+b_+v))/2;
        const double large = (v/b_)*(r/b_)*(.5+1/b_);
        const double low = (l-v)*(l<v ? large : small);
        const double top = (r-u)*(r>u ? large : small);
        const auto A = [&](double a){
          return a*mean([&](double x){ return psi_increment(a,x); });
        };
        const double au=A(u), av=A(v);
        lower = std::max(lower,rr-av-pr+low);
        upper = std::min(upper,rl-au-pl+top);
        scale += av+std::abs(low)+std::abs(top);
      }
    }
    const double margin = 256*eps*scale;
    return lower>margin ? 1 : upper < -margin ? -1 : 0;
  }

  // Compare H(n) and H(n-1) without subtracting their rounded heights.
  // First change the size at the old alpha, then integrate the new alpha
  // score to its zero. The trapezoid error uses a bound on |score''|.
  int adjacent(const Slice& left, const Slice& right) {
    const double n=right.n, t=n+b_-1, u=right.lo, v=left.hi;
    const double gap=v-u;
    if (!(gap>0)) return 0;
    const double gain = mean([&](double x){
      return std::log1p((x/(n-x))*((b_-1)/t));
    });
    const double loss = std::log1p(v/t);
    const double change = (left.hi-left.lo)/(t+left.lo);
    const double error = gap*gap*gap/6*(mu_/(u*u*u) + n/libm::pow(u+b_,3))
                       + 128*eps*(gain+loss);
    const double lower = gain-loss + std::max(0.,left.lo-right.hi)/(2*(t+v));
    const double upper = gain-loss + change + gap/(2*(t+left.lo));
    return lower>error ? 1 : upper < -error ? -1 : 0;
  }

  SizePoint point(const Slice& s) {
    const double a=free_a_?s.middle():a_, b=free_a_?b_:s.middle();
    const double ll=x_.size()*mean([&](double x){
      return distributions::dbbinom(x,s.n,a,b,true);
    });
    return {s.n,a,b,ll};
  }
  bool record(const Slice& s) {
    const auto p=point(s);
    if (!std::isfinite(p.loglik)) return false;
    peaks.push_back(p);
    if (p.loglik>best.loglik) { runner=best.loglik; best=p; }
    else runner=std::max(runner,p.loglik);
    return true;
  }

  // Visit consecutive runs of increasing/decreasing edges in order.
  // An unclassified edge keeps both endpoints eligible.
  bool scan(const Slice& left, const Slice& right) {
    if (--intervals_ < 0) return false;
    int sign=direction(left,right);
    if (!sign && right.n-left.n>1) {
      Slice mid;
      return bracket(left.n+std::floor((right.n-left.n)/2),mid) &&
             scan(left,mid) && scan(mid,right);
    }
    if (!sign && free_a_) sign=adjacent(left,right);
    if (previous_>=0 && sign<=0 && !record(left)) return false;
    previous_=sign;
    return true;
  }

 public:
  SizePoint best;
  double runner=-INFINITY, prob=NAN, face=-INFINITY;
  std::vector<SizePoint> peaks;

  SizeProfile(ispan x, double a, double b, double tol, int maxit)
      : x_(x), a_(a), b_(b), tol_(tol), free_a_(std::isnan(a)), maxit_(maxit),
        cells_(enumeration_budget(maxit)), intervals_(certificate_budget(maxit)) {}

  bool run() {
    mu_=mean([&](double x){ top_=std::max(top_,x); return x; });
    pairs_=mean([](double x){ return x*(x-1); });
    positive_=mean([](double x){ return x>0 ? 1. : 0.; });
    if (!(mu_>0 && mu_<top_ && positive_>0)) return false;
    if (!free_a_) {
      prob=a_/(a_+mu_);
      face=x_.size()*mean([&](double x){
        return distributions::dnbinom(x,a_,prob,true);
      });
      if (!std::isfinite(face)) return false;
    }
    Slice left, right;
    if (!bracket(top_,left)) return false;
    const double witness=free_a_ ? -INFINITY : point(left).loglik;
    const double squares=second_moment();
    double end=top_;
    int sign=0;
    for (int i=0; i<maxit_ && end<=largest; ++i) {
      if (free_a_) sign=decreasing(end)?-1:0;
      else if (std::isfinite(squares)) sign=second_order_tail(end,squares);
      else sign=tail(end);
      // Compare with NB at p=(a+b)/(N+a+b). Each count factor
      // inflates by at most 1+(a+1)/(N-M), uniformly in beta.
      if (!free_a_ && end>top_ && witness>face +
          x_.size()*mu_*std::log1p((a_+1)/(end-top_)) +
          4096*eps*(x_.size()+std::abs(face))) sign=-1;
      if (sign) break;
      end*=2;
    }
    if (!sign) return false;
    right=left;
    if (top_<end && !(bracket(end,right) && scan(left,right))) return false;
    if (previous_>=0 && sign<0 && !record(right)) return false;
    // Keep a finite witness even for a strictly increasing profile.
    return !peaks.empty() || record(left);
  }
};

} // namespace bbinom_detail
} // namespace cppunivariate
