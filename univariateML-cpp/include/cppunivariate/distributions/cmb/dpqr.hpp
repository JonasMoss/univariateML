// Conway--Maxwell--binomial d/p/q/r: a table of all weights at small sizes,
// sums outward from the peaks at large ones.
#pragma once
#include "../binom/dpqr.hpp"
#include "../../special/constants.hpp"
#include "../../special/count_tails.hpp"
#include "../../special/special.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>
namespace cppunivariate {
namespace cmb_detail {
inline bool valid(double size,double prob,double nu) {
  return std::isfinite(size) && size>=0 && size<=1e7 && size==std::floor(size) &&
    std::isfinite(prob) && prob>=0 && prob<=1 && std::isfinite(nu);
}
// nu=0 is a finite geometric series. Reflect positive log odds so every
// exponential has a nonpositive argument; eta=0 is the uniform limit.
inline double geometric_logmass(double x,double size,double eta) {
  if(x<0 || x>size || x!=std::floor(x)) return special::kNegInf;
  if(eta==0) return -std::log1p(size);
  if(eta>0) {x=size-x;eta=-eta;}
  return x*eta+special::log1mexp(eta)-special::log1mexp((size+1)*eta);
}
inline special::LogTails geometric_tails(double q,double size,double eta) {
  if(q<0) return special::tails_from_log(special::kNegInf,true);
  if(q>=size) return special::tails_from_log(special::kNegInf,false);
  q=std::floor(q);
  if(eta>0) {
    const auto t=geometric_tails(size-q-1,size,-eta);
    return {t.upper,t.lower,t.valid};
  }
  const double z=eta==0 ? std::log1p(size) : special::log1mexp((size+1)*eta);
  const double lo=eta==0 ? std::log1p(q)-z : special::log1mexp((q+1)*eta)-z;
  const double up=eta==0 ? std::log(size-q)-z : (q+1)*eta+special::log1mexp((size-q)*eta)-z;
  return lo<up ? special::tails_from_log(lo,true) : special::tails_from_log(up,false);
}
inline double logchoose(int N,int k) {return special::count_tails::log_choose(N,k);}
// The log weight eta*k+nu*log choose(N,k), less `offset`. For nu>0 the weight
// is choose(N,k)p^k(1-p)^(N-k) to the power nu, with logit(p)=eta/nu, so its
// size-N terms cancel exactly in a binomial deviance. Otherwise the offset is
// the weight at the better end, from which both parts fall together.
struct Weights {
  double N,eta,nu,offset,p=0,q=0,centre=0;
  bool tilted,flipped;
  special::count_tails::Corrections fixed;
  Weights(double size,double e,double v) : N(size),eta(e),nu(v),offset(0),
      tilted(v>0 && std::abs(e/v)<=30),flipped(e>0) {
    fixed.factorial(N,1);
    if(tilted) {
      const double t=eta/nu;
      p=1/(1+std::exp(-t));q=1/(1+std::exp(t));centre=0.5*N*std::tanh(0.5*t);
      offset=nu*N*special::softplus(t);
    } else if(flipped) offset=N*eta;
  }
  // Also returns log choose(N,k), which shares its corrections.
  double at(double k,double &choose) const {
    auto all=fixed;
    all.factorial(k,-1);all.factorial(N-k,-1);
    const double corrections=all.value();
    choose=special::count_tails::choose_entropy(N,k)+corrections;
    if(!tilted) return -std::abs(eta)*(flipped ? N-k : k)+nu*choose;
    const double d=(k-0.5*N)-centre;
    return nu*(corrections-special::count_tails::cell_deviance(k,N,p,d)
        -special::count_tails::cell_deviance(N-k,N,q,-d));
  }
};
struct Table {
  std::vector<double> h,lp,lc,uc;
  double logZ=0, mean=0, mh=0, vx=0, vh=0, cov=0;
  // lp[k]=weights.at(k)-shift, and logZ=weights.offset+shift.
  Weights weights;
  double shift=0;
  Table(int N,double eta,double nu) : h(static_cast<std::size_t>(N)+1),lp(h.size()),weights(N,eta,nu) {
    double peak=special::kNegInf;
    for (int k=0;k<=N;++k) {
      lp[k]=weights.at(k,h[k]);
      peak=std::max(peak,lp[k]);
    }
    if (nu>1e4) peak+=step_out(N,eta,nu);
    else for (double &value : lp) value-=peak;
    double rest=0; bool skipped=false;
    for (int k=0;k<=N;++k) {
      if (!skipped && lp[k]==0) { skipped=true; continue; }
      rest+=std::exp(lp[k]);
    }
    const double logz=std::log1p(rest);
    shift=peak+logz;logZ=weights.offset+shift;
    for (int k=0;k<=N;++k) {
      lp[k]=lp[k]-logz;
      const double w=std::exp(lp[k]); mean+=w*k; mh+=w*h[k];
    }
    for (int k=0;k<=N;++k) {
      const double w=std::exp(lp[k]),dx=k-mean,dh=h[k]-mh;
      vx+=w*dx*dx; vh+=w*dh*dh; cov+=w*dx*dh;
    }
    cumulative();
  }
  // A large nu multiplies the rounding of each weight. Refill the table from
  // its largest entry by log ratios, whose errors are relative to the ratios.
  // Returns how far the true peak lies above that entry.
  double step_out(int N,double eta,double nu) {
    const int top=static_cast<int>(std::max_element(lp.begin(),lp.end())-lp.begin());
    const auto step=[&](int k) {  // log weight(k+1)/weight(k)
      return eta+nu*special::log_positive_ratio(static_cast<double>(N)-k,k+1.0);
    };
    for (int direction : {1,-1}) {
      double sum=0,lost=0;
      lp[top]=0;
      for (int k=top;direction>0 ? k<N : k>0;k+=direction) {
        const double term=(direction>0 ? step(k) : -step(k-1))-lost,next=sum+term;
        lost=(next-sum)-term;sum=next;lp[k+direction]=sum;
      }
    }
    const double above=*std::max_element(lp.begin(),lp.end());
    for (double &value : lp) value-=above;
    return above;
  }
  static double logadd(double a,double b) {
    if (a==special::kNegInf) return b;
    if (b==special::kNegInf) return a;
    return std::max(a,b)+std::log1p(std::exp(-std::abs(a-b)));
  }
  void cumulative() {
    lc.resize(lp.size()); uc.resize(lp.size());
    // Do not turn a failed normalization into finite cumulative probabilities.
    for (double value : lp) {
      if (!(value<=0)) {
        std::fill(lc.begin(),lc.end(),special::kNaN);
        std::fill(uc.begin(),uc.end(),special::kNaN);
        return;
      }
    }
    double below=special::kNegInf,above=special::kNegInf;
    for (std::size_t k=0;k<lp.size();++k) {
      below=logadd(below,lp[k]); lc[k]=std::min(0.0,below);
      const std::size_t j=lp.size()-1-k;
      uc[j]=std::min(0.0,above); above=logadd(above,lp[j]);
    }
  }
  double density(double x,bool log) const {
    const double v=(x<0 || x>=lp.size() || x!=std::floor(x)) ? special::kNegInf : lp[static_cast<std::size_t>(x)];
    return log ? v : std::exp(v);
  }
  double cdf(double q,bool lower,bool log) const {
    const double k=std::floor(q),N=static_cast<double>(lp.size()-1);
    if (k<0 || k>=N) {
      const bool one=lower ? k>=N : k<0;
      return log ? (one ? 0 : special::kNegInf) : (one ? 1 : 0);
    }
    const std::size_t j=static_cast<std::size_t>(k);
    const double own=lower ? lc[j] : uc[j],other=lower ? uc[j] : lc[j];
    const double v=own<other ? own : special::log1mexp(other);
    return log ? v : std::exp(v);
  }
  double quantile(double p,bool lower,bool log,bool fuzz=true) const {
    if (std::isnan(p) || (log ? p>0 : p<0 || p>1)) return special::kNaN;
    if (p==(log ? special::kNegInf : 0)) return lower ? 0 : lp.size()-1;
    if (p==(log ? 0 : 1)) return lower ? lp.size()-1 : 0;
    int a=-1,b=static_cast<int>(lp.size()-1);
    while (b-a>1) {
      const int mid=a+(b-a)/2;
      const double f=cdf(mid,lower,log);
    if (std::isnan(f)) return std::numeric_limits<double>::quiet_NaN();
      if (special::discrete_reached(f,p,lower,log,fuzz)==1) b=mid; else a=mid;
    }
    return b;
  }
};
// Beyond this size d/p/q sum outward from the peaks, below it they fill a table.
constexpr double kTableSize=1000;
typedef special::compensated_log::Number Number;
// Weights exp(eta*k)*choose(N,k)^nu from one cell up or down, relative to that
// cell: a law for special::count_tails. At distance t from the cell x, y=N-x,
//   log weight = t*(eta+nu*log(y/x)) + nu*(bend(x,t)+bend(y,-t)),
// see factorial_bend. The first factor is formed in two words. Where the weights
// fall, the terms agree in sign up to the drift of the first cell.
struct SideLaw {
  double N,nu,base,other,sign,skip,last,slope=0;
  Number eta;
  // cells x+sign*(skip+s), 0<=s<=reach-skip
  SideLaw(double size,Number e,double v,double x,int direction,double reach,double first)
      : N(size),nu(v),base(x),other(size-x),sign(direction),skip(first),last(reach-first),eta(e) {
    slope=up(other==0 ? 1 : other,base==0 ? 1 : base);
  }
  // eta+nu*log(a/b)
  double up(double a,double b) const {
    namespace two=special::compensated_log;
    if(std::abs(nu)>1e6) {
      const Number v=two::add(eta,two::multiply(two::add(two::logarithm(a),two::negative(two::logarithm(b))),{nu,0}));
      return v.high+v.low;
    }
    const auto ratio=special::two_word::log(special::two_word::divide({a,0},{b,0}));
    const Number v=two::add(eta,two::multiply({ratio.high,ratio.low},{nu,0}));
    return v.high+v.low;
  }
  // log of weight(s+1)/weight(s)
  double rate(double s) const {
    const double t=skip+s;
    if(std::abs(nu)>1e4) return sign>0 ? up(other-t,base+t+1) : -up(other+t+1,base-t);
    const auto part=[](double z,double d) {return z==0 ? std::log(d) : std::log1p(d/z);};
    return sign>0 ? slope+nu*(part(other,-t)-part(base,t+1)) : -slope+nu*(part(base,-t)-part(other,t+1));
  }
  double log_mass(double s) const {
    const double t=skip+s;
    if(std::abs(nu)>1e4 && t<=64) {
      // A few steps cover a peak this sharp, and may cancel to a tie there.
      double sum=0;
      for(double j=0;j<t;++j) sum+=rate(j-skip);
      return sum;
    }
    return sign*t*slope+nu*(special::count_tails::factorial_bend(base,sign*t)
                            +special::count_tails::factorial_bend(other,-sign*t));
  }
  double step(double s) const {return std::exp(rate(s));}
  double scale(double s) const {
    const double t=sign*(skip+s),x=std::max(0.,base+t)+1,y=std::max(0.,other-t)+1;
    return special::count_tails::smooth_scale(s<last ? rate(s) : 0,nu*(1/x+1/y),std::min(x,y));
  }
  // For nu>0 the ratios fall. For nu<0 they rise, but every sum below stops
  // before they pass one.
  double remainder(double s) const {
    const double cells=last-s;
    if(nu<0 || !(cells>0)) return cells;
    const double r=rate(s);
    return r<0 ? std::min(cells,1/std::expm1(-r)) : r==0 ? cells : special::kPosInf;
  }
  bool closes(double) const {return false;}
  bool moves() const {return false;}
  void move(double) {}
  double log_closed(double) const {return special::kNaN;}
};
// The law without a table. For nu>0 the weights are log-concave with one peak,
// for nu<0 log-convex with a peak at each end and a valley between them. `turn`
// is the peak or the last cell of the valley's left side. Sums run away from the
// peaks, so geometric or counting bounds close them, and log_tail replaces long
// smooth stretches by quadrature. The cost hardly depends on the size.
struct Peaks {
  double N,nu,turn;
  Number eta;
  Peaks(double size,double p,double v) : N(size),nu(v) {
    namespace two=special::compensated_log;
    if(std::abs(nu)>1e6) eta=two::add(two::logarithm(p),two::negative(two::logarithm(two::sum(1,-p))));
    else {
      const auto odds=special::two_word::log_odds(p,true,false);
      eta={odds.high,odds.low};
    }
    turn=std::min(N,std::floor((N+1)/(1+std::exp(-eta.high/nu))));
    if(nu>0) {
      if(turn<N && side(turn,1,1,0).rate(0)>0) ++turn;
      else if(turn>0 && side(turn,-1,1,0).rate(0)>0) --turn;
    }
  }
  SideLaw side(double x,int direction,double reach,double skip) const {
    return SideLaw(N,eta,nu,x,direction,reach,skip);
  }
  // Log weight relative to the highest peak.
  double weight(double x) const {
    if(nu>0) return side(turn,x>turn ? 1 : -1,std::abs(x-turn),0).log_mass(std::abs(x-turn));
    const double tilt=N*eta.high;
    return x<=turn ? std::min(0.,-tilt)+side(0,1,x,0).log_mass(x)
                   : std::min(0.,tilt)+side(N,-1,N-x,0).log_mass(N-x);
  }
  double log_sum(double lo,double hi) const {
    using special::count_tails::log_tail;
    if(lo>hi) return special::kNegInf;
    if(nu>0) {
      const double from=std::max(lo,std::min(hi,turn));
      const double above=log_tail(side(from,1,hi-from,0));
      const double below=from>lo ? log_tail(side(from,-1,from-lo,1)) : special::kNegInf;
      return weight(from)+special::log_sum_exp(above,below);
    }
    const double left=std::min(hi,turn),right=std::max(lo,turn+1);
    return special::log_sum_exp(lo<=left ? weight(lo)+log_tail(side(lo,1,left-lo,0)) : special::kNegInf,
                                right<=hi ? weight(hi)+log_tail(side(hi,-1,hi-right,0)) : special::kNegInf);
  }
  double log_mass(double x) const {
    if(x<0 || x>N || x!=std::floor(x)) return special::kNegInf;
    return std::min(0.,weight(x)-log_sum(0,N));
  }
  special::LogTails tails(double q) const {return tails(q,log_sum(0,N));}
  special::LogTails tails(double q,double all) const {
    if(q<0) return special::tails_from_log(special::kNegInf,true);
    if(q>=N) return special::tails_from_log(special::kNegInf,false);
    q=std::floor(q);
    // Start from the side that looks lighter; one over a half needs the other.
    const bool lower=q<(nu>0 ? turn : 0.5*N);
    const double first=(lower ? log_sum(0,q) : log_sum(q+1,N))-all;
    if(first<=-0.69314718055994530942) return special::tails_from_log(first,lower);
    return special::tails_from_log((lower ? log_sum(q+1,N) : log_sum(0,q))-all,!lower);
  }
  double quantile(double p,bool lower,bool log,bool fuzz) const {
    const double all=log_sum(0,N);
    return special::count_tails::newton_quantile(0,N,nu>0 ? turn : std::floor(N/2),p,lower,log,fuzz,false,
      [&](double x) {return tails(x,all);},[&](double x) {return weight(x)-all;});
  }
};
inline Table table(int N,double p,double nu) {
  if (p>0 && p<1) return Table(N,std::log(p)-std::log1p(-p),nu);
  Table t(N,0,0);
  for (int k=0;k<=N;++k) t.lp[k]=((p==0 && k==0) || (p==1 && k==N)) ? 0 : special::kNegInf;
  t.cumulative();
  return t;
}
}
namespace distributions {
inline double dcmb(double x,double size,double prob,double nu,bool log=false) {
  if (!cmb_detail::valid(size,prob,nu) || std::isnan(x)) return special::kNaN;
  if(size==0 || prob==0 || prob==1) {
    const double v=x==(prob==1?size:0)?0:special::kNegInf;
    return log?v:std::exp(v);
  }
  if(nu==0 && prob>0 && prob<1) {
    const double v=cmb_detail::geometric_logmass(x,size,std::log(prob)-std::log1p(-prob));
    return log?v:std::exp(v);
  }
  if(nu==1 || size==1) return dbinom(x,size,prob,log);
  if(size>cmb_detail::kTableSize) {
    const double v=cmb_detail::Peaks(size,prob,nu).log_mass(x);
    return log?v:std::exp(v);
  }
  return cmb_detail::table(static_cast<int>(size),prob,nu).density(x,log);
}
inline double pcmb(double q,double size,double prob,double nu,bool lower_tail=true,bool log_p=false) {
  if (!cmb_detail::valid(size,prob,nu) || std::isnan(q)) return special::kNaN;
  if(size==0 || prob==0 || prob==1) {
    const bool one=lower_tail ? q>=(prob==1?size:0) : q<(prob==1?size:0);
    return log_p?(one?0:special::kNegInf):(one?1:0);
  }
  if(nu==0 && prob>0 && prob<1)
    return special::tail_probability(cmb_detail::geometric_tails(q,size,std::log(prob)-std::log1p(-prob)),lower_tail,log_p);
  if(nu==1 || size==1) return pbinom(q,size,prob,lower_tail,log_p);
  if(size>cmb_detail::kTableSize)
    return special::tail_probability(cmb_detail::Peaks(size,prob,nu).tails(q),lower_tail,log_p);
  return cmb_detail::table(static_cast<int>(size),prob,nu).cdf(q,lower_tail,log_p);
}
inline double cmb_sampling_quantile(double p,double size,double prob,double nu,bool lower_tail=true,bool log_p=false,bool fuzz=false) {
  if (!cmb_detail::valid(size,prob,nu)) return special::kNaN;
  if(size==0 || prob==0 || prob==1 || nu==1 || size==1) {
    if(fuzz) return qbinom(p,size,prob,lower_tail,log_p);
    return special::discrete_quantile(special::discrete_log_tails(p,lower_tail,log_p),0,size,
        [=](double q){return binom_tails(q,size,prob);},p,lower_tail,log_p,false);
  }
  if(nu==0) {
    const double eta=std::log(prob)-std::log1p(-prob);
    return special::discrete_quantile(special::discrete_log_tails(p,lower_tail,log_p),0,size,
        [=](double q){return cmb_detail::geometric_tails(q,size,eta);},p,lower_tail,log_p,fuzz);
  }
  if(size>cmb_detail::kTableSize) return cmb_detail::Peaks(size,prob,nu).quantile(p,lower_tail,log_p,fuzz);
  return cmb_detail::table(static_cast<int>(size),prob,nu).quantile(p,lower_tail,log_p,fuzz);
}
inline double qcmb(double p,double size,double prob,double nu,bool lower_tail=true,bool log_p=false) {
  if(!cmb_detail::valid(size,prob,nu)) return special::kNaN;
  return cmb_sampling_quantile(p,size,prob,nu,lower_tail,log_p,true);
}
template <typename Rng>
inline double rcmb(Rng &rng,double size,double prob,double nu) {
  if (!cmb_detail::valid(size,prob,nu)) return special::kNaN;
  if (size==0 || prob==0) return 0;
  if (prob==1) return size;
  return cmb_sampling_quantile(rng.runif(0,1),size,prob,nu);
}
}
}
