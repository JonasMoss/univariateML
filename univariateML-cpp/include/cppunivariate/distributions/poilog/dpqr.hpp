// Poisson counts with lognormal intensity, including sdlog=0.
#pragma once
#include "../../core/libm.hpp"
#include "mixed.hpp"

namespace cppunivariate { namespace poilog_detail {
typedef ExtendedReal Real;
inline bool valid(double m,double s) {
  return std::isfinite(m) && std::isfinite(s) && s>=0;
}

// Solve w + log(w) = b without exponentiating b when b is large.
inline Real omega(Real b) {
  if (b < -40) return std::exp(b);
  Real w=b>1 ? b-std::log(b) : std::exp(b);
  for (int i=0; i<16; ++i) {
    const Real diff=(w-b+std::log(w))*(w/(w+1));
    if (std::abs(diff)<1e-19*w) break;
    w-=diff;
  }
  return w;
}

struct Posterior {
  mixed_count::Joint peak;
  gig_detail::Factor rate;
  Real sd;

  // Relative log-density drop at t from the mode is precisely
  // t^2/(2 sd^2) + exp(mode) * (exp(t)-1-t).
  template<class Add> void visit(bool left, Add add) const {
    constexpr std::array<double,8> nodes{{.09501250983763744,.2816035507792589,
      .4580167776572274,.6178762444026438,.755404408355003,.8656312023878317,
      .9445750230732326,.9894009349916499}};
    constexpr std::array<double,8> weights{{.1894506104550685,.1826034150449236,
      .16915651939500254,.14959598881657673,.12462897125553387,.09515851168249278,
      .06225352393864789,.027152459411754095}};
    const auto loss=[&](Real d){
      const Real z=d/sd;
      return (z/2)*z+rate.loss(left ? -d : d);
    };
    Real step=std::min({sd,Real(1),std::exp(-rate.log_value/2)}), a=0;
    for (int i=0; i<4096 && step>0; ++i) {
      const Real h=step/2, m=a+h;
      for (int j=0; j<8; ++j) {
        const Real t=h*nodes[j];
        for (Real d : {m-t,m+t}) add(d,h*weights[j]*std::exp(-loss(d)));
      }
      a+=step;
      if (loss(a)>=58) break;
      // On the right a broad flat part can end in an exponential wall.
      step*=2;
      if (!left && rate.log_value+a+step>-10) step=std::min(Real(1),step);
    }
  }
  Real normalizer() const {
    Real sum=0;
    for (bool left : {true,false}) visit(left,[&](Real,Real w){ sum+=w; });
    return sum;
  }
};

struct Normal {
  Real mu, sd;
  Real mode() const {return mu;}
  Real loss(Real d) const {const Real z=d/sd; return (z/2)*z;}
  Real normalizer() const {return sd*std::sqrt(2*std::acos(Real(-1)));}
  Real area(Real d, bool) const {return sd*std::exp(special::normal_log_mills(d/sd));}
  Posterior posterior(Real n) const {
    const Real ls=2*std::log(sd), v=(n*sd)*sd;
    const Real base=n>0 ? std::log(n) : 0;
    const Real offset=mu-base;
    Real dx,dy;
    if (n>0 && v>4*(1+std::abs(offset))) {
      // In a very sharp Poisson peak even log(w)-log(v) can lose
      // every digit. Solve v*expm1(dy)+dy = offset directly.
      dy=offset/(v+1);
      for (int i=0; i<6 && std::isfinite(v); ++i)
        dy-=((v*std::expm1(dy)-offset)+dy)/(v*std::exp(dy)+1);
      dx=dy-offset;
    } else {
      const Real w=omega(mu+ls+v);
      dx=v-w;
      dy=w>1 ? std::log(w)-ls-base : offset+dx;
      if (n>0 && std::abs(offset)<1 && std::abs(dx)<.5) {
        dx=-v*std::expm1(dy);
        dy=offset+dx;
      }
    }
    return {{dx,dy},gig_detail::Factor(base+dy),sd};
  }
};
} // namespace poilog_detail

namespace distributions {
inline double dpoilog(double x, double meanlog, double sdlog, bool log) {
  if (!poilog_detail::valid(meanlog,sdlog) || std::isnan(x)) return special::kNaN;
  if (x<0 || !std::isfinite(x) || std::floor(x)!=x) return log ? special::kNegInf : 0;
  if (sdlog==0) {
    const double r=std::exp(meanlog);
    if (std::isnormal(r)) return dpois(x,r,log);
    // A subnormal rate can lose precision in its logarithm. Beyond
    // overflow the log mass can still be finite at very large counts.
    const double lp=x==0 ? -r : std::isfinite(r) ? x*meanlog-libm::lgamma(x+1)
        : mixed_count::Joint{0,meanlog-std::log(ExtendedReal(x))}.log_pois(x);
    return log ? lp : std::exp(lp);
  }
  const auto lp=mixed_count::log_mass(x,poilog_detail::Normal{meanlog,sdlog});
  return log ? lp : std::exp(lp);
}

inline double ppoilog(double q, double meanlog, double sdlog, bool lower_tail, bool log_p) {
  if (!poilog_detail::valid(meanlog,sdlog)) return special::kNaN;
  if (sdlog==0) {
    const double r=std::exp(meanlog);
    if (std::isnormal(r)) return ppois(q,r,lower_tail,log_p);
    if (std::isnan(q)) return special::kNaN;
    if (q<0 || std::isinf(q))
      return special::tail_probability(special::tails_from_log(-INFINITY,q<0),lower_tail,log_p);
    // In either extreme the first term gives the small log tail
    // within binary64 rounding. For r overflowing, the multiplier
    // is at most 1/(1-q/r), negligible beside the log deviance.
    const double k=std::isinf(r) ? std::floor(q) : std::floor(q)+1;
    return special::tail_probability(special::tails_from_log(
        dpoilog(k,meanlog,0,true),std::isinf(r)),lower_tail,log_p);
  }
  return special::tail_probability(mixed_count::tails(q,poilog_detail::Normal{meanlog,sdlog}),lower_tail,log_p);
}

inline double qpoilog(double p, double meanlog, double sdlog, bool lower_tail, bool log_p) {
  if (!poilog_detail::valid(meanlog,sdlog)) return special::kNaN;
  const poilog_detail::Normal prior{meanlog,sdlog};
  if (sdlog==0 && std::isnormal(std::exp(meanlog))) return qpois(p,std::exp(meanlog),lower_tail,log_p);
  const bool small_lower=meanlog>0;
  return special::discrete_quantile(special::discrete_log_tails(p,lower_tail,log_p),
      0.,special::kPosInf,[&](double q){
        return sdlog==0 ? special::tails_from_log(ppoilog(q,meanlog,sdlog,small_lower,true),small_lower)
                        : mixed_count::tails(q,prior);
      },p,lower_tail,log_p);
}

template<typename Rng>
inline double rpoilog(Rng& rng, double meanlog, double sdlog) {
  if (!poilog_detail::valid(meanlog,sdlog)) return special::kNaN;
  return rng.rpois(std::exp(sdlog==0 ? meanlog : meanlog+sdlog*rng.rnorm()));
}
} } // namespace cppunivariate::distributions
