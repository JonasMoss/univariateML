#pragma once
#include "../../core/libm.hpp"
#include "../nig/dpqr.hpp"

namespace cppunivariate { namespace distributions {
namespace hyperbolic_detail {

// gamma^2 = alpha^2 - beta^2, C^2 = delta*gamma, rho = beta/alpha.
// For h = asinh((x-mu)/delta) - atanh(rho), set s = 2*C*sinh(h/2).
// The NIG geometry gives the same exponent penalty E = s^2/2 here.
// With r = |s|, q = hypot(C,r/2), the Jacobian in units alpha/gamma^2
// is (1 + sign(s)*rho)*r + H(r), H = C^4/(q*(q+r/2)^2).
// Both pieces are positive even in the asymmetric Laplace limit.
struct Shape {
  nig_detail::Shape geometry;
  nig_detail::Scaled factor; // F = C^2 * exp(C^2) * K_1(C^2)
  double C, rho, half_inverse; // 1/(2F)

  Shape(double alpha,double beta,double delta)
      : geometry(alpha,beta,delta) {
    const double m=geometry.d*geometry.gamma.high;
    const int e=geometry.alpha_exponent+geometry.delta_exponent, odd=e&1;
    factor=nig_detail::bessel_factor(m,e);
    C=std::scalbn(std::sqrt(odd ? 2*m : m),(e-odd)/2);
    rho=beta/alpha;
    half_inverse=std::scalbn(.5/factor.m,-factor.e);
  }

  double ray(int direction) const {
    // Form 1 +/- rho before division to retain the shorter tail.
    return (geometry.a+direction*geometry.b)/geometry.a*half_inverse;
  }

  // H/C, the acceptance probability for a normal proposal.
  double acceptance(double r) const {
    if (r==0) return 1;
    const double q=std::hypot(C,.5*r), t=C/(q+.5*r);
    return (C/q)*t*t;
  }

  // The outward tail is exp(-E)*(ray + correction). Integrate the H
  // term in w = C^2 exp(-|h|), so -dw = H(r) dr. At fixed r, set
  // y = 1-w(t)/w(r). Then E(t)-E(r) = y*(r*q + w(r)*y/2)/(1-y).
  // Scale v = y*max(1,q)*max(1,r) so its effective range stays bounded.
  double correction(double r) const {
    const double q=std::hypot(C,.5*r);
    const double a=std::max(1.,q), b=std::max(1.,r), t=C/(q+.5*r);
    const double root=(C/a)*t/b;
    const double prefactor=(C*half_inverse)*root*t;
    if (prefactor==0) return 0;
    const double linear=(r/b)*(q/a), quadratic=.5*root*root;
    const double inverse=1/a/b;
    // Stop at a further 64 nats of decay. A quartic map resolves the
    // thin layer at y=1 when C and r are both small.
    const double k=linear+64*inverse;
    const double end=128/(k+std::sqrt(k*k+256*quadratic));
    const double gap=std::max(0.,libm::fma(-end,inverse,1.));
    const auto kernel=[&](double u) {
      const double u4=u*u*u*u;
      const double v=end*(1-u4);
      const double exponent=v*(linear+quadratic*v)/(gap+(end*inverse)*u4);
      return 4*u*u*u*std::exp(-exponent);
    };
    return prefactor*end*nig_detail::integrate(kernel,0,1,1,3e-14,3e-16);
  }

  double central_correction() const {
    return C<1 ? correction(0) : .5-half_inverse;
  }

  nig_detail::Tail tail(int direction,nig_detail::Number loss) const {
    if (!std::isfinite(loss.high)) return {special::kNegInf,0,direction<0};
    const double r=std::sqrt(loss.high)*1.4142135623730950488;
    const double remainder=loss.high==0 ? central_correction() : correction(r);
    const nig_detail::Scaled outward{ray(direction)+remainder,0,loss};
    const double value=outward.value();
    if (!(value>.75)) return {outward.log(),value,direction<0};
    // The short side can be arbitrarily small compared with the long
    // one. Complement the Rayleigh part separately, without subtracting
    // the entire tail from one.
    const double opposite=ray(-direction)-ray(direction)*std::expm1(-loss.high)
        +(2*central_correction()-std::exp(-loss.high)*remainder);
    return {std::log(opposite),opposite,direction>0};
  }

  // Probability between the mode and s = direction*r near the median.
  // Integrate the symmetric part with u = t*q(t)/(r*q(r)).
  double central_mass(int direction,double r) const {
    const double q=std::hypot(C,.5*r), scale=std::max(1.,C);
    const double width=r*(q/scale), z=(C/scale)*C;
    const auto kernel=[&](double u) {
      const double y=u*width;
      const double e=y*((y/(.5*std::hypot(z,y)+.5*z))*(.5*scale));
      return std::exp(-e);
    };
    const double avg=r<1e-8 ? 1 : nig_detail::integrate(kernel,0,1,1);
    return (q*half_inverse)*r*avg-direction*(rho*half_inverse)*std::expm1(-.5*r*r);
  }

  // x = mu + delta*beta/gamma + alpha/gamma^2 * (s*q + rho*E).
  // In a long excursion towards the short tail, combine the shift
  // with the mode first and rationalize q-r/2 to keep its small part.
  double abscissa(int direction,double r,double delta,double mu) const {
    const auto& g=geometry;
    const double unit=g.a/(g.gamma.high*g.gamma.high);
    int e=0;
    const double m=std::frexp(r,&e);
    if (r>0 && r>=C) {
      const double u=C/r, v=u*(u/(std::hypot(u,.5)+.5));
      const double weight=(g.a+direction*g.b)/g.a;
      const double shift=libm::fma(weight,u*u+.5,-v*v);
      const double distance=direction*unit*m*m*shift;
      const int exponent=2*e-g.alpha_exponent;
      const double value=std::scalbn(distance,exponent);
      if (std::isfinite(value)) return mu+value;
      return 2*(.5*mu+std::scalbn(distance,exponent-1));
    }
    const auto ratio=special::compensated_log::divide(g.beta,g.gamma);
    const double mode=libm::fma(delta,ratio.high,mu)+delta*ratio.low;
    if (r==0) return mode;
    int f=0;
    const double q=std::hypot(C,.5*r), h=std::frexp(q,&f);
    const double shift=unit*m*h*(1+direction*rho*(.5*r/q));
    const int exponent=e+f-g.alpha_exponent;
    const double distance=direction*std::scalbn(shift,exponent);
    if (std::isfinite(mode) && std::isfinite(distance)) return mode+distance;
    // Either summand may overflow before cancellation. For r<C both
    // are bounded by |mu| + 2*delta*alpha/gamma, with alpha/gamma < 2^27.
    const double d=std::scalbn(delta,-32);
    const double center=libm::fma(d,ratio.high,std::scalbn(mu,-32))+d*ratio.low;
    return std::scalbn(center+direction*std::scalbn(shift,exponent-32),32);
  }
};

} // namespace hyperbolic_detail

inline double dhyperbolic(double x,double alpha,double beta,double delta,double mu,bool log) {
  if (!nig_detail::valid(alpha,beta,delta,mu) || std::isnan(x)) return special::kNaN;
  if (!std::isfinite(x)) return log ? special::kNegInf : 0;
  const hyperbolic_detail::Shape shape(alpha,beta,delta);
  const auto& g=shape.geometry;
  const auto loss=nig_detail::point(g,x,delta,mu).penalty;
  const nig_detail::Scaled density{g.gamma.high*g.gamma.high/(2*g.a*shape.factor.m),
                                    g.alpha_exponent-shape.factor.e,loss};
  return log ? density.log() : density.value();
}

inline double phyperbolic(double q,double alpha,double beta,double delta,double mu,
                          bool lower_tail,bool log_p) {
  if (!nig_detail::valid(alpha,beta,delta,mu) || std::isnan(q)) return special::kNaN;
  if (std::isinf(q)) {
    const bool zero=(q<0)==lower_tail;
    return log_p ? (zero ? special::kNegInf : 0.) : (zero ? 0. : 1.);
  }
  if (q==mu && beta==0) return log_p ? -nig_detail::log_two : .5;
  const hyperbolic_detail::Shape shape(alpha,beta,delta);
  const auto at=nig_detail::point(shape.geometry,q,delta,mu);
  return shape.tail(at.difference<0 ? -1 : 1,at.penalty).probability(lower_tail,log_p);
}

inline double qhyperbolic(double p,double alpha,double beta,double delta,double mu,
                          bool lower_tail,bool log_p) {
  if (!nig_detail::valid(alpha,beta,delta,mu)) return special::kNaN;
  const auto tails=special::quantile_log_tails(p,lower_tail,log_p);
  if (!tails.valid) return special::kNaN;
  if (tails.lower==special::kNegInf) return special::kNegInf;
  if (tails.upper==special::kNegInf) return special::kPosInf;

  const hyperbolic_detail::Shape shape(alpha,beta,delta);
  const bool left=tails.lower<=tails.upper;
  const double target=left ? tails.lower : tails.upper;
  const double probability=special::smaller_probability(p,left,lower_tail,log_p);
  const int side=left ? -1 : 1;
  const double offset=special::probability_offset(p,log_p)*(lower_tail ? 1 : -1);
  const double tilt=shape.rho*shape.half_inverse;
  const bool central=std::abs(offset)<.1 && std::abs(tilt)<.1;
  const double mass=std::abs(offset+tilt);
  const bool outward=central || probability<=shape.ray(side)+shape.central_correction();
  const int direction=central ? (offset+tilt<0 ? -1 : 1) : (outward ? side : -side);
  if (central && mass==0) return shape.abscissa(direction,0,delta,mu);

  // The residual after removing exp(-E) is decreasing in r, so each
  // outward tail is at most exp(-E). This brackets either quantile.
  double lo=0, hi=std::sqrt(-target)*1.4142135623730950488;
  const double ray=shape.ray(direction), bound=shape.C*shape.half_inverse;
  double r=hi*.5;
  if (central) r=std::min({r,mass/bound,std::sqrt(2*mass/ray)});
  for (int iter=0;iter<128;++iter) {
    const double energy=.5*r*r;
    const double slope=ray*r+bound*shape.acceptance(r);
    double residual, derivative, tolerance;
    if (central) {
      residual=shape.central_mass(direction,r)-mass;
      derivative=std::exp(-energy)*slope;
      tolerance=4e-15*mass;
    } else if (outward) {
      const double ratio=ray+shape.correction(r);
      residual=(target+energy)-std::log(ratio);
      derivative=slope/ratio;
      tolerance=4e-15*std::max(1.,-target);
    } else {
      residual=shape.tail(direction,{energy,0}).probability(left,false)-probability;
      derivative=std::exp(-energy)*slope;
      tolerance=4e-15*probability;
    }
    if (!std::isfinite(residual)) return special::kNaN;
    if (std::abs(residual)<=tolerance || hi-lo<=4e-15*r)
      return shape.abscissa(direction,r,delta,mu);
    if (residual>0) hi=r; else lo=r;
    const double next=r-residual/derivative;
    r=next>lo && next<hi ? next : lo+.5*(hi-lo);
  }
  return special::kNaN;
}

// Independent rejection sampler in s. The two Rayleigh terms have
// total unnormalized mass 2. The remaining H term is bounded by C
// times a Gaussian kernel on the entire line.
template <typename Rng>
inline double rhyperbolic(Rng& rng,double alpha,double beta,double delta,double mu) {
  if (!nig_detail::valid(alpha,beta,delta,mu)) return special::kNaN;
  const hyperbolic_detail::Shape shape(alpha,beta,delta);
  const auto& g=shape.geometry;
  const double ray_probability=1/(1+nig_detail::sqrt_half_pi*shape.C);
  for (int iter=0;iter<1000;++iter) {
    if (rng.runif(0.,1.)<ray_probability) {
      const double r=std::sqrt(-2*std::log1p(-rng.runif(0.,1.)));
      const bool short_side=rng.runif(0.,1.)<(g.a-std::abs(g.b))/(2*g.a);
      const int direction=short_side==(beta>0) ? -1 : 1;
      return shape.abscissa(direction,r,delta,mu);
    }
    const double s=rng.rnorm(), r=std::abs(s);
    if (rng.runif(0.,1.)<shape.acceptance(r))
      return shape.abscissa(s<0 ? -1 : 1,r,delta,mu);
  }
  return special::kNaN;
}

} } // namespace cppunivariate::distributions
