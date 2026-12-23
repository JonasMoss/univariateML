#include "test_support.hpp"
#include "cppunivariate/distributions/dnorm/mle.hpp"
#include "cppunivariate/distributions/dnorm/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <cmath>
#include <limits>
#include <vector>
TEST_CASE("dnorm: golden and independent score") {
  const auto g=mltest::load_distribution_golden("dnorm");
  const auto r=cppunivariate::dnorm_mle({g.data.data(),g.data.size()});
  REQUIRE(r.status==cppunivariate::DnormStatus::Ok);
  CHECK(r.mean==doctest::Approx(g.estimates.at("mean")).epsilon(mltest::kGolden_dnorm).scale(0));
  CHECK(r.sd==doctest::Approx(g.estimates.at("sd")).epsilon(mltest::kGolden_dnorm).scale(0));
  CHECK(r.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_dnorm).scale(0));
  const double h=1e-5;
  double ga=0,gb=0;
  for (double x:g.data) {
    ga+=(cppunivariate::distributions::ddnorm(x,r.mean+h,r.sd,true)-cppunivariate::distributions::ddnorm(x,r.mean-h,r.sd,true))/(2*h);
    gb+=(cppunivariate::distributions::ddnorm(x,r.mean,r.sd+h,true)-cppunivariate::distributions::ddnorm(x,r.mean,r.sd-h,true))/(2*h);
  }
  CHECK(std::hypot(ga,gb)<1e-3);
}
TEST_CASE("dnorm: statuses, held subsets and tails") {
  const double nan=std::numeric_limits<double>::quiet_NaN();
  const std::vector<double> constant{3,3,3}, adjacent{3,3,4}, ordinary{0,1,2,4,8}, invalid{0,1.5};
  CHECK(cppunivariate::dnorm_mle({constant.data(),constant.size()}).status==cppunivariate::DnormStatus::PointMass);
  CHECK(cppunivariate::dnorm_mle({adjacent.data(),adjacent.size()}).status==cppunivariate::DnormStatus::TwoPointLimit);
  CHECK(cppunivariate::dnorm_mle({invalid.data(),invalid.size()}).status==cppunivariate::DnormStatus::InvalidData);
  CHECK(cppunivariate::dnorm_mle({ordinary.data(),ordinary.size()},-1).status==cppunivariate::DnormStatus::InvalidControl);
  CHECK(cppunivariate::dnorm_mle({ordinary.data(),ordinary.size()},1e-8,400,1,nan).status==cppunivariate::DnormStatus::Ok);
  CHECK(cppunivariate::dnorm_mle({ordinary.data(),ordinary.size()},1e-8,400,nan,1).status==cppunivariate::DnormStatus::Ok);
  const auto fixed=cppunivariate::dnorm_mle({constant.data(),constant.size()},1e-8,400,2,1);
  CHECK(fixed.status==cppunivariate::DnormStatus::Ok);
  CHECK(fixed.iterations==0);
  CHECK(std::isfinite(cppunivariate::distributions::ddnorm(1000,2,1,true)));
  CHECK(cppunivariate::distributions::pdnorm(1.5,2,1)==cppunivariate::distributions::pdnorm(1,2,1));
  cppunivariate::distributions::StdRng<> rng(19);
  const double z=cppunivariate::distributions::rdnorm(rng,2,1);
  CHECK(z==std::floor(z));
}
TEST_CASE("dnorm: held mean collapse and quantile inequalities") {
  const double nan=std::numeric_limits<double>::quiet_NaN();
  const std::vector<double> x{3,4},constant{3,3};
  CHECK(cppunivariate::dnorm_mle({x.data(),x.size()},1e-9,200,4,nan).status==cppunivariate::DnormStatus::ScaleLimit);
  CHECK(cppunivariate::dnorm_mle({constant.data(),constant.size()},1e-9,200,2,nan).status==cppunivariate::DnormStatus::Ok);
  CHECK(cppunivariate::dnorm_mle({constant.data(),constant.size()},1e-9,200,nan,1).mean==doctest::Approx(3.5));
  CHECK(cppunivariate::dnorm_mle({x.data(),x.size()},1e-9,1).status==cppunivariate::DnormStatus::TwoPointLimit);
  CHECK(std::isfinite(cppunivariate::distributions::ddnorm(0,0,1e300,true)));
  CHECK(cppunivariate::distributions::ddnorm(1e300,0,1e100,true)==-std::numeric_limits<double>::infinity());
  for (double p:std::vector<double>{1e-12,0.1,0.5,0.9}) {
    const double q=cppunivariate::distributions::qdnorm(p,-10,2);
    CHECK(cppunivariate::distributions::pdnorm(q,-10,2)>=p-1e-15);
    CHECK(cppunivariate::distributions::pdnorm(q-1,-10,2)<p);
  }
}
TEST_CASE("dnorm: broad cells use known interval width") {
  const std::vector<double> x{-1e12,-1e12,0,1e12,2e12};
  const auto r=cppunivariate::dnorm_mle({x.data(),x.size()});
  REQUIRE(r.status==cppunivariate::DnormStatus::Ok);
  CHECK(r.mean==doctest::Approx(2e11+0.5).epsilon(1e-12));
  CHECK(r.sd==doctest::Approx(std::sqrt(1.36e24)).epsilon(1e-12));
  double ll=0;
  for (double z:x) ll+=cppunivariate::special::dnorm(z+0.5,r.mean,r.sd,true);
  CHECK(r.logLik==doctest::Approx(ll).epsilon(1e-12));
  const std::vector<double> small{0,1,3};
  const auto held=cppunivariate::dnorm_mle({small.data(),small.size()},1e-9,200,1e8);
  CHECK(held.status==cppunivariate::DnormStatus::Ok);
  CHECK(std::isfinite(held.logLik));
}

// Independent high-precision oracle; see quality/truth.py.
// Extreme-tail and quantile references are independent of the C++ backend.
TEST_CASE("dnorm: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("dnorm",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::ddnorm(x, p[0], p[1], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::pdnorm(x, p[0], p[1], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qdnorm(x, p[0], p[1], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rdnorm(rng, p[0], p[1]); });
}

TEST_CASE("dnorm: extreme tails and discrete support") {
  // mpmath snippet (parameters converted from the binary64 inputs):
  // from mpmath import *; mp.dps=500
  // m=mpf(0.0); s=mpf(1.0)
  // d=lambda k:(erfc((k-m)/(s*sqrt(2)))-erfc((k+1-m)/(s*sqrt(2))))/2; S=lambda k:erfc((k+1-m)/(s*sqrt(2)))/2
  // print(log(d(mpf(1e+100)))); print(log(S(mpf(54.0))))
  // lo,hi=0,1
  // while log(S(hi))>-10000: hi*=2
  // while hi-lo>1:
  //     k=(lo+hi)//2
  //     if log(S(k))>-10000: lo=k
  //     else: hi=k
  // print(hi)
  CHECK(cppunivariate::distributions::ddnorm(1e+100, 0.0, 1.0, true) == doctest::Approx(-5e+199).epsilon(1e-10));
  CHECK(cppunivariate::distributions::pdnorm(54.0, 0.0, 1.0, false, true) == doctest::Approx(-1517.4266020241887).epsilon(1e-10));
  CHECK(cppunivariate::distributions::qdnorm(-10000, 0.0, 1.0, false, true) == 141.0);
  CHECK(cppunivariate::distributions::ddnorm(0.5, 0.0, 1.0, false) == 0);
}

TEST_CASE("dnorm: exact and rounded half probabilities") {
  // mp.dps=100; print(erfc(0)/2); print(exp(mpf(-0.6931471805599453))-mpf('.5'))
  CHECK(cppunivariate::distributions::qdnorm(0.5,0,1,true,false)==-1);
  CHECK(cppunivariate::distributions::qdnorm(-0.6931471805599453,0,1,true,true)==-1);
}

TEST_CASE("dnorm: exact and rounded half inputs stay inside the continuity band") {
  // At mean=0, sd=1, P(X<=-1) is exactly 1/2. The binary64
  // logarithm -0x1.62e42fefa39efp-1 exceeds exact log(1/2),
  // but this and its neighbours are inside the continuity band.
  const double lh=-0x1.62e42fefa39efp-1;
  CHECK(cppunivariate::distributions::pdnorm(-1,0,1)==.5);
  CHECK(cppunivariate::distributions::qdnorm(.5,0,1)==-1);
  CHECK(cppunivariate::distributions::qdnorm(lh,0,1,true,true)==-1);
  CHECK(cppunivariate::distributions::qdnorm(std::nextafter(lh,-INFINITY),0,1,true,true)==-1);
  CHECK(cppunivariate::distributions::qdnorm(lh,0,1,false,true)==-1);
  CHECK(cppunivariate::distributions::qdnorm(std::nextafter(lh,-INFINITY),0,1,false,true)==-1);
}

TEST_CASE("dnorm: structured stop payloads") {
  const std::vector<double> x{1,1};
  const auto r=cppunivariate::dnorm_mle({x.data(),x.size()});
  REQUIRE(r.stop_detail.limit_coef.size()==1);
  CHECK(r.stop_detail.limit_model==cppunivariate::StopModel::PointMass);
  CHECK(r.stop_detail.limit_coef[0]==1);
  CHECK(r.stop_detail.limit_loglik==0);
  CHECK(r.stop_detail.candidates.size()==1);
}

TEST_CASE("dnorm: translated adjacent limit retains original support") {
  const std::vector<double> x{2,2,3};
  const auto r=cppunivariate::dnorm_mle({x.data(),x.size()});
  REQUIRE(r.status==cppunivariate::DnormStatus::TwoPointLimit);
  REQUIRE(r.stop_detail.limit_coef.size()==3);
  CHECK(r.stop_detail.limit_coef[0]==2);
  CHECK(r.stop_detail.limit_coef[1]==3);
  CHECK(r.stop_detail.limit_coef[2]==doctest::Approx(1./3));
  CHECK(r.stop_detail.limit_loglik==doctest::Approx(2*std::log(2./3)+std::log(1./3)));
}

TEST_CASE("dnorm: held mean zero-scale face uses discretization cells") {
  const std::vector<double> x{2,2};
  const auto interior=cppunivariate::dnorm_mle({x.data(),x.size()},1e-9,200,2.5);
  REQUIRE(interior.status==cppunivariate::DnormStatus::ScaleLimit);
  REQUIRE(interior.stop_detail.limit_coef.size()==1);
  CHECK(interior.stop_detail.limit_coef[0]==2);
  CHECK(interior.stop_detail.limit_loglik==0);
  const auto seam=cppunivariate::dnorm_mle({x.data(),x.size()},1e-9,200,2);
  REQUIRE(seam.stop_detail.limit_coef.size()==3);
  CHECK(seam.stop_detail.limit_coef[0]==1);
  CHECK(seam.stop_detail.limit_coef[1]==2);
  CHECK(seam.stop_detail.limit_coef[2]==.5);
  CHECK(seam.stop_detail.limit_loglik==doctest::Approx(-2*std::log(2.)));
}

#include "cppunivariate/distributions/dnorm/dpqr.hpp"
TEST_CASE("dnorm: bounded seed corrections require a representable jump") {
  CHECK(mltest::truth_lattice_quantile(cppunivariate::distributions::qdnorm(.5,1e308,1),.5,true,
      [](double x) {return cppunivariate::distributions::pdnorm(x,1e308,1,true,false);},false,true,false));
  CHECK(cppunivariate::distributions::qdnorm(.5,0,1)==-1);
}

TEST_CASE("dnorm quantiles above 2^53 are minimal representable doubles") {
  for (bool lower : {false,true}) for (bool log : {false,true}) {
    const double p=log ? std::log(.75) : .75;
    const double h=cppunivariate::distributions::qdnorm(p,0,1e20,lower,log);
    REQUIRE(std::isfinite(h));
    REQUIRE(std::abs(h)>9007199254740992.0);
    CHECK(mltest::truth_lattice_quantile(h,p,lower,[&](double x) {
      return cppunivariate::distributions::pdnorm(x,0,1e20,lower,log);
    },false,true,log));
  }
}

TEST_CASE("dnorm: rounded seeds cannot bypass inversion at 2^53") {
  for (double k : {9007199254740990.0,9007199254740992.0,9007199254740994.0}) {
    for (bool lower : {false,true}) for (bool log : {false,true}) {
      const double at=cppunivariate::distributions::pdnorm(k,0,1e20,lower,log);
      const double p=std::nextafter(at,lower ? INFINITY : -INFINITY);
      const double edge=cppunivariate::distributions::pdnorm(9007199254740992.0,0,1e20,lower,log);
      if (lower ? edge>=p : edge<=p) continue;
      const double h=cppunivariate::distributions::qdnorm(p,0,1e20,lower,log);
      REQUIRE(std::isfinite(h));
      CHECK(mltest::truth_lattice_quantile(h,p,lower,[&](double x) {
        return cppunivariate::distributions::pdnorm(x,0,1e20,lower,log);
      },false,true,log));
    }
  }
}

TEST_CASE("dnorm: overflowing translated lattice differences retain finite standardized points") {
  // Independent 100-digit references: 2026-11-08-pdnorm-fix-data/check.py.
  for (double sign : {-1.0,1.0}) {
    const double x=sign*1e308, mean=-x, sd=1e308;
    for (bool lower : {false,true}) for (bool log : {false,true}) {
      const double tail=(sign<0)==lower ? 0.0227501319481792072 : 0.977249868051820793;
      CHECK(cppunivariate::distributions::pdnorm(x,mean,sd,lower,log)
            ==doctest::Approx(log ? std::log(tail) : tail).epsilon(2e-14));
    }
    CHECK(cppunivariate::distributions::ddnorm(x,mean,sd,true)
          ==doctest::Approx(-712.11514717537074343).epsilon(2e-15));
    CHECK(cppunivariate::distributions::ddnorm(x,mean,sd)
          /std::exp(-712.11514717537074343)==doctest::Approx(1).epsilon(2e-13));
    CHECK(cppunivariate::distributions::pdnorm(x,mean,1)==(sign<0 ? 0 : 1));
  }
  CHECK(cppunivariate::distributions::pdnorm(-7.976931348623157e307,1e308,1e308)
        ==doctest::Approx(0.03611282497155248489).epsilon(2e-14));
  const double largest=std::numeric_limits<double>::max();
  CHECK(cppunivariate::distributions::pdnorm(-largest,largest,largest)
        ==doctest::Approx(0.0227501319481792072).epsilon(2e-14));
  CHECK(cppunivariate::distributions::pdnorm(-INFINITY,1e308,1e308)==0);
  CHECK(cppunivariate::distributions::pdnorm(INFINITY,-1e308,1e308)==1);
  for (double mean : {-1e308,1e308}) for (bool lower : {false,true}) for (bool log : {false,true}) {
    const double p=log ? std::log(.01) : .01;
    const double h=cppunivariate::distributions::qdnorm(p,mean,1e308,lower,log);
    // Some reflected targets lie beyond the finite binary64 range.
    if ((mean>0)==lower) {
      REQUIRE(std::isfinite(h));
      CHECK(mltest::truth_lattice_quantile(h,p,lower,[&](double x) {
        return cppunivariate::distributions::pdnorm(x,mean,1e308,lower,log);
      },false,true,log));
      const double z=h/1e308-mean/1e308;
      CHECK(std::erfc((lower ? -z : z)/std::sqrt(2.0))/2
            ==doctest::Approx(.01).epsilon(2e-13));
    }
  }
}

TEST_CASE("dnorm: slow reference discrete quantile round trips on every truth point") {
  mltest::discrete_roundtrips("dnorm",
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::pdnorm(x,t[0], t[1],l,g);},
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::qdnorm(x,t[0], t[1],l,g);});
}

TEST_CASE("dnorm: held mean near a cell edge gives the closed-form scale") {
  const std::vector<double> x{0};
  const double free=std::numeric_limits<double>::quiet_NaN();
  // mpmath, 820 digits. The scales below are rounded from the 45-digit
  // references recorded in 2026-11-26-dnorm-accuracy-data/master-reference.txt.
  const double means[]{-0x1p-52,-0x1p-60,-0x1p-100,-std::numeric_limits<double>::denorm_min()};
  const double scales[]{0.117779742319532281499,0.109646972936213314698,
                        0.0849321800288019042722,0.0259161288772421900792};
  for (int j=0; j<4; ++j) {
    const auto fit=cppunivariate::dnorm_mle({x.data(),x.size()},1e-10,200,means[j],free);
    REQUIRE(fit.status==cppunivariate::DnormStatus::Ok);
    CHECK(cppunivariate::outcome(fit).certified);
    CHECK(fit.mean==means[j]);
    CHECK(std::abs(fit.sd/scales[j]-1)<=1e-10);
  }
}

TEST_CASE("dnorm: subnormal fixed scale preserves the exact midpoint") {
  const std::vector<double> x{0};
  const double sd=std::numeric_limits<double>::denorm_min();
  const double free=std::numeric_limits<double>::quiet_NaN();
  const auto fit=cppunivariate::dnorm_mle({x.data(),x.size()},1e-10,200,free,sd);
  REQUIRE(fit.status==cppunivariate::DnormStatus::Ok);
  CHECK(cppunivariate::outcome(fit).certified);
  CHECK(fit.mean==0.5); // Exact by reflection, also reproduced at 820 digits.
  CHECK(fit.sd==sd);
  CHECK(fit.logLik==0);
  const auto seam=cppunivariate::dnorm_mle({x.data(),x.size()},1e-10,200,0,sd);
  REQUIRE(seam.status==cppunivariate::DnormStatus::Ok);
  CHECK(seam.logLik==doctest::Approx(-std::log(2.0)));
}

TEST_CASE("dnorm: adjacent cells resolve the seam score and location rounding") {
  const std::vector<double> balanced{-1,0}, unbalanced{-1,-1,0};
  const double free=std::numeric_limits<double>::quiet_NaN();
  // 820-digit independent scores, with references recorded to 45 digits.
  const auto fit=cppunivariate::dnorm_mle({balanced.data(),balanced.size()},1e-10,200,-0x1p-100,free);
  REQUIRE(fit.status==cppunivariate::DnormStatus::Ok);
  CHECK(std::abs(fit.sd/0.0606222877745911967260-1)<=1e-10);
  const auto scale=cppunivariate::dnorm_mle({unbalanced.data(),unbalanced.size()},1e-10,200,-0x1p-100,free);
  REQUIRE(scale.status==cppunivariate::DnormStatus::Ok);
  CHECK(std::abs(scale.sd/1.83146252051206182243e-30-1)<=1e-10);
  const auto location=cppunivariate::dnorm_mle({unbalanced.data(),unbalanced.size()},1e-10,200,free,0x1p-100);
  REQUIRE(location.status==cppunivariate::DnormStatus::Ok);
  CHECK(std::abs(location.mean-(-3.39783927225616276170e-31))<=1e-10*location.sd);
  const auto limited=cppunivariate::dnorm_mle({unbalanced.data(),unbalanced.size()},1e-10,200,free,
                                             std::numeric_limits<double>::denorm_min());
  CHECK(cppunivariate::outcome(limited).reason==cppunivariate::OutcomeReason::Tolerance);
}

TEST_CASE("dnorm: a subnormal held scale keeps the separated-cell location finite") {
  const std::vector<double> x{-2,-2,0};
  const double sd=std::numeric_limits<double>::denorm_min();
  const double free=std::numeric_limits<double>::quiet_NaN();
  const auto fit=cppunivariate::dnorm_mle({x.data(),x.size()},1e-10,200,free,sd);
  REQUIRE(fit.status==cppunivariate::DnormStatus::Ok);
  // In the gap, the projected score is -2-3*mean and the true scaled
  // score differs by at most 3*sd. The optimum is within sd of -2/3.
  CHECK(std::abs(fit.mean+2.0/3.0)<=1e-10*(2.0/3.0));
  CHECK(fit.sd==sd);
  CHECK(fit.logLik==-std::numeric_limits<double>::infinity());
}

TEST_CASE("dnorm: subnormal public density uses the exact cell edges") {
  const double sd=std::numeric_limits<double>::denorm_min();
  for (double mean:{0.,1.}) {
    CHECK(cppunivariate::distributions::ddnorm(0,mean,sd)==0.5);
    CHECK(cppunivariate::distributions::ddnorm(0,mean,sd,true)==doctest::Approx(-std::log(2.0)));
  }
  CHECK(cppunivariate::distributions::ddnorm(0,0.5,sd)==1.);
  CHECK(cppunivariate::distributions::ddnorm(0,-1,sd)==0.);
  CHECK(cppunivariate::distributions::ddnorm(0x1p54,0x1p54,sd)==0.5);
}

TEST_CASE("dnorm: separated-cell location near zero resolves on the scale of sd") {
  const double free=std::numeric_limits<double>::quiet_NaN();
  const double sd=1e-151;
  for(double sign:{1.,-1.}) {
    std::vector<double> x{-2,-1,1};
    if(sign<0) for (double& cell:x) cell=-1-cell;
    const auto fit=cppunivariate::dnorm_mle(mltest::as_span(x),1e-10,200,free,sd);
    REQUIRE(fit.status==cppunivariate::DnormStatus::Ok);
    CHECK(cppunivariate::outcome(fit).certified);
    // The limiting score is -2q - phi(q)/Phi(-q).
    const double reference=-0.306713042463949369;
    CHECK(std::abs(fit.mean/sd-sign*reference)<1e-10);
    CHECK(fit.logLik==cppunivariate::distributions::ddnorm(x[0],fit.mean,sd,true)+
                     cppunivariate::distributions::ddnorm(x[1],fit.mean,sd,true)+
                     cppunivariate::distributions::ddnorm(x[2],fit.mean,sd,true));
    const auto limited=cppunivariate::dnorm_mle(mltest::as_span(x),1e-10,200,free,
                                                std::numeric_limits<double>::denorm_min());
    CHECK(cppunivariate::outcome(limited).reason==cppunivariate::OutcomeReason::Tolerance);
  }
}

// 80-digit references. Above 2^53 the sum x+1 loses the lattice unit.
TEST_CASE("dnorm: the lattice unit survives at large locations") {
  namespace d=cppunivariate::distributions;
  const double far=-3.5889728793818477e17;
  CHECK(d::pdnorm(far,far,.10752041698818898,false,true)==doctest::Approx(-46.410457626758421).epsilon(1e-12).scale(0));
  CHECK(d::pdnorm(1e16,1e16,2,false,true)==doctest::Approx(-1.1759117615936186).epsilon(1e-12).scale(0));
  CHECK(d::ddnorm(1e16,1e16,2,true)==doctest::Approx(-1.6530635142555676).epsilon(1e-12).scale(0));
  CHECK(d::qdnorm(3.425799008093394e-09,far,.10752041698818898,false,false)==far);
}
