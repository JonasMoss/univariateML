#pragma once
#include "test_support.hpp"
#include "dpqr.hpp"
#include "../rng_std.hpp"

namespace hyperbolic_probability_tests {
namespace d=cppunivariate::distributions;

TEST_CASE("hyperbolic: joint parameter domain and probability endpoints") {
  d::StdRng<> rng(81);
  const std::array<std::array<double,4>,8> invalid{{
      {1,1,1,0},{1,-1,1,0},{1,2,1,0},{-2,0,1,0},
      {2,0,0,0},{INFINITY,0,1,0},{2,NAN,1,0},{1,0,1,INFINITY}}};
  for (const auto& params:invalid) {
    const auto [a,b,s,m]=params;
    CHECK(std::isnan(d::dhyperbolic(0,a,b,s,m,false)));
    CHECK(std::isnan(d::phyperbolic(0,a,b,s,m,true,false)));
    CHECK(std::isnan(d::qhyperbolic(.5,a,b,s,m,true,false)));
    CHECK(std::isnan(d::rhyperbolic(rng,a,b,s,m)));
  }
  CHECK(std::isnan(d::qhyperbolic(1.1,1,0,1,0,true,false)));
  CHECK(std::isnan(d::qhyperbolic(.1,1,0,1,0,false,true)));
  for (bool lower:{false,true}) {
    const double edge=lower ? -INFINITY : INFINITY;
    CHECK(d::dhyperbolic(edge,1,0,1,0,false)==0);
    CHECK(d::phyperbolic(edge,1,0,1,0,lower,true)==-INFINITY);
    CHECK(d::phyperbolic(-edge,1,0,1,0,lower,true)==0);
    CHECK(d::qhyperbolic(0,1,0,1,0,lower,false)==edge);
    CHECK(d::qhyperbolic(0,1,0,1,0,lower,true)==-edge);
  }
}

TEST_CASE("hyperbolic: Laplace and normal limits across the binary64 range") {
  for (double x:{0.,.125,1.,7.,50.,1e3}) {
    // alpha=2 and beta=.5 give right and left Laplace rates 1.5 and 2.5.
    const double right=d::phyperbolic(x,2,.5,1e-100,0,false,true);
    const double left=d::phyperbolic(-x,2,.5,1e-100,0,true,true);
    CHECK(std::abs(right-(std::log(.625)-1.5*x))<1e-12);
    CHECK(std::abs(left-(std::log(.375)-2.5*x))<1e-12);
    // alpha=delta, beta=0 gives standard normal as delta*gamma grows.
    const double normal=cppunivariate::special::normal_log_upper(x);
    CHECK(std::abs(d::phyperbolic(x,1e300,0,1e300,0,false,true)-normal)<1e-10);
    CHECK(std::abs(d::qhyperbolic(normal,1e300,0,1e300,0,false,true)-x)<1e-10);
  }
}

TEST_CASE("hyperbolic: reflection and log-tail inversion including short tails") {
  for (double b:{0.,.375,.9999999,std::nextafter(1.,0.)})
    for (double delta:{1e-12,.1,1.,100.}) for (bool lower:{true,false}) {
      for (double lp:{-1e-300,-1e-15,-.4,-.7,-1.,-15.,-35.,-38.,-800.,-1e5}) {
        const double x=d::qhyperbolic(lp,1,b,delta,0,lower,true);
        INFO("beta="<<b<<" delta="<<delta<<" lp="<<lp<<" lower="<<lower);
        REQUIRE(std::isfinite(x));
        const double back=d::phyperbolic(x,1,b,delta,0,lower,true);
        CHECK(std::abs(back/lp-1)<1e-11);
        CHECK(std::abs(d::phyperbolic(-x,1,-b,delta,0,!lower,true)/lp-1)<1e-11);
      }
    }
  CHECK(d::qhyperbolic(.5,1,0,1,3,true,false)==3);
  CHECK(d::qhyperbolic(-.6931471805599453,1,0,1,0,true,true)>0);
  CHECK(d::qhyperbolic(-1e300,1e-100,0,1,0,false,true)==INFINITY);
  for (double b:{0.,-5e-309}) {
    const double lp=d::phyperbolic(1e308,1e-308,b,1e308,-1e308,false,true);
    const double q=d::qhyperbolic(lp,1e-308,b,1e308,-1e308,false,true);
    CHECK(std::abs(q/1e308-1)<1e-12);
  }
}

TEST_CASE("hyperbolic: independent sampler probability integral transform") {
  constexpr int draws=4096;
  d::StdRng<> rng(13057);
  // Exercise both components of the rejection envelope, including
  // examples dominated by the signed Rayleigh and by the normal.
  for (double delta:{1e-12,1.,1e6}) {
    std::array<double,draws> pit{};
    for (double& u:pit) {
      const double x=d::rhyperbolic(rng,2,-1.5,delta,.75);
      u=d::phyperbolic(x,2,-1.5,delta,.75,true,false);
    }
    REQUIRE(std::all_of(pit.begin(),pit.end(),[](double u){return u>=0 && u<=1;}));
    std::sort(pit.begin(),pit.end());
    double ks=0;
    for (int i=0;i<draws;++i)
      ks=std::max({ks,pit[i]-double(i)/draws,double(i+1)/draws-pit[i]});
    INFO("delta="<<delta);
    CHECK(ks<2.5/std::sqrt(draws));
  }
}

} // namespace hyperbolic_probability_tests
