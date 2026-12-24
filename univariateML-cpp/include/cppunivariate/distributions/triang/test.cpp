#include "test_support.hpp"
#include "cppunivariate/distributions/triang/mle.hpp"
#include "cppunivariate/distributions/triang/dpqr.hpp"
#include <random>
#include <vector>

TEST_CASE("triang: golden") {
  const auto g=mltest::load_distribution_golden("triang");
  const auto r=cppunivariate::triang_mle(mltest::as_span(g.data));
  CHECK(r.status==cppunivariate::TriangStatus::Ok);
  CHECK(r.a==doctest::Approx(g.estimates.at("a")).epsilon(mltest::kGolden_triang).scale(0));
  CHECK(r.b==doctest::Approx(g.estimates.at("b")).epsilon(mltest::kGolden_triang).scale(0));
  CHECK(r.c==doctest::Approx(g.estimates.at("c")).epsilon(mltest::kGolden_triang).scale(0));
  CHECK(r.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_triang).scale(0));
}
TEST_CASE("triang: corners, ties, incompatible and constant samples") {
  const double nan=std::numeric_limits<double>::quiet_NaN();
  std::vector<double> x{0,1};
  auto r=cppunivariate::triang_mle(mltest::as_span(x));
  CHECK(r.status==cppunivariate::TriangStatus::Ok);
  CHECK(r.not_unique);
  // Of the two reflected fits, the first in the order a, b, c.
  CHECK(r.c==1); CHECK(r.b==1);
  CHECK(r.a==doctest::Approx(-.5).epsilon(mltest::kFitReferenceTol).scale(0));
  CHECK(std::exp(r.logLik)==doctest::Approx(16.0/27));
  CHECK(cppunivariate::triang_mle(mltest::as_span(x),1e-12,100,0,1).status==cppunivariate::TriangStatus::Incompatible);
  x={2,2,2};
  CHECK(cppunivariate::triang_mle(mltest::as_span(x)).status==cppunivariate::TriangStatus::Unbounded);
  CHECK(cppunivariate::triang_mle(mltest::as_span(x),1e-12,100,0,nan).status==cppunivariate::TriangStatus::Ok);
  for(bool reflect:{false,true}) {
    x.clear();
    for(int i=0;i<100;++i) {
      const double z=cppunivariate::distributions::qtriang(i/100.0,0,1,0);
      x.push_back(reflect?1-z:z);
    }
    r=cppunivariate::triang_mle(mltest::as_span(x));
    CHECK(r.status==cppunivariate::TriangStatus::Ok);
    CHECK(r.c==(reflect?r.b:r.a));
  }
}
TEST_CASE("triang: every fixed subset and reference density") {
  const std::vector<double> x{.02,.2,.3,.4,.45,.65,.9};
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(int mask=0;mask<8;++mask) {
    auto r=cppunivariate::triang_mle(mltest::as_span(x),1e-12,100,
      mask&1?0:nan,mask&2?1:nan,mask&4?.4:nan);
    CHECK(r.status==cppunivariate::TriangStatus::Ok);
    if(mask&1) CHECK(r.a==0);
    if(mask&2) CHECK(r.b==1);
    if(mask&4) CHECK(r.c==.4);
    double ll=0;
    for(double z:x) ll+=cppunivariate::distributions::dtriang(z,r.a,r.b,r.c,true);
    CHECK(r.logLik==doctest::Approx(ll).epsilon(1e-12));
  }
  for(double c:{-1.,2.}) {
    auto r=cppunivariate::triang_mle(mltest::as_span(x),1e-12,100,nan,nan,c);
    CHECK(r.status==cppunivariate::TriangStatus::Ok);
    CHECK((c<0?r.a:r.b)==c);
  }
}
TEST_CASE("triang: certified pruning agrees with exhaustive enumeration") {
  std::mt19937 gen(20261028);
  std::uniform_real_distribution<double> u(0,1);
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(int seed=0;seed<200;++seed) {
    std::vector<double>x;
    for(int i=0;i<5+seed%70;++i) {
      double z=cppunivariate::distributions::qtriang(u(gen),0,1,(seed%11)/10.0);
      if(seed%4==0) z=std::round(z*20)/20;
      x.push_back(z);
    }
    const double a=seed%3==0?-.1:nan, b=seed%5==0?1.1:nan;
    const auto fast=cppunivariate::triang_mle(mltest::as_span(x),1e-12,100,a,b);
    const auto brute=cppunivariate::triang_mle(mltest::as_span(x),1e-12,100,a,b,nan,false);
    CHECK(fast.status==cppunivariate::TriangStatus::Ok);
    CHECK(fast.status==brute.status);
    CHECK(std::abs(fast.logLik-brute.logLik)<1e-10);
    CHECK(fast.not_unique==brute.not_unique);
    CHECK(fast.c==brute.c);
  }
}
TEST_CASE("triang: CDF quantile and corner density") {
  for(double c:{0.,.4,1.}) for(double p:{0.,.1,.5,.9,1.}) {
    const auto q=cppunivariate::distributions::qtriang(p,0,1,c);
    CHECK(cppunivariate::distributions::ptriang(q,0,1,c)==doctest::Approx(p));
  }
  CHECK(cppunivariate::distributions::dtriang(0,0,1,0)==2);
  CHECK(cppunivariate::distributions::dtriang(1,0,1,1)==2);
}

// Independent high-precision oracle; see quality/truth.py.
TEST_CASE("triang: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("triang",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dtriang(x, p[0], p[1], p[2], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::ptriang(x, p[0], p[1], p[2], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qtriang(x, p[0], p[1], p[2], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rtriang(rng, p[0], p[1], p[2]); });
}

TEST_CASE("triang: constant data with held exterior mode") {
  const std::vector<double> x(5,.4);
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(double b:{nan,2.}) {
    const auto r=cppunivariate::triang_mle(mltest::as_span(x),1e-12,100,nan,b,-1);
    REQUIRE(r.status==cppunivariate::TriangStatus::Ok);
    CHECK(r.a==-1); CHECK(r.b==doctest::Approx(std::isnan(b)?1.8:2).epsilon(mltest::kFitReferenceTol).scale(0));
    CHECK(r.c==-1);
  }
}

// mpmath reproduction: import mpmath as m; m.mp.dps=100
// logF=lambda x:m.log(2)+2*m.log(x); Q=lambda l:m.exp((l-m.log(2))/2)
TEST_CASE("triang: extreme tail regressions") {
  CHECK(cppunivariate::distributions::ptriang(1e-300,0,1,0.5,true,true) == doctest::Approx(2*std::log(1e-300)+std::log(2.0)).epsilon(1e-12).scale(1e-300));
  CHECK(cppunivariate::distributions::qtriang(-800,0,1,0.5,true,true) == doctest::Approx(std::exp((-800-std::log(2.0))/2)).epsilon(1e-12).scale(1e-300));
  CHECK(cppunivariate::distributions::qtriang(-INFINITY,0,1,0.5,true,true) == doctest::Approx(0).epsilon(1e-12).scale(1e-300));
}

// mpmath: m.mp.dps=400; x=m.mpf(float.fromhex('0x0.0000000000001p-1022'))
// For mode 0, F(x)=x*(2-x); for mode 1, S(1-e)=e*(2-e).
TEST_CASE("triang: endpoint modes retain the opposite small tail") {
  const double tiny=std::numeric_limits<double>::denorm_min();
  CHECK(cppunivariate::distributions::ptriang(tiny,0,1,0,true,true) == doctest::Approx(std::log(tiny)+std::log(2.0)).epsilon(1e-12));
  const double x=std::nextafter(1.0,0.0), e=1-x;
  CHECK(cppunivariate::distributions::ptriang(x,0,1,1,false,true) == doctest::Approx(std::log(e)+std::log(2-e)).epsilon(1e-12));
  CHECK(cppunivariate::distributions::dtriang(tiny,0,1e300,1e300,true) == doctest::Approx(std::log(2.0)+std::log(tiny)-2*std::log(1e300)).epsilon(1e-12));
}


TEST_CASE("triang P2 exact constant exterior mode profile") {
  const std::vector<double> x(5,.4);
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(double b:{nan,2.0}) {
    const auto r=cppunivariate::triang_mle(mltest::as_span(x),1e-12,100,nan,b,-1);
    REQUIRE(r.status==cppunivariate::TriangStatus::Ok);
    CHECK(r.a==-1);
    CHECK(r.b==doctest::Approx(std::isnan(b)?1.8:b).epsilon(mltest::kFitReferenceTol).scale(0));
  }
  const auto r=cppunivariate::triang_mle(mltest::as_span(x),1e-12,100,nan,nan,2);
  REQUIRE(r.status==cppunivariate::TriangStatus::Ok);
  CHECK(r.b==2);
  CHECK(r.a==doctest::Approx(-1.2).epsilon(mltest::kFitReferenceTol).scale(0));
}

TEST_CASE("triang TASK-134 rationalized endpoint inverses on both tails") {
  for(double p:{1e-300,1e-100,1e-30,1e-12}) {
    const double x=cppunivariate::distributions::qtriang(p,0,1,0);
    CHECK(x>0);
    CHECK(x/(p/(1+std::sqrt(1-p)))==doctest::Approx(1).epsilon(2e-13));
    const double y=cppunivariate::distributions::qtriang(p,-1,0,0,false);
    CHECK(y<0);
    CHECK(y/(-p/(1+std::sqrt(1-p)))==doctest::Approx(1).epsilon(2e-13));
    CHECK(cppunivariate::distributions::qtriang(p,0,1,1)/std::sqrt(p)==doctest::Approx(1).epsilon(2e-13));
  }
}

TEST_CASE("triang TASK-134 scales before exponentiating extreme log probabilities") {
  const double expected=std::exp(std::log(1e300)-800-std::log(2.));
  CHECK(cppunivariate::distributions::qtriang(-800,0,1e300,0,true,true)/expected==doctest::Approx(1).epsilon(2e-13));
  CHECK(cppunivariate::distributions::qtriang(-800,-1e300,0,0,false,true)/(-expected)==doctest::Approx(1).epsilon(2e-13));
}

#include "cppunivariate/distributions/triang/inference.hpp"

TEST_CASE("triang: TASK-102.5 inference analytic and invalid-input checks") {

  const std::vector<double> x{.1,.2,.3,.4,.6,.8,.9};
  const auto ci=cppunivariate::triang_mode_wald_interval(mltest::as_span(x),0,1);
  REQUIRE(ci.status==cppunivariate::InferenceStatus::Ok);
  const auto f=cppunivariate::triang_mle(mltest::as_span(x),1e-12,100,0,1,NAN);
  CHECK((ci.lower+ci.upper)/2==doctest::Approx(f.c));
  const auto t=cppunivariate::triang_mode_tests(mltest::as_span(x),0,1,.5);
  REQUIRE(t.score.status==cppunivariate::InferenceStatus::Ok);
  CHECK(t.score.statistic==doctest::Approx(1./7));
  CHECK(t.likelihood_ratio.status==cppunivariate::InferenceStatus::Ok);
  CHECK(t.likelihood_ratio.statistic>=0);
  CHECK(cppunivariate::triang_mode_tests(mltest::as_span(x),0,1,0).score.status==cppunivariate::InferenceStatus::InvalidParameter);
  CHECK(cppunivariate::triang_mode_tests(mltest::as_span(x),0,1,.4).score.status==cppunivariate::InferenceStatus::InvalidObservation);

  const std::vector<double> empty;
  const cppunivariate::span data{empty.data(),empty.size()};
  CHECK(cppunivariate::triang_mode_wald_interval(data,0,1).status==cppunivariate::InferenceStatus::EmptySample);
  const std::vector<double> invalid{NAN,1,2};
  const cppunivariate::span bad{invalid.data(),invalid.size()};
  CHECK(cppunivariate::triang_mode_wald_interval(bad,0,1).status==cppunivariate::InferenceStatus::InvalidObservation);
}

TEST_CASE("triang: TASK-102.5 invalid confidence levels") {
  const std::vector<double> x{.2,.4,.6,.8};
  const auto data=mltest::as_span(x);
  for(double alpha:std::vector<double>{-1.,0.,1.,2.,NAN,INFINITY})
    CHECK(cppunivariate::triang_mode_wald_interval(data,0,1,alpha).status==cppunivariate::InferenceStatus::InvalidParameter);
}

TEST_CASE("triang: audit-support case 8173 public coordinates") {
  const std::vector<double> x{0.03627073533558047,0.036270735335580485,0.03627073533558049,0.03627073533558051,0.036270735335580555};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,NAN,NAN,NAN);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 8194 public coordinates") {
  const std::vector<double> x{0.03627073533558047,0.036270735335580485,0.03627073533558049,0.03627073533558051,0.036270735335580555};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,0.036270735335580465,NAN,NAN);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 8195 public coordinates") {
  const std::vector<double> x{2.1270091277547183e+149,5.56117281364277e+149,5.239257282111793e+149,3.8924929029308256e+149,5.514445431996137e+149,5.285874607041478e+149,5.398522144183517e+149,3.251642995048314e+149,6.451318151317536e+149,4.357297092676162e+149,5.2674134634435175e+149,3.8801221367903053e+149};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,0.036270735335580465,NAN,NAN);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 8268 public coordinates") {
  const std::vector<double> x{0.03627073533658046,0.03627073533758046,0.03627073533858047,0.036270735340580465,0.03627073534458047};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,0.036270735335580465,NAN,0.3888433021027595);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 8289 public coordinates") {
  const std::vector<double> x{1.0045256123717767,1.0045256123707769,1.0045256123697768,1.0045256123677768,1.004525612363777};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,NAN,1.0045256123727768,0.3888433021027595);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 11117 public coordinates") {
  const std::vector<double> x{0.03627073533558047,0.03627073533558048,0.036270735335580485,0.0362707353355805,0.03627073533558053};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,NAN,NAN,NAN);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 11118 public coordinates") {
  const std::vector<double> x{1.0045256123727766,1.0045256123727764,1.0045256123727762,1.0045256123727757,1.0045256123727748};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,NAN,NAN,NAN);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 11119 public coordinates") {
  const std::vector<double> x{0.03627073533558047,0.03627073533558048,0.036270735335580485,0.0362707353355805,0.03627073533558053};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,0.036270735335580465,NAN,NAN);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 11122 public coordinates") {
  const std::vector<double> x{1.0045256123727766,1.0045256123727764,1.0045256123727762,1.0045256123727757,1.0045256123727748};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,NAN,1.0045256123727768,NAN);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 11130 public coordinates") {
  const std::vector<double> x{1.0045256123727766,1.0045256123727764,1.0045256123727762,1.0045256123727757,1.0045256123727748};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,NAN,1.0045256123727768,0.3888433021027595);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 8165 public coordinates") {
  const std::vector<double> x{0.5267413463432983,0.5267413463438251,0.5267413463443518,0.5267413463448785,0.526741346345932};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,NAN,NAN,NAN);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 8168 public coordinates") {
  const std::vector<double> x{0.999999999998,0.999999999999,1.0,1.000000000001,1.000000000003};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,NAN,NAN,NAN);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 8172 public coordinates") {
  const std::vector<double> x{1.0045256123717767,1.0045256123707769,1.0045256123697768,1.0045256123677768,1.004525612363777};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,NAN,NAN,NAN);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 8213 public coordinates") {
  const std::vector<double> x{1.0045256123717767,1.0045256123707769,1.0045256123697768,1.0045256123677768,1.004525612363777};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,NAN,1.0045256123727768,NAN);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 8270 public coordinates") {
  const std::vector<double> x{0.03627073533558047,0.036270735335580485,0.03627073533558049,0.03627073533558051,0.036270735335580555};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,0.036270735335580465,NAN,0.3888433021027595);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: audit-support case 11127 public coordinates") {
  const std::vector<double> x{0.03627073533558047,0.03627073533558048,0.036270735335580485,0.0362707353355805,0.03627073533558053};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::triang_mle(data,1e-10,100,0.036270735335580465,NAN,0.3888433021027595);
  REQUIRE(fit.status==cppunivariate::TriangStatus::Ok);
  if(fit.status==cppunivariate::TriangStatus::Ok) {
    double raw=0;
    for(double z:x) {
      CHECK(z>=fit.a);CHECK(z<=fit.b);
      raw+=cppunivariate::distributions::dtriang(z,fit.a,fit.b,fit.c,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("triang: endpoint representation certificates against 400-digit profiles") {
  SUBCASE("case 8165") {
    const std::vector<double> x{0.5267413463432983,0.5267413463438251,0.5267413463443518,0.5267413463448785,0.526741346345932};
    const auto fit=cppunivariate::triang_mle(mltest::as_span(x),1e-10,100,NAN,NAN,NAN);
    CHECK(fit.status==cppunivariate::TriangStatus::Ok);
    CHECK(fit.a==0.5267413463432983); CHECK(fit.b==0.5267413463466865); CHECK(fit.c==0.5267413463432983);
    CHECK(fit.logLik==doctest::Approx(132.84792080737714).epsilon(1e-14));
    CHECK(cppunivariate::triang_detail::rounded_endpoint(mltest::as_span(x),fit.a,fit.b,fit.c,false,false));
    const auto strict=cppunivariate::triang_mle(mltest::as_span(x),1e-14,100,NAN,NAN,NAN);
    CHECK(strict.status==cppunivariate::TriangStatus::Ok);
  }
  SUBCASE("case 8168") {
    const std::vector<double> x{0.999999999998,0.999999999999,1.0,1.000000000001,1.000000000003};
    const auto fit=cppunivariate::triang_mle(mltest::as_span(x),1e-10,100,NAN,NAN,NAN);
    CHECK(fit.status==cppunivariate::TriangStatus::Ok);
    CHECK(fit.a==0.999999999998); CHECK(fit.b==1.0000000000044325); CHECK(fit.c==0.999999999998);
    CHECK(fit.logLik==doctest::Approx(129.6426460734028).epsilon(1e-14));
    CHECK(cppunivariate::triang_detail::rounded_endpoint(mltest::as_span(x),fit.a,fit.b,fit.c,false,false));
    const auto strict=cppunivariate::triang_mle(mltest::as_span(x),1e-14,100,NAN,NAN,NAN);
    CHECK(strict.status==cppunivariate::TriangStatus::Ok);
  }
  SUBCASE("case 8172") {
    const std::vector<double> x{1.0045256123717767,1.0045256123707769,1.0045256123697768,1.0045256123677768,1.004525612363777};
    const auto fit=cppunivariate::triang_mle(mltest::as_span(x),1e-10,100,NAN,NAN,NAN);
    CHECK(fit.status==cppunivariate::TriangStatus::Ok);
    CHECK(fit.a==1.004525612361764); CHECK(fit.b==1.0045256123717767); CHECK(fit.c==1.0045256123717767);
    CHECK(fit.logLik==doctest::Approx(127.65928931238614).epsilon(1e-14));
    CHECK(cppunivariate::triang_detail::rounded_endpoint(mltest::as_span(x),fit.a,fit.b,fit.c,false,false));
    const auto strict=cppunivariate::triang_mle(mltest::as_span(x),1e-14,100,NAN,NAN,NAN);
    CHECK(strict.status==cppunivariate::TriangStatus::Ok);
  }
  SUBCASE("case 8173") {
    const std::vector<double> x{0.03627073533558047,0.036270735335580485,0.03627073533558049,0.03627073533558051,0.036270735335580555};
    const auto fit=cppunivariate::triang_mle(mltest::as_span(x),1e-10,100,NAN,NAN,NAN);
    CHECK(fit.status==cppunivariate::TriangStatus::Ok);
    CHECK(fit.a==0.03627073533558047); CHECK(fit.b==0.036270735335580576); CHECK(fit.c==0.03627073533558047);
    CHECK(fit.logLik==doctest::Approx(184.9859234257181).epsilon(1e-14));
    CHECK(cppunivariate::triang_detail::rounded_endpoint(mltest::as_span(x),fit.a,fit.b,fit.c,false,false));
    const auto strict=cppunivariate::triang_mle(mltest::as_span(x),1e-14,100,NAN,NAN,NAN);
    CHECK(strict.status==cppunivariate::TriangStatus::Ok);
  }
  SUBCASE("case 8194") {
    const std::vector<double> x{0.03627073533558047,0.036270735335580485,0.03627073533558049,0.03627073533558051,0.036270735335580555};
    const auto fit=cppunivariate::triang_mle(mltest::as_span(x),1e-10,100,0.036270735335580465,NAN,NAN);
    CHECK(fit.status==cppunivariate::TriangStatus::Ok);
    CHECK(fit.a==0.036270735335580465); CHECK(fit.b==0.036270735335580576); CHECK(fit.c==0.03627073533558047);
    CHECK(fit.logLik==doctest::Approx(184.66323082003026).epsilon(1e-14));
    CHECK(cppunivariate::triang_detail::rounded_endpoint(mltest::as_span(x),fit.a,fit.b,fit.c,true,false));
    const auto strict=cppunivariate::triang_mle(mltest::as_span(x),1e-14,100,0.036270735335580465,NAN,NAN);
    CHECK(strict.status==cppunivariate::TriangStatus::Ok);
  }
  SUBCASE("case 8213") {
    const std::vector<double> x{1.0045256123717767,1.0045256123707769,1.0045256123697768,1.0045256123677768,1.004525612363777};
    const auto fit=cppunivariate::triang_mle(mltest::as_span(x),1e-10,100,NAN,1.0045256123727768,NAN);
    CHECK(fit.status==cppunivariate::TriangStatus::Ok);
    CHECK(fit.a==1.0045256123615323); CHECK(fit.b==1.0045256123727768); CHECK(fit.c==1.0045256123717767);
    CHECK(fit.logLik==doctest::Approx(127.1883141769809).epsilon(1e-14));
    CHECK(cppunivariate::triang_detail::rounded_endpoint(mltest::as_span(x),fit.a,fit.b,fit.c,false,true));
    const auto strict=cppunivariate::triang_mle(mltest::as_span(x),1e-14,100,NAN,1.0045256123727768,NAN);
    CHECK(strict.status==cppunivariate::TriangStatus::Ok);
  }
  SUBCASE("case 11117") {
    const std::vector<double> x{0.03627073533558047,0.03627073533558048,0.036270735335580485,0.0362707353355805,0.03627073533558053};
    const auto fit=cppunivariate::triang_mle(mltest::as_span(x),1e-10,100,NAN,NAN,NAN);
    CHECK(fit.status==cppunivariate::TriangStatus::Ok);
    CHECK(fit.a==0.03627073533558047); CHECK(fit.b==0.03627073533558054); CHECK(fit.c==0.03627073533558047);
    CHECK(fit.logLik==doctest::Approx(187.0509892942418).epsilon(1e-14));
    CHECK(cppunivariate::triang_detail::rounded_endpoint(mltest::as_span(x),fit.a,fit.b,fit.c,false,false));
    const auto strict=cppunivariate::triang_mle(mltest::as_span(x),1e-14,100,NAN,NAN,NAN);
    CHECK(strict.status==cppunivariate::TriangStatus::Ok);
  }
  SUBCASE("case 11118") {
    const std::vector<double> x{1.0045256123727766,1.0045256123727764,1.0045256123727762,1.0045256123727757,1.0045256123727748};
    const auto fit=cppunivariate::triang_mle(mltest::as_span(x),1e-10,100,NAN,NAN,NAN);
    CHECK(fit.status==cppunivariate::TriangStatus::Ok);
    CHECK(fit.a==1.0045256123727744); CHECK(fit.b==1.0045256123727766); CHECK(fit.c==1.0045256123727766);
    CHECK(fit.logLik==doctest::Approx(169.72230978024317).epsilon(1e-14));
    CHECK(cppunivariate::triang_detail::rounded_endpoint(mltest::as_span(x),fit.a,fit.b,fit.c,false,false));
    const auto strict=cppunivariate::triang_mle(mltest::as_span(x),1e-14,100,NAN,NAN,NAN);
    CHECK(strict.status==cppunivariate::TriangStatus::Ok);
  }
  SUBCASE("case 11119") {
    const std::vector<double> x{0.03627073533558047,0.03627073533558048,0.036270735335580485,0.0362707353355805,0.03627073533558053};
    const auto fit=cppunivariate::triang_mle(mltest::as_span(x),1e-10,100,0.036270735335580465,NAN,NAN);
    CHECK(fit.status==cppunivariate::TriangStatus::Ok);
    CHECK(fit.a==0.036270735335580465); CHECK(fit.b==0.03627073533558054); CHECK(fit.c==0.03627073533558047);
    CHECK(fit.logLik==doctest::Approx(186.57443839522017).epsilon(1e-14));
    CHECK(cppunivariate::triang_detail::rounded_endpoint(mltest::as_span(x),fit.a,fit.b,fit.c,true,false));
    const auto strict=cppunivariate::triang_mle(mltest::as_span(x),1e-14,100,0.036270735335580465,NAN,NAN);
    CHECK(strict.status==cppunivariate::TriangStatus::Ok);
  }
  SUBCASE("case 11122") {
    const std::vector<double> x{1.0045256123727766,1.0045256123727764,1.0045256123727762,1.0045256123727757,1.0045256123727748};
    const auto fit=cppunivariate::triang_mle(mltest::as_span(x),1e-10,100,NAN,1.0045256123727768,NAN);
    CHECK(fit.status==cppunivariate::TriangStatus::Ok);
    CHECK(fit.a==1.0045256123727744); CHECK(fit.b==1.0045256123727768); CHECK(fit.c==1.0045256123727766);
    CHECK(fit.logLik==doctest::Approx(169.24575888122152).epsilon(1e-14));
    CHECK(cppunivariate::triang_detail::rounded_endpoint(mltest::as_span(x),fit.a,fit.b,fit.c,false,true));
    const auto strict=cppunivariate::triang_mle(mltest::as_span(x),1e-14,100,NAN,1.0045256123727768,NAN);
    CHECK(strict.status==cppunivariate::TriangStatus::Ok);
  }
}

TEST_CASE("triang: exact-input extreme arithmetic regression") {
  CHECK(cppunivariate::distributions::qtriang(-13.815510557964274,0.0,100000000.0,0.5,true,true) == doctest::Approx(50.25001237531874).epsilon(1e-10).scale(0));
}

TEST_CASE("triang: symmetric samples with free coefficients tie with the reflected fit (TASK-214.36)") {
  // Archive 008159 and class `two`: for two observations the reflection
  // maps the maximizer (a, b, c) to (s - b, s - a, s - c), s = min + max.
  const std::vector<std::vector<double>> samples{
    {0x1.b39c89419999ap-3,0x1.1cbb678066666p-1},
    {0x1.51a7f854ccccdp-2,0x1.3acf968e00000p-1}};
  for(const auto& x:samples) {
    const auto r=cppunivariate::triang_mle(mltest::as_span(x));
    CHECK(r.status==cppunivariate::TriangStatus::Ok);
    CHECK(r.not_unique);
    CHECK(r.reflection_tie);
    CHECK(r.maximizers.size==1);
    CHECK_FALSE(cppunivariate::outcome(r).unique);
    const double s=x[0]+x[1];
    CHECK(std::abs(r.c-(s-r.c))>1e-3);
    // Both fits have the same likelihood.
    double lr=0,lm=0;
    for(double z:x) {
      lr+=cppunivariate::distributions::dtriang(z,r.a,r.b,r.c,true);
      lm+=cppunivariate::distributions::dtriang(z,s-r.b,s-r.a,s-r.c,true);
    }
    CHECK(lr==doctest::Approx(lm).epsilon(1e-9));
  }
  // An asymmetric sample keeps unique = true.
  const std::vector<double> y{0,1,3};
  CHECK(cppunivariate::outcome(cppunivariate::triang_mle(mltest::as_span(y))).unique);
}

TEST_CASE("triang near-constant sample is an estimate at the best public endpoint, as its tie3 preimage is") {
  // TASK-214.42 batch F: b rounds to c + 2 ulp (0.52 nats below the supremum at
  // c + 4/3 ulp); the public point is the best representable neighbour.
  const std::vector<double> near{0.4665625208523124,0.4665625208523124,0.4665625208523125};
  const std::vector<double> tie{0.4665625208523124,0.4665625208523124,0.6148650215473026};
  CHECK(cppunivariate::triang_mle(mltest::as_span(tie)).status==cppunivariate::TriangStatus::Ok);
  const auto r=cppunivariate::triang_mle(mltest::as_span(near));
  REQUIRE(r.status==cppunivariate::TriangStatus::Ok);
  CHECK(r.a==near[0]);
  CHECK(r.c==near[0]);
  CHECK(r.b==std::nextafter(std::nextafter(near[0],INFINITY),INFINITY));
  CHECK(r.logLik==doctest::Approx(111.60).epsilon(1e-4));
}

TEST_CASE("triang: a reflected mode tie respects held endpoints exactly") {
  const std::vector<double> symmetric{0.25,0.75};
  const auto tied=cppunivariate::triang_mle(mltest::as_span(symmetric),1e-10,100,0,1);
  REQUIRE(tied.status==cppunivariate::TriangStatus::Ok);
  CHECK(tied.reflection_tie);
  CHECK_FALSE(cppunivariate::outcome(tied).unique);
}

TEST_CASE("triang: the exact held-endpoint comparison resolves a rounded likelihood tie") {
  const std::vector<double> nearby{0.2,0.8};
  const auto close=cppunivariate::triang_mle(mltest::as_span(nearby),1e-10,100,0,1);
  REQUIRE(close.status==cppunivariate::TriangStatus::Ok);
  CHECK(close.c==0.8);
  CHECK_FALSE(close.not_unique);
  CHECK(cppunivariate::outcome(close).unique);
  CHECK(cppunivariate::outcome(close).certified);
}

TEST_CASE("triang: overlapping held-endpoint likelihood bounds keep both modes") {
  const double y=(1+std::sqrt(5.0))/4;
  const std::vector<double> x{0.5,0.5,y};
  const auto r=cppunivariate::triang_mle(mltest::as_span(x),1e-10,100,0,1);
  REQUIRE(r.status==cppunivariate::TriangStatus::Ok);
  CHECK(r.c==0.5);
  REQUIRE(r.unresolved_modes.size()==1);
  CHECK(r.unresolved_modes[0].c==y);
  CHECK_FALSE(cppunivariate::outcome(r).uniqueness_known);
  CHECK_FALSE(cppunivariate::outcome(r).certified);
}
