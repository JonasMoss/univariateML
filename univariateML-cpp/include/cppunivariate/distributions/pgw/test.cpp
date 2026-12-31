#include "test_support.hpp"
#include "cppunivariate/distributions/pgw/mle.hpp"
#include "cppunivariate/distributions/pgw/dpqr.hpp"
#include "cppunivariate/distributions/weibull/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <cmath>
#include <limits>
#include <vector>

TEST_CASE("pgw: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("pgw",
    [](double x,const std::vector<double>& p,bool l){return cppunivariate::distributions::dpgw(x,p[0],p[1],p[2],l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::ppgw(x,p[0],p[1],p[2],t,l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::qpgw(x,p[0],p[1],p[2],t,l);},
    [](cppunivariate::distributions::StdRng<>& rng,const std::vector<double>& p){return cppunivariate::distributions::rpgw(rng,p[0],p[1],p[2]);},1e-10);
}
TEST_CASE("pgw: sampler uses the analytic inverse and has uniform PIT") {
  cppunivariate::distributions::StdRng<> rng(179), control(179);
  double sum=0, squares=0;
  for(int i=0;i<10000;++i) {
    const double u=control.runif(0,1);
    const double x=cppunivariate::distributions::rpgw(rng,2,1.5,2.5);
    CHECK(x==cppunivariate::distributions::qpgw(u,2,1.5,2.5,true,false));
    const double f=cppunivariate::distributions::ppgw(x,2,1.5,2.5,true,false);
    sum+=f; squares+=f*f;
  }
  CHECK(std::abs(sum/10000-.5)<.012);
  CHECK(std::abs(squares/10000-1.0/3)<.012);
}

TEST_CASE("pgw: endpoints, invalid input and Weibull identities") {
  const double inf=std::numeric_limits<double>::infinity();
  for(bool lower:{false,true}) for(bool log:{false,true}) {
    CHECK(cppunivariate::distributions::qpgw(log ? -inf : 0,2,3,4,lower,log)==(lower ? 0 : inf));
    CHECK(cppunivariate::distributions::qpgw(log ? 0 : 1,2,3,4,lower,log)==(lower ? inf : 0));
    CHECK(std::isnan(cppunivariate::distributions::qpgw(log ? .1 : 1.1,2,3,4,lower,log)));
    CHECK(cppunivariate::distributions::ppgw(-1,2,3,4,lower,log)==(log ? (lower ? -inf : 0) : (lower ? 0 : 1)));
    CHECK(cppunivariate::distributions::ppgw(inf,2,3,4,lower,log)==(log ? (lower ? 0 : -inf) : (lower ? 1 : 0)));
    for(double x:{.01,1.,10.,100.}) {
      CHECK(cppunivariate::distributions::ppgw(x,2,3,1,lower,log)==doctest::Approx(cppunivariate::distributions::pweibull(x,3,2,lower,log)).epsilon(1e-12));
      CHECK(cppunivariate::distributions::qpgw(log ? -x : std::exp(-x),2,3,1,lower,log)==doctest::Approx(cppunivariate::distributions::qweibull(log ? -x : std::exp(-x),3,2,lower,log)).epsilon(1e-12));
    }
  }
  CHECK(cppunivariate::distributions::dpgw(0,2,.5,3,false)==inf);
  CHECK(cppunivariate::distributions::dpgw(0,2,2,3,false)==0);
  CHECK(cppunivariate::distributions::dpgw(0,2,1,3,false)==1.5);
  CHECK(cppunivariate::distributions::dpgw(-1,2,3,4,true)==-inf);
  CHECK(cppunivariate::distributions::dpgw(inf,2,3,4,true)==-inf);
  for(double bad:{0.,-1.,inf,std::numeric_limits<double>::quiet_NaN()}) {
    CHECK(std::isnan(cppunivariate::distributions::dpgw(1,bad,2,3,true)));
    CHECK(std::isnan(cppunivariate::distributions::ppgw(1,2,bad,3,true,true)));
    CHECK(std::isnan(cppunivariate::distributions::qpgw(.5,2,3,bad,true,false)));
  }
}

TEST_CASE("pgw: overflowed powers and subnormal factors retain log tails") {
  const double e=std::exp(1.0);
  CHECK(cppunivariate::distributions::ppgw(e,1,1e308,1e-308,false,true)==doctest::Approx(-std::expm1(1.0)).epsilon(2e-13));
  CHECK(cppunivariate::distributions::qpgw(-std::expm1(1.0),1,1e308,1e-308,false,true)==doctest::Approx(e).epsilon(2e-13));
  CHECK(cppunivariate::distributions::dpgw(e,1,1e308,1e-308,true)==doctest::Approx(-std::expm1(1.0)).epsilon(2e-13));
  const double c=std::numeric_limits<double>::denorm_min();
  CHECK(cppunivariate::distributions::ppgw(1e-200,1,2,c,true,true)==doctest::Approx(std::log(c)-400*std::log(10.0)).epsilon(2e-15));
  CHECK(cppunivariate::distributions::ppgw(1e-308,1,1,1e308,false,true)==doctest::Approx(-std::expm1(1.0)).epsilon(2e-13));
  const double a=1e200, x=std::nextafter(a,INFINITY);
  const double v=2*cppunivariate::special::softplus(1e16*std::log1p((x-a)/a));
  CHECK(cppunivariate::distributions::ppgw(x,a,1e16,2,false,true)==doctest::Approx(-std::expm1(v)).epsilon(2e-14));
}

TEST_CASE("pgw: both proper boundary paths converge to their stated laws") {
  for(double x:{.5,1.,2.}) {
    const double u=x*x;
    CHECK(cppunivariate::distributions::ppgw(x,1e4,2,1e8,false,true)==doctest::Approx(-std::expm1(u)).epsilon(1e-6));
  }
  for(double x:{2.1,3.,4.}) {
    CHECK(cppunivariate::distributions::ppgw(x,2,1e4,.0002,false,true)==doctest::Approx(1-(x/2)*(x/2)).epsilon(1e-12));
  }
  CHECK(cppunivariate::distributions::ppgw(1.9,2,1e4,.0002,true,true)<-500);
  CHECK(cppunivariate::distributions::dpgw(2,2,1e4,.0002,false)==doctest::Approx(.5).epsilon(1e-6));
}

TEST_CASE("pgw: unresolved inverse cancellation is explicit") {
  // The exact algebraic center is scale, including vanishing shapes.
  CHECK(cppunivariate::distributions::qpgw(-3,1,1e-300,2,false,true)==1);
  // A nearby binary64 hazard gives a finite, noncentral quantile. The
  // division by b amplifies inverse rounding beyond the contract.
  CHECK(std::isnan(cppunivariate::distributions::qpgw(-3.000000004,1e-308,1e-12,2,false,true)));
}

TEST_CASE("pgw: subnormal inverse hazard and overflowed log power are rescued") {
  const double c=std::numeric_limits<double>::denorm_min();
  const double lp=std::log(c)+std::log(1000.0);
  // log(H)=lp and H/c approximately 1000; retaining log(H/c) avoids
  // quantizing a subnormal H before division. Residual log rounding is
  // amplified by the final exponential, hence the quantile contract margin.
  CHECK(cppunivariate::distributions::qpgw(lp,1,2,c,true,true)==doctest::Approx(std::exp(500.0)).epsilon(1e-9));
  const double x=std::exp(10.0);
  CHECK(cppunivariate::distributions::ppgw(x,1,1e308,1e-308,false,true)==doctest::Approx(-std::expm1(10.0)).epsilon(2e-12));
  CHECK(cppunivariate::distributions::dpgw(x,1,1e308,1e-308,true)==doctest::Approx(-std::expm1(10.0)).epsilon(2e-12));
  CHECK(cppunivariate::distributions::qpgw(-std::expm1(10.0),1,1e308,1e-308,false,true)==doctest::Approx(x).epsilon(2e-12));
}

TEST_CASE("pgw: rescaling subnormal powers preserves natural-tail accuracy") {
  // Independent limiting forms: F ~ c*x^2 (relative remainder O(1e-24))
  // and S=exp(1-x^(b*c)) when b*log(x) is enormous. The latter's omitted
  // softplus correction is smaller than exp(-1e308).
  CHECK(std::abs(cppunivariate::distributions::ppgw(1e-160,1,2,1e308,true,false)/
      ((1e308*1e-160)*1e-160)-1)<1e-10);
  const double k=1e308*1e-308;
  CHECK(std::abs(cppunivariate::distributions::ppgw(700,1,1e308,1e-308,false,false)/
      std::exp(1-std::pow(700.0,k))-1)<1e-10);
}

TEST_CASE("pgw: binary scaling resolves subnormal inverse ratios near scale") {
  // 1000-digit exact-binary64 references retained in edge-references.json.
  const double c=std::numeric_limits<double>::denorm_min();
  CHECK(cppunivariate::distributions::qpgw(-744.8065848419628,1,1e-4,c,true,true)==
      doctest::Approx(1.0000000013261663).epsilon(1e-10));
  CHECK(cppunivariate::distributions::qpgw(-737.5323166423991,1,2,c,true,true)==
      doctest::Approx(1.4035922178637614e217).epsilon(1e-11));
}

TEST_CASE("pgw: tiny natural upper tails survive extreme rescaling") {
  // Independent 1000-digit references: check-ranges.py and check-ranges.json
  // in dev/research/evaluations/2026-11-12-pgw-dpqr-data/.
  struct Point { double x, scale, shape, exponent, upper; };
  const std::vector<Point> points{
    {3e-300, 1e-300, 1.0, 4.7256055559161645, 2.6801379583380074e-304},
    {6.551080335043532e-308, 1.0, 1.0, 9.999999999999807e+307, 2.680137958338261e-304},
    {9.999999999999998e+199, 1e+200, 3e+18, 1.8188645488006158e+222, 2.6801379583375254e-304},
    {3e+300, 1e+300, 5.963050297740191, 1.0, 9.859676543765704e-305}
  };
  for (const auto& point:points) {
    INFO("scale="<<point.scale<<" shape="<<point.shape<<" exponent="<<point.exponent);
    const double actual=cppunivariate::distributions::ppgw(point.x,point.scale,point.shape,point.exponent,false,false);
    CHECK(std::abs(actual/point.upper-1)<=1e-10);
  }
}

TEST_CASE("pgw: Weibull inverses retain the cancellation guard") {
  CHECK(cppunivariate::distributions::qpgw(-1,2,1e-308,1,false,true)==2);
  // The binary64 value exp(-1) is not the exact e^-1. At this small
  // shape the inverse cannot silently replace that displacement by zero.
  CHECK(std::isnan(cppunivariate::distributions::qpgw(std::exp(-1.),1,1e-12,1,false,false)));
}

TEST_CASE("pgw: all eight holds on the frozen sample") {
  const auto g = mltest::load_distribution_golden("pgw");
  const auto x = mltest::as_span(g.data);
  for (int mask=0; mask<8; ++mask) {
    CAPTURE(mask);
    const auto fit = cppunivariate::pgw_mle(x,1e-10,200,
        mask & 1 ? 2. : NAN,mask & 2 ? 1.5 : NAN,mask & 4 ? 2.5 : NAN);
    REQUIRE(fit.status == cppunivariate::PgwStatus::Ok);
    CHECK(fit.certified);
    CHECK(cppunivariate::outcome(fit).unique);
    if (mask & 1) CHECK(fit.scale == 2);
    if (mask & 2) CHECK(fit.shape == 1.5);
    if (mask & 4) CHECK(fit.exponent == 2.5);
    const auto evaluated = cppunivariate::pgw_mle(x,1e-10,200,fit.scale,fit.shape,fit.exponent);
    CHECK(fit.logLik == evaluated.logLik);
    CHECK(evaluated.iterations == 0);
    if (!mask) {
      CHECK(fit.scale == doctest::Approx(g.estimates.at("scale")).epsilon(mltest::kGolden_pgw).scale(0));
      CHECK(fit.shape == doctest::Approx(g.estimates.at("shape")).epsilon(mltest::kGolden_pgw).scale(0));
      CHECK(fit.exponent == doctest::Approx(g.estimates.at("exponent")).epsilon(mltest::kGolden_pgw).scale(0));
      CHECK(fit.logLik == doctest::Approx(g.logLik).epsilon(mltest::kGolden_pgw).scale(0));
    }
  }
}

TEST_CASE("pgw: stationary fit, power-scale transport and work limits") {
  const std::vector<double> v{1,2,4,4,4,8};
  const auto x = mltest::as_span(v);
  const auto f = cppunivariate::pgw_mle(x);
  REQUIRE(f.certified);
  CHECK(f.scale == doctest::Approx(3.73245537946567).epsilon(1e-11));
  CHECK(f.shape == doctest::Approx(1.94452451532915).epsilon(1e-11));
  CHECK(f.exponent == doctest::Approx(.829314314683401).epsilon(1e-11));
  CHECK(f.logLik == doctest::Approx(-12.69123170746374).epsilon(1e-12));
  const auto tiny = cppunivariate::pgw_mle(x,1e-10,200,NAN,NAN,1e-12);
  REQUIRE(tiny.certified);
  CHECK(tiny.scale == doctest::Approx(.9999999999555992).scale(0).epsilon(1e-10));
  CHECK(tiny.shape == doctest::Approx(580016338949.567).scale(0).epsilon(1e-10));
  std::vector<double> u;
  double jacobian = 0;
  for (double y : v) { u.push_back(3*y*y); jacobian += std::log(6*y); }
  std::reverse(u.begin(),u.end());
  const auto t = cppunivariate::pgw_mle(mltest::as_span(u));
  CHECK(t.certified);
  CHECK(t.scale == doctest::Approx(3*f.scale*f.scale).epsilon(1e-10));
  CHECK(t.shape == doctest::Approx(f.shape/2).epsilon(1e-10));
  CHECK(t.exponent == doctest::Approx(f.exponent).epsilon(1e-10));
  CHECK(t.logLik == doctest::Approx(f.logLik-jacobian).epsilon(1e-12));
  CHECK(cppunivariate::pgw_mle(x,0).status == cppunivariate::PgwStatus::InvalidArgument);
  CHECK(cppunivariate::pgw_mle(x,1e-10,0).status == cppunivariate::PgwStatus::InvalidArgument);
  CHECK(cppunivariate::pgw_mle(x,1e-10,1).status == cppunivariate::PgwStatus::IterationFailure);
  CHECK(cppunivariate::pgw_mle(x,1e-30,200,2,1.5).status != cppunivariate::PgwStatus::Ok);
}

TEST_CASE("pgw: optimized limits, tied endpoints and held shape") {
  const std::vector<double> v{1,1,2,4}, w{1,2,3,4,5}, pair{1,2};
  const auto t = cppunivariate::pgw_mle(mltest::as_span(v));
  const auto h = cppunivariate::pgw_mle(mltest::as_span(v),1e-10,200,1);
  for (const auto& r : {t,h}) {
    REQUIRE(r.status == cppunivariate::PgwStatus::ThresholdBoundary);
    CHECK(cppunivariate::outcome(r).certified);
    CHECK(r.stop_detail.limit_model == cppunivariate::StopModel::ThresholdWeibull);
    REQUIRE(r.stop_detail.limit_coef.size() == 3);
    CHECK(r.stop_detail.limit_coef[0] == 1);
    CHECK(r.stop_detail.limit_coef[1] == doctest::Approx(.932199045391163).epsilon(1e-12));
    CHECK(r.stop_detail.loglik_lower <= r.logLik);
    CHECK(r.stop_detail.loglik_upper >= r.logLik);
  }
  CHECK(t.stop_detail.limit_coef[2] == 0);
  CHECK(h.stop_detail.limit_coef[2] == -std::log(2.));
  CHECK(h.logLik == doctest::Approx(t.logLik-2*std::log(2.)).epsilon(1e-13));
  const auto g = cppunivariate::pgw_mle(mltest::as_span(w));
  REQUIRE(g.status == cppunivariate::PgwStatus::PowerGompertzBoundary);
  CHECK(g.certified);
  CHECK(g.stop_detail.limit_model == cppunivariate::StopModel::PowerGompertz);
  REQUIRE(g.stop_detail.limit_coef.size() == 2);
  CHECK(g.stop_detail.limit_coef[0] == doctest::Approx(4.34252469874256).epsilon(1e-12));
  CHECK(g.stop_detail.limit_coef[1] == doctest::Approx(1.81623400630141).epsilon(1e-12));
  CHECK(g.logLik == doctest::Approx(-8.48721647083337).epsilon(1e-12));
  CHECK(cppunivariate::pgw_mle(mltest::as_span(pair)).status == cppunivariate::PgwStatus::ThresholdBoundary);
  CHECK(cppunivariate::pgw_mle(mltest::as_span(pair),1e-10,200,NAN,1).status ==
        cppunivariate::PgwStatus::PowerGompertzBoundary);
}

TEST_CASE("pgw: held scale far from data, cancellation and Weibull reduction") {
  const std::vector<double> v{1,2,4}, u{1,1,std::nextafter(1.,2.)};
  const auto f = cppunivariate::pgw_mle(mltest::as_span(v),1e-10,200,1000);
  REQUIRE(f.certified);
  CHECK(f.shape == doctest::Approx(1.56886616934299).epsilon(1e-10));
  CHECK(f.exponent == doctest::Approx(6933.55681941973).epsilon(1e-10));
  const auto a = cppunivariate::pgw_mle(mltest::as_span(v),1e-10,200,2,NAN,100);
  REQUIRE(a.certified);
  CHECK(a.shape == doctest::Approx(3.12312735348226e-17).scale(0).epsilon(1e-10));
  const auto w = cppunivariate::weibull_mle(mltest::as_span(u),1e-10,200);
  const auto p = cppunivariate::pgw_mle(mltest::as_span(u),1e-10,200,NAN,NAN,1);
  REQUIRE(p.certified);
  CHECK(p.scale == w.scale);
  CHECK(p.shape == w.shape);
  CHECK(p.scale == u.back());
  CHECK(p.shape == doctest::Approx(0x1.0ee4fbb9adcbep+53).epsilon(1e-10));
  CHECK(p.logLik == doctest::Approx(104.9063933533192).epsilon(1e-12));
  const std::vector<double> y{1,2,4,8}, z{1,2,3,8};
  const auto first = cppunivariate::pgw_mle(mltest::as_span(y),1e-10,200,NAN,NAN,1);
  const auto second = cppunivariate::pgw_mle(mltest::as_span(z),1e-10,200,NAN,NAN,2);
  CHECK(first.scale == doctest::Approx(4.15801345804653).epsilon(1e-10));
  CHECK(first.shape == doctest::Approx(1.44927725328281).epsilon(1e-10));
  CHECK(second.scale == doctest::Approx(8.49747019792260).epsilon(1e-10));
  CHECK(second.shape == doctest::Approx(1.19037413265170).epsilon(1e-10));
}

TEST_CASE("pgw: constants and invalid data") {
  const std::vector<double> v{2,2,2};
  const auto x = mltest::as_span(v);
  for (const auto& r : {cppunivariate::pgw_mle(x), cppunivariate::pgw_mle(x,1e-10,200,3),
                        cppunivariate::pgw_mle(x,1e-10,200,2,NAN,2)}) {
    CHECK(r.status == cppunivariate::PgwStatus::Unbounded);
    CHECK(cppunivariate::outcome(r).reason == cppunivariate::OutcomeReason::Unbounded);
  }
  CHECK(cppunivariate::pgw_mle(x,1e-10,200,1).status == cppunivariate::PgwStatus::ThresholdBoundary);
  CHECK(cppunivariate::pgw_mle(x,1e-10,200,NAN,2).status == cppunivariate::PgwStatus::PowerGompertzBoundary);
  CHECK(cppunivariate::pgw_mle(x,1e-10,200,3,NAN,2).status == cppunivariate::PgwStatus::Ok);
  CHECK(cppunivariate::pgw_mle(x,1e-10,200,2,2).status == cppunivariate::PgwStatus::Ok);
  CHECK(cppunivariate::pgw_mle(x,1e-10,200,0).status == cppunivariate::PgwStatus::InvalidArgument);
  for (const auto& values : std::vector<std::vector<double>>{{},{0,1},{-1,1},{1,INFINITY},{NAN}}) {
    CHECK(cppunivariate::pgw_mle(mltest::as_span(values)).status == cppunivariate::PgwStatus::InvalidInput);
  }
}

TEST_CASE("pgw: held-shape shallow Gompertz boundary resolves in reciprocal exponent") {
  const std::vector<double> x{
    2.019554555880619,1.024599642380084,.4931857998120416,.9380126946590805,
    .5816824844342474,2.213492714822961,.2877578945220581,4.2053512613249415,
    4.629579156633731,.6292056626167443,.5432298625215024,3.683614577513994,
    1.9799457605975694,2.4615028379443182};
  const auto g = cppunivariate::pgw_mle(mltest::as_span(x),1e-10,200,NAN,.95);
  REQUIRE(g.status == cppunivariate::PgwStatus::PowerGompertzBoundary);
  CHECK(g.certified);
  CHECK(g.logLik == doctest::Approx(-21.878033182477012).epsilon(1e-12));
  const auto short_run = cppunivariate::pgw_mle(mltest::as_span(x),1e-10,10,NAN,.95);
  CHECK(short_run.status == cppunivariate::PgwStatus::Budget);
  CHECK(short_run.stop_detail.budget_exhausted);
  CHECK_FALSE(cppunivariate::outcome(short_run).certified);
}

TEST_CASE("pgw: only the threshold limit carries an endpoint penalty") {
  for (const auto model : {cppunivariate::StopModel::Gamma,cppunivariate::StopModel::InvGamma,
                           cppunivariate::StopModel::PowerGompertz}) {
    CHECK(cppunivariate::valid_stop_coefficients(model,{2,1}));
    CHECK_FALSE(cppunivariate::valid_stop_coefficients(model,{2,1,0}));
    CHECK_FALSE(cppunivariate::valid_stop_coefficients(model,{0,1}));
  }
  const auto threshold = cppunivariate::StopModel::ThresholdWeibull;
  CHECK(cppunivariate::valid_stop_coefficients(threshold,{2,1,0}));
  CHECK(cppunivariate::valid_stop_coefficients(threshold,{2,1,-std::log(2.)}));
  CHECK_FALSE(cppunivariate::valid_stop_coefficients(threshold,{2,1}));
  CHECK_FALSE(cppunivariate::valid_stop_coefficients(threshold,{2,1,1}));
}
