#include "test_support.hpp"
#include "cppunivariate/distributions/lgser/mle.hpp"
#include "cppunivariate/distributions/lgser/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <cmath>
#include <limits>
#include <vector>
namespace dist = cppunivariate::distributions;
#define D_APPROX(x) doctest::Approx(x).epsilon(mltest::kTol)
#define D_APPROX_FD(x) doctest::Approx(x).epsilon(mltest::kFdTol)
namespace {
 std::vector<int> as_ints(const std::vector<double> &v) {
   std::vector<int> out;
   for (double x : v) out.push_back(static_cast<int>(x));
   return out;
 }
 cppunivariate::ispan as_ispan(const std::vector<int> &v) { return {v.data(), v.size()}; }
 }
 TEST_CASE("lgser") {
  auto g = mltest::load_distribution_golden("lgser");
  auto v = as_ints(g.data);
  auto r = cppunivariate::lgser_mle(as_ispan(v));
  CHECK(r.theta == doctest::Approx(g.estimates.at("theta")).epsilon(mltest::kGolden_lgser).scale(0));
  CHECK(r.logLik == doctest::Approx(g.logLik).epsilon(mltest::kGolden_lgser).scale(0));
}

TEST_CASE("lgser: mean just above one") {
  const std::vector<int> x{1, 1, 1, 2};
  const auto r = cppunivariate::lgser_mle(cppunivariate::ispan{x.data(), x.size()});
  REQUIRE(!r.all_ones);
  CHECK(r.theta > 0.0);
  CHECK(r.theta < 1.0);
  // mean(x) = 5/4 = -theta / ((1 - theta) log(1 - theta)).
  CHECK(-r.theta / ((1.0 - r.theta) * std::log1p(-r.theta)) == doctest::Approx(1.25).epsilon(1e-12));
}

// Independent high-precision oracle; see quality/truth.py.
// Extreme-tail and quantile references are independent of the C++ backend.
TEST_CASE("lgser: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("lgser",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dlgser(x, p[0], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::plgser(x, p[0], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qlgser(x, p[0], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rlgser(rng, p[0]); });
}

TEST_CASE("lgser: P2 every hold subset preserves coefficients and golden likelihood") {
 const auto g=mltest::load_distribution_golden("lgser");
 std::vector<int> x;for(double v:g.data)x.push_back(static_cast<int>(v));
 const double nan=std::numeric_limits<double>::quiet_NaN();
 for(unsigned mask=1;mask<2;++mask) {
   const auto r=cppunivariate::lgser_mle({x.data(),x.size()},(mask & 1)?g.estimates.at("theta"):nan);
   REQUIRE(std::isfinite(r.logLik));
   CHECK(r.logLik>=g.logLik-1e-6*x.size());
   if(mask & 1)CHECK(r.theta==g.estimates.at("theta"));
 }
}

TEST_CASE("lgser: P2 held boundary likelihood and domain") {
 const std::vector<int> x{1,2},same{1,1};
 const auto incompatible=cppunivariate::lgser_mle({x.data(),x.size()},0);
 CHECK_FALSE(std::isfinite(incompatible.logLik));
 const auto valid=cppunivariate::lgser_mle({same.data(),same.size()},0.4);
 CHECK(valid.theta==0.4);
 CHECK(std::isfinite(valid.logLik));
 const auto invalid=cppunivariate::lgser_mle({x.data(),x.size()},-1);
 CHECK_FALSE(std::isfinite(invalid.logLik));
}


TEST_CASE("lgser: extreme tails and discrete support") {
  // mpmath snippet (parameters converted from the binary64 inputs):
  // from mpmath import *; mp.dps=500
  // t=mpf(0.9)
  // d=lambda k:-t**k/(k*log(1-t)); S=lambda k:nsum(lambda j:d(j),[k+1,inf])
  // print(log(d(mpf(1e+100)))); print(log(S(mpf(6486.0))))
  // lo,hi=0,1
  // while log(S(hi))>-10000: hi*=2
  // while hi-lo>1:
  //     k=(lo+hi)//2
  //     if log(S(k))>-10000: lo=k
  //     else: hi=k
  // print(hi)
  CHECK(cppunivariate::distributions::dlgser(1e+100, 0.9, true) == doctest::Approx(-1.0536051565782628e+99).epsilon(1e-10));
  CHECK(cppunivariate::distributions::plgser(6486.0, 0.9, false, true) == doctest::Approx(-690.7840521798125).epsilon(1e-10));
  CHECK(cppunivariate::distributions::qlgser(-10000, 0.9, false, true) == 94817.0);
  CHECK(cppunivariate::distributions::dlgser(0.5, 0.9, false) == 0);
}

TEST_CASE("lgser: TASK-132 invalid counts and empty input have statuses") {
  const std::vector<int> empty, negative{-1,2}, zero(4,0), one(4,1);
  CHECK(cppunivariate::lgser_mle(cppunivariate::ispan{empty.data(),empty.size()}).status == cppunivariate::LgserStatus::InvalidInput);
  CHECK(cppunivariate::lgser_mle(cppunivariate::ispan{negative.data(),negative.size()}).status == cppunivariate::LgserStatus::InvalidInput);
  CHECK(cppunivariate::lgser_mle(cppunivariate::ispan{one.data(),one.size()}).status == cppunivariate::LgserStatus::PointMass);
}

TEST_CASE("lgser: structured stop payloads") {
  const std::vector<int> x{1,1};
  const auto r=cppunivariate::lgser_mle({x.data(),x.size()});
  REQUIRE(r.stop_detail.limit_coef.size()==1);
  CHECK(r.stop_detail.limit_model==cppunivariate::StopModel::PointMass);
  CHECK(r.stop_detail.limit_coef[0]==1);
  CHECK(r.stop_detail.limit_loglik==0);
  CHECK(r.stop_detail.candidates.size()==1);
}

#include "cppunivariate/distributions/lgser/dpqr.hpp"
namespace {
struct LgserFixedRng { double u; double runif(double,double) {return u;} };
}
TEST_CASE("lgser: inverse sampler is the quantile for every theta") {
  LgserFixedRng high{.999},middle{.5};
  CHECK(cppunivariate::distributions::rlgser(high,.1)==3);
  // log(1-theta) rounds to zero below 1e-16, where every draw is one.
  for(double theta:{1e-300,1e-20,1e-17}) CHECK(cppunivariate::distributions::rlgser(high,theta)==1);
  // Draws beyond the recurrence come from the distribution function.
  for(double theta:{.9999999,.999999999999,std::nextafter(1.,0.)}) for(auto rng:{high,middle}) {
    const double k=cppunivariate::distributions::rlgser(rng,theta);
    CAPTURE(theta);CAPTURE(k);
    CHECK(cppunivariate::distributions::plgser(k,theta,true,false)>=rng.u*(1-1e-12));
    if(k<1e15) CHECK(cppunivariate::distributions::plgser(k-1,theta,true,false)<rng.u*(1+1e-12));
    else CHECK(cppunivariate::distributions::plgser(k*(1-1e-9),theta,true,false)<rng.u);
  }
}

TEST_CASE("lgser: extreme count-tail regression") {
  CHECK(cppunivariate::distributions::plgser(1,0.9999999999999999,true,true) == doctest::Approx(-3.6037789929704576).epsilon(1e-10).scale(0));
}

TEST_CASE("lgser: slow reference discrete quantile round trips on every truth point") {
  mltest::discrete_roundtrips("lgser",
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::plgser(x,t[0],l,g);},
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::qlgser(x,t[0],l,g);});
}

TEST_CASE("lgser normalizer uses the returned theta for huge counts") {
  const std::vector<int> x{2147483647,2147483646,2147483644,2147483639,2147483636};
  const auto r=cppunivariate::lgser_mle({x.data(),x.size()});
  REQUIRE(r.status==cppunivariate::LgserStatus::Ok);
  CHECK(r.logLik==doctest::Approx(-123.673117687587994373).epsilon(1e-14));
}

#include "cppunivariate/distributions/lgser/zmlogarithmic_mle.hpp"
TEST_CASE("logarithmic hurdle parent identification depends on the hold") {
  const std::vector<int> z{0,0};const cppunivariate::ispan x{z.data(),z.size()};
  CHECK_FALSE(cppunivariate::outcome(cppunivariate::zmlogarithmic_mle(x)).unique);
  const auto held=cppunivariate::zmlogarithmic_mle(x,1e-10,200,.5);
  REQUIRE(held.status==cppunivariate::ZmlogarithmicStatus::Ok);
  CHECK(cppunivariate::outcome(held).unique);
}

TEST_CASE("zero-modified logarithmic replay retains its primary fit uncertified") {
  const std::vector<int> x{2147483646,2147483647};
  const cppunivariate::ispan sample{x.data(),x.size()};
  const auto primary=cppunivariate::lgser_mle(sample);
  REQUIRE(primary.status==cppunivariate::LgserStatus::Ok);
  const auto r=cppunivariate::zmlogarithmic_mle(sample,1e-10,1);
  REQUIRE(r.status==cppunivariate::ZmlogarithmicStatus::Ok);
  CHECK(r.prob==primary.theta);
  CHECK(r.logLik==primary.logLik);
  CHECK(cppunivariate::outcome(r).kind==cppunivariate::OutcomeKind::Estimate);
  CHECK_FALSE(cppunivariate::outcome(r).certified);
  const auto held=cppunivariate::zmlogarithmic_mle(sample,1e-10,1,NAN,.2);
  REQUIRE(held.status==cppunivariate::ZmlogarithmicStatus::Ok);
  CHECK(held.prob==primary.theta);
  CHECK(held.logLik==doctest::Approx(primary.logLik+2*std::log1p(-.2)).epsilon(1e-14));
  CHECK_FALSE(cppunivariate::outcome(held).certified);
}

TEST_CASE("lgser theta-zero evaluation is the point mass at one") {
  CHECK(cppunivariate::distributions::dlgser(0, 0, false) == 0);
  CHECK(cppunivariate::distributions::dlgser(1, 0, true) == 0);
  CHECK(cppunivariate::distributions::dlgser(2, 0, false) == 0);
  CHECK(cppunivariate::distributions::plgser(.5, 0, true, false) == 0);
  CHECK(cppunivariate::distributions::plgser(1, 0, true, false) == 1);
  CHECK(cppunivariate::distributions::plgser(1, 0, false, true) ==
        -std::numeric_limits<double>::infinity());
  for (const double p : {0., .5, 1.}) {
    CHECK(cppunivariate::distributions::qlgser(p, 0, true, false) == 1);
    CHECK(cppunivariate::distributions::qlgser(p, 0, false, false) == 1);
  }
  CHECK(std::isnan(cppunivariate::distributions::qlgser(-.5, 0, true, false)));
}

// References: dev/validation/silent-failures/counts-b.py, 20 and 30 digits.
TEST_CASE("lgser: tails near theta one match independent sums") {
  struct {double x,rest,lower,upper;} const cases[]={
    {1,9.99999999995449e-06, -2.4434803577324518, -0.0908639097003146},
    {1000000,9.99999999995449e-06, -3.610481105968759e-07, -14.834254797665828},
    {5000000,9.999999994736442e-08, -0.03534691254583597, -3.360165628339677}};
  for(const auto &c:cases) {
    CAPTURE(c.x);CAPTURE(c.rest);
    for(bool lower:{true,false}) {
      const double reference=lower?c.lower:c.upper;
      CHECK(cppunivariate::distributions::plgser(c.x,1-c.rest,lower,true)==doctest::Approx(reference).epsilon(1e-11).scale(std::abs(reference)<1?1:0));
      if(std::exp(reference)>1e-300)
        CHECK(cppunivariate::distributions::plgser(c.x,1-c.rest,lower,false)==doctest::Approx(std::exp(reference)).epsilon(1e-10).scale(0));
    }
  }
}

// Reference: the series summed by mpmath, 80 digits. theta^26 is subnormal, the
// tail is not. Replay with dpqr-sweep --case 801/lgser/extreme/0.
TEST_CASE("lgser: a subnormal power does not reach a normal tail") {
  CHECK(cppunivariate::distributions::plgser(25,6.978833476537347e-13,false,false)==
        doctest::Approx(4.7818675577139663e-306).epsilon(1e-11).scale(0));
}
