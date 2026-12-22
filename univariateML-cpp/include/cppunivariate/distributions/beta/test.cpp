#include "test_support.hpp"
#include "cppunivariate/cppunivariate.hpp"
#include "cppunivariate/distributions/beta/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <random>
#include <vector>

#define C_APPROX(x) doctest::Approx(x).epsilon(mltest::kTol)
#define C_APPROX_FD(x) doctest::Approx(x).epsilon(mltest::kFdTol)

TEST_CASE("beta") {
  auto g = mltest::load_distribution_golden("beta");
  auto r = cppunivariate::beta_mle(mltest::as_span(g.data), 1.490116e-08, mltest::kFitMaxit);
  CHECK(r.alpha == doctest::Approx(g.estimates.at("shape1")).epsilon(mltest::kGolden_beta).scale(0));
  CHECK(r.beta == doctest::Approx(g.estimates.at("shape2")).epsilon(mltest::kGolden_beta).scale(0));
  CHECK(r.logLik == doctest::Approx(g.logLik).epsilon(mltest::kGolden_beta).scale(0));
}

#undef C_APPROX
#undef C_APPROX_FD

TEST_CASE("beta dpqr: U(0,1) special case (shape1=shape2=1)") {
  CHECK(cppunivariate::distributions::dbeta(0.3, 1.0, 1.0, false) == doctest::Approx(1.0));
  CHECK(cppunivariate::distributions::pbeta(0.4, 1.0, 1.0, true, false) == doctest::Approx(0.4));
  CHECK(cppunivariate::distributions::qbeta(0.7, 1.0, 1.0, true, false) == doctest::Approx(0.7));
  // Asymmetric round-trip.
  const double q = cppunivariate::distributions::qbeta(0.6, 2.0, 5.0, true, false);
  CHECK(cppunivariate::distributions::pbeta(q, 2.0, 5.0, true, false) == doctest::Approx(0.6));
}

// Independent high-precision oracle; see quality/truth.py.
// Current failures: notes/evaluations/2026-10-29-dpqr-truth/summary.csv.
TEST_CASE("beta: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("beta",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dbeta(x, p[0], p[1], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::pbeta(x, p[0], p[1], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qbeta(x, p[0], p[1], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rbeta(rng, p[0], p[1]); });
}

TEST_CASE("beta P2 held subsets and score roots") {
  const std::vector<double> x{.2,.2,.6,.8};
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for (int mask=1;mask<4;++mask) {
    const auto r=cppunivariate::beta_mle(mltest::as_span(x),1e-12,100,
      mask&1?2:nan,mask&2?3:nan);
    REQUIRE(r.status==cppunivariate::BetaStatus::Ok);
    if(mask&1) CHECK(r.alpha==2);
    else CHECK(std::abs(cppunivariate::mean_log(mltest::as_span(x))-
      cppunivariate::special::digamma(r.alpha)+cppunivariate::special::digamma(r.alpha+r.beta))<1e-11);
    if(mask&2) CHECK(r.beta==3);
    else {
      double score=0;
      for(double v:x) score+=std::log1p(-v);
      CHECK(std::abs(score/x.size()-cppunivariate::special::digamma(r.beta)+
        cppunivariate::special::digamma(r.alpha+r.beta))<1e-11);
    }
    double ll=0;
    for(double v:x) ll+=cppunivariate::distributions::dbeta(v,r.alpha,r.beta,true);
    CHECK(r.logLik==doctest::Approx(ll).epsilon(1e-12));
  }
  CHECK(cppunivariate::beta_mle(mltest::as_span(x),1e-12,1,2).status==cppunivariate::BetaStatus::IterationFailure);
  const std::vector<double> z(5,.4);
  CHECK(cppunivariate::beta_mle(mltest::as_span(z),1e-12,100,2).status==cppunivariate::BetaStatus::Ok);
}

TEST_CASE("beta P2 held shape retains tiny log complements") {
  const std::vector<double> x(5,1e-100);
  const auto r=cppunivariate::beta_mle(mltest::as_span(x),1e-12,100,1);
  REQUIRE(r.status==cppunivariate::BetaStatus::Ok);
  CHECK(r.beta==doctest::Approx(1e100).epsilon(1e-12));
  CHECK(r.logLik==doctest::Approx(5*(100*std::log(10.0)-1)).epsilon(1e-12));
}


// Generating mpmath snippet (binary64 inputs retained exactly):
// import mpmath as mp; mp.mp.dps=100
// a,b=mp.mpf(2),mp.mpf(3)
// lp=lambda y: mp.log(mp.betainc(a,b,0,mp.exp(y),regularized=True))
// print(lp(mp.log(mp.mpf(float.fromhex('0x0.0000000000001p-1022')))))
// print(mp.exp(mp.findroot(lambda y: lp(y)+800,-400)))
TEST_CASE("beta: targeted tail and endpoint regressions") {
  CHECK(cppunivariate::distributions::pbeta(5e-324, 2.0, 3.0, true, true) == doctest::Approx(-1487.0883843735344).epsilon(1e-10));
  CHECK(cppunivariate::distributions::qbeta(-800.0, 2.0, 3.0, true, true) == doctest::Approx(7.818647138068588e-175).epsilon(1e-10));
  CHECK(cppunivariate::distributions::dbeta(0.0, 2.0, 3.0, true) == -INFINITY);
}

// import mpmath as mp; mp.mp.dps=100
// Beta(1,b) has f(0)=b, and Beta(a,1) has f(1)=a.
TEST_CASE("beta: targeted tail unit-shape endpoint limits") {
  CHECK(cppunivariate::distributions::dbeta(0,1,3,true)==doctest::Approx(std::log(3.0)));
  CHECK(cppunivariate::distributions::dbeta(1,2,1,true)==doctest::Approx(std::log(2.0)));
}

TEST_CASE("beta: P3 unfinished optimizer is a failure") {
  auto g=mltest::load_distribution_golden("beta");
  const auto x=mltest::as_span(g.data);
  CHECK(cppunivariate::beta_mle(x,1e-8,1).status==cppunivariate::BetaStatus::IterationFailure);
}

TEST_CASE("beta: symmetric median is an exact logit root") {
  CHECK(cppunivariate::distributions::qbeta(0.5,2,2,true,false)==doctest::Approx(0.5));
}

TEST_CASE("beta: TASK-132 invalid data never report success") {
  for (const auto& data : {std::vector<double>{},std::vector<double>{NAN,2.0},std::vector<double>{INFINITY,2.0},std::vector<double>{-INFINITY,2.0},std::vector<double>{-1.0,2.0},std::vector<double>{0.0,2.0},std::vector<double>{1.0,0.5},std::vector<double>{2.0,0.5}}) {
    const cppunivariate::span x{data.data(),data.size()};
    CHECK(cppunivariate::beta_mle(x,1e-8,200).status != cppunivariate::BetaStatus::Ok);
  }
}

#include "cppunivariate/distributions/beta/score.hpp"
TEST_CASE("beta: inference every free subset and MLE score") {
  std::vector<double> x{0.08,0.2,0.4,0.6,0.8};
  const auto full=cppunivariate::beta_inference(mltest::as_span(x),1.3, 2.7);
  REQUIRE(full.status==cppunivariate::InferenceStatus::Ok);
  for(unsigned mask=0; mask<4; ++mask) {
    std::vector<double> sums(2,0);
    std::array<double,4> products{};
    std::size_t rows=0;
    const auto a=cppunivariate::beta_inference(mltest::as_span(x),1.3, 2.7,mask,
      [&](const std::vector<double>& row) {++rows; for(std::size_t j=0;j<row.size();++j) { sums[j]+=row[j]; for(std::size_t k=0;k<row.size();++k) products[j*row.size()+k]+=row[j]*row[k]; }});
    REQUIRE(a.status==cppunivariate::InferenceStatus::Ok);
    CHECK(rows==x.size());
    CHECK(a.observations==x.size());
    for(std::size_t j=0;j<a.dimension;++j) {
      CHECK(a.score[j]==doctest::Approx(sums[j]));
      CHECK(a.score[j]==doctest::Approx(full.score[a.free_indices[j]]));
      for(std::size_t k=0;k<a.dimension;++k) {
        const auto dst=j*a.dimension+k, src=a.free_indices[j]*2+a.free_indices[k];
        CHECK(a.opg[dst]==doctest::Approx(full.opg[src]));
        CHECK(a.opg[dst]==doctest::Approx(products[dst]));
        CHECK(a.observed[dst]==doctest::Approx(full.observed[src]));
        CHECK(a.fisher[dst]==doctest::Approx(full.fisher[src]));
      }
    }
    const auto f=cppunivariate::beta_mle(mltest::as_span(x),1e-12,2000,(mask&1)?NAN:1.3,(mask&2)?NAN:2.7);
    REQUIRE(f.status==cppunivariate::BetaStatus::Ok);
    const auto fitted=cppunivariate::beta_inference(mltest::as_span(x),f.alpha,f.beta,mask);
    REQUIRE(fitted.status==cppunivariate::InferenceStatus::Ok);
    for(std::size_t j=0;j<fitted.dimension;++j) CHECK(std::abs(fitted.score[j])<1e-7);
  }
  CHECK(cppunivariate::beta_inference(mltest::as_span(x),1.3, 2.7,4).status==cppunivariate::InferenceStatus::InvalidSubset);
  CHECK(cppunivariate::beta_inference(cppunivariate::span{x.data(),0},1.3, 2.7).status==cppunivariate::InferenceStatus::EmptySample);
}

TEST_CASE("beta: analytic information versus log density central differences") {
  std::vector<double> x{0.4}, p{1.3,2.7};
  const auto r=cppunivariate::beta_inference(mltest::as_span(x),p[0],p[1]);
  REQUIRE(r.status==cppunivariate::InferenceStatus::Ok);
  const auto ld=[&]() {return cppunivariate::distributions::dbeta(x[0],p[0],p[1],true);};
  const double step=1e-4, base=ld();
  for(std::size_t j=0;j<2;++j) {
    const double saved=p[j];
    p[j]=saved+step; const double plus=ld();
    p[j]=saved-step; const double minus=ld(); p[j]=saved;
    CHECK(r.score[j]==doctest::Approx((plus-minus)/(2*step)).epsilon(2e-6));
    CHECK(r.observed[j*2+j]==doctest::Approx(-(plus-2*base+minus)/(step*step)).epsilon(2e-6));
  }
  p[0]+=step; p[1]+=step; const double pp=ld();
  p[1]-=2*step; const double pm=ld();
  p[0]-=2*step; const double mm=ld();
  p[1]+=2*step; const double mp=ld();
  CHECK(r.observed[1]==doctest::Approx(-(pp-pm-mp+mm)/(4*step*step)).epsilon(2e-6));
}

TEST_CASE("beta: inference validity and total normalization") {
  std::vector<double> x{.4};
  const auto one=cppunivariate::beta_inference(mltest::as_span(x),2,3);
  x.push_back(x[0]);
  const auto two=cppunivariate::beta_inference(mltest::as_span(x),2,3);
  REQUIRE(two.status==cppunivariate::InferenceStatus::Ok);
  for(std::size_t j=0;j<two.dimension;++j) CHECK(two.score[j]==doctest::Approx(2*one.score[j]));
  for(std::size_t j=0;j<two.dimension*two.dimension;++j) {
    CHECK(two.opg[j]==doctest::Approx(2*one.opg[j]));
    CHECK(two.observed[j]==doctest::Approx(2*one.observed[j]));
    CHECK(two.fisher[j]==doctest::Approx(2*one.fisher[j]));
  }
  CHECK(cppunivariate::beta_inference(mltest::as_span(x),2,-1).status==cppunivariate::InferenceStatus::InvalidParameter);
  x[0]=1;
  CHECK(cppunivariate::beta_inference(mltest::as_span(x),2,3,0).status==cppunivariate::InferenceStatus::InvalidObservation);
}

TEST_CASE("beta: small concentrated and imbalanced inference") {
  for(double a : {1e-3,1.,1e6}) for(double b : {1e-3,1.,1e6}) {
    std::vector<double> x{a/(a+b)};
    const auto r=cppunivariate::beta_inference(mltest::as_span(x),a,b);
    CHECK(r.status==cppunivariate::InferenceStatus::Ok);
    CHECK(r.fisher[0]>0);
    CHECK(r.fisher[3]>0);
    CHECK(r.fisher_condition>=1);
  }
}

TEST_CASE("beta: cancellation-safe differences obey special-function recurrences") {
  for(double z : {19.,20.,99.,100.,1000.,1e5,1e6}) {
    CHECK(cppunivariate::beta_detail::psi_increment(z,1)==doctest::Approx(1/z).epsilon(2e-12));
    CHECK(cppunivariate::beta_detail::tri_difference(z,1)==doctest::Approx(1/z/z).epsilon(2e-12));
  }
}

TEST_CASE("beta mean nuisance concentration inference") {
  std::vector<double> x{.1,.2,.4,.6,.8};cppunivariate::span data{x.data(),x.size()};
  const auto r=cppunivariate::beta_mean_inference(data,.5);
  REQUIRE(r.status==cppunivariate::InferenceStatus::Ok);
  const auto ci=cppunivariate::beta_mean_lr_interval(data,3.841458820694124);
  REQUIRE(ci.status==cppunivariate::InferenceStatus::Ok);
  CHECK(ci.lower<r.estimate);CHECK(ci.upper>r.estimate);
  for(double t:{ci.lower,ci.upper}) CHECK(cppunivariate::beta_mean_inference(data,t).likelihood_ratio.statistic==doctest::Approx(3.841458820694124).epsilon(1e-7));
}

// TASK-148. The former free fit returned status Ok with alpha 43% off for data
// near 1e-17, and wrong precisions for nearly constant data. References are
// mpmath MLEs at 60+ digits (dev/validation/beta-free-fit-check.py).
TEST_CASE("beta: free fit near the boundaries and near constant data") {
  struct Case { std::vector<double> x; double alpha, beta, logLik; };
  std::vector<Case> cases;
  const auto ramp = [](double scale, bool mirror) {
    std::vector<double> x;
    for (int i = 1; i <= 50; ++i) {
      const double v = scale * i * (1 + 0.01 * (i % 7));
      x.push_back(mirror ? 1 - v : v);
    }
    return x;
  };
  cases.push_back({ramp(1e-17, false), 2.0072808783723451, 7645386285069185.1, 1749.6542133490738});
  cases.push_back({ramp(1e-200, false), 2.0072808783723454, 7.6453862850691888e+198, 22818.307814244592});
  cases.push_back({ramp(1e-12, true), 76453743555.827302, 2.0072777888541409, 1174.0079166642071});
  {
    std::vector<double> x;
    for (int i = 1; i <= 50; ++i) x.push_back(0.3 + 1e-9 * (i - 25));
    cases.push_back({x, 302521009010145.09, 705882352676332.97, 831.7478831455809});
  }
  {
    std::vector<double> x;
    for (int i = 1; i <= 50; ++i) x.push_back(i % 2 ? 1e-30 * i : 1 - 1e-12 * i);
    cases.push_back({x, 0.018808931292276311, 0.030846739792523061, 1996.7168952952675});
  }
  for (const auto &c : cases) {
    const auto r = cppunivariate::beta_mle(mltest::as_span(c.x), 1.490116e-08, 100);
    REQUIRE(r.status == cppunivariate::BetaStatus::Ok);
    CHECK(r.alpha == doctest::Approx(c.alpha).epsilon(1e-12));
    CHECK(r.beta == doctest::Approx(c.beta).epsilon(1e-12));
    CHECK(r.logLik == doctest::Approx(c.logLik).epsilon(1e-12));
  }
}

// Independent 1600-digit exact-input reference; beta-smoke.py.
TEST_CASE("beta: centered large-shape density") {
  CHECK(cppunivariate::distributions::dbeta(0.5,100000000.0,100000000.0,true)==
        doctest::Approx(9.331122608361428).epsilon(1e-10).scale(0));
}

TEST_CASE("beta: concentrated fit logLik evaluates the returned binary64 shapes") {
  const std::vector<double> x{0.2499999999995,0.24999999999975,0.25,0.25000000000025,0.25000000000075};
  const auto r=cppunivariate::beta_mle(mltest::as_span(x),1.490116e-8,100);
  REQUIRE(r.status==cppunivariate::BetaStatus::Ok);
  double ll=0;
  for(double v:x)ll+=cppunivariate::distributions::dbeta(v,r.alpha,r.beta,true);
  CHECK(std::abs(r.logLik-ll)<=1e-10*std::max(1.,std::abs(ll)));
  // Independent 180-digit root of the two digamma scores. Strict concavity
  // makes this stationary point the unique continuous maximum.
  CHECK(r.logLik<=135.27888712924002+1e-12);
  CHECK(135.27888712924002-r.logLik<=1e-10*135.27888712924002);
  // Independent exact-input mpmath reference at the returned public shapes.
  const auto held=cppunivariate::beta_mle(mltest::as_span(x),1e-10,100,
      2.53375903435621e23,7.6012771030666e23);
  CHECK(held.logLik==doctest::Approx(135.2788871075539).epsilon(1e-12));
}

TEST_CASE("beta invalid held shapes are input failures rather than solver failures") {
  const std::vector<double> x{.2,.4,.6};
  const auto r=cppunivariate::beta_mle(mltest::as_span(x),1e-10,100,0,NAN);
  CHECK(r.status==cppunivariate::BetaStatus::InvalidInput);
}

TEST_CASE("beta: two large shapes keep their tails and quantiles") {
  namespace d=cppunivariate::distributions;
  // a, b, p, nearest double x to the quantile, and log P at that x:
  // dev/validation/beta-large/references.py. NAN marks no reference.
  struct Row {double a,b,p,x,log_tail;};
  const std::vector<Row> rows{{
      {100000,100000,1e-300,0.45865099456722,-690.7755278982146},
      {100000,100000,1e-10,0.4928881555116435,-23.02585092994058},
      {100000,100000,0.3,0.49941370187173967,-1.2039728043259272},
      {150000,4e+08,1e-300,0.0003401413773210683,-690.7755278982132},
      {150000,4e+08,1e-10,0.00036873636271828893,-23.025850929940393},
      {150000,4e+08,0.3,0.0003743513617167716,-1.2039728043259192},
      {1e+10,1e+10,1e-300,0.4998690187371627,-690.7755278984705},
      {1e+10,1e+10,1e-10,0.49997750926356344,-23.02585092996559},
      {1e+10,1e+10,0.3,0.499998145964207,-1.2039728043319795},
      {3e+12,1e+12,1e-300,0.7499919790112224,-690.7755278929261},
      {3e+12,1e+12,1e-10,0.7499986227276496,-23.025850931271034},
      {3e+12,1e+12,0.3,0.7499998864639887,-1.2039728044704943},
      {1e+18,1e+18,1e-300,0.49999998690187347,-690.775529949117},
      {1e+18,1e+18,1e-10,0.49999999775092635,-23.02585101790276},
      {1e+18,1e+18,0.3,0.4999999998145964,-1.2039728111431598},
      {1e+20,1e+10,1e-300,0.9999999998999629,-692.1871265675567},
      {1e+20,1e+10,1e-10,0.9999999998999937,-22.863911056147053},
      {1e+20,1e+10,0.3,0.9999999998999994,-1.249730539359252},
      {1e+20,3e+20,1e-300,0.24999999919790683,-690.7755397815863},
      {1e+20,3e+20,1e-10,0.24999999986227292,-23.02585368697835},
      {1e+20,3e+20,0.3,0.2499999999886464,-1.203973251320397},
      {1e+14,1e+20,1e-300,9.999952953014988e-07,-690.7755278831374},
      {1e+14,1e+20,1e-10,9.999983638679956e-07,-23.025850925487923},
      {1e+14,1e+20,0.3,9.99998947561025e-07,-1.203972804996999}}};
  for (const Row &r:rows) {
    INFO(r.a << " " << r.b << " " << r.p);
    CHECK(std::abs(d::qbeta(r.p,r.a,r.b,true,false)/r.x-1)<=4e-16);
    CHECK(std::abs(d::pbeta(r.x,r.a,r.b,true,true)/r.log_tail-1)<=1e-13);
    CHECK(std::abs(d::pbeta(r.x,r.a,r.b,true,false)/std::exp(r.log_tail)-1)<=1e-12);
    const double upper=d::pbeta(r.x,r.a,r.b,false,true);
    CHECK(std::abs(upper-std::log1p(-std::exp(r.log_tail)))<=1e-14);
  }
  // The center of a symmetric law, where the fraction returned 0.007 at 1e20.
  for (double a:{1e5,1e12,1e20,1e60,1e300}) CHECK(std::abs(d::pbeta(.5,a,a,true,false)-.5)<=1e-15);
  CHECK(d::qbeta(.3,1e300,1e300,true,false)==.5);
  CHECK(d::pbeta(.3,1e5,1e300,true,false)==1);
  // Shapes whose sum overflows refuse, without a long loop.
  CHECK(std::isnan(d::qbeta(.3,1.7e308,1.7e308,true,false)));
}
