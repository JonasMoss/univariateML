#include <limits>
#include "cppunivariate/distributions/std/mle.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/lst/mle.hpp"
#include "cppunivariate/distributions/lst/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include "cppunivariate/core/finite_diff.hpp"
#include <vector>
#include <cmath>

TEST_CASE("lst: golden and analytic score") {
  auto g = mltest::load_distribution_golden("lst");
  auto r = cppunivariate::lst_mle(mltest::as_span(g.data),1e-10,200);
  CHECK(r.status == cppunivariate::LstStatus::Ok);
  // Preserve the frozen BFGS-era golden tolerance. The certificate also
  // checks the complete coefficient box against independent roots below.
  CHECK(r.mu == doctest::Approx(g.estimates.at("mu")).epsilon(mltest::kGolden_lst).scale(0));
  CHECK(r.sigma == doctest::Approx(g.estimates.at("sigma")).epsilon(mltest::kGolden_lst).scale(0));
  CHECK(r.df == doctest::Approx(g.estimates.at("df")).epsilon(mltest::kGolden_lst).scale(0));
  CHECK(r.logLik == doctest::Approx(g.logLik).epsilon(mltest::kGolden_lst).scale(0));
  cppunivariate::LstCost cost{mltest::as_span(g.data)};
  double p[3] = {r.mu,std::log(r.sigma),std::log(r.df-1.0)};
  double grad[3], numeric[3];
  cost.gradient(p,grad);
  cppunivariate::finite_diff_gradient(cost,p,numeric);
  for (int i=0;i<3;++i) {
    CHECK(std::abs(grad[i]) < 1e-3);
    CHECK(std::abs(numeric[i]) < 1e-3);
    CHECK(std::abs(grad[i]-numeric[i]) < 1e-4);
  }
}
TEST_CASE("lst: analytic gradients away from optimum") {
  const std::vector<double> x = {-3,-1,0,1,8};
  for (double df : {1.1,2.0,10.0,20000.0}) {
    cppunivariate::LstCost cost{mltest::as_span(x)};
    double p[3] = {0.3,std::log(1.2),std::log(df-1)};
    double a[3], b[3];
    cost.gradient(p,a);
    cppunivariate::finite_diff_gradient(cost,p,b);
    for (int j=0;j<3;++j) CHECK(a[j] == doctest::Approx(b[j]).epsilon(1e-5));
  }
}
TEST_CASE("lst: faces and collapse guard") {
  std::vector<double> x;
  for (int i=0;i<200;++i) x.push_back(cppunivariate::special::qt((i+0.5)/200,0.8,true,false));
  auto c = cppunivariate::lst_mle(mltest::as_span(x),1e-7,300);
  CHECK(c.status == cppunivariate::LstStatus::Ok);
  CHECK(c.df == 1.0);
  for (int i=0;i<200;++i) x[i] = cppunivariate::special::qnorm((i+0.5)/200,0,1,true,false);
  CHECK(cppunivariate::lst_mle(mltest::as_span(x),1e-7,300).status == cppunivariate::LstStatus::NormalBoundary);
  for (const std::vector<double> normal : {std::vector<double>{0,1}, {0,0,1,2}})
    CHECK(cppunivariate::lst_mle(mltest::as_span(normal),1e-7,200).status == cppunivariate::LstStatus::NormalBoundary);
  const std::vector<double> constant{1,1,1,1};
  CHECK(cppunivariate::lst_mle(mltest::as_span(constant),1e-7,200).status == cppunivariate::LstStatus::Unbounded);
}
TEST_CASE("lst: dpqr location-scale convention and tails") {
  cppunivariate::distributions::StdRng<> rng(123);
  for (double df : {0.5,1.0,1.5,3.0,10.0}) {
    for (double p : {0.001,0.2,0.8,0.999}) {
      const double q = cppunivariate::distributions::qlst(p,2,3,df,true,false);
      CHECK(cppunivariate::distributions::plst(q,2,3,df,true,false) == doctest::Approx(p));
      CHECK(cppunivariate::distributions::qlst(std::log(p),2,3,df,false,true) ==
            doctest::Approx(cppunivariate::distributions::qlst(p,2,3,df,false,false)));
      CHECK(cppunivariate::distributions::dlst(q,2,3,df,true) == doctest::Approx(cppunivariate::special::dt((q-2)/3,df,true)-std::log(3.0)));
    }
    CHECK(std::isfinite(cppunivariate::distributions::rlst(rng,2,3,df)));
  }
}

TEST_CASE("lst: a wide gap certifies the Cauchy endpoint in original units (#121)") {
  // Independent roots and values from dev/validation/silent-failures/student.py.
  for (double unit : {1., -1., 1e-200, 1e200}) {
    CAPTURE(unit);
    const std::vector<double> x{3*unit,unit,1e9*unit,0.,2*unit};
    const auto r = cppunivariate::lst_mle(mltest::as_span(x));
    REQUIRE(r.status == cppunivariate::LstStatus::Ok);
    const auto o = cppunivariate::outcome(r);
    CHECK(o.certified);
    CHECK(o.uniqueness_known);
    CHECK(o.unique);
    CHECK(r.restricted == 16u);
    CHECK(r.df == 1);
    CHECK(r.mu/unit == doctest::Approx(1.50000000140453146).epsilon(1e-10));
    CHECK(r.sigma/std::abs(unit) == doctest::Approx(1.21274862195597915).epsilon(1e-10));
    CHECK(r.logLik + 5*std::log(std::abs(unit)) == doctest::Approx(-49.9191209195464133).epsilon(1e-10));
  }
  const std::vector<double> x{0,1,2,3,1e300};
  const auto r = cppunivariate::lst_mle(mltest::as_span(x));
  REQUIRE(r.status == cppunivariate::LstStatus::Ok);
  CHECK(r.certified);
  CHECK(r.df == 1);
  CHECK(r.logLik == doctest::Approx(-1390.023645045081).epsilon(1e-10));
  const auto small = cppunivariate::lst_mle_certified(mltest::as_span(x),1e-10,200,0);
  CHECK(small.status == cppunivariate::LstStatus::CertificateBudget);
  CHECK_FALSE(cppunivariate::t_wide_detail::solve(mltest::as_span(x),1e-10,1).excludes_larger);
  CHECK_FALSE(cppunivariate::t_wide_detail::solve(mltest::as_span(x),1e-20,200).excludes_larger);
  const std::vector<double> tied{0,0,1,1e300};
  CHECK_FALSE(cppunivariate::t_wide_detail::solve(mltest::as_span(tied),1e-10,200).loglik.valid());
}

TEST_CASE("lst: fixed df score, ties and validation") {
  const std::vector<double> x = {-5,-2,-1,0,0,1,2,9};
  for (double df : {1.0,2.5,10.0}) {
    auto r = cppunivariate::lst_mle_fixed_df(mltest::as_span(x),df,1e-8,5000);
    REQUIRE(r.status == cppunivariate::LstStatus::Ok);
    CHECK(r.df == df);
    cppunivariate::LstCost cost{mltest::as_span(x),df};
    double p[2] = {r.mu,std::log(r.sigma)}, g[2];
    cost.gradient(p,g);
    CHECK(std::hypot(r.sigma*g[0],g[1]) < 1e-8);
    CHECK(r.logLik == doctest::Approx(-cost(p)).epsilon(1e-12));
  }
  for (double df : {0.0,-1.0,std::numeric_limits<double>::infinity()})
    CHECK(cppunivariate::lst_mle_fixed_df(mltest::as_span(x),df,1e-8,100).status == cppunivariate::LstStatus::InvalidDf);
  const std::vector<double> tied = {0,0,0,1};
  CHECK(cppunivariate::lst_mle_fixed_df(mltest::as_span(tied),2,1e-8,100).status == cppunivariate::LstStatus::Unbounded);
  CHECK(cppunivariate::lst_mle_fixed_df(mltest::as_span(tied),3,1e-8,100).status == cppunivariate::LstStatus::ScaleBoundary);
  CHECK(cppunivariate::lst_mle_fixed_df(mltest::as_span(tied),4,1e-8,5000).status == cppunivariate::LstStatus::Ok);
  CHECK(cppunivariate::lst_mle_fixed_df(mltest::as_span(x),3,1e-12,0).status == cppunivariate::LstStatus::IterationFailure);
}

// Independent high-precision oracle; see quality/truth.py.
// Current failures: notes/evaluations/2026-10-29-dpqr-truth/summary.csv.
TEST_CASE("lst: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("lst",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dlst(x, p[0], p[1], p[2], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::plst(x, p[0], p[1], p[2], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qlst(x, p[0], p[1], p[2], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rlst(rng, p[0], p[1], p[2]); });
}

TEST_CASE("lst: every held golden subset preserves coefficients and likelihood") {
  const auto g=mltest::load_distribution_golden("lst");
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(int mask=1;mask<8;++mask) {
    CAPTURE(mask);
    const auto r=cppunivariate::lst_mle(mltest::as_span(g.data),1e-8,1000,((mask & 1) ? g.estimates.at("mu") : nan),((mask & 2) ? g.estimates.at("sigma") : nan),((mask & 4) ? g.estimates.at("df") : nan));
    // TASK-385: both joint holds (location, scale) certify.
    if(mask==1||mask==2)CHECK(r.certified);
    if(mask & 1)CHECK(r.mu==g.estimates.at("mu"));
    if(mask & 2)CHECK(r.sigma==g.estimates.at("sigma"));
    if(mask & 4)CHECK(r.df==g.estimates.at("df"));
    CHECK(r.status==cppunivariate::LstStatus::Ok);
    CHECK(std::isfinite(r.logLik));
    CHECK(r.logLik>=g.logLik-1e-6*g.data.size());
  }
}

TEST_CASE("lst: held-location half ties compare the normal face") {
  const double nan=std::numeric_limits<double>::quiet_NaN();
  const std::vector<double> x={0,1};
  CHECK(cppunivariate::lst_mle(mltest::as_span(x),1e-8,200,0,nan,nan).status==cppunivariate::LstStatus::Unbounded);
}

TEST_CASE("lst: held profiles preserve extreme units") {
  const std::vector<double> x={-2,-.5,0,.7,3};
  const double nan=std::numeric_limits<double>::quiet_NaN();
  const auto base=cppunivariate::lst_mle(mltest::as_span(x),1e-8,200,0,nan,1e20);
  for(double unit:{1e-300,1e300}) {
    auto y=x;for(double& v:y)v*=unit;
    const auto fit=cppunivariate::lst_mle(mltest::as_span(y),1e-8,200,0,nan,1e20);
    CHECK(fit.sigma/unit==doctest::Approx(base.sigma).epsilon(1e-8));
    CHECK(fit.logLik+x.size()*std::log(unit)==doctest::Approx(base.logLik).epsilon(1e-8));
  }
  CHECK(base.sigma==doctest::Approx(std::sqrt(2.748)).epsilon(mltest::kFitReferenceTol).scale(0));
}


// Generating mpmath snippet (binary64 inputs retained exactly):
// import mpmath as mp; mp.mp.dps=100
// n=mp.mpf(3); x=mp.mpf(1e300)
// print(-mp.log(mp.beta(n/2,mp.mpf('.5')))-mp.log(n)/2-(n+1)/2*mp.log1p(x*x/n))
// ls=lambda y: mp.log(mp.betainc(n/2,mp.mpf('.5'),0,n/(n+mp.exp(2*y)),regularized=True)/2)
// print(mp.exp(mp.findroot(lambda y: ls(y)+800,800/n)))
TEST_CASE("lst: targeted tail and endpoint regressions") {
  CHECK(cppunivariate::distributions::dlst(1e+300, 0.0, 1.0, 3.0, true) == doctest::Approx(-2761.905775865142).epsilon(1e-10));
  CHECK(cppunivariate::distributions::qlst(-800.0, 0.0, 1.0, 3.0, false, true) == doctest::Approx(6.698981179231598e+115).epsilon(1e-10));
}

// import mpmath as mp; mp.mp.dps=100
// n=mp.mpf(3); s=mp.mpf(1e-300); x=mp.mpf(1e300)
// c=(n/2-1)*mp.log(n)-mp.log(mp.beta(n/2,mp.mpf('.5')))
// print(mp.exp(mp.log(s)+(c+2200)/n),c-n*mp.log(x/s))
// The omitted Student tail correction is O((x/s)**-2), below 1e-1200.
TEST_CASE("lst: targeted tail scaling before exponentiation") {
  CHECK(cppunivariate::distributions::qlst(-2200,0,1e-300,3,false,true)
        == doctest::Approx(3.13882410493767e18).epsilon(1e-10));
  CHECK(cppunivariate::distributions::plst(1e300,0,1e-300,3,false,true)
        == doctest::Approx(-4144.5554439502375).epsilon(1e-10));
  CHECK(cppunivariate::distributions::dlst(1e300,0,1e-300,3,true)
        == doctest::Approx(-4834.232359559784).epsilon(1e-10));
}


TEST_CASE("lst: P3 restrictions and closed faces") {
 const std::vector<double> x{-100,-2,-.01,0,.01,2,100};const auto data=mltest::as_span(x);
 const auto f=cppunivariate::lst_mle(data,1e-8,1000); REQUIRE(f.status==cppunivariate::LstStatus::Ok);
 CHECK(f.df==1);CHECK(f.restricted==16u);
 const auto h=cppunivariate::lst_mle(data,1e-8,1000,0,1,.5);
 CHECK(h.status==cppunivariate::LstStatus::Ok);CHECK(h.restricted==0u);
}

TEST_CASE("lst: profile search evaluates each grid point once") {
  const std::vector<double> grid{-1.0,0.0,1.0};
  int grid_calls=0;
  const auto result=cppunivariate::lst_detail::maximize([&](double x) {
    if (x==-1.0 || x==0.0 || x==1.0) ++grid_calls;
    return -x*x;
  },grid,1e-8,0);
  CHECK(result.point==0.0);
  CHECK_FALSE(result.converged);
  CHECK(grid_calls==3);
}

TEST_CASE("lst: verified extreme conditional bracket") {
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(double unit:{1.0,1e100}) {
    const std::vector<double> x{0,1e-300*unit,unit};
    const auto r=cppunivariate::lst_mle(mltest::as_span(x),1e-10,200,0,nan,1);
    REQUIRE(r.status==cppunivariate::LstStatus::Ok);
    CHECK(r.sigma/unit==doctest::Approx(1e-300).epsilon(1e-9).scale(1e-300));
    CHECK(r.logLik+3*std::log(unit)==doctest::Approx(-std::log(1e-300)-3*std::log(cppunivariate::pi)-std::log(2.0)).epsilon(1e-10));
  }
  const std::vector<double> tiny{0,1e-300,1};
  CHECK(cppunivariate::lst_mle(mltest::as_span(tiny),1e-10,1,0,nan,1).status==cppunivariate::LstStatus::IterationFailure);
  const std::vector<double> edge{0,std::numeric_limits<double>::denorm_min(),1};
  CHECK(cppunivariate::lst_mle(mltest::as_span(edge),1e-10,200,0,nan,1).status==cppunivariate::LstStatus::IterationFailure);
  const double big=std::numeric_limits<double>::max();
  const std::vector<double> opposite{big,-big,0};
  const auto wide=cppunivariate::lst_mle(mltest::as_span(opposite),1e-10,200,big,nan,1);
  REQUIRE(wide.status==cppunivariate::LstStatus::Ok);
  CHECK(wide.sigma/big==doctest::Approx(std::sqrt((std::sqrt(73.0)-5)/6)).epsilon(1e-9));
  CHECK(std::isfinite(wide.logLik));
}

TEST_CASE("lst: face comparison cannot resolve rounded extreme objectives") {
  const double magnitude=1e20;
  CHECK(cppunivariate::compare_face(-magnitude,-magnitude,2e-8)==cppunivariate::FaceComparison::NumericalTie);
  CHECK(cppunivariate::compare_face(-magnitude,-2*magnitude,2e-8)==cppunivariate::FaceComparison::FirstWins);
  CHECK(cppunivariate::compare_face(-2*magnitude,-magnitude,2e-8)==cppunivariate::FaceComparison::SecondWins);
  CHECK(cppunivariate::compare_face(-10.,-10.,2e-8)==cppunivariate::FaceComparison::FirstWins);
}

TEST_CASE("lst: audited huge held-parameter magnitude") {
  const double nan=std::numeric_limits<double>::quiet_NaN();
  std::vector<double> x{1,2};
  cppunivariate::span s{x.data(),x.size()};
  const auto r=cppunivariate::lst_mle(s,1e-6,200,0,1e-10,nan);
  CHECK(r.status==cppunivariate::LstStatus::Ok);
  CHECK(std::isfinite(r.logLik));
  CHECK(r.status!=cppunivariate::LstStatus::NormalBoundary);
}

TEST_CASE("lst: certificate root boxes, bounded refusals and exact sample faces") {
  const auto g=mltest::load_distribution_golden("lst");
  const auto r=cppunivariate::t_certificate(mltest::as_span(g.data),1);
  REQUIRE(r.status==cppunivariate::TCertificateStatus::Finite);
  CHECK(r.coefficient_lower[0]<0.07455070888521645);
  CHECK(r.coefficient_upper[0]>0.07455070888521645);
  CHECK(r.coefficient_lower[2]<3.0242427094268456);
  CHECK(r.coefficient_upper[2]>3.0242427094268456);
  CHECK(r.profiles<=4096);
  for(int budget:{0,1}) {
    const auto b=cppunivariate::t_certificate(mltest::as_span(g.data),1,budget);
    CHECK(b.status==cppunivariate::TCertificateStatus::Budget);
    CHECK(b.profiles<=budget);
    CHECK(std::isnan(b.mu));
  }
  const std::vector<double> balanced{0,0,1,1},constant{2,2,2},invalid{0,1,INFINITY};
  CHECK(cppunivariate::t_certificate(mltest::as_span(balanced),1).status==cppunivariate::TCertificateStatus::Normal);
  CHECK(cppunivariate::t_certificate(mltest::as_span(constant),1).status==cppunivariate::TCertificateStatus::Unbounded);
  CHECK(cppunivariate::t_certificate(mltest::as_span(invalid),1).status==cppunivariate::TCertificateStatus::InvalidData);
  CHECK_FALSE((cppunivariate::t_cert_detail::I(1)/cppunivariate::t_cert_detail::I(-1,1)).valid());
}

TEST_CASE("lst: interior Student maxima near the Cauchy restriction (#163)") {
  // Rows 65 (stalled subdivision) and 296 (failed nuisance ball) of the
  // seeded replay. References from the independent 50-digit score solve.
  std::vector<double> small{
    -3.273002812044101, -2.9116081878620714, -0.8289376022028432,
    -0.6089681379397437, 0.6600538509577984, 1.165356302529143,
    1.5365861350855199, 1.9357655499945277, 2.143391304058082, 32.089573006445356};
  const std::vector<double> wide{
    -143.68006119377554, -1.6872863597658416, -1.6202720513557647,
    -1.5451288072034128, -1.1332966335116834, -1.1168703382817768,
    -0.9392283056374996, -0.8909676338546175, -0.6306110893153856,
    -0.5101358441243, -0.4055695813476122, -0.3230111528688159,
    -0.28299940773699006, -0.11968298745243597, 0.07286480132631144,
    0.19756318548661536, 0.5535776941513915, 0.5663989262037709,
    0.5674615761808792, 0.6458655965764313, 0.6661260423189139,
    1.103789101218414, 1.2081386760593478, 1.4319969931346421,
    1.4658636921098784, 1.6808572060746816, 2.9090554158257818,
    3.361538170681897, 4.149227072282328, 28.91991886951387};
  const auto check=[](const std::vector<double>& data, std::array<double,3> reference) {
    CAPTURE(reference[2]);
    const auto x=mltest::as_span(data);
    const auto proof=cppunivariate::t_certificate(x,1);
    REQUIRE(proof.status==cppunivariate::TCertificateStatus::Finite);
    CHECK(proof.coefficient_lower[2]>1);
    const auto fit=cppunivariate::lst_mle(x);
    REQUIRE(fit.status==cppunivariate::LstStatus::Ok);
    CHECK(fit.certified);
    CHECK(fit.singleton_proved);
    CHECK(fit.restricted==0);
    const std::array<double,3> coef{{fit.mu,fit.sigma,fit.df}};
    for(int j=0;j<3;++j){
      CHECK(proof.coefficient_lower[j]<reference[j]);
      CHECK(proof.coefficient_upper[j]>reference[j]);
      CHECK(std::abs(coef[j]-reference[j])<1e-10*std::abs(reference[j]));
    }
  };
  check(small,{0.7184614008250844,1.4688420881564996,1.0722026197350916});
  check(wide,{0.06804861450265687,0.9474862132789923,1.0369305939527491});

  // The curvature box can include the restriction, but the root box must
  // exclude it. Move the outlier to put the root ~1e-11 above the floor.
  small.back()=39.68589241164029;
  check(small,{0.7568802087538908,1.4211114700486907,1.0000015});
  small.back()=39.68608265759837;
  const auto unresolved=cppunivariate::t_certificate(mltest::as_span(small),1);
  CHECK(unresolved.status==cppunivariate::TCertificateStatus::NumericalFailure);
  CHECK_FALSE(unresolved.stop_detail.comparison_tie);
  const auto local=cppunivariate::lst_mle(mltest::as_span(small));
  REQUIRE(local.status==cppunivariate::LstStatus::Ok);
  CHECK_FALSE(local.certified);
  CHECK_FALSE(local.singleton_proved);

  small.back()=40;
  CHECK(cppunivariate::t_certificate(mltest::as_span(small),1).status==
        cppunivariate::TCertificateStatus::Cauchy);
}

TEST_CASE("lst: certificate cancellation margins at series cutoffs") {
  // Independent 80-digit values, generated by the retained arithmetic checker.
  for(double u:{std::nextafter(.01,0.),.01,std::nextafter(.01,1.)}) {
    const auto remainder=cppunivariate::t_cert_detail::lr(cppunivariate::t_cert_detail::I(u));
    const auto positive=cppunivariate::t_cert_detail::nl(cppunivariate::t_cert_detail::I(u));
    const auto negative=cppunivariate::t_cert_detail::nl(cppunivariate::t_cert_detail::I(-u));
    CHECK(remainder.lo<0.000049669146831917154);
    CHECK(remainder.hi>0.000049669146831917154);
    CHECK(positive.lo<0.000099336653377651115);
    CHECK(positive.hi>0.000099336653377651115);
    CHECK(negative.lo<0.000100670013377905084);
    CHECK(negative.hi>0.000100670013377905084);
  }
}

TEST_CASE("lst: certificate resolves retained competing shape maxima") {
  // Independent 80-digit roots and weighted counterexamples from TASK-140.
  {
    const std::vector<double> support{-3.3753182637169354,-1.2713352565886626,-0.8001089566898665,0.4550011648748676,0.4631607376683885,0.48440591294209223,1.2931658287635732};
    const std::vector<int> counts{1,11,8,11,7,8,9};
    std::vector<double> x;for(std::size_t j=0;j<support.size();++j)x.insert(x.end(),counts[j],support[j]);
    for(double floor:{1.,2.}){
      const auto r=cppunivariate::t_certificate(mltest::as_span(x),floor);
      REQUIRE(r.status==cppunivariate::TCertificateStatus::Finite);
      CHECK(r.profiles<2000);
      CHECK(r.coefficient_lower[0]<0.020343843626779073);
      CHECK(r.coefficient_upper[0]>0.020343843626779073);
      CHECK(r.coefficient_lower[1]<0.9693130976148451);
      CHECK(r.coefficient_upper[1]>0.9693130976148451);
      CHECK(r.coefficient_lower[2]<33.90540690730407);
      CHECK(r.coefficient_upper[2]>33.90540690730407);
    }
  }
  {
    const std::vector<double> support{-2.5267827738984026,-1.3086958612269082,-0.917311177389449,-0.7470612434645413,-0.6822670978323393,0.5175256317384838,0.8692557396694677};
    const std::vector<int> counts{2,1,4,4,1,8,11};
    std::vector<double> x;for(std::size_t j=0;j<support.size();++j)x.insert(x.end(),counts[j],support[j]);
    for(double floor:{1.,2.}){
      const auto r=cppunivariate::t_certificate(mltest::as_span(x),floor);
      REQUIRE(r.status==cppunivariate::TCertificateStatus::Finite);
      CHECK(r.profiles<2000);
      CHECK(r.coefficient_lower[0]<0.01964559936858695);
      CHECK(r.coefficient_upper[0]>0.01964559936858695);
      CHECK(r.coefficient_lower[1]<0.9797749809886654);
      CHECK(r.coefficient_upper[1]>0.9797749809886654);
      CHECK(r.coefficient_lower[2]<49.705241724474675);
      CHECK(r.coefficient_upper[2]>49.705241724474675);
    }
  }
}

TEST_CASE("lst: certificate closes the shallow retained normal sample") {
  const std::vector<double> x{0.050954662455960954,-0.41009991819347347,-0.27514948570271125,1.738894665940981,0.7827929830488856,-0.6094885407586247,0.16676804415486185,2.1605246276102874,-0.2387465089482371,-2.306020779595189,0.7712778390740149,0.868444961637359,1.0920372377409862,-0.6483986076864828,0.46991123089786935,-0.42877220249733083,-0.6711991838272713,-0.02262549573968949,-1.4089791730105745,0.03065718253139144,0.7394838316847435,-0.9188201716268543,-0.9824239413172151,-1.2717118121176605,0.7072827328968989,1.1005705147845657,-0.31552546144261623,0.24877221879696262,-0.7638326991319095,-0.8839285063895818,0.6899451665252806,-0.06974028824316554,-0.497841648238298,0.8381413762133866,-0.26457437687827884,-0.38679889567518655,-0.1278879326472602,-0.06134395969980899,-1.9342834627670904,-0.9650194594318576,0.12782341531106875,-0.5397482053246428,1.393079864160065,-1.8866780642217882,0.48159934707033075,0.37619107597635915,-0.7842379492323549,0.16661327780961455,0.06570257810373901,1.5033378387590548,-1.5584653425173214,0.5575584145186088,-0.7733568166152429,0.17687773844287813,-0.453478962001212,-2.6420087840828708,-2.0359122776319354,0.40101402508509254,2.637322231411576,-1.2594962766931357,0.896216299275718,-1.124759799790428,-0.31742515720096587,-0.3950423506433641,2.0094231968658294,0.6377817892826372,1.362962386207389,0.4899601440673617,0.7184328548359303,0.7179914812225302,0.616123650652679,0.2661075130421014,-0.6585341582181332,-1.012868755256849,-0.5993024660073559,1.0810268064227586,0.5679558382979852,1.3096494218560304,0.8540889501811413,-1.3334550306342379};
  for(double floor:{1.,2.}) {
    const auto r=cppunivariate::t_certificate(mltest::as_span(x),floor);
    REQUIRE(r.status==cppunivariate::TCertificateStatus::Finite);
    CHECK(r.profiles<2000);
    CHECK(r.coefficient_lower[2]<218.257164105);
    CHECK(r.coefficient_upper[2]>218.257164105);
    // A smaller explicit budget refuses, preserving witnesses and no estimate.
    const auto b=cppunivariate::t_certificate(mltest::as_span(x),floor,40);
    CHECK(b.status==cppunivariate::TCertificateStatus::Budget);
    CHECK(b.profiles==40);
    CHECK(std::isnan(b.mu));
    CHECK(std::isfinite(b.stop_detail.loglik_lower));
    CHECK(b.stop_detail.loglik_upper==INFINITY);
  }
}

TEST_CASE("work budgets: unit multipliers widen before multiplication and saturate") {
  CHECK(cppunivariate::solver_budget(1)==1);
  CHECK(cppunivariate::certificate_budget(1)==128);
  CHECK(cppunivariate::enumeration_budget(1)==100000);
  CHECK(cppunivariate::enumeration_budget(100000)==10000000000LL);
  CHECK(cppunivariate::enumeration_budget(2147483647)==10000000000LL);
  CHECK(cppunivariate::certificate_budget(2147483647)==12800000LL);
  CHECK(cppunivariate::solver_budget(0)==0);
}

TEST_CASE("lst and std: iterlim scales certificate budget and preserves witnesses") {
  const std::vector<double> x{0.050954662455960954,-0.41009991819347347,-0.27514948570271125,1.738894665940981,0.7827929830488856,-0.6094885407586247,0.16676804415486185,2.1605246276102874,-0.2387465089482371,-2.306020779595189,0.7712778390740149,0.868444961637359,1.0920372377409862,-0.6483986076864828,0.46991123089786935,-0.42877220249733083,-0.6711991838272713,-0.02262549573968949,-1.4089791730105745,0.03065718253139144,0.7394838316847435,-0.9188201716268543,-0.9824239413172151,-1.2717118121176605,0.7072827328968989,1.1005705147845657,-0.31552546144261623,0.24877221879696262,-0.7638326991319095,-0.8839285063895818,0.6899451665252806,-0.06974028824316554,-0.497841648238298,0.8381413762133866,-0.26457437687827884,-0.38679889567518655,-0.1278879326472602,-0.06134395969980899,-1.9342834627670904,-0.9650194594318576,0.12782341531106875,-0.5397482053246428,1.393079864160065,-1.8866780642217882,0.48159934707033075,0.37619107597635915,-0.7842379492323549,0.16661327780961455,0.06570257810373901,1.5033378387590548,-1.5584653425173214,0.5575584145186088,-0.7733568166152429,0.17687773844287813,-0.453478962001212,-2.6420087840828708,-2.0359122776319354,0.40101402508509254,2.637322231411576,-1.2594962766931357,0.896216299275718,-1.124759799790428,-0.31742515720096587,-0.3950423506433641,2.0094231968658294,0.6377817892826372,1.362962386207389,0.4899601440673617,0.7184328548359303,0.7179914812225302,0.616123650652679,0.2661075130421014,-0.6585341582181332,-1.012868755256849,-0.5993024660073559,1.0810268064227586,0.5679558382979852,1.3096494218560304,0.8540889501811413,-1.3334550306342379};
  for(double floor:{1.,2.}) {
    const auto stop=cppunivariate::t_certificate(mltest::as_span(x),floor,-1,7);
    REQUIRE(stop.status==cppunivariate::TCertificateStatus::Budget);
    CHECK(stop.profiles==896);
    CHECK(stop.stop_detail.budget_exhausted);
    CHECK(std::isfinite(stop.stop_detail.loglik_lower));
    CHECK_FALSE(stop.stop_detail.candidates.empty());
    CHECK(cppunivariate::t_certificate(mltest::as_span(x),floor,-1,20).status==cppunivariate::TCertificateStatus::Finite);
  }
}

TEST_CASE("lst: held-scale screening matches exhaustive location nominations") {
  // Recreate the original grid and evaluate every nomination with LstCost.
  const std::vector<std::vector<double>> samples{
    {-100,-40,-1,-.5,0,.5,1,40,100}, {-3,3}, {-3,-3,-1,0,1,3,3},
    {-1e8,-1.2,-.4,.1,.3,.9,1.7,1000}, {-8,-8,-8,-1,.1,.15,.2,5,10}
  };
  for(const auto& x:samples)for(double s:{.0001,.7,3.}) {
    auto grid=x;
    for(std::size_t j=1;j<x.size();++j)for(int k=1;k<8;++k)
      grid.push_back(x[j-1]+(x[j]-x[j-1])*k/8);
    for(double v:x)for(double delta:{-.5*s,.5*s})
      if(v+delta>x.front() && v+delta<x.back())grid.push_back(v+delta);
    std::sort(grid.begin(),grid.end());
    grid.erase(std::unique(grid.begin(),grid.end()),grid.end());
    for(double df:{1.,2.00001,3.,1e6})for(int budget:{1,200}) {
      CAPTURE(x.front());CAPTURE(s);CAPTURE(df);CAPTURE(budget);
      const cppunivariate::LstCost cost{mltest::as_span(x),df,true};
      const auto ll=[&](double mu) {
        const double p[]={mu,std::log(s)};
        return -cost(p);
      };
      const auto full=cppunivariate::lst_detail::maximize(ll,grid,1e-10*s,budget);
      const auto r=cppunivariate::lst_detail::conditional(mltest::as_span(x),df,NAN,s,1e-10,budget);
      if(full.converged) {
        REQUIRE(r.status==cppunivariate::LstStatus::Ok);
        CHECK(r.mu==full.point);
        CHECK(r.logLik==ll(full.point));
      } else CHECK(r.status==cppunivariate::LstStatus::IterationFailure);
    }
  }
}

TEST_CASE("lst: location exclusions cover adjacent refinement points and tolerate ties") {
  std::vector<double> grid;
  for(int i=-64;i<=64;++i)grid.push_back(i);
  const auto upper=[](double a,double b) {
    const double d=std::clamp(0.,a,b);
    return -d*d;
  };
  const auto skip=cppunivariate::lst_detail::location_exclusions(grid,1,1,1,0,upper);
  REQUIRE(skip.size()==grid.size());
  CHECK(skip.front());CHECK(skip.back());
  for(int j=63;j<=65;++j)CHECK_FALSE(skip[j]);
  const auto tied=cppunivariate::lst_detail::location_exclusions(grid,1,1,1,0,
    [&](double a,double b){return 1e-18*upper(a,b);});
  CHECK(std::count(tied.begin(),tied.end(),true)==0);
  CHECK(cppunivariate::lst_detail::location_exclusions(grid,1,1e-300,1,0,upper).empty());
}

TEST_CASE("lst: held-scale certificate isolates competing maxima and retains ties") {
  const std::vector<double> two{-3,3};
  const auto tie=cppunivariate::lst_mle(mltest::as_span(two),1e-7,200,NAN,1,3);
  REQUIRE(tie.status==cppunivariate::LstStatus::CertificateTie);
  CHECK(tie.stop_detail.comparison_tie);
  REQUIRE(tie.stop_detail.candidates.size()==2);
  // For two symmetric observations, maxima are +/-sqrt(a^2-df*sigma^2).
  for(const auto& c:tie.stop_detail.candidates)CHECK(std::abs(c.coef[0])==doctest::Approx(std::sqrt(6.)).epsilon(mltest::kFitReferenceTol).scale(0));
  const std::vector<double> one{-1,1};
  const auto unique=cppunivariate::lst_mle(mltest::as_span(one),1e-7,200,NAN,1,3);
  REQUIRE(unique.status==cppunivariate::LstStatus::Ok);
  CHECK(std::abs(unique.mu)<1e-8);
  const std::vector<double> asymmetric{-3,-2,0,1,5};
  const auto fit=cppunivariate::lst_mle(mltest::as_span(asymmetric),1e-7,200,NAN,1,3);
  REQUIRE(fit.status==cppunivariate::LstStatus::Ok);
  CHECK(fit.mu==doctest::Approx(-.3210104101280357).epsilon(mltest::kFitReferenceTol).scale(0));
  const auto budget=cppunivariate::t_location_detail::solve(mltest::as_span(two),1,3,0);
  CHECK(budget.failure==1);
  CHECK(budget.detail.budget_exhausted);
  CHECK(std::isfinite(budget.detail.loglik_lower));
  CHECK_FALSE(budget.detail.candidates.empty());
}

TEST_CASE("lst: held-location scale bracket proves coefficient accuracy and collapse values") {
  const std::vector<double> x{0,1};
  const auto equality=cppunivariate::lst_mle(mltest::as_span(x),1e-7,200,0,NAN,1);
  REQUIRE(equality.status==cppunivariate::LstStatus::ScaleBoundary);
  CHECK(equality.stop_detail.limit_loglik==doctest::Approx(-2*std::log(cppunivariate::pi)));
  const std::vector<double> symmetric{-3,3};
  for(double df:{.25,1.,3.,1e20,1e300}){
    const auto fit=cppunivariate::lst_mle(mltest::as_span(symmetric),1e-7,200,0,NAN,df);
    REQUIRE(fit.status==cppunivariate::LstStatus::Ok);
    CHECK(fit.sigma==doctest::Approx(3).epsilon(1e-9));
  }
  const auto small=cppunivariate::lst_mle(mltest::as_span(symmetric),1e-7,1,0,NAN,3);
  CHECK(small.status!=cppunivariate::LstStatus::Ok);
}

TEST_CASE("lst: fixed-shape joint root inclusion works up to normal-sized shape") {
  const std::vector<double> x{-2,-1,0,1,3};
  for(double df:{1.,3.,1e20,1e300}) {
    const auto fit=cppunivariate::lst_mle(mltest::as_span(x),1e-7,500,NAN,NAN,df);
    REQUIRE(fit.status==cppunivariate::LstStatus::Ok);
    double mu=fit.mu,scale=fit.sigma;
    CHECK(cppunivariate::t_location_detail::joint_inclusion(mltest::as_span(x),df,500,mu,scale));
    CHECK(mu==doctest::Approx(fit.mu).epsilon(1e-8));
    CHECK(scale==doctest::Approx(fit.sigma).epsilon(1e-8));
  }
}

TEST_CASE("lst: non-Cauchy held-location equality has the correct scale-zero value") {
  const std::vector<double> x{0,0,0,1};
  const auto r=cppunivariate::lst_mle(mltest::as_span(x),1e-7,200,0,NAN,3);
  REQUIRE(r.status==cppunivariate::LstStatus::ScaleBoundary);
  const double c=cppunivariate::special::lgamma(2)-cppunivariate::special::lgamma(1.5)-.5*std::log(3*cppunivariate::pi);
  CHECK(r.stop_detail.limit_loglik==doctest::Approx(4*c+2*std::log(3)).epsilon(1e-12));
}

TEST_CASE("lst: subunit joint shape stops with a witness rather than an EM maximum") {
  const std::vector<double> x{-5,-4,-3,-2,-1,1,2,3,4,5};
  const auto r=cppunivariate::lst_mle(mltest::as_span(x),1e-7,200,NAN,NAN,.5);
  REQUIRE(r.status==cppunivariate::LstStatus::NonUniqueSymmetry);
  CHECK(std::isnan(r.mu));CHECK(std::isnan(r.sigma));
  CHECK(std::isfinite(r.stop_detail.loglik_lower));
  CHECK(r.stop_detail.loglik_upper==INFINITY);
  CHECK_FALSE(r.stop_detail.candidates.empty());
}

TEST_CASE("lst: held scale has a certified decreasing-shape Cauchy regime") {
  const std::vector<double> x{-100,-2,-.01,0,.01,2,100};
  const auto proof=cppunivariate::t_location_detail::decreasing_shape(mltest::as_span(x),1,200);
  REQUIRE(proof.result==1);
  CHECK(proof.evaluations<cppunivariate::certificate_budget(200));
  const auto r=cppunivariate::lst_mle(mltest::as_span(x),1e-7,200,NAN,1,NAN);
  REQUIRE(r.status==cppunivariate::LstStatus::Ok);
  CHECK(r.df==1);CHECK(r.restricted==16u);CHECK(std::abs(r.mu)<1e-8);
  CHECK(r.iterations<=cppunivariate::certificate_budget(200));
  const auto small=cppunivariate::lst_mle(mltest::as_span(x),1e-7,1,NAN,1,NAN);
  CHECK(small.status!=cppunivariate::LstStatus::Ok);
}

TEST_CASE("lst: subunit joint equality is a numerical refusal, not a selected face") {
  const std::vector<double> x{-1,0,1};
  const auto r=cppunivariate::lst_mle_fixed_df(mltest::as_span(x),.5,1e-7,200);
  REQUIRE(r.status==cppunivariate::LstStatus::NumericalFailure);
  CHECK(std::isfinite(r.stop_detail.loglik_lower));
  CHECK(r.stop_detail.limit_coef.empty());
}

TEST_CASE("lst: fused collapse comparison does not manufacture rational equality") {
  const std::vector<double> x{0,1,2,3};
  const double df=1./3;
  REQUIRE(df*3==1); // Rounded multiplication hides the negative exact exponent.
  REQUIRE(cppunivariate::libm::fma(df,3.,-1.)<0);
  const auto held=cppunivariate::lst_mle(mltest::as_span(x),1e-7,200,0,NAN,df);
  CHECK(held.status==cppunivariate::LstStatus::Unbounded);
  const auto joint=cppunivariate::lst_mle_fixed_df(mltest::as_span(x),df,1e-7,200);
  CHECK(joint.status==cppunivariate::LstStatus::Unbounded);
}

TEST_CASE("lst: location candidate bounds evaluate the rounded physical coefficient") {
  const double center=1e7;
  const std::vector<double> x{center,center,std::nextafter(center,INFINITY),center+1};
  const auto r=cppunivariate::t_location_detail::solve(mltest::as_span(x),1e-4,3,500);
  REQUIRE(r.failure==0);
  REQUIRE_FALSE(r.detail.candidates.empty());
  for(const auto& candidate:r.detail.candidates){
    const double p[2]={candidate.coef[0],std::log(candidate.coef[1])};
    const double ll=-cppunivariate::LstCost{mltest::as_span(x),3,true}(p);
    CHECK(ll>=candidate.loglik_lower);CHECK(ll<=candidate.loglik_upper);
  }
}

TEST_CASE("lst: joint numerical witnesses retain the represented translated likelihood") {
  const double a=1e7,b=std::nextafter(a,INFINITY),c=std::nextafter(b,INFINITY),d=std::nextafter(c,INFINITY);
  const std::vector<double> x{a,b,c,d};
  const auto r=cppunivariate::lst_mle_fixed_df(mltest::as_span(x),3,1e-7,500);
  REQUIRE(r.status==cppunivariate::LstStatus::Ok);
  CHECK_FALSE(r.certified);
  CHECK(r.sigma==doctest::Approx((b-a)*std::sqrt((5+2*std::sqrt(13.))/12)).epsilon(1e-10).scale(0));
  const double stored[2]={r.mu,std::log(r.sigma)};
  CHECK(r.logLik==doctest::Approx(-cppunivariate::LstCost{mltest::as_span(x),3,true}(stored)).epsilon(1e-13));
  REQUIRE_FALSE(r.stop_detail.candidates.empty());
  for(const auto& candidate:r.stop_detail.candidates){
    const double p[2]={candidate.coef[0],std::log(candidate.coef[1])};
    const double ll=-cppunivariate::LstCost{mltest::as_span(x),3,true}(p);
    CHECK(ll>=candidate.loglik_lower);CHECK(ll<=candidate.loglik_upper);
  }
  CHECK(r.stop_detail.loglik_upper==INFINITY);
}

TEST_CASE("lst: balanced Cauchy midpoint rounding cannot return an endpoint as a maximizer") {
  const double a=1e7,b=std::nextafter(a,INFINITY);
  const std::vector<double> x{a,a,b,b};
  const auto r=cppunivariate::lst_mle_fixed_df(mltest::as_span(x),1,1e-7,200);
  REQUIRE(r.status==cppunivariate::LstStatus::NumericalFailure);
  REQUIRE_FALSE(r.stop_detail.candidates.empty());
  const auto& candidate=r.stop_detail.candidates.front();
  const double p[2]={candidate.coef[0],std::log(candidate.coef[1])};
  const double ll=-cppunivariate::LstCost{mltest::as_span(x),1,true}(p);
  CHECK(ll>=candidate.loglik_lower);CHECK(ll<=candidate.loglik_upper);
  CHECK(r.stop_detail.loglik_upper==INFINITY);
}

TEST_CASE("lst: joint critical shape carries the proved global collapse supremum") {
  const std::vector<double> x{0,0,0,1};
  const auto r=cppunivariate::lst_mle_fixed_df(mltest::as_span(x),3,1e-7,200);
  REQUIRE(r.status==cppunivariate::LstStatus::ScaleBoundary);
  REQUIRE(r.stop_detail.limit_coef.size()==2);
  CHECK(r.stop_detail.limit_coef[0]==0);CHECK(r.stop_detail.limit_coef[1]==3);
  const double c=cppunivariate::special::lgamma(2)-cppunivariate::special::lgamma(1.5)-.5*std::log(3*cppunivariate::pi);
  const double limit=4*c+2*std::log(3);
  CHECK(r.stop_detail.loglik_lower<=limit);CHECK(r.stop_detail.loglik_upper>=limit);
  CHECK(r.stop_detail.limit_model==cppunivariate::StopModel::TCollapsePath);
}

TEST_CASE("lst: representable Cauchy location is projected onto the maximizing curve") {
  const double a=1e7,b=std::nextafter(a,INFINITY),c=std::nextafter(b,INFINITY),d=std::nextafter(c,INFINITY);
  const std::vector<double> x{a,a,d,d};
  const auto r=cppunivariate::lst_mle_fixed_df(mltest::as_span(x),1,1e-7,200);
  REQUIRE(r.status==cppunivariate::LstStatus::Ok);
  CHECK(r.mu>a);CHECK(r.mu<d);
  CHECK(r.sigma/(b-a)==doctest::Approx(std::sqrt(2.)).epsilon(mltest::kFitReferenceTol).scale(0));
  CHECK(r.logLik==doctest::Approx(-4*(std::log(cppunivariate::pi)+std::log(d-a))).epsilon(1e-12));
}

TEST_CASE("lst: finite data with an unrepresentable range stop as a numerical failure") {
  const std::vector<double> x{-1e308,0,1e308};
  const auto r=cppunivariate::lst_mle_fixed_df(mltest::as_span(x),3,1e-7,200);
  CHECK(r.status==cppunivariate::LstStatus::NumericalFailure);
  CHECK(std::isnan(r.mu));CHECK(std::isnan(r.sigma));
  CHECK(r.stop_detail.loglik_upper==INFINITY);
}

TEST_CASE("lst: held solver caps preserve physical finite witnesses") {
  const std::vector<double> x{-3,-1,.2,1,8};
  const auto r=cppunivariate::lst_mle_fixed_df(mltest::as_span(x),3,1e-7,1);
  REQUIRE(r.status==cppunivariate::LstStatus::IterationFailure);
  REQUIRE_FALSE(r.stop_detail.candidates.empty());
  CHECK(std::isfinite(r.stop_detail.loglik_lower));CHECK(r.stop_detail.loglik_upper==INFINITY);
}

TEST_CASE("lst: held-scale location precision uses empirical spread") {
  const std::vector<double> x{-2,-1,0,1,3};
  const auto r=cppunivariate::lst_mle(mltest::as_span(x),1e-7,500,NAN,1e100,3);
  REQUIRE(r.status==cppunivariate::LstStatus::Ok);
  CHECK(std::abs(r.mu-.2)<=1e-7*std::max(.2,r.sigma));
  CHECK(r.mu==doctest::Approx(.2).epsilon(1e-7));
  const double tiny=std::numeric_limits<double>::denorm_min();
  const std::vector<double> subnormal{tiny,2*tiny};
  const auto s=cppunivariate::lst_mle(mltest::as_span(subnormal),1e-7,500,0,NAN,.001);
  CHECK(s.status==cppunivariate::LstStatus::NumericalFailure);
}

TEST_CASE("lst: uncertified free-shape searches still stop on solver exhaustion") {
  const auto g=mltest::load_distribution_golden("lst");
  for(int mask:{1,2,3}) {
    const auto r=cppunivariate::lst_mle(mltest::as_span(g.data),1e-8,1,
      mask&1?g.estimates.at("mu"):NAN,mask&2?g.estimates.at("sigma"):NAN,NAN);
    CHECK(r.status==(mask==2?cppunivariate::LstStatus::CertificateBudget:mask==3?cppunivariate::LstStatus::NumericalFailure:cppunivariate::LstStatus::IterationFailure));
  }
}

TEST_CASE("lst: shape-only certificate agrees with the independent 80-digit root") {
  const auto g=mltest::load_distribution_golden("lst");
  const auto r=cppunivariate::lst_mle(mltest::as_span(g.data),1e-8,200,g.estimates.at("mu"),g.estimates.at("sigma"),NAN);
  REQUIRE(r.status==cppunivariate::LstStatus::Ok);
  CHECK(r.df==doctest::Approx(3.024242709426846).epsilon(mltest::kFitReferenceTol).scale(0));
  CHECK(r.logLik==doctest::Approx(-898.624781104657356037).epsilon(1e-12));
  const std::vector<double> x{-1,1};
  const auto normal=cppunivariate::lst_mle(mltest::as_span(x),1e-8,200,0,1,NAN);
  REQUIRE(normal.status==cppunivariate::LstStatus::NormalBoundary);
  CHECK(normal.stop_detail.limit_model==cppunivariate::StopModel::Norm);
  CHECK(normal.stop_detail.limit_coef==std::vector<double>{0,1});
  const auto stopped=cppunivariate::lst_mle(mltest::as_span(g.data),1e-8,1,g.estimates.at("mu"),g.estimates.at("sigma"),NAN);
  CHECK(stopped.status!=cppunivariate::LstStatus::Ok);
  CHECK(std::isfinite(stopped.stop_detail.loglik_lower));
}

TEST_CASE("lst: subunit joint global uniqueness fails under strict atom inequalities") {
  const std::vector<double> x{-100,-99,0,99,100};
  const double B=10000,C=9801;
  // At location zero the unique scale score root has a=df*s^2 below.
  const auto a=(cppunivariate::t_cert_detail::root(cppunivariate::t_cert_detail::I(4*(B+C)*(B+C)+20*B*C))-2*(B+C))/10;
  const auto central_scale=cppunivariate::t_cert_detail::root(a*2);
  cppunivariate::t_cert_detail::Sum difference;
  for(double v:x){
    const auto left=cppunivariate::t_cert_detail::log1p(cppunivariate::t_cert_detail::sq((cppunivariate::t_cert_detail::I(v)-99.5)/.5)*2);
    const auto right=cppunivariate::t_cert_detail::log1p(cppunivariate::t_cert_detail::sq(cppunivariate::t_cert_detail::I(v)/central_scale)*2);
    difference.add((right-left)*.75);
  }
  const auto gap=difference.get()+cppunivariate::t_cert_detail::log(central_scale/.5)*5;
  REQUIRE(gap.valid());CHECK(gap.lo>.44);CHECK(gap.hi<.45);
  // Strict atoms give existence. This witness beats every fit at zero;
  // reflection therefore forces at least two distinct global maximizers.
  const auto stopped=cppunivariate::lst_mle_fixed_df(mltest::as_span(x),.5,1e-8,200);
  REQUIRE(stopped.status==cppunivariate::LstStatus::NonUniqueSymmetry);
  REQUIRE(stopped.stop_detail.candidates.size()==2);
  for(const auto& point:stopped.stop_detail.candidates){
    const double p[2]={point.coef[0],std::log(point.coef[1])};
    const double ll=-cppunivariate::LstCost{mltest::as_span(x),.5,true}(p);
    CHECK(ll>=point.loglik_lower);CHECK(ll<=point.loglik_upper);
  }
}

TEST_CASE("lst: shape-only holds allow a certified shape below one half") {
  const std::vector<double> x{-100,100};
  const auto r=cppunivariate::lst_mle(mltest::as_span(x),1e-8,200,0,1,NAN);
  REQUIRE(r.status==cppunivariate::LstStatus::Ok);
  CHECK(r.df>0);CHECK(r.df<.5);
  CHECK(r.restricted==0u);
  CHECK(r.logLik> -10000-std::log(2*cppunivariate::pi));
}

TEST_CASE("lst: free-shape held solver stops retain admissible witnesses and unknown upper bounds") {
  const auto g=mltest::load_distribution_golden("lst");
  for(int mask:{1,2,3}) {
    const auto r=cppunivariate::lst_mle(mltest::as_span(g.data),1e-8,1,
      mask&1?g.estimates.at("mu"):NAN,mask&2?g.estimates.at("sigma"):NAN,NAN);
    REQUIRE(r.status!=cppunivariate::LstStatus::Ok);
    CHECK(r.stop_detail.loglik_upper==INFINITY);
    CHECK(std::isfinite(r.stop_detail.loglik_lower));
    CHECK_FALSE(r.stop_detail.candidates.empty());
    for(const auto& candidate:r.stop_detail.candidates) {
      REQUIRE(candidate.coef.size()==3);
      const double point[2]={candidate.coef[0],std::log(candidate.coef[1])};
      const double ll=-cppunivariate::LstCost{mltest::as_span(g.data),candidate.coef[2],true}(point);
      CHECK(ll>=candidate.loglik_lower);CHECK(ll<=candidate.loglik_upper);
    }
  }
}

TEST_CASE("lst: shape-only certificate refuses unjustifiable requested coefficient precision") {
  const auto g=mltest::load_distribution_golden("lst");
  const auto r=cppunivariate::lst_mle(mltest::as_span(g.data),1e-20,200,g.estimates.at("mu"),g.estimates.at("sigma"),NAN);
  CHECK(r.status!=cppunivariate::LstStatus::Ok);
  CHECK(r.stop_detail.loglik_upper==INFINITY);
  CHECK(std::isfinite(r.stop_detail.loglik_lower));
}

TEST_CASE("lst: default-budget certificates at the regression tolerance") {
  const auto g=mltest::load_distribution_golden("lst");
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(int mask=1;mask<=3;++mask) {
    CAPTURE(mask);
    const auto r=cppunivariate::lst_mle(mltest::as_span(g.data),1.220703e-4,200,
      mask&1?g.estimates.at("mu"):nan,
      mask&2?g.estimates.at("sigma"):nan,nan);
    REQUIRE(r.status==cppunivariate::LstStatus::Ok);
    CHECK(r.certified);
    CHECK(r.logLik>=g.logLik-1e-6*g.data.size());
  }
}

TEST_CASE("lst: normal-relative value bounds reject a dominated near-normal point") {
  const std::vector<double> x={-1,2};
  cppunivariate::StopDetail point;
  cppunivariate::t_shape_detail::retain_point(mltest::as_span(x),.2,1.5297058413452655,8886110.5205078721,false,point);
  const auto fit=cppunivariate::norm_mle(mltest::as_span(x),.2,NAN);
  const auto normal=cppunivariate::t_shape_detail::normal_point(mltest::as_span(x),fit.mean,fit.sd);
  REQUIRE(point.candidates.size()==1);
  REQUIRE(normal.candidates.size()==1);
  CHECK(point.candidates[0].loglik_upper-point.loglik_lower<1e-9);
  CHECK(cppunivariate::t_shape_detail::dominated(point,normal));
  CHECK(point.candidates.size()==2);
  const auto r=cppunivariate::lst_mle(mltest::as_span(x),1.220703e-4,200,.2,NAN,NAN);
  CHECK(r.status==cppunivariate::LstStatus::NormalBoundary);
  CHECK(r.certified);
}

TEST_CASE("lst: signed normal profile covers every finite shape at actual holds") {
  std::vector<double> x;
  for(int j=0;j<100;++j)x.push_back(cppunivariate::special::qnorm((j+.5)/100.,0,1,true,false));
  for(int mask:{1,2}){
    const double mu=mask==1?0:NAN,scale=mask==2?1:NAN;
    const auto proof=cppunivariate::t_signed_detail::solve(mltest::as_span(x),mu,scale,false,200);
    REQUIRE(proof.proved);CHECK(proof.coefficient_upper<0);CHECK(proof.cutoff>proof.lower_shape);
    CHECK(proof.evaluations<=cppunivariate::certificate_budget(200));
    const auto result=cppunivariate::lst_mle(mltest::as_span(x),1e-8,200,mu,scale,NAN);
    CHECK(result.status==cppunivariate::LstStatus::NormalBoundary);CHECK(result.certified);
    CHECK(std::isfinite(result.stop_detail.loglik_upper));
  }
}

TEST_CASE("lst: signed face zero and uncertain coefficients make no claim") {
  std::vector<cppunivariate::t_cert_detail::I> q{0,0,0,0,3,3};
  const auto zero=cppunivariate::t_signed_detail::coefficient(q,false);
  CHECK(zero.lo<=0);CHECK(zero.hi>=0);
  q={1,4};
  const auto value=cppunivariate::t_signed_detail::coefficient(q,false);
  CHECK(value.lo<=1.25);CHECK(value.hi>=1.25);
}

TEST_CASE("lst: compact cover refuses normal when its negative leading term hides a finite winner") {
  std::vector<double> x;for(int j=0;j<3;++j){x.push_back(-.001);x.push_back(.001);}
  for(int j=0;j<2;++j){x.push_back(-1);x.push_back(1);}
  const auto proof=cppunivariate::t_signed_detail::solve(mltest::as_span(x),0,NAN,false,200);
  CHECK_FALSE(proof.proved);CHECK(proof.coefficient_upper<0);
  // An independent finite witness disproves the face; the budgeted cover
  // may remain unresolved without locating this narrow scale optimum.
  cppunivariate::StopDetail witness;
  cppunivariate::t_shape_detail::retain_point(mltest::as_span(x),0,.001,.2,false,witness);
  REQUIRE_FALSE(witness.candidates.empty());
  const auto normal=cppunivariate::norm_mle(mltest::as_span(x),0,NAN);
  const auto face=cppunivariate::t_shape_detail::normal_point(mltest::as_span(x),0,normal.sd);
  CHECK(witness.loglik_lower>face.candidates[0].loglik_upper);
  const auto fit=cppunivariate::lst_mle(mltest::as_span(x),1e-8,200,0,NAN,NAN);
  CHECK(fit.status==cppunivariate::LstStatus::Ok);CHECK_FALSE(fit.certified);
}

TEST_CASE("lst: zero normal profile coefficient preserves uncertified legacy search") {
  const double a=std::sqrt(9+4*std::sqrt(6.));
  const std::vector<double> x{-a,a,-1,1,-1,1,-1,1};
  const auto proof=cppunivariate::t_signed_detail::solve(mltest::as_span(x),0,NAN,false,200);
  CHECK_FALSE(proof.proved);CHECK(proof.coefficient_lower<=0);CHECK(proof.coefficient_upper>=0);
  const auto fit=cppunivariate::lst_mle(mltest::as_span(x),1e-8,200,0,NAN,NAN);
  CHECK(fit.status==cppunivariate::LstStatus::Ok);CHECK_FALSE(fit.certified);
}

TEST_CASE("lst: inverse-shape score enclosures retain the normal cancellation") {
  const auto g=cppunivariate::t_signed_detail::scaled_gamma({32,1e6},false);
  REQUIRE(g.valid());CHECK(g.lo>.249);CHECK(g.hi<=.25);
  const auto ratio=cppunivariate::t_signed_detail::remainder_ratio({0,1});
  REQUIRE(ratio.valid());CHECK(ratio.lo<=.1931471805599453094);CHECK(ratio.hi==.5);
}

TEST_CASE("lst: a broad inherited scale bracket contracts by uniform monotone signs") {
  cppunivariate::t_signed_detail::Engine e;
  e.free_scale=true;e.n=2;e.maxit=200;e.q={.4,1.6};
  cppunivariate::t_cert_detail::I p(-5,5);
  CHECK(e.nuisance(.01,p.lo).lo>0);CHECK(e.nuisance(.01,p.hi).hi<0);
  REQUIRE(e.scale_box(100,p,true));
  CHECK(p.hi-p.lo<1e-9);CHECK(p.lo>-1);CHECK(p.hi<1);
}

TEST_CASE("lst: scalar root inclusion refreshes curvature after contraction") {
  const std::vector<double> x{
    0.75720486532275033,0.078164112246018269,-0.29617000018298156,0.050073394207876487,
    1.0344803503783386,-1.8705333801050186,-3.0989867299391776,0.90730333404638741,
    0.86382261359534596,0.96758662859438438,-2.1019173105838753,0.92132097699594229,
    0.036567641718837307,1.4540366392763326,-1.3249887416131778,1.8563850477064809,
    0.1116342606423634,0.82160146027238912,1.052750325400404,-0.26650613879082141,
    -0.056457642305623237,-0.70494265187825933,1.6655563810952159,-0.89923880231305531,
    0.75255399723301819,1.2416742840838393,0.19691343696481184,0.48281862013640198,
    0.47676973303520387,0.16249408360302275,1.2896057451399137,1.2237821902695254,
    -0.49720872015426054,0.22303829922632412,0.97071652876075509,-0.29379211607275513,
    -0.88709293449384896,0.1573121349613944,-0.91759370430874165,-0.87160768908349917,
    -1.0101932449454551,0.27404867073227768,-1.4213256807182235,-0.32019158419304417,
    2.2647456405063782,1.1884078696369769,-0.09363209189861052,0.12587651816843237,
    1.0681883028736228,0.16552218950837555,-1.0151526789594714,0.7577305226233213,
    -1.1747273207870981,-0.37395687570530867,-1.707127708692465,-1.0711494510562174,
    1.5766445114569931,-2.1286971407445163,-2.3761726139159434,-1.213674694998772,
    0.56454955707753385,-0.37330024029843223,-0.60150897220800825,0.42511880543734426
  };
  const auto result=cppunivariate::lst_mle(mltest::as_span(x),1e-10,200,0,1,NAN);
  REQUIRE(result.status==cppunivariate::LstStatus::Ok);CHECK(result.certified);
  CHECK(result.df==doctest::Approx(18.49267086468155611686).epsilon(1e-10));
}

TEST_CASE("lst: positive-series shape remainder avoids the direct subtraction seam") {
  const auto value=cppunivariate::t_shape_detail::shape_remainder(.011);
  REQUIRE(value.valid());
  CHECK(value.hi-value.lo<1e-16);
  CHECK(value.lo>0);
  const auto old=cppunivariate::t_cert_detail::shape_remainder(.011);
  CHECK(value.hi-value.lo<old.hi-old.lo);
}

#include "cppunivariate/distributions/std/dpqr.hpp"
#include "cppunivariate/distributions/sstd/dpqr.hpp"
#include "cppunivariate/distributions/ht/dpqr.hpp"
#include "cppunivariate/distributions/st/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
TEST_CASE("Student extreme shapes retain normal tails and terminating samplers") {
  for(double nu:{1e8,1e16,1e100,std::numeric_limits<double>::max()}) {
    CHECK(std::isfinite(cppunivariate::distributions::psstd(0,0,1,nu,2)));
    for(double p:{.01,.25,.5,.75,.99}) {
      CAPTURE(nu);CAPTURE(p);
      const double q=cppunivariate::distributions::qlst(p,0,1,nu,true,false);
      CHECK(q==doctest::Approx(cppunivariate::special::qnorm(p,0,1,true,false)).epsilon(1e-6));
      CHECK(cppunivariate::distributions::plst(q,0,1,nu,true,false)==doctest::Approx(p).epsilon(1e-10));
      const double s=cppunivariate::distributions::qsstd(p,0,1,nu,2);
      CHECK(cppunivariate::distributions::psstd(s,0,1,nu,2)==doctest::Approx(p).epsilon(1e-10));
      const double h=cppunivariate::distributions::qht(p,0,nu,1,true,false);
      CHECK(cppunivariate::distributions::pht(h,0,nu,1,true,false)==doctest::Approx(p).epsilon(1e-10));
      const double t=cppunivariate::distributions::qst(p,0,1,2,nu,true,false);
      CAPTURE(t);
      if(nu>1e99) {
        const double expected=cppunivariate::distributions::qsn(p,0,1,2,true,false);
        CHECK(t==doctest::Approx(expected).epsilon(1e-9));
      }
      CHECK(cppunivariate::distributions::pst(t,0,1,2,nu,true,false)==doctest::Approx(p).epsilon(1e-9));
    }
    cppunivariate::distributions::StdRng<> rng(163);
    for(int i=0;i<100;++i) {
      CHECK(std::isfinite(cppunivariate::distributions::rstd(rng,0,1,nu)));
      CHECK(std::isfinite(cppunivariate::distributions::rsstd(rng,0,1,nu,2)));
      CHECK(std::isfinite(cppunivariate::distributions::rst(rng,0,1,2,nu)));
      CHECK(std::isfinite(cppunivariate::distributions::rht(rng,0,nu,1)));
    }
  }
}

TEST_CASE("Student huge-shape logarithmic tails survive backend underflow") {
  for(double nu:{1e100,std::numeric_limits<double>::max()}) {
    for(double x:{10.,40.,100.,1000.}) {
      const double lp=cppunivariate::distributions::plst(x,0,1,nu,false,true);
      CHECK(lp==doctest::Approx(cppunivariate::special::normal_log_upper(x)).epsilon(1e-12));
      CHECK(cppunivariate::distributions::qlst(lp,0,1,nu,false,true)==doctest::Approx(x).epsilon(1e-10));
    }
    CHECK(cppunivariate::distributions::dlst(1e-10,0,1,nu,true)==doctest::Approx(cppunivariate::special::log_t_mode(nu)).epsilon(1e-14));
  }
}

TEST_CASE("half Student huge shapes retain relative accuracy near zero") {
  for(double nu:{1e8,1e100,std::numeric_limits<double>::max()}) {
    for(double p:{1e-100,1e-12,1e-8,1e-4}) {
      const double x=cppunivariate::distributions::qht(p,0,nu,1,true,false);
      const double got=cppunivariate::distributions::pht(x,0,nu,1,true,false);
      CHECK(got/p==doctest::Approx(1.).epsilon(1e-10));
    }
  }
}

TEST_CASE("Student samplers reject an unrepresentable gamma shape") {
  cppunivariate::distributions::StdRng<> rng(163);
  const double nu=std::numeric_limits<double>::denorm_min();
  CHECK(std::isnan(cppunivariate::distributions::rlst(rng,0,1,nu)));
  CHECK(std::isnan(cppunivariate::distributions::rht(rng,0,nu,1)));
  CHECK(std::isnan(cppunivariate::distributions::rst(rng,0,1,2,nu)));
}

TEST_CASE("large gamma sampler retains its scaled fluctuations") {
  cppunivariate::distributions::StdRng<> rng(163);
  double sum=0,square=0;
  for(int i=0;i<10000;++i) {
    const double z=(rng.rgamma(1e6,2)/2-1e6)/1000;
    REQUIRE(std::isfinite(z));sum+=z;square+=z*z;
  }
  CHECK(std::abs(sum/10000)<.04);
  CHECK(std::abs(square/10000-1)<.05);
}

#include "cppunivariate/distributions/sged/dpqr.hpp"
TEST_CASE("skew samplers reject overflowing standardization") {
  struct FixedRng {
    double rt(double) {return .5;}
    double rgamma(double,double) {return 1e-10;}
    double runif(double a,double b) {return (a+b)/2;}
  } rng;
  for(double nu:{10.,std::numeric_limits<double>::max()}) {
    CHECK(std::isnan(cppunivariate::distributions::rsstd(rng,0,1,nu,std::numeric_limits<double>::max())));
    CHECK(std::isnan(cppunivariate::distributions::rsged(rng,0,1,nu,std::numeric_limits<double>::max())));
  }
}

TEST_CASE("Student density square overflow retains the scaled radius") {
  const double nu=std::numeric_limits<double>::max();
  // Independent 360-digit values: tail-extreme-data/std-overflow-oracle.py.
  const double rows[][2]={
    {1.3407807929942597e+154,-6.2303296397089188e+307},
    {1.4e+154,-6.6272046396795535e+307},
  };
  for(const auto& row:rows) {
    CHECK(cppunivariate::distributions::dstd(row[0],0,1,nu,true)/row[1]==doctest::Approx(1.).epsilon(1e-12));
    CHECK(cppunivariate::distributions::dsstd(row[0],0,1,nu,1,true)/row[1]==doctest::Approx(1.).epsilon(1e-12));
    CHECK(cppunivariate::distributions::dlst(row[0],0,1,nu,true)/row[1]==doctest::Approx(1.).epsilon(1e-12));
    CHECK(cppunivariate::distributions::dht(row[0],0,nu,1,true)/row[1]==doctest::Approx(1.).epsilon(1e-12));
    CHECK(cppunivariate::distributions::dstd(row[0],0,1,nu,false)==0);
  }
  // The raw difference overflows, but the exact scaled displacement is two.
  // Independent 240-digit normal-limit oracle: dpqr-extreme-data/skew-overflow.py.
  CHECK(cppunivariate::distributions::psstd(1e308,-1e308,1e308,nu,2)==doctest::Approx(0.95873377826037).epsilon(1e-12));
  CHECK(cppunivariate::distributions::dsstd(1e308,-1e308,1e308,nu,2,true)==doctest::Approx(-711.9341554033035).epsilon(1e-12));
  CHECK(std::isnan(cppunivariate::distributions::pht(1e308,-1e308,nu,1e308,true,false)));
  CHECK(std::isnan(cppunivariate::distributions::dht(1e308,-1e308,nu,1e308,true)));
}

// Independent 70-digit direct-density stationary roots: acc-fb-t-data/oracle.py.
TEST_CASE("lst held accuracy stationary reference 30618") {
 const std::vector<double> x{-3.0,-1.0,-0.4,0.2,0.8,1.1,2.0,5.0};
 const auto r=cppunivariate::lst_mle({x.data(),x.size()},1e-10,200,NAN,NAN,0.4);
 REQUIRE(r.status==cppunivariate::LstStatus::Ok);
 CHECK(std::abs(r.mu-(0.5815210488489929))<=1e-10*0.7487878603207752);
 CHECK(std::abs(r.sigma-(0.7487878603207752))<=1e-10*0.7487878603207752);
 CHECK(r.df==0.4);
 CHECK_FALSE(r.certified);
}
TEST_CASE("lst held accuracy stationary reference 30619") {
 const std::vector<double> x{-3.0,-1.0,-0.4,0.2,0.8,1.1,2.0,5.0};
 const auto r=cppunivariate::lst_mle({x.data(),x.size()},1e-10,200,NAN,NAN,0.7);
 REQUIRE(r.status==cppunivariate::LstStatus::Ok);
 CHECK(std::abs(r.mu-(0.45904622395414546))<=1e-10*0.9330233281574825);
 CHECK(std::abs(r.sigma-(0.9330233281574825))<=1e-10*0.9330233281574825);
 CHECK(r.df==0.7);
 CHECK_FALSE(r.certified);
}

TEST_CASE("lst joint inclusion fallback stationary reference 31000") {
 const std::vector<double> x{100000000,100000001.01544973,100000000.39498815,99999999.21842423,99999999.48873337,100000000.8069866,100000001.0345989,99999999.84352086,99999999.26082227,100000000.30362305,100000001.29060736,100000000.63311836,99999999.47243297,99999999.78516717,100000001.10196362,100000001.28665563,100000000.08244431};
 const auto r=cppunivariate::lst_mle({x.data(),x.size()},1e-10,200,NAN,NAN,1);
 REQUIRE(r.status==cppunivariate::LstStatus::Ok);
 CHECK_FALSE(r.certified);
 CHECK(std::abs(r.mu-(100000000.2764773))<=1e-10*100000000.2764773);
 CHECK(std::abs(r.sigma-(0.5421821791326248))<=1e-10*0.5421821791326248);
 CHECK(r.df==1);
}

// Seventy-digit knot-constrained or near-restriction references.
TEST_CASE("lst corner and near restriction accuracy 33000") {
 const std::vector<double> x{-27.022272533573503,-6.313751514675043,-3.732050807568877,-2.6050890646938014,-1.9626105055051506,-1.539864963814583,-1.2348971565350515,-1.0,-0.8097840331950071,-0.6494075931975106,-0.5095254494944288,-0.3838640350354158,-0.2679491924311227,-0.1583844403245363,-0.0524077792830412,0.0524077792830412,0.1583844403245363,0.2679491924311227,0.3838640350354158,0.5095254494944288,0.6494075931975106,0.8097840331950071,1.0,1.2348971565350515,1.539864963814583,1.9626105055051506,2.6050890646938014,3.732050807568877,6.313751514675043,27.022272533573503};
 const auto r=cppunivariate::lst_mle({x.data(),x.size()},1e-10,200,NAN,1.0,NAN);
 REQUIRE(r.status==cppunivariate::LstStatus::Ok);
 CHECK(r.certified);
 CHECK(std::abs(r.mu-(0.0))<=1e-10*1.0);
 CHECK(r.sigma==1.0);
 CHECK(std::abs(r.df-(1.0001))<=1e-10*1.0001);
 CHECK(r.restricted==0u);
}

TEST_CASE("lst near-constant and tied samples end in scale collapse") {
  // Equivariant preimages (TASK-214.42 batch D): the near-constant sample has
  // a tie of mass 2 among 3 points, as the tie3 sample does.
  for(const auto& x:{std::vector<double>{0.07491187021483056,0.07491187021483056,0.07491187021483058},
                     std::vector<double>{0.07491187021483056,0.07491187021483056,0.8287057205213066}}) {
    const auto r=cppunivariate::lst_mle(mltest::as_span(x),1e-10,1000);
    CHECK(r.status==cppunivariate::LstStatus::Unbounded);
    CHECK(r.stop_detail.loglik_lower==INFINITY);
  }
}

TEST_CASE("lst: public Norm candidate at class offset") {
  const std::vector<double> x{
      0x1.66c0460f7b00ep+50, 0x1.66c0460f7b011p+50, 0x1.66c0460f7b014p+50,
      0x1.66c0460f7b015p+50, 0x1.66c0460f7b017p+50, 0x1.66c0460f7b01bp+50};
  const cppunivariate::span sample{x.data(),x.size()};
  const auto fit=cppunivariate::lst_mle(sample,1e-10,200,NAN,NAN,NAN);
  const auto& candidates=fit.stop_detail.candidates;
  const auto c=std::find_if(candidates.begin(),candidates.end(),[](const auto& candidate) {
    return candidate.model==cppunivariate::StopModel::Norm;
  });
  REQUIRE(c!=candidates.end());
  REQUIRE(c->coef.size()==2);
  double ll=0;
  for(auto v:x)ll+=cppunivariate::distributions::dnorm(v,c->coef[0],c->coef[1],true);
  REQUIRE(std::isfinite(ll));
  const double margin=1e-12*(x.size()+std::abs(ll));
  CHECK(ll >= c->loglik_lower - margin);
  CHECK(ll <= c->loglik_upper + margin);
}

TEST_CASE("lst: reflection does not prove joint attainment at critical subunit mass") {
  const std::vector<double> x{-1,0,1};
  const auto data=mltest::as_span(x);
  const auto proof=cppunivariate::t_symmetry_detail::subunit(data,data,.5,200,.25,.05);
  CHECK(proof.outcome==0);
}

TEST_CASE("lst: reflected held-location certificate also excludes free shapes below one") {
  std::vector<double> x;
  for(int i=0;i<2000;++i) {
    const double radius=-cppunivariate::special::qt((i+.5)/4000,300,true,false);
    x.push_back(-radius);x.push_back(radius);
  }
  const auto r=cppunivariate::lst_mle(mltest::as_span(x),1e-7,500,0,NAN,NAN);
  REQUIRE(r.status==cppunivariate::LstStatus::Ok);
  CHECK(r.certified);
  CHECK(r.mu==0);
  CHECK(r.df==doctest::Approx(539.460572974731).epsilon(mltest::kFitReferenceTol).scale(0));
}

TEST_CASE("lst: held ordinary scale closes an interior location-shape cover") {
  std::vector<double> x{-5,5};
  for(int i=0;i<10;++i){x.push_back(-1);x.push_back(1);}
  const auto r=cppunivariate::lst_mle(mltest::as_span(x),1e-7,500,NAN,1,NAN);
  REQUIRE(r.status==cppunivariate::LstStatus::Ok);
  CHECK(r.certified);
  CHECK(r.df>1);
  CHECK(std::abs(r.mu)<1e-7);
  CHECK(r.sigma==1);
}

TEST_CASE("lst: held-location scale tubes cover asymmetric data with free df") {
  std::vector<double> x{-5,5,-1};
  for(int i=0;i<9;++i){x.push_back(-1);x.push_back(1);}
  const auto r=cppunivariate::lst_mle(mltest::as_span(x),1e-7,500,0,NAN,NAN);
  REQUIRE(r.status==cppunivariate::LstStatus::Ok);
  CHECK(r.certified);
  CHECK(r.mu==0);
  CHECK(r.df>2);
}

TEST_CASE("lst: free-location criticality uses the largest atom") {
  const std::vector<double> x{0,1,1};
  const auto fit=cppunivariate::lst_mle_fixed_df(mltest::as_span(x),.5,1e-7,200);
  CHECK(fit.status==cppunivariate::LstStatus::Unbounded);
  CHECK(cppunivariate::outcome(fit).reason==cppunivariate::OutcomeReason::Unbounded);
}


TEST_CASE("lst and std: normal-seam nominations and root inclusion on face-sim samples") {
#include "seam_samples.hpp"
  for (const auto& sample : samples) {
    CAPTURE(sample.first);
    const auto x=mltest::as_span(sample.second);
    const auto normal=cppunivariate::norm_mle(x);
    const auto lst=cppunivariate::lst_mle(x);
    const auto student=cppunivariate::student_t_mle(x);
    REQUIRE(lst.status==cppunivariate::LstStatus::Ok);
    REQUIRE(student.status==cppunivariate::StudentTStatus::Ok);
    CHECK(lst.certified);
    CHECK(student.certified);
    CHECK(std::isfinite(lst.df));
    CHECK(std::isfinite(student.nu));
    double gain_lst=0,gain_std=0;
    for (double v:x) {
      const double gaussian=cppunivariate::distributions::dnorm(v,normal.mean,normal.sd,true);
      gain_lst+=cppunivariate::distributions::dlst(v,lst.mu,lst.sigma,lst.df,true)-gaussian;
      gain_std+=cppunivariate::distributions::dstd(v,student.mu,student.sigma,student.nu,true)-gaussian;
    }
    CHECK(gain_lst>0);
    CHECK(gain_std>0);
  }
}

TEST_CASE("lst and std: a budget-limited seam certificate can retain a checked fit") {
#include "seam_samples.hpp"
  const auto x=mltest::as_span(samples.back().second);
  for(double floor:{1.,2.}){
    const auto result=cppunivariate::t_certificate(x,floor,33);
    REQUIRE(result.status==cppunivariate::TCertificateStatus::Budget);
    REQUIRE(result.stop_detail.candidates.size()==1);
    CHECK(result.stop_detail.candidates.front().model==cppunivariate::StopModel::Lst);
  }
  const auto lst=cppunivariate::lst_mle_certified(x,1e-10,200,33,true);
  const auto student=cppunivariate::student_t_mle_certified(x,1e-10,200,33,true);
  REQUIRE(lst.status==cppunivariate::LstStatus::Ok);
  REQUIRE(student.status==cppunivariate::StudentTStatus::Ok);
  CHECK_FALSE(lst.certified);
  CHECK_FALSE(student.certified);
  const auto normal=cppunivariate::norm_mle(x);
  CHECK(lst.logLik>normal.logLik);
  CHECK(student.logLik>normal.logLik);
}

TEST_CASE("lst and std: a higher retained collapse bound vetoes the finite fallback") {
#include "seam_samples.hpp"
  const auto x=mltest::as_span(samples.back().second);
  for(bool standardized:{false,true}){
    const auto result=cppunivariate::t_certificate(x,standardized?2:1,33);
    REQUIRE(result.status==cppunivariate::TCertificateStatus::Budget);
    REQUIRE(result.stop_detail.candidates.size()==1);
    const auto& finite=result.stop_detail.candidates.front();
    REQUIRE(finite.model==cppunivariate::StopModel::Lst);
    cppunivariate::LstResult fit{NAN,NAN,NAN,NAN,0,cppunivariate::LstStatus::CertificateBudget};
    fit.stop_detail=result.stop_detail;
    fit.stop_detail.candidates.push_back({{0.,standardized?2.:1.},
      finite.loglik_upper+1,finite.loglik_upper+2,cppunivariate::StopModel::TCollapsePath});
    CHECK_FALSE(cppunivariate::t_local_accuracy::joint_fallback(
      fit,x,1e-10,200,standardized,fit.df));
    CHECK(fit.status==cppunivariate::LstStatus::CertificateBudget);
    CHECK(std::isnan(fit.df));
    CHECK(fit.stop_detail.candidates.size()==2);
  }
}
