#include "test_support.hpp"
#include "cppunivariate/distributions/skellam/mle.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <vector>
TEST_CASE("skellam: mass, tails and extreme log quantiles") {
  CHECK(cppunivariate::distributions::dskellam(0,1,1,true)==doctest::Approx(-1.1760064585170438));
  CHECK(cppunivariate::distributions::dskellam(0,1e12,1e12,true)==doctest::Approx(-15.081022681448863));
  CHECK(cppunivariate::distributions::dskellam(-1,0,0)==0);
  CHECK(cppunivariate::distributions::dskellam(0,0,0)==1);
  CHECK(cppunivariate::distributions::dskellam(1.5,2,3)==0);
  double sum=0;for(int k=-80;k<=80;++k) sum+=cppunivariate::distributions::dskellam(k,4,3);
  CHECK(sum==doctest::Approx(1));
  for(bool lower:{true,false}) for(double lp:{-0.01,-1.0,-20.0,-1000.0}) {
    const double q=cppunivariate::distributions::qskellam(lp,4,3,lower,true);
    const double f=cppunivariate::distributions::pskellam(q,4,3,lower,true);
    const double prev=cppunivariate::distributions::pskellam(q-1,4,3,lower,true);
    CHECK((lower ? f>=lp : f<=lp));
    CHECK((lower ? prev<lp : prev>lp));
  }
}
TEST_CASE("skellam: attained faces, fixed subsets, validation") {
  std::vector<double> x{1,1,1,1};
  auto r=cppunivariate::skellam_mle(mltest::as_span(x));
  CHECK(r.status==cppunivariate::SkellamStatus::Ok);CHECK(r.mu1==1);CHECK(r.mu2==0);
  x={-4,-2,-1,0,1,2,5,8};
  r=cppunivariate::skellam_mle(mltest::as_span(x));
  CHECK(r.status==cppunivariate::SkellamStatus::Ok);CHECK(r.mu1-r.mu2==doctest::Approx(1.125).epsilon(mltest::kFitReferenceTol).scale(0));
  for(double h:{-1e-4,1e-4}) {
    double ll=0;for(double v:x) ll+=cppunivariate::distributions::dskellam(v,r.mu1+h,r.mu2,true);
    CHECK(ll<=r.logLik+1e-9);
  }
  CHECK(cppunivariate::skellam_mle(mltest::as_span(x),1e-9,150,0).status==cppunivariate::SkellamStatus::Impossible);
  CHECK(cppunivariate::skellam_mle(mltest::as_span(x),1e-9,1).status==cppunivariate::SkellamStatus::IterationFailure);
  x={0,0};r=cppunivariate::skellam_mle(mltest::as_span(x));CHECK(r.mu1==0);CHECK(r.mu2==0);CHECK(r.logLik==0);
  x={0.5};CHECK(cppunivariate::skellam_mle(mltest::as_span(x)).status==cppunivariate::SkellamStatus::InvalidInput);
}
TEST_CASE("skellam: golden") {
  auto g=mltest::load_distribution_golden("skellam");
  auto r=cppunivariate::skellam_mle(mltest::as_span(g.data));
  CHECK(r.status==cppunivariate::SkellamStatus::Ok);
  CHECK(r.mu1==doctest::Approx(g.estimates.at("mu1")).epsilon(mltest::kGolden_skellam).scale(0));
  CHECK(r.mu2==doctest::Approx(g.estimates.at("mu2")).epsilon(mltest::kGolden_skellam).scale(0));
  CHECK(r.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_skellam).scale(0));
  for(int coordinate=0;coordinate<2;++coordinate) {
    const double h=1e-4*std::max(1.0,coordinate==0?r.mu1:r.mu2);
    double plus=0,minus=0;
    for(double v:g.data) {
      plus+=cppunivariate::distributions::dskellam(v,r.mu1+(coordinate==0?h:0),r.mu2+(coordinate==1?h:0),true);
      minus+=cppunivariate::distributions::dskellam(v,r.mu1-(coordinate==0?h:0),r.mu2-(coordinate==1?h:0),true);
    }
    CHECK(std::abs((plus-minus)/(2*h))<1e-3);
  }
}

TEST_CASE("skellam: standalone sampling and invalid arguments") {
  cppunivariate::distributions::StdRng<> rng(53);
  CHECK(cppunivariate::distributions::rskellam(rng,0,0)==0);
  for(int j=0;j<10;++j) {
    const double v=cppunivariate::distributions::rskellam(rng,4,3);
    CHECK(std::isfinite(v));CHECK(v==std::floor(v));
  }
  CHECK(std::isnan(cppunivariate::distributions::dskellam(0,-1,1)));
  CHECK(std::isnan(cppunivariate::distributions::pskellam(0,INFINITY,1)));
  CHECK(std::isnan(cppunivariate::distributions::qskellam(2,1,1)));
  const std::vector<double> empty;
  CHECK(cppunivariate::skellam_mle(mltest::as_span(empty)).status==cppunivariate::SkellamStatus::InvalidInput);
}

#include "cppunivariate/distributions/skellam/dpqr.hpp"

// Independent high-precision oracle; see quality/truth.py.
TEST_CASE("skellam: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("skellam",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dskellam(x, p[0], p[1], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::pskellam(x, p[0], p[1], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qskellam(x, p[0], p[1], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rskellam(rng, p[0], p[1]); });
}

TEST_CASE("skellam: P3 unfinished optimizer is a failure") {
  auto g=mltest::load_distribution_golden("skellam");
  const auto x=mltest::as_span(g.data);
  CHECK(cppunivariate::skellam_mle(x,1e-8,1).status==cppunivariate::SkellamStatus::IterationFailure);
}

TEST_CASE("skellam TASK-134 subnormal log tails and near-zero face") {
  const double expected[]={-733.33365531008144,-738.50417158558412,-743.68035323493075};
  for(int k=174;k<=176;++k) {
    const double face=cppunivariate::distributions::pskellam(k,1,0,false,true);
    CHECK(face==doctest::Approx(expected[k-174]).epsilon(2e-13));
    // Coupling: shifting by an independent Poisson(e) changes this tail
    // by a relative factor between exp(-e) and one.
    const double near=cppunivariate::distributions::pskellam(k,1,1e-8,false,true);
    CHECK(near<=face+2e-12);
    CHECK(near>=face-1e-8-2e-12);
    CHECK(cppunivariate::distributions::pskellam(-k-1,1e-8,1,true,true)==near);
  }
}

TEST_CASE("skellam: certified profile dominates a dense finite grid") {
  for(const std::vector<double> x: {std::vector<double>{-4,-2,-1,0,1,2,5,8},
                                  {0,0,1,2,8,20}, {-20,-8,-2,-1,0,0},
                                  {-1,0,1}}) {
    const auto fit=cppunivariate::skellam_mle(mltest::as_span(x));
    REQUIRE(fit.status==cppunivariate::SkellamStatus::Ok);
    double mean=0;for(double v:x) mean+=v;mean/=x.size();
    for(int i=0;i<=240;++i) {
      const double t=std::exp(-12.0+17.0*i/240);
      double ll=0;
      for(double v:x) ll+=cppunivariate::distributions::dskellam(v,t+std::max(mean,0.0),t+std::max(-mean,0.0),true);
      CHECK(ll<=fit.logLik+1e-8*x.size());
    }
  }
}

TEST_CASE("skellam: tail-cover budget retains the feasible rate witness") {
  const std::vector<double> x{-1e9,0,1e9};
  const auto r=cppunivariate::skellam_mle({x.data(),x.size()},1e-9,1);
  CHECK(r.status==cppunivariate::SkellamStatus::IterationFailure);
  REQUIRE(r.stop_detail.budget_exhausted);
  REQUIRE(r.stop_detail.candidates.size()==1);
  const auto& c=r.stop_detail.candidates.front();
  REQUIRE(c.coef.size()==2);
  CHECK(c.coef[0]>0);
  CHECK(c.coef[1]>0);
  double ll=0;
  for(double v:x)ll+=cppunivariate::distributions::dskellam(v,c.coef[0],c.coef[1],true);
  CHECK(ll>=c.loglik_lower);
  CHECK(ll<=c.loglik_upper);
  CHECK(std::isfinite(r.stop_detail.loglik_lower));
  CHECK(r.stop_detail.loglik_upper==INFINITY);
}

TEST_CASE("Skellam nonfinite positive series fails numerically") {
  CHECK(std::isnan(cppunivariate::skellam_detail::logmass(NAN,1,1)));
}

#include "cppunivariate/distributions/skellam/dpqr.hpp"
TEST_CASE("skellam: quantile search guards and representability") {
  CHECK(std::isnan(cppunivariate::distributions::qskellam(.5,1e308,1e308)));
}

TEST_CASE("skellam: large replication preserves the Poisson boundary mean") {
  const double k=2000000001.;const std::vector<double> x(10000000,k);
  const auto r=cppunivariate::skellam_mle(mltest::as_span(x));
  REQUIRE(r.status==cppunivariate::SkellamStatus::Ok);
  CHECK(r.mu1==k);CHECK(r.mu2==0);
}

TEST_CASE("skellam: extreme count-tail regression") {
  CHECK(cppunivariate::distributions::pskellam(99629757,1e8,1,true,false) == doctest::Approx(1.0030217828350785e-300).epsilon(1e-10).scale(0));
  CHECK(cppunivariate::distributions::dskellam(99629757,1e8,1,true) == doctest::Approx(-696.3705538160286).epsilon(1e-12));
}

TEST_CASE("skellam: slow reference discrete quantile round trips on every truth point") {
  mltest::discrete_roundtrips("skellam",
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::pskellam(x,t[0], t[1],l,g);},
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::qskellam(x,t[0], t[1],l,g);});
}

TEST_CASE("skellam: repeated CDF calls agree at a large rate") {
  // References: dev/validation/silent-failures/counts-b.py.
  for(bool lower:{false,true}) for(bool log:{false,true}) {
    const double first=cppunivariate::distributions::pskellam(999998,1e6,1,lower,log);
    CHECK(first==doctest::Approx(log?(lower?-0.6934131775887441:-0.6928812542667508):
      std::exp(lower?-0.6934131775887441:-0.6928812542667508)).epsilon(1e-12));
    CHECK(cppunivariate::distributions::pskellam(999998,1e6,1,lower,log)==first);
  }
}

TEST_CASE("skellam: strict, stationary, and refuted Poisson faces") {
  const std::vector<double> strict{1,2}, stationary{0,3,3};
  for(double sign:{1.,-1.}) {
    auto reflected_strict=strict;
    auto reflected_stationary=stationary;
    for(double& k:reflected_strict) k*=sign;
    for(double& k:reflected_stationary) k*=sign;
    const auto proved=cppunivariate::skellam_mle(mltest::as_span(reflected_strict));
    REQUIRE(proved.status==cppunivariate::SkellamStatus::Ok);
    CHECK(std::min(proved.mu1,proved.mu2)==0.);
    CHECK(cppunivariate::outcome(proved).certified);

    const auto stationary_fit=cppunivariate::skellam_mle(mltest::as_span(reflected_stationary));
    REQUIRE(stationary_fit.status==cppunivariate::SkellamStatus::Ok);
    CHECK(std::min(stationary_fit.mu1,stationary_fit.mu2)==0.);
    CHECK(cppunivariate::outcome(stationary_fit).certified);
    CHECK(cppunivariate::outcome(stationary_fit).uniqueness_known);

    // Both faces have positive inward score. Their improvements fall on
    // opposite sides of the old selection margin, within the total gap.
    for(const std::pair<int,int> counts: {std::pair<int,int>{17,161}, {15,142}}) {
      std::vector<double> x(counts.first,0.);
      x.insert(x.end(),counts.second,4*sign);
      const auto fit=cppunivariate::skellam_mle(mltest::as_span(x));
      REQUIRE(fit.status==cppunivariate::SkellamStatus::Ok);
      CHECK(std::min(fit.mu1,fit.mu2)>0.);
      const double mean=4.*counts.second/x.size();
      const double face=counts.first*cppunivariate::distributions::dskellam(0,mean,0,true)+
                        counts.second*cppunivariate::distributions::dskellam(4,mean,0,true);
      const double gain=(fit.logLik-face)/x.size();
      CHECK(gain>0.);
      CHECK(gain<1e-8);
      CHECK((gain<5e-9)==(counts.first==17));
      CHECK(cppunivariate::outcome(fit).certified);
      CHECK(cppunivariate::outcome(fit).uniqueness_known);
    }
  }
}

TEST_CASE("skellam: a negative inward score does not exclude a better interior") {
  std::vector<double> x(20,0.);
  x.back()=20.;
  // The face score is -1/21 per observation, but (1.5, 0.5) improves
  // its likelihood. A local face maximum cannot be certified on its sign.
  const auto fit=cppunivariate::skellam_mle(mltest::as_span(x));
  REQUIRE(fit.status==cppunivariate::SkellamStatus::Ok);
  CHECK(fit.mu2>0.);
  CHECK(cppunivariate::outcome(fit).certified);
}

TEST_CASE("skellam: a positive held-rate face score selects the interior root") {
  const std::vector<double> x{0,0};
  const auto fit=cppunivariate::skellam_mle(mltest::as_span(x),1e-10,150,1.00005);
  REQUIRE(fit.status==cppunivariate::SkellamStatus::Ok);
  CHECK(fit.mu2>0.);
  CHECK((fit.logLik+2*fit.mu1)/x.size()<1e-8);
  CHECK(cppunivariate::outcome(fit).certified);

  const auto boundary=cppunivariate::skellam_mle(mltest::as_span(x),1e-10,150,1.);
  REQUIRE(boundary.status==cppunivariate::SkellamStatus::Ok);
  CHECK(boundary.mu2==0.);
  CHECK(cppunivariate::outcome(boundary).certified);
}

TEST_CASE("skellam: profile isolation certifies both a competing face and large rates") {
  const std::vector<double> examples[]={{0,3,3},{-3,0,-3},{-2,2},{-8,-7,992,999992}};
  for (const auto& x : examples) {
    const auto fit=cppunivariate::skellam_mle(mltest::as_span(x));
    REQUIRE(fit.status==cppunivariate::SkellamStatus::Ok);
    CHECK(cppunivariate::outcome(fit).certified);
    CHECK(cppunivariate::outcome(fit).uniqueness_known);
  }
  const auto wide=cppunivariate::skellam_mle(mltest::as_span(examples[3]));
  CHECK(wide.mu1==doctest::Approx(93687656308.46).epsilon(1e-10));
  CHECK(wide.mu1-wide.mu2==doctest::Approx(250242.25).epsilon(1e-10));
}

TEST_CASE("skellam: strict likelihood comparison resolves two interior maxima") {
  std::vector<double> x(1899,0);
  x.push_back(-1);
  x.insert(x.end(),100,20);
  const auto fit=cppunivariate::skellam_mle(mltest::as_span(x));
  REQUIRE(fit.status==cppunivariate::SkellamStatus::Ok);
  CHECK(cppunivariate::outcome(fit).certified);
  CHECK(cppunivariate::outcome(fit).uniqueness_known);
  // Independent 60-decimal Bessel-ratio solve at the larger peak.
  constexpr double reference=6.330794545801920663;
  CHECK(std::abs(fit.mu2-reference)<=1e-10*reference);
}

TEST_CASE("skellam: positive curvature refutes a stationary Poisson face") {
  std::vector<double> x(7,0);
  x.insert(x.end(),40,1);
  x.insert(x.end(),9,8);
  // Mean 2, exact inward score zero, inward curvature 1/90 per observation.
  const auto fit=cppunivariate::skellam_mle(mltest::as_span(x));
  REQUIRE(fit.status==cppunivariate::SkellamStatus::Ok);
  CHECK(fit.mu2>0);
  CHECK(cppunivariate::outcome(fit).certified);
}

TEST_CASE("skellam: unresolved global comparison retains the search's face") {
  const double k=0x1p31-1;
  const std::vector<double> x{k,k-1,k-3,k-8,k-11};
  const auto fit=cppunivariate::skellam_mle(mltest::as_span(x));
  REQUIRE(fit.status==cppunivariate::SkellamStatus::Ok);
  CHECK(fit.mu1==(5*k-23)/5);
  CHECK(fit.mu2==0);
  CHECK_FALSE(cppunivariate::outcome(fit).certified);
  CHECK_FALSE(cppunivariate::outcome(fit).uniqueness_known);
}

// References: dev/validation/silent-failures/counts-b.py, 20 and 30 digits.
TEST_CASE("skellam: tails at any rates match independent mixtures") {
  struct {double x,a,b,lower,upper;} const cases[]={
    {9899990465850.0,10000000000000.0,100000000000.0, -6.607727933993517, -0.0013508076499477752},
    {1414213.0,1000000000000.0,1000000000000.0, -0.1727537917078675, -1.8410215777441246},
    {296998348636.0,300000000000.0,3000000000.0, -6.607736561251199, -0.001350795988357927},
    {269999480000.0,270000000000.0,5.2e-09, -1.84214970889811, -0.17254119869513224},
    {999998,1000000.0,1, -0.6934131775887441, -0.6928812542667508},
    {3,1,2, -0.0037441968304786585, -5.589419663795327},
    {-1,1.21889324740167e-06,0.7279235155416044, -0.6595405328814282, -0.7279226282812842},
    {-700000.0,1000000.0,1690000.0, -21.331590137427103, -5.442621252951834e-10},
    {0,1000000000000000.0,1000000000000000.0, -0.6931471716393248, -0.693147189480566},
    {100600,100000,12, -0.026831437128481732, -3.6315667735687733}};
  for(const auto &c:cases) {
    CAPTURE(c.x);CAPTURE(c.a);CAPTURE(c.b);
    for(bool lower:{true,false}) {
      const double reference=lower?c.lower:c.upper;
      CHECK(cppunivariate::distributions::pskellam(c.x,c.a,c.b,lower,true)==doctest::Approx(reference).epsilon(1e-11).scale(std::abs(reference)<1?1:0));
      if(std::exp(reference)>1e-300)
        CHECK(cppunivariate::distributions::pskellam(c.x,c.a,c.b,lower,false)==doctest::Approx(std::exp(reference)).epsilon(1e-10).scale(0));
    }
  }
  // The symmetric law has median zero, and 0 is the least count reaching it.
  for(double rate:{1e2,1e8,1e11,1e15}) CHECK(cppunivariate::distributions::qskellam(.5,rate,rate,true,false)==0);
  // Medians next to a nearly pure Poisson count, bracketed on both sides.
  for(double rate:{2.7e9,2.7e11,2.7e14}) {
    const double q=cppunivariate::distributions::qskellam(.5,rate,5.2e-9,true,false);
    CHECK(std::abs(q-rate)<=1);
    CHECK(cppunivariate::distributions::pskellam(q,rate,5.2e-9,true,false)>=.5);
    CHECK(cppunivariate::distributions::pskellam(q-1,rate,5.2e-9,true,false)<.5);
  }
}

// Contour integrals at 60 and 90 digits.
TEST_CASE("skellam: log masses at large rates keep their digits in double arithmetic") {
  namespace d=cppunivariate::distributions;
  CHECK(d::dskellam(-296595016632297.0,7146.157415138683,296594997130675.3,true)==doctest::Approx(-18.222235120555345).epsilon(2e-14));
  CHECK(d::dskellam(159926640191324.0,159929993259324.06,3313671982.733604,true)==doctest::Approx(-22.1239946683959148).epsilon(2e-14));
  CHECK(d::dskellam(3000001.0,1000000.0,2000000.5,true)==doctest::Approx(-2687494.4385988641).epsilon(2e-14));
  CHECK(d::dskellam(0.0,10000000000000.0,10000000000000.0,true)==doctest::Approx(-16.2323152279459361).epsilon(2e-14));
}

// The exponents at 700 digits.
TEST_CASE("skellam: rates next to the largest double neither overflow nor hang") {
  namespace d=cppunivariate::distributions;
  CHECK(d::dskellam(1e308,1.7e308,1e307,true)==doctest::Approx(-1.11309425839492e307).epsilon(1e-13));
  CHECK(d::pskellam(1e308,1.7e308,1e307,true,true)==doctest::Approx(-1.11309425839492e307).epsilon(1e-13));
  CHECK(d::dskellam(-1.7e308,1.7e308,1.7e308,true)==doctest::Approx(-4.16744540851683e307).epsilon(1e-13));
  // The variance overflows.
  CHECK(std::isnan(d::pskellam(0,1.7e308,1.7e308,true,false)));
}

// References: dev/validation/dpqr-ulp/count_references.py, at two precisions.
TEST_CASE("skellam: tails near 1e-300 keep their relative accuracy") {
  namespace d=cppunivariate::distributions;
  struct Row {double x,a,b,lower,upper;};
  const std::vector<Row> rows{
    {-1279.0,361.3084,532.1532, -597.50414527041180341,-3.2154872712989663408e-260},
    {8106.0,9591.254,5549.79, -5.0449010857159643796e-233,-534.88394862039849425},
    {12560.0,16823.921875,0.0288, -597.08325113458170693,-4.8982257311976842695e-260},
    {159.0,1.0,0.0, -7.8515439506713560496e-286,-656.47862640222785601},
    {-86.0,0.0,1.0, -301.20938936026204041,-1.5361170280470292568e-131},
    {-200.0,1.5,2.5, -683.94267110245851343,-9.2783767263417152416e-298},
    {100140.0,100000.0,12.0, -0.3778720528824520039,-1.156193244430089706},
    {300000.0,10000000000.0,10000000000.0, -0.0170925266009089613,-4.0776480421135987992}};
  for(const auto &t:rows) {
    CAPTURE(t.x);
    for(bool lower:{true,false}) {
      const double reference=lower?t.lower:t.upper;
      CHECK(std::abs(d::pskellam(t.x,t.a,t.b,lower,true)/reference-1)<=2e-14);
      CHECK(std::abs(d::pskellam(t.x,t.a,t.b,lower,false)/std::exp(reference)-1)<=2e-13);
    }
    // Close to zero the log of one tail is minus the other tail.
    if(std::min(t.lower,t.upper)<-40) CHECK(d::pskellam(t.x,t.a,t.b,t.lower<t.upper,false)==-d::pskellam(t.x,t.a,t.b,t.lower>t.upper,true));
  }
}
