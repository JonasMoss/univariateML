#include "test_support.hpp"
#include "cppunivariate/distributions/genbeta/mle.hpp"
#include "cppunivariate/distributions/genbeta/dpqr.hpp"

TEST_CASE("genbeta: free endpoint structural outcomes") {
  const std::vector<double> x{1, 2, 2};
  for (double a : {double(NAN), 2.}) for (double power : {double(NAN), 1.}) {
    const auto fit = [&](double b) {
      return cppunivariate::outcome(cppunivariate::genbeta_mle(
          mltest::as_span(x), NAN, 1e-10, 100, a, b, power));
    };
    CHECK(fit(NAN).kind == cppunivariate::OutcomeKind::Nonexistence);
    CHECK(fit(NAN).reason == cppunivariate::OutcomeReason::Unbounded);
    CHECK(fit(2).reason == cppunivariate::OutcomeReason::Unsupported);
    CHECK(fit(0).reason == cppunivariate::OutcomeReason::InvalidArgument);
  }
  const std::vector<double> bad{0, 1};
  CHECK(cppunivariate::genbeta_mle(mltest::as_span(bad), NAN).status
        == cppunivariate::GenbetaStatus::InvalidData);
  CHECK(cppunivariate::genbeta_mle(mltest::as_span(x), NAN, 0).status
        == cppunivariate::GenbetaStatus::InvalidData);
}

TEST_CASE("genbeta: golden and held-scale likelihood") {
  const auto g=mltest::load_distribution_golden("genbeta");
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(g.data),1);
  REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
  CHECK(r.shape1==doctest::Approx(g.estimates.at("shape1")).epsilon(mltest::kGolden_genbeta).scale(0));
  CHECK(r.shape2==doctest::Approx(g.estimates.at("shape2")).epsilon(mltest::kGolden_genbeta).scale(0));
  CHECK(r.shape3==doctest::Approx(g.estimates.at("shape3")).epsilon(mltest::kGolden_genbeta).scale(0));
  CHECK(r.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_genbeta).scale(0));
  double ll=0;for(double x:g.data)ll+=cppunivariate::distributions::dgenbeta(x,r.shape1,r.shape2,r.shape3,1,true);
  CHECK(ll==doctest::Approx(r.logLik).epsilon(1e-10));
  for(int j=0;j<3;++j) {
    std::array<double,3> v{{r.shape1,r.shape2,r.shape3}};
    auto value=[&](double h){auto w=v;w[j]*=std::exp(h);double ans=0;for(double x:g.data)ans+=cppunivariate::distributions::dgenbeta(x,w[0],w[1],w[2],1,true);return ans;};
    CHECK(std::abs((value(1e-5)-value(-1e-5))/2e-5)<1e-3);
  }
}
TEST_CASE("genbeta: invalid observations, controls, and attained power ridge") {
  const std::vector<double> x{.1,.2,.3,.4};
  const double nan=std::numeric_limits<double>::quiet_NaN();
  const auto f=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,300,nan,1);
  CHECK(f.status==cppunivariate::GenbetaStatus::Ok);
  CHECK(f.shape3==1);
  CHECK(cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,300,1e308,1,1e308).status==cppunivariate::GenbetaStatus::SearchUnresolved);
  CHECK(cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,300,1e308,1e308,1).status==cppunivariate::GenbetaStatus::SearchUnresolved);
  for(double s:{0.,-.1,.4})CHECK(cppunivariate::genbeta_mle(mltest::as_span(x),s).status!=cppunivariate::GenbetaStatus::Ok);
  CHECK(cppunivariate::genbeta_mle(mltest::as_span(x),1,0).status==cppunivariate::GenbetaStatus::InvalidData);
  CHECK(cppunivariate::distributions::dgenbeta(1,2,1,3,1,false)==doctest::Approx(6));
  CHECK(cppunivariate::distributions::dgenbeta(0,.5,2,2,1,false)==doctest::Approx(2/std::exp(cppunivariate::special::lbeta(.5,2))));
}
TEST_CASE("genbeta: exact gamma and effective-endpoint power face comparisons") {
  std::vector<double> gamma,power;
  for(int i=0;i<300;++i) {
    const double u=(i+.5)/300;
    gamma.push_back(std::exp(-cppunivariate::special::qgamma(u,2,1.0/3,true,false)));
    power.push_back(.7*u*u);
  }
  CHECK(cppunivariate::genbeta_mle(mltest::as_span(gamma),1).status==cppunivariate::GenbetaStatus::UnitGammaBoundary);
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(power),1);
  CHECK(r.status==cppunivariate::GenbetaStatus::PowerBoundary);
  const auto p=cppunivariate::power_mle(mltest::as_span(power));
  CHECK(r.logLik==doctest::Approx(p.logLik).epsilon(1e-10));
}

#include "cppunivariate/distributions/genbeta/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
TEST_CASE("genbeta: probability endpoints and sampler CDF") {
  CHECK(cppunivariate::distributions::qgenbeta(0,20,1000,2,1,true,false)==0);
  CHECK(std::isinf(cppunivariate::distributions::qgenbeta(0,20,1000,2,1,false,false))==false);
  CHECK(cppunivariate::distributions::pgenbeta(-1,20,1000,2,1,true,false)==0);
  CHECK(cppunivariate::distributions::pgenbeta(std::numeric_limits<double>::infinity(),20,1000,2,1,true,false)==1);
  CHECK(std::isnan(cppunivariate::distributions::qgenbeta(.1,20,1000,2,1,true,true)));
  cppunivariate::distributions::StdRng<> rng(7813);
  std::vector<double> samples;
  for(int i=0;i<20000;++i) samples.push_back(cppunivariate::distributions::rgenbeta(rng,20,1000,2,1));
  for(double point:{.05,.1,.2}) {
    int count=0;for(double x:samples) if(x<=point) ++count;
    const double prob=cppunivariate::distributions::pgenbeta(point,20,1000,2,1,true,false);
    CHECK(std::abs(count/20000.-prob)<=5*std::sqrt(prob*(1-prob)/20000.));
  }
}
// from mpmath import mp; mp.dps=100; x=mp.mpf('1e-100'); z=x*x
// float(mp.log(mp.betainc(20,1000,0,z,regularized=True)))
TEST_CASE("genbeta: log beta tails beyond probability underflow") {
  CHECK(cppunivariate::distributions::pgenbeta(1e-100,20,1000,2,1,true,true)==doctest::Approx(-9114.3321059628252).epsilon(2e-14));
  for(double lp:{-27.631021115928547,-69.07755278982137,-230.25850929940458,-690.7755278982137,-800.,-10000.}) for(bool lower:{true,false}) {
    const double q=cppunivariate::distributions::qgenbeta(lp,20,1000,2,1,lower,true);
    REQUIRE(q>0);
    REQUIRE(std::isfinite(q));
    CHECK(cppunivariate::distributions::pgenbeta(q,20,1000,2,1,lower,true)==doctest::Approx(lp).epsilon(2e-11));
  }
}

TEST_CASE("P2 genbeta constant conditional beta fits") {
 std::vector<double> x(5,.4);
 const double nan=std::numeric_limits<double>::quiet_NaN();
 auto a=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,300,nan,3,1);
 REQUIRE(a.status==cppunivariate::GenbetaStatus::Ok);
 CHECK(a.shape2==3);
 CHECK(a.shape3==1);
 auto b=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,300,2,nan,1);
 REQUIRE(b.status==cppunivariate::GenbetaStatus::Ok);
 CHECK(b.shape1==2);
 CHECK(b.shape3==1);
 auto ridge=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,300,nan,1,nan);
 REQUIRE(ridge.status==cppunivariate::GenbetaStatus::Ok);
 CHECK(ridge.shape1*ridge.shape3==doctest::Approx(-1/std::log(.4)).epsilon(mltest::kFitReferenceTol).scale(0));
}


TEST_CASE("genbeta: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("genbeta",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dgenbeta(x, p[0], p[1], p[2], p[3], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::pgenbeta(x, p[0], p[1], p[2], p[3], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qgenbeta(x, p[0], p[1], p[2], p[3], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rgenbeta(rng, p[0], p[1], p[2], p[3]); });
}

TEST_CASE("genbeta: P3 unfinished optimizer is a failure") {
  auto g=mltest::load_distribution_golden("genbeta");
  const auto x=mltest::as_span(g.data);
  CHECK(cppunivariate::genbeta_mle(x,1,1e-8,1).status==cppunivariate::GenbetaStatus::SearchUnresolved);
}

TEST_CASE("genbeta finite upper density limit preserves log range") {
  // shape2=1: f(scale)=shape1*shape3/scale, from B(a,1)=1/a.
  CHECK(cppunivariate::distributions::dgenbeta(3,1e308,1,2,3,true)==
        doctest::Approx(std::log(1e308)+std::log(2.)-std::log(3.)));
  CHECK(cppunivariate::distributions::dgenbeta(3,2,1,2,3,false)==doctest::Approx(4./3));
}

TEST_CASE("genbeta: face comparison cannot resolve rounded extreme objectives") {
  const double magnitude=1e99;
  CHECK(cppunivariate::compare_face(-magnitude,-magnitude,2e-8)==cppunivariate::FaceComparison::NumericalTie);
  CHECK(cppunivariate::compare_face(-magnitude,-2*magnitude,2e-8)==cppunivariate::FaceComparison::FirstWins);
  CHECK(cppunivariate::compare_face(-2*magnitude,-magnitude,2e-8)==cppunivariate::FaceComparison::SecondWins);
  CHECK(cppunivariate::compare_face(-10.,-10.,2e-8)==cppunivariate::FaceComparison::FirstWins);
}

TEST_CASE("genbeta: audited huge held-parameter magnitude") {
  const double nan=std::numeric_limits<double>::quiet_NaN();
  std::vector<double> x{std::exp(-1.),std::exp(-2.)};
  cppunivariate::span s{x.data(),x.size()};
  const auto r=cppunivariate::genbeta_mle(s,1,1e-7,300,nan,1e100,nan);
  CHECK((r.status==cppunivariate::GenbetaStatus::Ok || r.status==cppunivariate::GenbetaStatus::PowerBoundary || r.status==cppunivariate::GenbetaStatus::SearchUnresolved));
  CHECK(r.status!=cppunivariate::GenbetaStatus::UnitGammaBoundary);
}

TEST_CASE("genbeta: structured face payloads") {
  std::vector<double> x,p;
  for(int i=0;i<300;++i) {const double u=(i+.5)/300;
    x.push_back(std::exp(-cppunivariate::special::qgamma(u,2,1./3,true,false)));p.push_back(.7*u*u);}
  const auto g=cppunivariate::genbeta_mle(mltest::as_span(x),1);
  REQUIRE(g.stop_detail.limit_coef.size()==3);
  double ll=0;for(double v:x)ll+=cppunivariate::special::dgamma(-std::log(v),g.stop_detail.limit_coef[0],g.stop_detail.limit_coef[1],true)-std::log(v);
  CHECK(g.stop_detail.limit_loglik==doctest::Approx(ll));CHECK(g.stop_detail.limit_coef[2]==1);
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(p),1);
  REQUIRE(r.stop_detail.limit_coef.size()==2);
  CHECK(r.stop_detail.limit_coef[0]==doctest::Approx(p.back()));
  const auto public_fit=cppunivariate::power_mle(mltest::as_span(p));
  CHECK(r.stop_detail.limit_coef[0]==doctest::Approx(public_fit.alpha));
  CHECK(r.stop_detail.limit_coef[1]==doctest::Approx(public_fit.beta));
  CHECK(r.stop_detail.limit_loglik==doctest::Approx(public_fit.logLik));
}

TEST_CASE("genbeta certificate: held shapes power root includes q below one") {
  const std::vector<double> x{.02,.2,.6,.9};
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(double p:{.1,1.,10.})for(double q:{.01,.7,2.,30.}) {
    const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,200,p,q,nan);
    REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
    double score=4;
    for(double v:x){const double z=-r.shape3*std::log(v);score-=p*z;score+=(q-1)*z/std::expm1(z);}
    CHECK(std::abs(score)<1e-9);
  }
}

TEST_CASE("genbeta certificate: tiny held q retains the power score scale") {
  const std::vector<double> x{.02,.2,.6,.9};
  double mean=0;for(double v:x)mean-=std::log(v)/x.size();
  for(double q:{1e-16,1e-100,1e-300}) {
    const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,200,2,q);
    REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
    CHECK(r.shape3/q==doctest::Approx(1/(1.5*mean)).epsilon(1e-12));
    CHECK(std::isfinite(r.logLik));
  }
}

TEST_CASE("genbeta certificate: large held q retains the weighted exponential tail") {
  const std::vector<double> x{.5};
  const double q=std::exp(705.);
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,200,2,q);
  REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
  const double z=r.shape3*std::log(2.);
  CHECK(z>700);
  CHECK(std::abs(z-(705-std::log(2-1/z)))<1e-9);
}

TEST_CASE("genbeta certificate: critical p one half retains the quadratic score") {
  const std::vector<double> x{.02,.2,.6,.9};
  double second=0;for(double v:x)second+=std::pow(std::log(v),2)/x.size();
  for(double q:{1e-100,1e-300}) {
    const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,1000,.5,q);
    REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
    CHECK(r.shape3/std::sqrt(q)==doctest::Approx(std::sqrt(12/second)).epsilon(1e-12));
  }
}

TEST_CASE("genbeta certificate: held p one transports the Kumaraswamy certificate") {
  const std::vector<double> u{.02,.2,.6,.9};
  const auto parent=cppunivariate::kumar_mle(mltest::as_span(u),1e-7,300);
  REQUIRE(parent.status==cppunivariate::KumarStatus::Ok);
  for(double scale:{1e-200,1.,7.,1e200}) {
    std::vector<double> x;for(double v:u)x.push_back(scale*v);
    const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),scale,1e-7,300,1);
    REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
    CHECK(r.shape1==1);
    CHECK(r.shape2==doctest::Approx(parent.b).epsilon(1e-6));
    CHECK(r.shape3==doctest::Approx(parent.a).epsilon(1e-6));
    CHECK(r.logLik+u.size()*std::log(scale)==doctest::Approx(parent.logLik).epsilon(1e-10));
    double ll=0;for(double v:x)ll+=cppunivariate::distributions::dgenbeta(v,1,r.shape2,r.shape3,scale,true);
    CHECK(ll==doctest::Approx(r.logLik).epsilon(1e-10));
  }
}

TEST_CASE("genbeta certificate: held p one preserves parent stops and witness coordinates") {
  const std::vector<double> u{.02,.2,.6,.9};
  for(int maxit:{1,2,3}) {
    const auto k=cppunivariate::kumar_mle(mltest::as_span(u),1e-7,maxit);
    std::vector<double> x;for(double v:u)x.push_back(7*v);
    const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),7,1e-7,maxit,1);
    CHECK((r.status==cppunivariate::GenbetaStatus::Ok)==(k.status==cppunivariate::KumarStatus::Ok));
    CHECK(r.stop_detail.budget_exhausted==k.stop_detail.budget_exhausted);
    REQUIRE(r.stop_detail.candidates.size()==k.stop_detail.candidates.size());
    for(std::size_t i=0;i<k.stop_detail.candidates.size();++i) {
      const auto& c=r.stop_detail.candidates[i];const auto& p=k.stop_detail.candidates[i];
      REQUIRE(c.coef.size()==4);
      CHECK(c.coef[0]==1);CHECK(c.coef[1]==p.coef[1]);CHECK(c.coef[2]==p.coef[0]);CHECK(c.coef[3]==7);
      CHECK(c.loglik_lower==doctest::Approx(p.loglik_lower-u.size()*std::log(7.)).epsilon(1e-12));
      CHECK(c.loglik_upper==doctest::Approx(p.loglik_upper-u.size()*std::log(7.)).epsilon(1e-12));
    }
  }
}

TEST_CASE("genbeta certificate: unresolvable scalar coefficient inclusion stops") {
  const std::vector<double> x{.02,.2,.6,.9};
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-20,300,2,.7);
  CHECK(r.status==cppunivariate::GenbetaStatus::SearchUnresolved);
  REQUIRE(r.stop_detail.candidates.size()==1);
  CHECK(r.stop_detail.candidates[0].coef.size()==4);
  CHECK(std::isinf(r.stop_detail.loglik_upper));
}

TEST_CASE("genbeta certificate: parent budget and numerical stops are terminal") {
  const std::vector<double> x{.5,.500000000001};
  const auto short_fit=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,1,1);
  CHECK(short_fit.status==cppunivariate::GenbetaStatus::SearchUnresolved);
  CHECK(short_fit.stop_detail.budget_exhausted);
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,300,1);
  CHECK(r.status==cppunivariate::GenbetaStatus::SearchUnresolved);
  CHECK_FALSE(r.stop_detail.budget_exhausted);
  REQUIRE(r.stop_detail.candidates.size()==1);
  CHECK(r.stop_detail.candidates[0].coef.size()==4);
  CHECK(r.stop_detail.candidates[0].coef[0]==1);
  CHECK(r.stop_detail.candidates[0].coef[3]==1);
}

TEST_CASE("genbeta certificate: held p free q and power has a complete finite search") {
  const auto g=mltest::load_distribution_golden("genbeta");
  double mean=0,jac=0;for(double v:g.data){mean-=std::log(v)/g.data.size();jac-=std::log(v);}
  const double exponential=g.data.size()*(-std::log(mean)-1)+jac;
  for(double p:{.1,.4,.5,2.,10.}) {
    CAPTURE(p);
    const auto r=cppunivariate::genbeta_mle(mltest::as_span(g.data),1,1e-7,300,p);
    CAPTURE(static_cast<int>(r.certificate_failure));
    REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
    CHECK(r.shape1==p);
    CHECK(r.logLik>=exponential-1e-8);
    double power_score=1-p*r.shape3*mean,q_score=0;
    for(double v:g.data) {
      const double z=-r.shape3*std::log(v);
      power_score+=(r.shape2-1)*z/std::expm1(z)/g.data.size();
      q_score+=std::log(-std::expm1(-z))/g.data.size();
    }
    q_score+=cppunivariate::special::digamma(p+r.shape2)-cppunivariate::special::digamma(r.shape2);
    CHECK(std::abs(power_score)<1e-9);
    CHECK(std::abs(q_score)<1e-9);
  }
  CHECK(cppunivariate::genbeta_mle(mltest::as_span(g.data),1,1e-7,1,.4).status==cppunivariate::GenbetaStatus::SearchUnresolved);
}

TEST_CASE("genbeta certificate: rounded logarithms do not prove constant-data nonexistence") {
  const double v=std::exp(-700.);
  const std::vector<double> x{v,std::nextafter(v,1.)};
  REQUIRE(x[0]!=x[1]);
  REQUIRE(std::log(x[0])==std::log(x[1]));
  {
    const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,300,.4);
    CHECK(r.status==cppunivariate::GenbetaStatus::SearchUnresolved);
    CHECK(r.certificate_failure==cppunivariate::GenbetaCertificateFailure::Arithmetic);
  }
  // TASK-214.39: all shapes free, the near-constant sample ends at a named face (was a numerical stop).
  {
    const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,300);
    CHECK(r.status==cppunivariate::GenbetaStatus::PowerBoundary);
    CHECK_FALSE(cppunivariate::outcome(r).certified);
  }
}

TEST_CASE("genbeta held q: free p and power certify finite frozen-sample maxima") {
  const auto g=mltest::load_distribution_golden("genbeta");
  for(double q:{.01,.1,.3}) {
    const auto r=cppunivariate::genbeta_mle(mltest::as_span(g.data),1,1e-7,300,NAN,q);
    CAPTURE(q); CAPTURE(static_cast<int>(r.certificate_failure)); CAPTURE(r.iterations);
    REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
    CHECK(r.shape2==q);
    double ll=0,sp=0,sa=1;
    for(double x:g.data) {
      const double y=-std::log(x),z=r.shape3*y;
      ll+=cppunivariate::distributions::dgenbeta(x,r.shape1,q,r.shape3,1,true);
      sp-=z/g.data.size();
      sa+=(-r.shape1*z+(q-1)*z/std::expm1(z))/g.data.size();
    }
    sp+=cppunivariate::special::digamma(r.shape1+q)-cppunivariate::special::digamma(r.shape1);
    CHECK(ll==doctest::Approx(r.logLik).epsilon(1e-10));
    CHECK(std::abs(sp*r.shape1)<1e-9);
    CHECK(std::abs(sa)<1e-9);
  }
}

TEST_CASE("genbeta held q: unresolved neighborhoods and precision remain terminal") {
  const auto g=mltest::load_distribution_golden("genbeta");
  const auto s=mltest::as_span(g.data);
  for(int limit:{1,2,300}) {
    const auto r=cppunivariate::genbeta_mle(s,1,1e-7,limit,NAN,.7);
    CHECK(r.status==cppunivariate::GenbetaStatus::SearchUnresolved);
    CHECK(r.status!=cppunivariate::GenbetaStatus::UnitGammaBoundary);
    if(!r.stop_detail.candidates.empty()) {
      CHECK(r.stop_detail.candidates[0].coef.size()==4);
      CHECK(r.stop_detail.candidates[0].coef[1]==.7);
      CHECK(std::isfinite(r.stop_detail.loglik_lower));
      CHECK(std::isinf(r.stop_detail.loglik_upper));
    }
  }
  const auto r=cppunivariate::genbeta_mle(s,1,1e-20,300,NAN,.3);
  CHECK(r.status==cppunivariate::GenbetaStatus::SearchUnresolved);
}

TEST_CASE("genbeta held q: q above one power face has a finite improvement") {
  // q=2, v=(.5,1.5), h=100 and p=1/h: per-observation log likelihood
  // equals -1 + log(1+1/h) + mean(log(1-exp(-h*v))) > -1.
  const std::vector<double> x{std::exp(-.5),std::exp(-1.5)};
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-7,300,NAN,2);
  CHECK(r.status!=cppunivariate::GenbetaStatus::PowerBoundary);
  double normalized=0;
  for(double v:x)normalized+=(cppunivariate::distributions::dgenbeta(v,.01,2,100,1,true)+std::log(v))/2;
  CHECK(normalized> -1+.009);
}

TEST_CASE("genbeta all-free: conditional conjugate enclosure preserves the default golden") {
  const auto g=mltest::load_distribution_golden("genbeta");
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(g.data),1);
  REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
  const auto& c=r.conditional_bounds;
  REQUIRE(c.enclosed);
  CHECK(c.loglik_lower<=r.logLik);
  CHECK(c.loglik_upper>=r.logLik);
  CHECK(c.loglik_upper-c.loglik_lower<1e-6);
  CHECK(c.shape1_lower<=r.shape1*(1+1e-7));CHECK(c.shape1_upper>=r.shape1*(1-1e-7));
  CHECK(c.shape2_lower<=r.shape2*(1+1e-7));CHECK(c.shape2_upper>=r.shape2*(1-1e-7));
  CHECK(r.tail_bounds.small_excluded);
  CHECK(r.tail_bounds.large_excluded);
  CHECK(r.tail_bounds.small_upper<r.logLik);
  CHECK(r.tail_bounds.large_upper<r.logLik);
}

TEST_CASE("genbeta all-free: inner q-interval enclosure includes corner conditional roots") {
  for(double h:{.1,1.,10.})for(double q:{.1,1.,10.}) {
    const auto r=cppunivariate::genbeta_free_p_cert::inner_range(h*.9,h*1.1,q*.8,q*1.2,300);
    REQUIRE(r.enclosed);
    for(double s:{h*.9,h*1.1})for(double b:{q*.8,q*1.2}) {
      CHECK(cppunivariate::special::digamma(r.lower+b)-cppunivariate::special::digamma(r.lower)>s);
      CHECK(cppunivariate::special::digamma(r.upper+b)-cppunivariate::special::digamma(r.upper)<s);
    }
  }
}

TEST_CASE("genbeta all-free: conjugate upper bound also covers nonstationary proposals") {
  const std::vector<double> y{.1,.3,1.,2.6};
  const auto p=cppunivariate::genbeta_detail::profile(y,1,NAN,NAN,300);
  REQUIRE(p.ok);
  const auto c=cppunivariate::genbeta_allfree_bounds::conditional(y,1,p.a*1.2,p.b*.8,0,300);
  REQUIRE(c.enclosed);
  CHECK(c.loglik_lower<=p.ll);
  CHECK(c.loglik_upper>=p.ll);
  const auto bad=cppunivariate::genbeta_allfree_bounds::conditional(y,INFINITY,1,1,0,300);
  CHECK_FALSE(bad.enclosed);
  CHECK(std::isinf(bad.loglik_upper));
}

TEST_CASE("genbeta all-free: small-power shape compactness includes the gamma-rate seam") {
  const std::vector<double> y{.1,.3,1.,2.6};
  double c=0;for(double v:y)c-=std::log(v)/y.size();
  for(double h:{.001,.01,.1}) {
    const auto p=cppunivariate::genbeta_detail::profile(y,h,NAN,NAN,1000);
    const auto r=cppunivariate::genbeta_allfree_bounds::conditional(y,h,p.a,p.b,0,300);
    REQUIRE(r.enclosed);
    CHECK(r.shape2_lower>=std::exp(-2-c-h)*(1-1e-11));
    CHECK(r.shape1_lower*h>0);
    CHECK(r.shape1_upper*h<r.shape2_upper+h+1e-8);
  }
}

TEST_CASE("genbeta all-free: a uniform q strip excludes the singular inner ridge") {
  const std::vector<double> y{.1,.3,1.,2.6};
  const auto g=cppunivariate::gamma_mle(mltest::as_span(y),1e-10,300);
  const auto t=cppunivariate::genbeta_allfree_bounds::tails(y,1,0,g.shape,-INFINITY,300);
  REQUIRE(t.ridge_shape2_lower<1);
  REQUIRE(t.ridge_shape2_upper>1);
  CHECK(t.ridge_loglik_upper<y.size()*(-std::log(.9)-1));
  for(double q:{t.ridge_shape2_lower,1.,t.ridge_shape2_upper})for(double h:{.001,.1,1.,10.,100.}) {
    const auto p=cppunivariate::genbeta_detail::profile(y,h,NAN,q,300);
    if(p.ok)CHECK(p.ll<=t.ridge_loglik_upper);
  }
}

TEST_CASE("genbeta all-free: held-q ridge nonuniqueness does not imply an all-free maximum") {
  const std::vector<double> y{1./6,.5};
  double likelihood=0;for(double v:y)likelihood+=std::log(3.)-3*v;
  for(double p:{1.,3.,6.}) {
    double value=0;for(double v:y)value+=std::log(p*(3/p))-p*(3/p)*v;
    CHECK(value==doctest::Approx(likelihood).epsilon(1e-14));
  }
  const double moving=2*(-std::log(1./3-1./6)-1);
  CHECK(moving>likelihood);
}

TEST_CASE("genbeta all-free certificate: a tiny ledger never accepts a proposal") {
  const auto g=mltest::load_distribution_golden("genbeta");
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(g.data),1);
  REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
  std::vector<double> y;double mean=0,jac=0;
  for(double x:g.data){y.push_back(-std::log(x));mean+=y.back()/g.data.size();jac-=std::log(x);}
  const auto stopped=cppunivariate::genbeta_allfree_cert::verify(y,mean,jac,1e-7,1,r);
  CHECK(stopped.status==cppunivariate::GenbetaStatus::SearchUnresolved);
  CHECK(stopped.stop_detail.budget_exhausted);
  CHECK_FALSE(stopped.stop_detail.candidates.empty());
  CHECK(std::isinf(stopped.stop_detail.loglik_upper));
}

TEST_CASE("genbeta all-free certificate: accepted finite fits carry a completed certificate") {
  const auto g=mltest::load_distribution_golden("genbeta");
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(g.data),1);
  REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
  CHECK(r.allfree_certified);
  CHECK(r.iterations<cppunivariate::certificate_budget(300));
  CHECK(r.shape1==doctest::Approx(g.estimates.at("shape1")).epsilon(mltest::kFitReferenceTol).scale(0));
  CHECK(r.shape2==doctest::Approx(g.estimates.at("shape2")).epsilon(mltest::kFitReferenceTol).scale(0));
  CHECK(r.shape3==doctest::Approx(g.estimates.at("shape3")).epsilon(mltest::kFitReferenceTol).scale(0));
}

TEST_CASE("genbeta all-free certificate: replication preserves the coefficient certificate") {
  const auto g=mltest::load_distribution_golden("genbeta");
  const auto original=cppunivariate::genbeta_mle(mltest::as_span(g.data),1);
  REQUIRE(original.status==cppunivariate::GenbetaStatus::Ok);
  std::vector<double> x;for(int i=0;i<20;++i)x.insert(x.end(),g.data.begin(),g.data.end());
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1);
  CAPTURE(static_cast<int>(r.certificate_failure));CAPTURE(r.iterations);
  REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
  CHECK(r.allfree_certified);
  CHECK(r.shape1==doctest::Approx(original.shape1).epsilon(1e-7));
  CHECK(r.shape2==doctest::Approx(original.shape2).epsilon(1e-7));
  CHECK(r.shape3==doctest::Approx(original.shape3).epsilon(1e-7));
  CHECK(r.logLik==doctest::Approx(20*original.logLik).epsilon(1e-10));
}

TEST_CASE("genbeta all-free certificate: moving power face has complete compact coverage") {
  std::vector<double> x;
  for(int i=0;i<300;++i){const double u=(i+.5)/300;x.push_back(.7*u*u);}
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1);
  CAPTURE(static_cast<int>(r.certificate_failure));CAPTURE(r.iterations);
  REQUIRE(r.status==cppunivariate::GenbetaStatus::PowerBoundary);
  CHECK(r.allfree_certified);
  CHECK(r.stop_detail.limit_model==cppunivariate::StopModel::Power);
  CHECK(std::isfinite(r.stop_detail.loglik_upper));
  CHECK(r.stop_detail.loglik_upper>=r.logLik);
  CHECK(r.stop_detail.loglik_lower<=r.logLik);
  std::vector<double> y;double jac=0;
  for(double z:x){y.push_back(-std::log(z));jac-=std::log(z);}
  const auto gamma=cppunivariate::gamma_mle(mltest::as_span(y),1e-10,300);
  const auto stopped=cppunivariate::genbeta_power_face_cert::verify(y,x.back(),jac,gamma.shape,1,r);
  CHECK(stopped.status==cppunivariate::GenbetaStatus::SearchUnresolved);
  CHECK(stopped.stop_detail.budget_exhausted);
  CHECK_FALSE(stopped.allfree_certified);
  CHECK(stopped.stop_detail.limit_coef.empty());
  CHECK(std::isinf(stopped.stop_detail.loglik_upper));
}


TEST_CASE("genbeta all-free certificate: a shallow gamma-adjacent proposal retains its uncertified legacy fit") {
  std::vector<double> x;
  for(int i=0;i<300;++i)x.push_back(cppunivariate::distributions::qgenbeta((i+.5)/300,3,2,.7,1,true,false));
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1);
  CHECK(r.status==cppunivariate::GenbetaStatus::Ok);
  CHECK_FALSE(r.stop_detail.budget_exhausted);
  CHECK(r.certificate_failure==cppunivariate::GenbetaCertificateFailure::Budget);
  CHECK_FALSE(r.allfree_certified);
  CHECK_FALSE(r.stop_detail.candidates.empty());
  CHECK(std::isinf(r.stop_detail.loglik_upper));
  // Independent 90-digit stationary equations: acc-profile-data/shallow-reference.json.
  CHECK(r.shape1==doctest::Approx(5.364602384807961).epsilon(1e-10));
  CHECK(r.logLik==doctest::Approx(38.823408377416484).epsilon(1e-9));
  CHECK(r.iterations<=cppunivariate::certificate_budget(300)+1);
}

TEST_CASE("genbeta all-free: incomplete gamma certificates preserve the legacy payload") {
  std::vector<double> x;
  for(int i=0;i<300;++i)x.push_back(std::exp(-cppunivariate::special::qgamma((i+.5)/300,2,1./3,true,false)));
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1);
  CHECK(r.status==cppunivariate::GenbetaStatus::UnitGammaBoundary);
  CHECK(r.stop_detail.limit_model==cppunivariate::StopModel::UnitGamma);
  CHECK(r.stop_detail.limit_coef.size()==3);
  std::vector<double> y;double mean=0,jac=0;
  for(double z:x){y.push_back(-std::log(z));mean+=y.back()/x.size();jac-=std::log(z);}
  const auto fallback=cppunivariate::genbeta_gamma_face_cert::verify(y,mean,jac,1e-7,1,r);
  CHECK(fallback.status==cppunivariate::GenbetaStatus::UnitGammaBoundary);
  CHECK_FALSE(fallback.allfree_certified);
  CHECK_FALSE(fallback.stop_detail.budget_exhausted);
  CHECK(fallback.stop_detail.limit_coef==r.stop_detail.limit_coef);
  CHECK(std::isinf(fallback.stop_detail.loglik_upper));
}

TEST_CASE("genbeta all-free: signed squared-power certificate selects a global gamma face") {
  std::vector<double> x{std::exp(-.001)};
  for(int i=1;i<100;++i)x.push_back(std::exp(-(.5+(i-.5)/99)));
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1);
  REQUIRE(r.status==cppunivariate::GenbetaStatus::UnitGammaBoundary);
  CHECK(r.allfree_certified);
  CHECK(r.certificate_failure==cppunivariate::GenbetaCertificateFailure::None);
  CHECK(r.stop_detail.limit_model==cppunivariate::StopModel::UnitGamma);
  CHECK(std::isfinite(r.stop_detail.loglik_lower));
  CHECK(std::isfinite(r.stop_detail.loglik_upper));
  CHECK(r.stop_detail.loglik_lower<=r.logLik);
  CHECK(r.stop_detail.loglik_upper>=r.logLik);
  CHECK(r.iterations<=cppunivariate::certificate_budget(300));
}

TEST_CASE("genbeta all-free: the quadratic-zero gamma seam is not certified by a rounding sign") {
  const double c=.5772156649015328606,
    a=1-std::sqrt(1-std::exp(-2*c));
  const std::vector<double> y{a,2-a};
  double contrast=0,m2=0,m4=0;
  for(double v:y){contrast-=std::log(v)/2;m2+=v*v/2;m4+=v*v*v*v/2;}
  const auto tail=cppunivariate::genbeta_allfree_bounds::tails(y,1,0,1,-INFINITY,300);
  std::int64_t work=0;
  const auto bound=cppunivariate::genbeta_gamma_face_cert::neighborhood(1,contrast,m2,m4,tail,300,work);
  CHECK(bound.kl<=1);
  CHECK(bound.kh>=1);
  CHECK(std::abs(bound.quadratic)<1e-8);
  CHECK_FALSE(bound.enclosed);
}

// Independent 70-digit stationary reference: frozen fit audit case 2565.
TEST_CASE("genbeta: coefficient accuracy on audit case 2565") {
  const std::vector<double> x{0.9741401156291772, 0.9742375491274399, 0.9743349826257024, 0.9744324161239649, 0.9746272831204901};
  const auto r = cppunivariate::genbeta_mle(mltest::as_span(x), 1, 1e-10, 300, NAN, NAN, 4.084996007320842);
  REQUIRE(r.status == cppunivariate::GenbetaStatus::Ok);
  CHECK(r.shape1 == doctest::Approx(203511.8113331388).epsilon(1e-10));
  CHECK(r.shape2 == doctest::Approx(22786.140706643033).epsilon(1e-10));
}

// Independent 70-digit stationary reference: frozen fit audit case 2568.
TEST_CASE("genbeta: coefficient accuracy on audit case 2568") {
  const std::vector<double> x{0.24995, 0.249975, 0.25, 0.250025, 0.250075};
  const auto r = cppunivariate::genbeta_mle(mltest::as_span(x), 1, 1e-10, 300, NAN, NAN, 4.084996007320842);
  REQUIRE(r.status == cppunivariate::GenbetaStatus::Ok);
  CHECK(r.shape1 == doctest::Approx(2017533.826562482).epsilon(1e-10));
  CHECK(r.shape2 == doctest::Approx(579011618.7379446).epsilon(1e-10));
}

// Independent 70-digit stationary reference: frozen fit audit case 10941.
TEST_CASE("genbeta: coefficient accuracy on audit case 10941") {
  const std::vector<double> x{0.9999999999999999, 0.9999999999999998, 0.9999999999999997, 0.9999999999999994, 0.999999999999999};
  const auto r = cppunivariate::genbeta_mle(mltest::as_span(x), 1, 1e-10, 300, NAN, 0.24298710443400298, 4.084996007320842);
  REQUIRE(r.status == cppunivariate::GenbetaStatus::Ok);
  CHECK(r.shape1 == doctest::Approx(133943415247365.88).epsilon(1e-10));
  CHECK(r.shape2 == doctest::Approx(0.24298710443400298).epsilon(1e-10));
}

// Independent 70-digit stationary reference: frozen fit audit case 2613.
TEST_CASE("genbeta: coefficient accuracy on audit case 2613") {
  const std::vector<double> x{1e-17, 2e-17, 3e-17, 5.0000000000000005e-17, 9.000000000000001e-17};
  const auto r = cppunivariate::genbeta_mle(mltest::as_span(x), 1, 1e-10, 300, NAN, 0.24298710443400298, 4.084996007320842);
  REQUIRE(r.status == cppunivariate::GenbetaStatus::Ok);
  CHECK(r.shape1 == doctest::Approx(0.00628923008455203).epsilon(mltest::kFitReferenceTol).scale(0));
  CHECK(r.shape2 == doctest::Approx(0.24298710443400298).epsilon(1e-10));
}

// With shape2=2 and power=1, the shape score is
// 1/a + 1/(a+1) = -mean(log x). Its unique root is analytic.
TEST_CASE("genbeta: large replication preserves conditional coefficient accuracy") {
  const std::vector<double> x(10000000,.999999);
  const long double c=-std::log(static_cast<long double>(x[0]));
  const double reference=static_cast<double>((2-c+std::sqrt(c*c+4))/(2*c));
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-10,300,NAN,2,1);
  REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
  CHECK(std::abs(r.shape1/reference-1)<=1e-10);
  CHECK(r.shape2==2);
  CHECK(r.shape3==1);
}

// The exact binary64 product 1e8*1e-8 exceeds one, although it rounds to one.
TEST_CASE("genbeta: exact power side at the support endpoint") {
  CHECK(cppunivariate::distributions::dgenbeta(0,1e8,2,1e-8,1,true) == -std::numeric_limits<double>::infinity());
}

TEST_CASE("genbeta: portable small-shape complementary tail") {
 CHECK(cppunivariate::distributions::pgenbeta(5e-324,1e-08,2.0,1.0,1.0,false,true)==doctest::Approx(-11.809396301153278).epsilon(1e-10));
}

TEST_CASE("genbeta: compensated nonlinear coordinate from likelihood seam") {
 CHECK(cppunivariate::distributions::dgenbeta(0.9743349826286254,9105166753969690.0,1020286444033552.8,4.084996007320842,1.0,true)==doctest::Approx(20.03567010654306).epsilon(1e-10));
}

TEST_CASE("genbeta: concentrated held-power logLik preserves the beta coordinate") {
  const std::vector<double> x{.24995,.249975,.25,.250025,.250075};
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-10,300,NAN,NAN,4.084996007320842);
  REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
  double sum=0;for(double v:x)sum+=cppunivariate::distributions::dgenbeta(v,r.shape1,r.shape2,r.shape3,r.scale,true);
  CHECK(r.logLik==doctest::Approx(sum).epsilon(1e-11));
  // Independent 100/150-digit sum at the original native returned point.
  CHECK(cppunivariate::genbeta_detail::public_loglik(mltest::as_span(x),2017533.8265625883,579011618.7379755,4.084996007320842,1)
    ==doctest::Approx(43.17544463960882).epsilon(1e-12));
}

TEST_CASE("genbeta exact power-product ridge is a proved nonunique maximum") {
  const std::vector<double> x{.5,.25,.125};
  const auto r=cppunivariate::genbeta_mle(mltest::as_span(x),1,1e-10,300,NAN,1,NAN);
  REQUIRE(r.status==cppunivariate::GenbetaStatus::Ok);
  CHECK(r.product_ridge);
  const auto o=cppunivariate::outcome(r);
  CHECK(o.certified);CHECK_FALSE(o.unique);
  CHECK(r.shape1*r.shape3==doctest::Approx(.72134752044448170368).epsilon(1e-14));
  double reflected=0;for(double v:x)reflected+=cppunivariate::distributions::dgenbeta(v,r.shape1/2,1,2*r.shape3,1,true);
  CHECK(reflected==doctest::Approx(r.logLik).epsilon(1e-13));
}

// TASK-214.39: scale held at 1, all shapes free, near-constant sample. No finite maximizer. The
// supremum is the power face (a -> infinity) or the log-gamma face (a -> 0, p -> infinity,
// p a -> lambda), by the ratio s / g of the standard deviation of -log x to its mean distance g
// from the minimum: power when s / g > 0.6577. The first two samples both have s / g > 0.6577
// (0.707 and 1.414), so the power face wins, by 0.217 and 2.30 in log likelihood. Finite
// (p, q, a) were scanned at 60 digits (dev/research/evaluations/2026-11-16-near-constant-limits-report.md);
// no bound excludes them, so the limits are not certified. References: 100-digit evaluation.
TEST_CASE("genbeta near-constant samples end at the power or log-gamma face, uncertified") {
  const double c=0x1.ac3e6812c3238p-1,cp=0x1.ac3e6812c3239p-1;
  const auto fit=[&](const std::vector<double>& x){return cppunivariate::genbeta_mle(mltest::as_span(x),1.0);};
  {
    const auto r=fit({c,c,cp});
    CHECK(r.status==cppunivariate::GenbetaStatus::PowerBoundary);
    const auto o=cppunivariate::outcome(r);
    CHECK(o.kind==cppunivariate::OutcomeKind::Limit);
    CHECK_FALSE(o.certified);
    CHECK(r.stop_detail.limit_model==cppunivariate::StopModel::Power);
    REQUIRE(r.stop_detail.limit_coef.size()==2);
    CHECK(r.stop_detail.limit_coef[0]==doctest::Approx(0.83641362408668052).epsilon(1e-10).scale(0));
    CHECK(r.stop_detail.limit_coef[1]==doctest::Approx(11300616257293141.0).epsilon(1e-10).scale(0));
    CHECK(r.stop_detail.limit_loglik==doctest::Approx(108.42679703335579741).epsilon(1e-12).scale(0));
  }
  {
    const auto r=fit({c,cp,cp});
    CHECK(r.status==cppunivariate::GenbetaStatus::PowerBoundary);
    CHECK_FALSE(cppunivariate::outcome(r).certified);
    REQUIRE(r.stop_detail.limit_coef.size()==2);
    CHECK(r.stop_detail.limit_coef[1]==doctest::Approx(22601232514586281.0).epsilon(1e-10).scale(0));
    CHECK(r.stop_detail.limit_loglik==doctest::Approx(110.50623857503563321).epsilon(1e-12).scale(0));
  }
  {
    // Four equal values and one larger: s / g = 0.5, the log-gamma face wins by 1.37.
    const auto r=fit({c,c,c,c,cp});
    CHECK(r.status==cppunivariate::GenbetaStatus::UnitGammaBoundary);
    const auto o=cppunivariate::outcome(r);
    CHECK(o.kind==cppunivariate::OutcomeKind::Limit);
    CHECK_FALSE(o.certified);
    CHECK(r.stop_detail.limit_model==cppunivariate::StopModel::UnitGamma);
    REQUIRE(r.stop_detail.limit_coef.size()==3);
    CHECK(r.stop_detail.limit_coef[0]==doctest::Approx(1.1319321248523135e+31).epsilon(1e-10).scale(0));
    CHECK(r.stop_detail.limit_coef[1]==doctest::Approx(1.5781160254903757e-32).epsilon(1e-10).scale(0));
    CHECK(r.stop_detail.limit_coef[2]==1.0);
    CHECK(r.stop_detail.limit_loglik==doctest::Approx(181.17076384173291807).epsilon(1e-12).scale(0));
  }
}

TEST_CASE("genbeta moving power retains each tied-maximum tail penalty") {
  const std::vector<double> y{.5,.5,1.5,2.5};
  const double power=1410, q=std::exp(705.), rate=4./3;
  const auto penalized=cppunivariate::genbeta_detail::profile(y,power,rate/power,q,300);
  const auto approaching=cppunivariate::genbeta_detail::profile(y,power,rate/power,q/power,300);
  REQUIRE(penalized.ok);
  REQUIRE(approaching.ok);
  // At each of the two contacts q*exp(-power*y) = 1. The change in
  // the beta normalizer contributes p*log(power) per observation.
  CHECK(penalized.ll-approaching.ll==doctest::Approx(
    4*(rate/power)*std::log(power)-2*(1-1/power)).epsilon(1e-11));
  CHECK(penalized.score==doctest::Approx(1-rate*1.25+705./2).epsilon(1e-11));
  const auto tail=cppunivariate::genbeta_power_face_cert::stats_sorted(y,power);
  CHECK(tail.lr+705==doctest::Approx(-std::log(2.)).epsilon(1e-11));
}
