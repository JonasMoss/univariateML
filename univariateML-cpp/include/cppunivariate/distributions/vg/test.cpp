#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/vg/mle.hpp"
#include "cppunivariate/distributions/vg/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <array>
#include <vector>
#include <limits>
#include <cmath>

TEST_CASE("vg: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("vg",
    [](double x,const std::vector<double>& p,bool l){return cppunivariate::distributions::dvg(x,p[0],p[1],p[2],p[3],l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::pvg(x,p[0],p[1],p[2],p[3],t,l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return cppunivariate::distributions::qvg(x,p[0],p[1],p[2],p[3],t,l);},
    [](cppunivariate::distributions::StdRng<>& rng,const std::vector<double>& p){return cppunivariate::distributions::rvg(rng,p[0],p[1],p[2],p[3]);},1e-10);
}

TEST_CASE("vg: conditional golden and all 16 hold patterns") {
  const auto g=mltest::load_distribution_golden("vg");
  const auto x=mltest::as_span(g.data);
  const std::array<double,4> theta{{g.estimates.at("lambda"),g.estimates.at("alpha"),
      g.estimates.at("beta"),g.estimates.at("mu")}};
  for (int mask=0;mask<16;++mask) {
    CAPTURE(mask);
    const auto held=[&](int j) {return (mask>>j)&1 ? theta[j] : NAN;};
    const auto r=cppunivariate::vg_mle(x,held(0),held(1),held(2),held(3));
    if (!(mask & 9)) {
      CHECK(r.status==cppunivariate::VgStatus::Unbounded);
      continue;
    }
    REQUIRE(r.status==cppunivariate::VgStatus::Ok);
    const std::array<double,4> observed{{r.lambda,r.alpha,r.beta,r.mu}};
    for (int j=0;j<4;++j) {
      if ((mask>>j)&1) CHECK(observed[j]==theta[j]);
      if (mask==1) CHECK(observed[j]==doctest::Approx(theta[j]).epsilon(mltest::kGolden_vg).scale(0));
    }
    CHECK(r.logLik>=g.logLik-1e-9);
    if (mask==1) {
      CHECK_FALSE(cppunivariate::outcome(r).certified);
      CHECK_FALSE(cppunivariate::outcome(r).uniqueness_known);
      CHECK(r.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_vg));
    }
    if (mask==15) CHECK(r.iterations==0);
  }
}

TEST_CASE("vg: singularity, Laplace reduction and gamma difference") {
  namespace d=cppunivariate::distributions;
  for (double l:{.125,.5}) {
    CHECK(d::dvg(3,l,2,.5,3,true)==INFINITY);
    CHECK(d::pvg(3,l,2,.5,3,true,false)==doctest::Approx(d::pbeta(.375,l,l,true,false)));
  }
  for (double x:{-1e3,-1.,0.,1.,1e3}) {
    CHECK(d::dvg(x,1,2,.5,0,true)==doctest::Approx(std::log(3.75/4)+.5*x-2*std::abs(x)).epsilon(1e-12));
    const double lp=x<0 ? std::log(.375)+2.5*x : std::log(.625)-1.5*x;
    CHECK(d::pvg(x,1,2,.5,0,x<0,true)==doctest::Approx(lp).epsilon(1e-12));
  }
  for (double l:{.025,.25,.5,.75,1.,2.}) {
    CHECK(d::qvg(.5,l,1,0,2,true,false)==2);
    for (bool lower:{true,false}) {
      const double q=d::qvg(-800,l,2,.75,0,lower,true);
      CHECK(d::pvg(q,l,2,.75,0,lower,true)==doctest::Approx(-800.).epsilon(1e-11));
      CHECK(d::pvg(1,l,2,.75,0,lower,true)==
            doctest::Approx(d::pvg(-1,l,2,-.75,0,!lower,true)).epsilon(1e-12));
    }
  }
  CHECK(std::isnan(d::pvg(1,0,2,0,0,true,true)));
  CHECK(std::isnan(d::dvg(1,1,2,-2,0,true)));
  CHECK(std::isnan(d::qvg(-1,1,2,0,0,true,false)));
}

TEST_CASE("vg: conditional diagnoses, tilt and location intervals") {
  const std::vector<double> data{-3,-1,1,3}, constant{2,2};
  const auto x=mltest::as_span(data);
  namespace c=cppunivariate;
  for (double l:{double(NAN),.25,.5}) {
    const auto r=c::vg_mle(x,l,2,0,-1);
    CHECK(r.status==c::VgStatus::Unbounded);
    CHECK(c::outcome(r).certified);
    CHECK(c::vg_mle(x,l,2,0).status==c::VgStatus::Unbounded);
  }
  CHECK(c::vg_mle(x,.25,2,0,0).status==c::VgStatus::Ok);
  CHECK(c::vg_mle(mltest::as_span(constant),2,NAN,.5,2).status==c::VgStatus::Unbounded);
  CHECK(c::vg_mle(mltest::as_span(constant),NAN,NAN,NAN,-1).status==c::VgStatus::Unbounded);
  CHECK(c::vg_mle(x,0).status==c::VgStatus::InvalidArgument);
  const auto tilt=c::vg_mle(x,2,2,NAN,0);
  REQUIRE(tilt.status==c::VgStatus::Ok);
  CHECK(tilt.beta==0);
  CHECK(c::outcome(tilt).certified);
  const auto laplace=c::vg_mle(x,1,NAN,0);
  REQUIRE(laplace.status==c::VgStatus::Ok);
  CHECK(laplace.alpha==.5);
  CHECK(laplace.mu==0);
  CHECK(laplace.maximizers.size==1);
  CHECK_FALSE(c::outcome(laplace).unique);
  const auto asymmetric=c::vg_mle(x,1,2,1);
  CHECK(asymmetric.mu==-2);
  CHECK(asymmetric.maximizers.size==1);
  CHECK(c::vg_mle(x,1,2,std::nextafter(1.,2.)).mu==-3);
  CHECK(c::vg_mle(x,1,2,std::nextafter(1.,0.)).mu==-1);
  const auto cusp=c::vg_mle(x,.75,2,0);
  CHECK(cusp.status==c::VgStatus::Ok);
  CHECK(std::abs(cusp.mu)==1);
  CHECK_FALSE(c::outcome(cusp).certified);
}

TEST_CASE("vg: endpoint gamma escape is distinct from a density pole") {
  namespace c=cppunivariate;
  const std::vector<double> data{3,-1,0,-1,3};
  const auto x=mltest::as_span(data);
  for (double p:{std::nextafter(.5,1.),.75,std::nextafter(1.,0.)}) {
    CAPTURE(p);
    for (double m:{double(NAN),-1.,3.}) {
      auto fit=c::vg_mle(x,p,NAN,NAN,m);
      CHECK(fit.status==c::VgStatus::Unbounded);
      CHECK(c::outcome(fit).certified);
    }
    CHECK(c::vg_mle(x,p,NAN,NAN,0).status!=c::VgStatus::Unbounded);
    CHECK(c::vg_mle(x,p,NAN,NAN,-2).status!=c::VgStatus::Unbounded);
    CHECK(c::vg_mle(x,p,2).status!=c::VgStatus::Unbounded);
    CHECK(c::vg_mle(x,p,NAN,0).status!=c::VgStatus::Unbounded);
  }
  CHECK(c::vg_mle(x,1).status!=c::VgStatus::Unbounded);
}

TEST_CASE("vg: held exterior location gives a one-sided gamma or exponential supremum") {
  namespace c=cppunivariate;
  const std::vector<double> data{-1,0,1}, pair{-1,1}, constant{1,1};
  const auto x=mltest::as_span(data);
  for (double p:{.25,.5,.75,1.}) for (double sign:{-1.,1.}) {
    CAPTURE(p); CAPTURE(sign);
    const auto f=c::vg_mle(x,p,NAN,NAN,2*sign);
    REQUIRE(c::outcome(f).kind==c::OutcomeKind::Limit);
    CHECK(c::outcome(f).certified);
    const auto& d=f.stop_detail;
    CHECK(d.limit_model==(p==1 ?
        (sign>0 ? c::StopModel::ReflectedExp : c::StopModel::TranslatedExp) :
        (sign>0 ? c::StopModel::ReflectedGamma : c::StopModel::TranslatedGamma)));
    REQUIRE(d.limit_coef.size()==(p==1 ? 2 : 3));
    CHECK(d.limit_coef[0]==2*sign);
    if (p<1) CHECK(d.limit_coef[1]==p);
    CHECK(d.limit_coef.back()==p/2);
    CHECK(d.limit_loglik==doctest::Approx(3*(p*std::log(p/2)-std::lgamma(p)-p)+(p-1)*std::log(6.)));
    CHECK(c::outcome(c::vg_mle(x,p,2,NAN,2*sign)).kind!=c::OutcomeKind::Limit);
    CHECK(c::outcome(c::vg_mle(x,p,NAN,0,2*sign)).kind!=c::OutcomeKind::Limit);
  }
  CHECK(c::vg_mle(x,1,NAN,NAN,-1).status==c::VgStatus::ExponentialLimit);
  CHECK(c::vg_mle(x,1,NAN,NAN,1).status==c::VgStatus::ExponentialLimit);
  CHECK(c::vg_mle(x,1,NAN,NAN,0).status==c::VgStatus::Ok);
  CHECK(c::vg_mle(mltest::as_span(constant),1,NAN,NAN,1).status==c::VgStatus::Unbounded);
  CHECK(c::vg_mle(mltest::as_span(constant),.75,NAN,NAN,0).status==c::VgStatus::GammaLimit);
  const auto tie=c::vg_mle(mltest::as_span(pair),1);
  REQUIRE(tie.status==c::VgStatus::ExponentialLimit);
  REQUIRE(tie.stop_detail.candidates.size()==2);
  CHECK(tie.stop_detail.candidates[0].model==c::StopModel::TranslatedExp);
  CHECK(tie.stop_detail.candidates[1].model==c::StopModel::ReflectedExp);
  CHECK(tie.stop_detail.limit_loglik==-2);
}

TEST_CASE("vg: balanced cusp maxima are isolated and tilt breaks the tie") {
  namespace c=cppunivariate;
  const std::vector<double> data{3,-1,-1,3}, constant{2,2};
  const auto x=mltest::as_span(data);
  for (double b:{0.,double(NAN)}) {
    auto f=c::vg_mle(x,.75,2,b);
    REQUIRE(f.status==c::VgStatus::Ok);
    CHECK(c::outcome(f).certified);
    CHECK_FALSE(c::outcome(f).unique);
    CHECK(f.maximizers.contains({{.75,2,f.beta,-1}}));
    CHECK(f.maximizers.contains({{.75,2,-f.beta,3}}));
    CHECK_FALSE(f.maximizers.contains({{.75,2,0,1}}));
    if (std::isnan(b)) CHECK(f.beta==doctest::Approx(8/(.75+std::hypot(.75,4.))));
    else CHECK(f.beta==0);
  }
  for (double b:{.5,std::numeric_limits<double>::denorm_min()}) {
    CHECK(c::vg_mle(x,.75,2,b).mu==-1);
    CHECK(c::vg_mle(x,.75,2,-b).mu==3);
  }
  // Independent Bessel roots in 2026-12-29-vg-location.py.
  for (double b:{0.,.5,-.5,10.}) {
    CAPTURE(b);
    const auto a=c::vg_mle(x,.75,NAN,b);
    REQUIRE(a.status==c::VgStatus::Ok);
    CHECK(c::outcome(a).certified);
    CHECK(c::outcome(a).unique==(b!=0));
    CHECK(a.mu==(b<0 ? 3 : -1));
    const double root=b==0 ? .44642679914427455 : b==10 ? 10.370673859201933 : .84583207637599362;
    CHECK(a.alpha==doctest::Approx(root).epsilon(1e-12));
    if (!b) {
      CHECK(a.maximizers.contains({{.75,a.alpha,0,-1}}));
      CHECK(a.maximizers.contains({{.75,a.alpha,0,3}}));
    }
  }
  CHECK(c::vg_mle(x,.75,NAN,0,NAN,1e-10,1).status==c::VgStatus::IterationFailure);
  CHECK(c::outcome(c::vg_mle(x,.75,NAN,0,NAN,1e-14)).reason==c::OutcomeReason::Tolerance);
  const auto f=c::vg_mle(mltest::as_span(constant),.75,2);
  CHECK(f.mu==2);
  CHECK(f.beta==0);
  CHECK(c::outcome(f).unique);
}

TEST_CASE("vg: small index quantiles below the location spacing") {
  namespace d=cppunivariate::distributions;
  const double m=-5.924131716741138, l=6.434668732660016e-5;
  for (double p:{.16583632781396695,.14925269503257027}) {
    CHECK(d::qvg(p,l,21.005804963588794,9.096482878525535,m,false,false)==m);
    CHECK(d::qvg(p,l,21.005804963588794,-9.096482878525535,-m,true,false)==-m);
  }
  // The same small-index law still has nontrivial far tails.
  const auto q=d::qvg(-20,l,2,.25,m,false,true);
  CHECK(q>m);
  CHECK(d::pvg(q,l,2,.25,m,false,true)==doctest::Approx(-20.).epsilon(1e-11));
}

TEST_CASE("vg: symmetric index one recovers the Laplace reference median and scale") {
  const auto laplace=mltest::load_distribution_golden("laplace");
  const auto f=cppunivariate::vg_mle(mltest::as_span(laplace.data),1,NAN,0);
  REQUIRE(f.status==cppunivariate::VgStatus::Ok);
  CHECK(cppunivariate::outcome(f).certified);
  CHECK_FALSE(cppunivariate::outcome(f).unique);
  CHECK(f.mu==laplace.estimates.at("mu"));
  CHECK(1/f.alpha==doctest::Approx(laplace.estimates.at("sigma")).epsilon(1e-14));
  CHECK(f.logLik==doctest::Approx(laplace.logLik).epsilon(1e-13));
}

TEST_CASE("vg: a held index above one competes with the gamma limits") {
  namespace c=cppunivariate;
  // For shape two and points at distance d the optimal threshold gives
  // distances with sum sqrt(2)*d and product d^2/4.
  for (double d:{1.,1e300,1e-300}) {
    const std::vector<double> x{0,d};
    const auto r=c::vg_mle(mltest::as_span(x),2);
    REQUIRE(r.status==c::VgStatus::GammaLimit);
    CHECK_FALSE(c::outcome(r).certified);
    CHECK(r.stop_detail.limit_loglik==doctest::Approx(4*std::log(2)-4-2*std::log(d)).epsilon(1e-12));
    CHECK(r.stop_detail.limit_coef[1]==2);
  }
  const double mid=.48380569384209093;
  const std::vector<double> near{mid,mid,std::nextafter(mid,1)};
  const auto r=c::vg_mle(mltest::as_span(near),2);
  CHECK(c::outcome(r).reason==c::OutcomeReason::Conditioning);
}
