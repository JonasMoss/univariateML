#include "test_support.hpp"
#include "cppunivariate/distributions/nig/mle.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <numeric>

namespace nig = cppunivariate::distributions;

TEST_CASE("nig: d/p/q/r against the mpmath truth table") {
  mltest::check_dpqr_truth("nig",
    [](double x,const std::vector<double>& p,bool l){return cppunivariate::distributions::dnig(x,p[0],p[1],p[2],p[3],l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return nig::pnig(x,p[0],p[1],p[2],p[3],t,l);},
    [](double x,const std::vector<double>& p,bool t,bool l){return nig::qnig(x,p[0],p[1],p[2],p[3],t,l);},
    [](nig::StdRng<>& rng,const std::vector<double>& p){return nig::rnig(rng,p[0],p[1],p[2],p[3]);},
    1e-10,1e-10,4096);
}

TEST_CASE("nig: log-tail inversion, symmetry and joint domain") {
  for (double x:{-1000.,-15.,-.5,.25,1.,15.,1000.}) {
    const bool lower=x<0;
    const double lp=nig::pnig(x,2,.5,1,0,lower,true);
    const double q=nig::qnig(lp,2,.5,1,0,lower,true);
    CHECK(std::abs(q/x-1)<1e-10);
    CHECK(lp==nig::pnig(-x,2,-.5,1,0,!lower,true));
  }
  CHECK(nig::qnig(.5,2,0,1,10,true,false)==10);
  CHECK(nig::qnig(-.6931471805599453,2,0,1,0,true,true)>0);
  CHECK(std::isnan(nig::dnig(0,1,-1,1,0,true)));
  CHECK(std::isnan(nig::pnig(0,1,1,1,0,true,true)));
  CHECK(std::isnan(nig::qnig(.5,1,2,1,0,true,false)));
  nig::StdRng<> rng(81);
  CHECK(std::isnan(nig::rnig(rng,1,1,1,0)));
}

TEST_CASE("nig: sampled mean, variance, and probability integral transform") {
  constexpr int draws=2048;
  constexpr double a=2, b=.5, d=1, m=-.25;
  const double g=std::sqrt((a-b)*(a+b));
  const double mean=m+b*d/g, variance=d*a*a/(g*g*g);
  nig::StdRng<> rng(12357);
  std::vector<double> pit;
  double sum=0, squares=0;
  for (int i=0;i<draws;++i) {
    const double x=nig::rnig(rng,a,b,d,m);
    const double z=x-mean;
    sum+=z;
    squares+=z*z;
    pit.push_back(nig::pnig(x,a,b,d,m,true,false));
  }
  CHECK(std::abs(sum/draws)<4*std::sqrt(variance/draws));
  CHECK(std::abs(squares/draws/variance-1)<.14);
  std::sort(pit.begin(),pit.end());
  double ks=0;
  for (int i=0;i<draws;++i) {
    CHECK(std::isfinite(pit[i]));
    ks=std::max({ks,pit[i]-double(i)/draws,double(i+1)/draws-pit[i]});
  }
  CHECK(ks<1.75/std::sqrt(draws));
}

TEST_CASE("nig: scaled Bessel splice and radial extremes") {
  namespace s=cppunivariate::special;
  const double denorm=std::numeric_limits<double>::denorm_min();
  CHECK(s::bessel_k01_log_scaled(1,denorm)==-std::log(denorm));
  CHECK(s::bessel_k01_scaled(0,denorm)==doctest::Approx(744.5560034370396).epsilon(4e-16));
  for (int order:{0,1}) for (double z:{1e-5,32.}) {
    const double lo=s::bessel_k01_scaled(order,std::nextafter(z,0.));
    const double hi=s::bessel_k01_scaled(order,std::nextafter(z,INFINITY));
    CHECK(std::abs(lo/hi-1)<2e-15);
  }
}

TEST_CASE("nig: the saddle-tail expansion agrees across the dispatch boundary") {
  namespace n=nig::nig_detail;
  const n::Shape shape(2,.5,1);
  const double g=std::sqrt(3.75);
  for (int direction:{-1,1}) for (double target:{255.99,256.,256.01,500.}) {
    const double h=shape.phi+direction*std::acosh(1+target/g);
    const double x=std::sinh(h);
    const auto p=n::point(shape,x,1,0);
    const bool lower=direction<0;
    CHECK(std::abs(n::density_selected_tail(shape,p,lower)
        -n::temme_far_tail(shape,p))<3e-12);
  }
}

TEST_CASE("nig: binary scaling handles overflowed displacements and coefficient sums") {
  for (bool lower:{false,true}) {
    const double l=nig::pnig(1e308,1e-308,0,1e308,-1e308,lower,true);
    const double standard=nig::pnig(2,1,0,1,0,lower,true);
    CHECK(std::abs(l-standard)<1e-12);
    const double r=nig::pnig(1e-308,1.5e308,-1e308,1e-308,0,lower,true);
    CHECK(std::abs(r-nig::pnig(1,1.5,-1,1,0,lower,true))<1e-12);
  }
  const double ld=nig::dnig(1e308,1e-308,0,1e308,-1e308,true);
  CHECK(std::abs(ld+std::log(1e308)-nig::dnig(2,1,0,1,0,true))<1e-12);
}

TEST_CASE("nig: inverse round trips near the faces and across scales") {
  struct Probe { double x, alpha, beta, delta, mu; };
  const std::vector<Probe> probes{
    {1e8,1e-8,2e-9,1,0},
    {1e10,1,std::nextafter(1.,0.),1,0},
    {1e7,33554432.,std::nextafter(33554432.,0.),1,0},
    {.57739,1e10,5e9,1,0},
    {3,1e300,0,1e300,0},
    {3e-280,2e280,5e279,1e-280,0},
    {3e280,2e-280,5e-281,1e280,0}
  };
  for (const auto& p:probes) {
    const double l=nig::pnig(p.x,p.alpha,p.beta,p.delta,p.mu,true,true);
    const double u=nig::pnig(p.x,p.alpha,p.beta,p.delta,p.mu,false,true);
    const double x=nig::qnig(std::min(l,u),p.alpha,p.beta,p.delta,p.mu,l<u,true);
    INFO("x="<<p.x<<" alpha="<<p.alpha<<" beta="<<p.beta<<" delta="<<p.delta);
    CHECK(std::abs(x/p.x-1)<1e-10);
  }
}

TEST_CASE("nig: deep inverse tails separate overflow from an unresolved crossing") {
  CHECK(nig::qnig(-1e300,1e-100,0,1,0,true,true)==-INFINITY);
  CHECK(nig::qnig(-1e300,1e-100,0,1,0,false,true)==INFINITY);
  const double lp=nig::pnig(1.7e308,1e-308,0,1e308,1e307,false,true);
  const double q=nig::qnig(lp,1e-308,0,1e308,1e307,false,true);
  CHECK(std::abs(q/1.7e308-1)<1e-10);
}

TEST_CASE("nig: central quantile sweep obeys the forward or supplied-scale backward contract") {
  const std::vector<std::array<double,4>> laws{{2,.5,1,0},{2,-.5,1,1},{1.25,.75,1,-.5}};
  for (const auto& law:laws) {
    const auto [a,b,d,m]=law;
    for (bool lower:{false,true}) for (bool log:{false,true}) {
      for (int i=1;i<200;++i) {
        const double probability=i/200.;
        const double p=log ? std::log(probability) : probability;
        const double x=nig::qnig(p,a,b,d,m,lower,log);
        INFO("beta="<<b<<" mu="<<m<<" input="<<p<<" lower="<<lower<<" log="<<log);
        REQUIRE(std::isfinite(x));
        const double at=nig::pnig(x,a,b,d,m,lower,log);
        // For a forward-accurate inverse, a steep local CDF need not meet
        // the backward tolerance. Check the probability interval implied by
        // a conservative fraction of the allowed relative x displacement.
        const double step=5e-10*std::abs(x);
        const double lo=nig::pnig(x-step,a,b,d,m,lower,log);
        const double hi=nig::pnig(x+step,a,b,d,m,lower,log);
        CHECK((std::abs(at-p)<=1e-12*std::abs(p)
              || (p>std::min(lo,hi) && p<std::max(lo,hi))));
      }
      for (double expected:{-.002,.002,-1e-6,1e-6,-1e-9,1e-9}) {
        const double p=nig::pnig(expected,a,b,d,m,lower,log);
        const double x=nig::qnig(p,a,b,d,m,lower,log);
        REQUIRE(std::isfinite(x));
        CHECK((std::abs(x-expected)<=1e-9*std::abs(expected) ||
              std::abs(nig::pnig(x,a,b,d,m,lower,log)-p)<=1e-12*std::abs(p)));
      }
    }
  }
}

TEST_CASE("nig: refined central log tails respect their allowance on oracle rows") {
  namespace n=nig::nig_detail;
  const auto source=mltest::detail::slurp(mltest::fixture_directory("nig")+"/truth.json");
  const auto parameters=mltest::truth_matrix(source,"parameters");
  for (const auto& row:mltest::truth_matrix(source,"values")) {
    const bool lower=row[3]<=row[4];
    const double expected=std::min(row[3],row[4]);
    if (expected < -8) continue;
    const auto& t=parameters[row[0]];
    const n::Shape shape(t[0],t[1],t[2]);
    const auto at=n::point(shape,row[1],t[2],t[3]);
    if (std::abs(shape.log_ad)>16 || std::abs(at.h)>16) continue;
    INFO("point="<<row[0]<<" x="<<row[1]);
    CHECK(std::abs(n::density_selected_tail(shape,at,lower,true)-expected)<8e-14);
  }
}

TEST_CASE("nig: near-zero oracle inverses satisfy the strict supplied-scale check") {
  const auto source=mltest::detail::slurp(mltest::fixture_directory("nig")+"/truth.json");
  const auto parameters=mltest::truth_matrix(source,"parameters");
  int checked=0;
  for (const auto& row:mltest::truth_matrix(source,"quantiles")) {
    const double expected=row[4];
    if (row[0]>1 || !(std::abs(expected)<.003)) continue;
    const auto& t=parameters[row[0]];
    const bool lower=row[1]!=0, log=row[2]!=0;
    const double p=row[3];
    const double x=nig::qnig(p,t[0],t[1],t[2],t[3],lower,log);
    INFO("point="<<row[0]<<" input="<<p<<" reference="<<expected);
    REQUIRE(std::isfinite(x));
    CHECK((std::abs(x-expected)<=1e-9*std::abs(expected) ||
           std::abs(nig::pnig(x,t[0],t[1],t[2],t[3],lower,log)-p)<=1e-12*std::abs(p)));
    ++checked;
  }
  CHECK(checked==24);
}


TEST_CASE("nig: strict contact mass tests use the eligible held location") {
  const auto status=[](std::vector<double> x,double a=NAN,double b=NAN,double m=NAN) {
    return cppunivariate::nig_mle(mltest::as_span(x),1e-10,200,a,b,NAN,m).status;
  };
  const auto unbounded=cppunivariate::NigStatus::Unbounded;
  CHECK(status({0,0,0})==unbounded);
  CHECK(status({0,1})==unbounded);
  CHECK(status({0,0,1,2,3})==unbounded);
  CHECK(status({0,0,1,2,3,4})!=unbounded);
  CHECK(status({0,0,1,2,3,4,5})!=unbounded);
  CHECK(status({-1,0,0,0,1})==unbounded);
  CHECK(status({-2,-1,0,0,0,1})!=unbounded);
  CHECK(status({-2,-1,0,0,0,1,2})!=unbounded);
  CHECK(status({0,0,1,2,3},NAN,NAN,1)!=unbounded);
  CHECK(status({0,0,0,1,2},2,NAN,0)==unbounded);
  CHECK(status({0,0,1,2,3},2,0,0)!=unbounded);
}

TEST_CASE("nig: held-location normal and two oriented inverse Gaussian limits") {
  const std::vector<double> balanced{-2,-2,2,2};
  const auto normal=cppunivariate::nig_mle(mltest::as_span(balanced),1e-10,200,NAN,NAN,NAN,0);
  REQUIRE(normal.status==cppunivariate::NigStatus::NormalLimit);
  CHECK(cppunivariate::outcome(normal).certified);
  CHECK(normal.stop_detail.limit_coef==std::vector<double>{0,2});
  const std::vector<double> symmetric{-2,-1,-.5,0,.5,1,2};
  const auto near_normal=cppunivariate::nig_mle(mltest::as_span(symmetric));
  CHECK(near_normal.status==cppunivariate::NigStatus::NormalLimit);
  CHECK_FALSE(cppunivariate::outcome(near_normal).certified);
  const std::vector<double> skew{-1.,-.9,-.2,.1,.3,.7,1.9};
  for (int sign:{1,-1}) {
    std::vector<double> x;
    for (double value:skew) x.push_back(11+4*sign*value);
    const auto side=cppunivariate::nig_mle(mltest::as_span(x));
    REQUIRE(side.status==cppunivariate::NigStatus::InvGaussLimit);
    CHECK_FALSE(cppunivariate::outcome(side).certified);
    const auto& detail=side.stop_detail;
    CHECK(detail.limit_model==(sign>0?cppunivariate::StopModel::TranslatedInvGauss:
                                   cppunivariate::StopModel::ReflectedInvGauss));
    REQUIRE(detail.limit_coef.size()==3);
    const double threshold=detail.limit_coef[0], mean=detail.limit_coef[1], shape=detail.limit_coef[2];
    double ll=0;
    for (double value:x) {
      const double y=sign*(value-threshold);
      REQUIRE(y>0);
      ll+=nig::dinvgauss(y,mean,shape,true);
    }
    CHECK(detail.limit_loglik==doctest::Approx(ll).epsilon(1e-10));
  }
}

TEST_CASE("nig: rational finite witness and extreme observation scales") {
  const std::vector<double> x{-4,-1,-.5,-.2,0,.2,.5,1,4};
  const auto base=cppunivariate::nig_mle(mltest::as_span(x));
  REQUIRE(base.status==cppunivariate::NigStatus::Ok);
  CHECK(base.attainment_proved);
  CHECK(base.competing_boundary_loglik_upper<base.logLik);
  CHECK_FALSE(cppunivariate::outcome(base).certified);
  CHECK_FALSE(cppunivariate::outcome(base).uniqueness_known);
  for (int exponent:{-500,500}) {
    std::vector<double> scaled;
    for (double value:x) scaled.push_back(std::scalbn(value,exponent));
    const auto fit=cppunivariate::nig_mle(mltest::as_span(scaled));
    REQUIRE(fit.status==cppunivariate::NigStatus::Ok);
    CHECK(std::scalbn(fit.alpha,exponent)==doctest::Approx(base.alpha).epsilon(1e-10));
    CHECK(std::scalbn(fit.delta,-exponent)==doctest::Approx(base.delta).epsilon(1e-10));
    CHECK(std::abs(fit.logLik-base.logLik+static_cast<double>(x.size())*exponent*std::log(2.))<1e-10);
  }
}

TEST_CASE("nig: frozen sample matches independent reference") {
  const auto g=mltest::load_distribution_golden("nig");
  const auto r=cppunivariate::nig_mle(mltest::as_span(g.data));
  REQUIRE(r.status==cppunivariate::NigStatus::Ok);
  for (const auto& entry:std::vector<std::pair<std::string,double>>{
      {"alpha",r.alpha},{"beta",r.beta},{"delta",r.delta},{"mu",r.mu}}) {
    const double expected=g.estimates.at(entry.first);
    CHECK(std::abs(entry.second-expected)<=1e-10*std::max(1.,std::abs(expected)));
  }
  CHECK(r.logLik==doctest::Approx(g.logLik).epsilon(1e-10));
}

TEST_CASE("nig: inward score differentiates at a held inverse Gaussian threshold") {
  const std::vector<double> x{-1.,-.9,-.2,.1,.3,.7,1.9};
  const double average=std::accumulate(x.begin(),x.end(),0.)/x.size();
  const cppunivariate::nig_fit_detail::SideProfile side{
      mltest::as_span(x),x.front(),average-x.front(),x.back()-x.front(),0.,1,1};
  const auto face=cppunivariate::nig_fit_detail::search_side(side,-1.8,0.,0.,200);
  REQUIRE(face.regular);
  CHECK(face.inward<0);
  const double noise=1e-5;
  const double beta=1/noise, t=face.shape/(2*face.mean*face.mean);
  const double alpha=std::sqrt(1+2*t*noise)/noise, delta=std::sqrt(face.shape*noise);
  const double ll=cppunivariate::nig_fit_detail::evaluated_loglik(
      mltest::as_span(x),{alpha,beta,delta,face.threshold});
  const double difference=face.mean*(ll/x.size()-face.value)/noise;
  CHECK(difference==doctest::Approx(face.inward).epsilon(1e-3));
}
