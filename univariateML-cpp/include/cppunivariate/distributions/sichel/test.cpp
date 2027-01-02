#include "test_support.hpp"
#include "cppunivariate/distributions/sichel/mle.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <vector>
#include <cmath>

TEST_CASE("sichel: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("sichel",
    [](double x,const std::vector<double>& p,bool l) {
      return cppunivariate::distributions::dsichel(x,p[0],p[1],p[2],l);
    },
    [](double x,const std::vector<double>& p,bool t,bool l) {
      return cppunivariate::distributions::psichel(x,p[0],p[1],p[2],t,l);
    },
    [](double x,const std::vector<double>& p,bool t,bool l) {
      return cppunivariate::distributions::qsichel(x,p[0],p[1],p[2],t,l);
    },
    [](cppunivariate::distributions::StdRng<>& rng,const std::vector<double>& p) {
      return cppunivariate::distributions::rsichel(rng,p[0],p[1],p[2]);
    });
}

#include "cppunivariate/distributions/pig/dpqr.hpp"
TEST_CASE("sichel: interior golden and all parameter holds") {
  const auto g=mltest::load_distribution_golden("sichel");
  const auto l=g.estimates.at("lambda"), c=g.estimates.at("chi"), p=g.estimates.at("psi");
  std::vector<int> data(g.data.begin(),g.data.end());
  for (int mask=0;mask<8;++mask) {
    CAPTURE(mask);
    const auto r=cppunivariate::sichel_mle({data.data(),data.size()},
        mask&1?l:NAN,mask&2?c:NAN,mask&4?p:NAN);
    REQUIRE(r.status==cppunivariate::SichelStatus::Ok);
    CHECK(r.lambda==doctest::Approx(l).epsilon(1e-10));
    CHECK(r.chi==doctest::Approx(c).epsilon(1e-10));
    CHECK(r.psi==doctest::Approx(p).epsilon(1e-10));
    CHECK(r.logLik==doctest::Approx(g.logLik).epsilon(1e-12));
    if (mask&1) CHECK(r.lambda==l);
    if (mask&2) CHECK(r.chi==c);
    if (mask&4) CHECK(r.psi==p);
    CHECK(cppunivariate::outcome(r).certified==(mask==7));
  }
}
TEST_CASE("sichel: Poisson-inverse Gaussian slice and remote upper tail") {
  namespace d=cppunivariate::distributions;
  for (double k:{0.,2.,5.,100.,100000.}) {
    CHECK(d::dsichel(k,-.5,3,.75,true)==doctest::Approx(d::dpig(k,2,3,true)).epsilon(1e-11));
    CHECK(d::psichel(k,-.5,3,.75,false,true)==doctest::Approx(d::ppig(k,2,3,false,true)).epsilon(1e-11));
  }
  for (double lp:{-30.,-800.,-10000.}) {
    const double k=d::qsichel(lp,.3,.1,2,false,true);
    CHECK(d::psichel(k,.3,.1,2,false,true)<=lp);
    CHECK(d::psichel(k-1,.3,.1,2,false,true)>lp);
  }
}
TEST_CASE("sichel: limits, numerical flag, invalid holds and budget") {
  const std::vector<int> v{0,0,0,1,1,2,3,3,5,9,14},a{1,1,2},z{0,0,0};
  const cppunivariate::ispan x{v.data(),v.size()},zeros{z.data(),z.size()};
  const auto f=cppunivariate::sichel_mle(x,-.5);
  REQUIRE(f.status==cppunivariate::SichelStatus::Ok);
  CHECK_FALSE(cppunivariate::outcome(f).certified);
  CHECK(f.chi/f.psi==doctest::Approx(std::pow(38./11,2)).epsilon(1e-10));
  const auto r=cppunivariate::sichel_mle({a.data(),a.size()});
  CHECK(r.status==cppunivariate::SichelStatus::PoissonLimit);
  CHECK(r.certified);
  CHECK(cppunivariate::sichel_mle(zeros).status==cppunivariate::SichelStatus::ZeroLimit);
  const auto nb=cppunivariate::sichel_mle(zeros,2,NAN,2);
  CHECK(nb.status==cppunivariate::SichelStatus::NbinomLimit);
  CHECK(nb.certified);
  CHECK(nb.stop_detail.limit_loglik==doctest::Approx(-6*std::log(2.)));
  const std::vector<int> sparse{0,0,0,0,4};
  const auto inv=cppunivariate::sichel_mle({sparse.data(),sparse.size()},NAN,4);
  REQUIRE(inv.status==cppunivariate::SichelStatus::InvGammaLimit);
  CHECK_FALSE(cppunivariate::outcome(inv).certified);
  CHECK(inv.stop_detail.limit_model==cppunivariate::StopModel::PoissonInvGamma);
  REQUIRE(inv.stop_detail.limit_coef.size()==2);
  CHECK(inv.stop_detail.limit_coef[0]>1);
  CHECK(inv.stop_detail.limit_coef[1]==2);
  CHECK(inv.stop_detail.limit_loglik==doctest::Approx(-6.935718023728).epsilon(1e-12));
  CHECK(cppunivariate::sichel_mle(x,0,-1).status==cppunivariate::SichelStatus::InvalidArgument);
  const auto short_run=cppunivariate::sichel_mle(x,NAN,NAN,NAN,1e-10,1);
  CHECK((short_run.status==cppunivariate::SichelStatus::IterationFailure ||
         short_run.status==cppunivariate::SichelStatus::Budget));
}

// The counts are underdispersed, so at held lambda the Poisson supremum exceeds
// every gamma mixture. The margin at 1e10 is 1.08e-10 (mpmath, 50 digits), and
// an inaccurate negative binomial likelihood reverses the comparison (#184).
TEST_CASE("sichel: large held index selects the Poisson limit for underdispersed counts") {
  const std::vector<int> x{0,1,1,1,2,0};
  for(double lambda:{1e10,1e12}) {
    const auto r=cppunivariate::sichel_mle({x.data(),x.size()},lambda);
    CHECK(r.status==cppunivariate::SichelStatus::PoissonLimit);
    CHECK(r.stop_detail.limit_loglik==doctest::Approx(-6.6047549645300).epsilon(1e-12));
  }
}
