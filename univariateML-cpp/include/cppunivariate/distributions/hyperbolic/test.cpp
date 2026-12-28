#include "cppunivariate/special/special.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/hyperbolic/dpqr.hpp"
#include "cppunivariate/distributions/hyperbolic/mle.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <cmath>
#include <limits>
#include <vector>
#include <array>

TEST_CASE("hyperbolic: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("hyperbolic",
      [](double x, const std::vector<double>& p, bool log) {
        return cppunivariate::distributions::dhyperbolic(x, p[0], p[1], p[2], p[3], log);
      },
      [](double x, const std::vector<double>& p, bool lower, bool log) {
        return cppunivariate::distributions::phyperbolic(x, p[0], p[1], p[2], p[3], lower, log);
      },
      [](double x, const std::vector<double>& p, bool lower, bool log) {
        return cppunivariate::distributions::qhyperbolic(x, p[0], p[1], p[2], p[3], lower, log);
      },
      [](cppunivariate::distributions::StdRng<>& rng, const std::vector<double>& p) {
        return cppunivariate::distributions::rhyperbolic(rng, p[0], p[1], p[2], p[3]);
      });
}

TEST_CASE("hyperbolic: conditional MLEs agree with the direct 60-digit scores") {
  namespace h = cppunivariate::hyperbolic_fit_detail;
  const std::vector<double> data{-3,-1,0,.25,1,2,6};
  const cppunivariate::span x{data.data(),data.size()};
  const auto check = [&](double a, double b, double m,
                         double expected_a, double expected_b, double expected_m) {
    const auto r = h::conditional_fit(x,a,b,1.3,m);
    REQUIRE(r.status == cppunivariate::HyperbolicStatus::Ok);
    CHECK(cppunivariate::outcome(r).certified);
    CHECK(cppunivariate::outcome(r).unique);
    CHECK(r.delta == 1.3);
    CHECK(std::abs(r.alpha-expected_a) < 1e-12);
    CHECK(std::abs(r.beta-expected_b) < 1e-12);
    CHECK(std::abs(r.mu-expected_m) < 1e-12);
    if (std::isfinite(a)) CHECK(r.alpha == a);
    if (std::isfinite(b)) CHECK(r.beta == b);
    if (std::isfinite(m)) CHECK(r.mu == m);
    double ll = 0;
    for (double xi : x)
      ll += cppunivariate::distributions::dhyperbolic(xi,r.alpha,r.beta,r.delta,r.mu,true);
    CHECK(std::abs(r.logLik-ll) < 1e-12);
  };
  check(2,.5,.25,2,.5,.25);
  check(NAN,NAN,.25,.62926938134296122,.07693414130359175,.25);
  check(NAN,.5,.25,1.08605891105676605,.5,.25);
  check(2,NAN,.25,2,.45784100409599245,.25);
  check(2,.5,NAN,2,.5,-.27961129893639153);
  check(NAN,0,NAN,.60807001818923261,0,.43784306687508325);
}

TEST_CASE("hyperbolic: distinguish fixed inputs, limits and exhausted solves") {
  namespace h = cppunivariate::hyperbolic_fit_detail;
  const std::vector<double> data{2,2,2,-1,NAN};
  const cppunivariate::span tied{data.data(),3}, x{data.data(),4};
  const auto reason = [](const cppunivariate::HyperbolicResult& r) {
    return cppunivariate::outcome(r).reason;
  };
  CHECK(reason(h::conditional_fit(tied,NAN,NAN,1,0)) == cppunivariate::OutcomeReason::Unbounded);
  CHECK(reason(h::conditional_fit(tied,NAN,1,1,2)) == cppunivariate::OutcomeReason::Unbounded);
  CHECK(reason(h::conditional_fit(tied,NAN,1,1,NAN)) == cppunivariate::OutcomeReason::Unbounded);
  CHECK(reason(h::conditional_fit(tied,NAN,1,1,0)) == cppunivariate::OutcomeReason::None);
  CHECK(reason(h::conditional_fit(tied,2,NAN,1,2)) == cppunivariate::OutcomeReason::None);
  CHECK(reason(h::conditional_fit(x,NAN,NAN,NAN,0)) == cppunivariate::OutcomeReason::Unsupported);
  CHECK(reason(h::conditional_fit(x,1,NAN,1,NAN)) == cppunivariate::OutcomeReason::Unsupported);
  CHECK(reason(h::conditional_fit(x,1,-1,1,0)) == cppunivariate::OutcomeReason::InvalidArgument);
  CHECK(reason(h::conditional_fit(x,1,0,0,0)) == cppunivariate::OutcomeReason::InvalidArgument);
  CHECK(reason(h::conditional_fit(x,NAN,1,1,0,0)) == cppunivariate::OutcomeReason::InvalidArgument);
  CHECK(reason(h::conditional_fit({},1,0,1,0)) == cppunivariate::OutcomeReason::InvalidInput);
  CHECK(reason(h::conditional_fit({data.data(),5},1,0,1,0)) == cppunivariate::OutcomeReason::InvalidInput);
  const auto capped = h::conditional_fit(x,NAN,0,1,NAN,1e-10,1);
  CHECK(reason(capped) == cppunivariate::OutcomeReason::NoConvergence);
  CHECK(capped.iterations == 1);
  const auto tight = h::conditional_fit(x,NAN,NAN,1,0,1e-18);
  CHECK(reason(tight) == cppunivariate::OutcomeReason::Tolerance);
  CHECK(tight.stop_detail.candidates.size() == 1);
}

TEST_CASE("hyperbolic: conditional roots retain scale, reflection and near ties") {
  namespace h = cppunivariate::hyperbolic_fit_detail;
  for (double scale : {1e-110,1.,1e110}) {
    std::vector<double> x{-3,-1,0,.25,1,2,6};
    for (double& xi : x) xi *= -scale;
    const auto r = h::conditional_fit({x.data(),x.size()},NAN,NAN,1.3*scale,-.25*scale);
    REQUIRE(r.status == cppunivariate::HyperbolicStatus::Ok);
    CHECK(std::abs(r.alpha*scale-.62926938134296122) < 1e-12);
    CHECK(std::abs(r.beta*scale+.07693414130359175) < 1e-12);
  }
  // At y = 2 +/- h and delta = 1, A - hypot(1,2) ~ h^2/(2*5^1.5).
  constexpr double h0 = 0x1p-25;
  const std::vector<double> close{2-h0,2+h0};
  const auto r = h::conditional_fit({close.data(),2},NAN,NAN,1,0);
  REQUIRE(r.status == cppunivariate::HyperbolicStatus::Ok);
  CHECK(std::abs(r.alpha*h0*h0 - 5*std::sqrt(5.)) < 1e-10);
  CHECK(std::abs(r.beta/r.alpha - 2/std::sqrt(5.)) < 1e-12);
  const std::vector<double> gap{-3,1};
  const auto m = h::conditional_fit({gap.data(),2},2,0,1e-40,NAN);
  REQUIRE(m.status == cppunivariate::HyperbolicStatus::Ok);
  CHECK(std::abs(m.mu + 1) < 1e-12);
}

namespace hyperbolic_probability_tests {
namespace d=cppunivariate::distributions;

TEST_CASE("hyperbolic: joint parameter domain and probability endpoints") {
  d::StdRng<> rng(81);
  const std::array<std::array<double,4>,8> invalid{{
      {1,1,1,0},{1,-1,1,0},{1,2,1,0},{-2,0,1,0},
      {2,0,0,0},{INFINITY,0,1,0},{2,NAN,1,0},{1,0,1,INFINITY}}};
  for (const auto& params:invalid) {
    const auto [a,b,s,m]=params;
    CHECK(std::isnan(d::dhyperbolic(0,a,b,s,m,false)));
    CHECK(std::isnan(d::phyperbolic(0,a,b,s,m,true,false)));
    CHECK(std::isnan(d::qhyperbolic(.5,a,b,s,m,true,false)));
    CHECK(std::isnan(d::rhyperbolic(rng,a,b,s,m)));
  }
  CHECK(std::isnan(d::qhyperbolic(1.1,1,0,1,0,true,false)));
  CHECK(std::isnan(d::qhyperbolic(.1,1,0,1,0,false,true)));
  for (bool lower:{false,true}) {
    const double edge=lower ? -INFINITY : INFINITY;
    CHECK(d::dhyperbolic(edge,1,0,1,0,false)==0);
    CHECK(d::phyperbolic(edge,1,0,1,0,lower,true)==-INFINITY);
    CHECK(d::phyperbolic(-edge,1,0,1,0,lower,true)==0);
    CHECK(d::qhyperbolic(0,1,0,1,0,lower,false)==edge);
    CHECK(d::qhyperbolic(0,1,0,1,0,lower,true)==-edge);
  }
}

TEST_CASE("hyperbolic: Laplace and normal limits across the binary64 range") {
  for (double x:{0.,.125,1.,7.,50.,1e3}) {
    // alpha=2 and beta=.5 give right and left Laplace rates 1.5 and 2.5.
    const double right=d::phyperbolic(x,2,.5,1e-100,0,false,true);
    const double left=d::phyperbolic(-x,2,.5,1e-100,0,true,true);
    CHECK(std::abs(right-(std::log(.625)-1.5*x))<1e-12);
    CHECK(std::abs(left-(std::log(.375)-2.5*x))<1e-12);
    // alpha=delta, beta=0 gives standard normal as delta*gamma grows.
    const double normal=cppunivariate::special::normal_log_upper(x);
    CHECK(std::abs(d::phyperbolic(x,1e300,0,1e300,0,false,true)-normal)<1e-10);
    CHECK(std::abs(d::qhyperbolic(normal,1e300,0,1e300,0,false,true)-x)<1e-10);
  }
}

TEST_CASE("hyperbolic: reflection and log-tail inversion including short tails") {
  for (double b:{0.,.375,.9999999,std::nextafter(1.,0.)})
    for (double delta:{1e-12,.1,1.,100.}) for (bool lower:{true,false}) {
      for (double lp:{-1e-300,-1e-15,-.4,-.7,-1.,-15.,-35.,-38.,-800.,-1e5}) {
        const double x=d::qhyperbolic(lp,1,b,delta,0,lower,true);
        INFO("beta="<<b<<" delta="<<delta<<" lp="<<lp<<" lower="<<lower);
        REQUIRE(std::isfinite(x));
        const double back=d::phyperbolic(x,1,b,delta,0,lower,true);
        CHECK(std::abs(back/lp-1)<1e-11);
        CHECK(std::abs(d::phyperbolic(-x,1,-b,delta,0,!lower,true)/lp-1)<1e-11);
      }
    }
  CHECK(d::qhyperbolic(.5,1,0,1,3,true,false)==3);
  CHECK(d::qhyperbolic(-.6931471805599453,1,0,1,0,true,true)>0);
  CHECK(d::qhyperbolic(-1e300,1e-100,0,1,0,false,true)==INFINITY);
  for (double b:{0.,-5e-309}) {
    const double lp=d::phyperbolic(1e308,1e-308,b,1e308,-1e308,false,true);
    const double q=d::qhyperbolic(lp,1e-308,b,1e308,-1e308,false,true);
    CHECK(std::abs(q/1e308-1)<1e-12);
  }
}

TEST_CASE("hyperbolic: independent sampler probability integral transform") {
  constexpr int draws=4096;
  d::StdRng<> rng(13057);
  // Exercise both components of the rejection envelope, including
  // examples dominated by the signed Rayleigh and by the normal.
  for (double delta:{1e-12,1.,1e6}) {
    std::array<double,draws> pit{};
    for (double& u:pit) {
      const double x=d::rhyperbolic(rng,2,-1.5,delta,.75);
      u=d::phyperbolic(x,2,-1.5,delta,.75,true,false);
    }
    REQUIRE(std::all_of(pit.begin(),pit.end(),[](double u){return u>=0 && u<=1;}));
    std::sort(pit.begin(),pit.end());
    double ks=0;
    for (int i=0;i<draws;++i)
      ks=std::max({ks,pit[i]-double(i)/draws,double(i+1)/draws-pit[i]});
    INFO("delta="<<delta);
    CHECK(ks<2.5/std::sqrt(draws));
  }
}

} // namespace hyperbolic_probability_tests

TEST_CASE("hyperbolic: endpoint medians give proved exponential limits") {
  namespace h = cppunivariate::hyperbolic_fit_detail;
  const auto fit = [](const std::vector<double>& x, double mu = NAN) {
    return h::conditional_fit({x.data(),x.size()},NAN,NAN,NAN,mu);
  };
  const auto r = fit({1,1,2,4});
  REQUIRE(cppunivariate::outcome(r).kind == cppunivariate::OutcomeKind::Limit);
  CHECK(cppunivariate::outcome(r).certified);
  CHECK(r.stop_detail.limit_model == cppunivariate::StopModel::TranslatedExp);
  CHECK(r.stop_detail.limit_coef == std::vector<double>{1,1});
  CHECK(r.stop_detail.limit_loglik == -4);
  const auto opposite = fit({-4,-1,-1});
  CHECK(opposite.stop_detail.limit_model == cppunivariate::StopModel::ReflectedExp);
  CHECK(opposite.stop_detail.limit_coef == std::vector<double>{-1,1});
  const auto both = fit({-3,1,1,-3});
  REQUIRE(both.stop_detail.candidates.size() == 2);
  CHECK(both.stop_detail.candidates[0].coef == std::vector<double>{-3,.5});
  CHECK(both.stop_detail.candidates[1].coef == std::vector<double>{1,.5});
  CHECK(both.stop_detail.candidates[1].model == cppunivariate::StopModel::ReflectedExp);
  CHECK(fit({-3,1},1).stop_detail.candidates.size() == 1);
  CHECK(fit({-3,1},0).status == cppunivariate::HyperbolicStatus::Unsupported);
  CHECK(fit({-3,0,1}).status == cppunivariate::HyperbolicStatus::Unsupported);
  CHECK(fit({5,5}).status == cppunivariate::HyperbolicStatus::Unbounded);
  const auto extreme = fit({-1e308,1e308});
  REQUIRE(extreme.stop_detail.candidates.size() == 2);
  CHECK(extreme.stop_detail.limit_coef[1] == 1e-308);
}

namespace hyperbolic_global_tests {

inline std::vector<double> witness(double last) {
  std::vector<double> x;
  for (double sign : {-1.,1.})
    for (int i = 0; i < 100; ++i)
      x.push_back(sign*(i < 24 ? .24 : i < 48 ? .72 : i < 99 ? 1.2 : 17.2));
  x.back() = last;
  return x;
}

inline cppunivariate::HyperbolicResult fit(const std::vector<double>& data,
                                          int maxit = 200, double tol = 1e-10) {
  return cppunivariate::hyperbolic_mle({data.data(),data.size()},NAN,NAN,NAN,NAN,tol,maxit);
}

TEST_CASE("hyperbolic: certify unrestricted interior optima and their affine images") {
  const auto symmetric = fit(witness(17.2));
  REQUIRE(symmetric.status == cppunivariate::HyperbolicStatus::Ok);
  CHECK(std::abs(symmetric.alpha-1.267172248660694) < 1e-10);
  CHECK(std::abs(symmetric.delta-.8824930816844354) < 1e-10);
  CHECK(std::abs(symmetric.mu) < 1e-10);
  CHECK(std::abs(symmetric.beta) < 1e-10);
  CHECK(std::abs(symmetric.logLik+334.0228578452433) < 1e-9);

  for (double scale : {1.,-2.,1e-80,1e80}) {
    auto x = witness(22);
    for (double& v : x) v = scale*(v+.5);
    std::reverse(x.begin(),x.end());
    const auto r = fit(x);
    const auto result = cppunivariate::outcome(r);
    REQUIRE(result.kind == cppunivariate::OutcomeKind::Estimate);
    CHECK(result.certified);
    CHECK(result.unique);
    CHECK(r.cells > 0);
    CHECK(std::abs(r.alpha*std::abs(scale)-1.204080061764587) < 1e-10);
    CHECK(std::abs(r.beta*scale-.1398323579842526) < 1e-10);
    CHECK(std::abs(r.delta/std::abs(scale)-.7706426804988273) < 1e-10);
    CHECK(std::abs(r.mu/scale-.5+.2331575811026068) < 1e-10);
    CHECK(std::abs(r.logLik+200*std::log(std::abs(scale))+339.5743292701541) < 1e-8);
  }
}

TEST_CASE("hyperbolic: distinguish all four escape laws") {
  const auto normal = fit({-4,-3,-2,-1,0,1,2,3,4});
  REQUIRE(normal.status == cppunivariate::HyperbolicStatus::NormalLimit);
  CHECK(normal.stop_detail.limit_model == cppunivariate::StopModel::Norm);
  CHECK(std::abs(normal.stop_detail.limit_coef.at(1)-std::sqrt(60./9)) < 1e-12);
  const auto laplace = fit({-2,0,0,0,2});
  REQUIRE(laplace.status == cppunivariate::HyperbolicStatus::LaplaceLimit);
  CHECK(laplace.stop_detail.limit_model == cppunivariate::StopModel::Laplace);
  CHECK(laplace.stop_detail.limit_coef == std::vector<double>{0,.8});
  const auto skew = fit({-3,-1,0,.25,1,2,6});
  REQUIRE(skew.status == cppunivariate::HyperbolicStatus::LaplaceLimit);
  CHECK(skew.stop_detail.limit_model == cppunivariate::StopModel::AsymmetricLaplace);
  CHECK(std::abs(skew.stop_detail.limit_loglik+16.02615042774687) < 1e-10);
  const auto ends = fit({-1,0,1});
  REQUIRE(ends.status == cppunivariate::HyperbolicStatus::ExponentialLimit);
  REQUIRE(ends.stop_detail.candidates.size() == 2);
  CHECK(ends.stop_detail.candidates[0].model != ends.stop_detail.candidates[1].model);
  CHECK(ends.stop_detail.limit_loglik == -3);
  // Neither orientation can report its rate at the subnormal scale.
  // A reflected candidate must not bypass the first payload's rejection.
  const double u = std::numeric_limits<double>::denorm_min();
  const auto tiny = fit({u,2*u,3*u});
  CHECK(tiny.status == cppunivariate::HyperbolicStatus::NumericalFailure);
  CHECK_FALSE(cppunivariate::outcome(tiny).certified);
  CHECK(tiny.stop_detail.candidates.empty());

  for (double sign : {-1.,1.}) {
    std::vector<double> x{.655,.76,.829,.889,.944,1,1.059,1.125,1.206,1.315,1.526};
    for (double& v : x) v *= sign;
    const auto gig = fit(x);
    REQUIRE(gig.status == cppunivariate::HyperbolicStatus::GigLimit);
    CHECK(cppunivariate::outcome(gig).certified);
    const auto& d = gig.stop_detail;
    CHECK(d.limit_model == (sign > 0 ? cppunivariate::StopModel::TranslatedGigOne
                                     : cppunivariate::StopModel::ReflectedGigOne));
    REQUIRE(d.limit_coef.size() == 3);
    CHECK(std::abs(sign*d.limit_coef[0]-.1994674788007179) < 1e-10);
    CHECK(std::abs(d.limit_coef[1]-14.93216449876264) < 1e-9);
    CHECK(std::abs(d.limit_coef[2]-10.84004599333933) < 1e-9);
    CHECK(std::abs(d.limit_loglik-.3091400384604996) < 1e-10);
  }
}

TEST_CASE("hyperbolic: partial searches cannot certify their best witness") {
  const auto limited = fit(witness(17.2),1);
  CHECK(cppunivariate::outcome(limited).kind == cppunivariate::OutcomeKind::Budget);
  CHECK_FALSE(cppunivariate::outcome(limited).certified);
  CHECK(limited.stop_detail.budget_exhausted);
  CHECK(limited.cells == 128);
  CHECK_FALSE(limited.stop_detail.candidates.empty());
  CHECK(limited.stop_detail.loglik_lower < -334.0228578452433);
  CHECK(limited.stop_detail.loglik_upper >= -334.0228578452433);
  const auto tight = fit(witness(22),200,1e-17);
  CHECK(cppunivariate::outcome(tight).reason == cppunivariate::OutcomeReason::Tolerance);
  CHECK_FALSE(tight.stop_detail.candidates.empty());
  CHECK(fit({1,1}).status == cppunivariate::HyperbolicStatus::Unbounded);
  CHECK(fit({1,2,NAN}).status == cppunivariate::HyperbolicStatus::InvalidInput);
  CHECK(fit({1,2,3},0).status == cppunivariate::HyperbolicStatus::InvalidArgument);
}
}  // namespace hyperbolic_global_tests

TEST_CASE("hyperbolic: rectangular upper bounds dominate independently fitted shapes") {
  namespace h = cppunivariate::hyperbolic_fit_detail;
  const std::vector<double> x{-6,-3,-1,.1,.1,.7,1,1.1,1.8,3,13};
  const h::Sample data({x.data(),x.size()});
  for (bool far : {false,true}) {
    int checked = 0;
    for (double t : {.03,.1,.24,.51,.94}) {
      for (double rho : {-.92,-.4,0.,.33,.96}) {
        const h::Cell b{far,t-.02,t+.02,rho-.025,rho+.025};
        const auto center = h::profile(data,far,t,rho,100);
        const auto fixed = h::dual_upper(data,b,center);
        const auto moving = h::moving_upper(data,b,center);
        REQUIRE(std::isfinite(fixed));
        if (std::isfinite(moving)) ++checked;
        for (auto u : {b.lo,(b.hi+3*b.lo)/4,b.hi}) {
          for (auto r : {b.left,(b.left+2*b.right)/3,b.right}) {
            const auto p = h::profile(data,far,u,r,100);
            REQUIRE(std::isfinite(p.value));
            CHECK(p.value <= fixed+1e-11);
            CHECK(p.value <= moving+1e-11);
          }
        }
      }
    }
    CHECK(checked >= 10);
  }
}

TEST_CASE("hyperbolic: the two search charts agree with the original log likelihood") {
  namespace h = cppunivariate::hyperbolic_fit_detail;
  const std::vector<double> x{-2,-1,.5,1,1,4};
  const h::Sample data({x.data(),x.size()});
  for (bool far : {false,true}) {
    for (double t : {.002,.125,.2,.75,1.,1.5}) {
      for (double rho : {-.9,.2,.99}) {
        const h::Fit f{far,{1.1,.05,t,rho}};
        const auto p = h::project(data,f,{});
        const auto e = h::evaluate(data,far,f.q,4);
        double ll = 0;
        for (double xi : x)
          ll += cppunivariate::distributions::dhyperbolic(
              xi,p.alpha.m,p.beta.m,p.delta.m,p.mu.m,true);
        CHECK(std::abs(e.value-std::log(data.unit)-ll/x.size()) < 1e-10);
        // Check the observed information independently by differencing
        // all four gradient components on each side of each coordinate.
        for (int i = 0; i < 4; ++i) {
          auto a = f.q, b = f.q;
          const double w = 1e-6*(i == 2 ? t : 1);
          a[i] -= w;
          b[i] += w;
          const auto l = h::evaluate(data,far,a,4), r = h::evaluate(data,far,b,4);
          for (int j = 0; j < 4; ++j) {
            const auto diff = (r.grad[j]-l.grad[j])/(2*w);
            CHECK(std::abs(diff-e.h[i][j]) < 2e-5*(1+std::abs(e.h[i][j])));
          }
        }
      }
    }
  }
}

TEST_CASE("hyperbolic: every hold pattern recovers the frozen optimum") {
  const auto g = mltest::load_distribution_golden("hyperbolic");
  const std::array<double,4> expected{{g.estimates.at("alpha"),g.estimates.at("beta"),
                                       g.estimates.at("delta"),g.estimates.at("mu")}};
  for (int mask = 0; mask < 16; ++mask) {
    CAPTURE(mask);
    auto p = expected;
    for (int j = 0; j < 4; ++j) if (mask & (1<<j)) p[j] = NAN;
    const auto r = cppunivariate::hyperbolic_mle(mltest::as_span(g.data),p[0],p[1],p[2],p[3]);
    REQUIRE(r.status == cppunivariate::HyperbolicStatus::Ok);
    const auto o = cppunivariate::outcome(r);
    const bool certified = mask < 4 || mask == 8 || mask == 15;
    CHECK(o.certified == certified);
    CHECK(o.uniqueness_known == certified);
    const std::array<double,4> actual{{r.alpha,r.beta,r.delta,r.mu}};
    for (int j = 0; j < 4; ++j) {
      if (std::isfinite(p[j])) CHECK(actual[j] == p[j]);
      CHECK(std::abs(actual[j]-expected[j]) <= mltest::kGolden_hyperbolic*
                                               std::max(1.,std::abs(expected[j])));
    }
    CHECK(std::abs(r.logLik-g.logLik) < mltest::kGolden_hyperbolic);
  }
}

TEST_CASE("hyperbolic: held values constrain the optimum and its reachable limits") {
  const std::vector<double> sample{-3,-1,0,.25,1,2,6};
  const auto x = mltest::as_span(sample);
  const auto r = cppunivariate::hyperbolic_mle(x,NAN,NAN,1);
  REQUIRE(r.status == cppunivariate::HyperbolicStatus::Ok);
  CHECK_FALSE(cppunivariate::outcome(r).certified);
  CHECK_FALSE(cppunivariate::outcome(r).uniqueness_known);
  CHECK(r.delta == 1);
  CHECK(std::abs(r.alpha-.6393902381733) < 1e-10);
  CHECK(std::abs(r.beta-.1511039567916) < 1e-10);
  CHECK(std::abs(r.mu+.1798762793737) < 1e-10);

  const auto capped = cppunivariate::hyperbolic_mle(x,2,NAN,NAN,NAN,1e-10,1);
  CHECK(cppunivariate::outcome(capped).kind == cppunivariate::OutcomeKind::Budget);
  CHECK(capped.stop_detail.budget_exhausted);
  const auto tight = cppunivariate::hyperbolic_mle(x,NAN,NAN,1,NAN,1e-18);
  CHECK(cppunivariate::outcome(tight).reason == cppunivariate::OutcomeReason::Tolerance);

  for (double sign : {-1.,1.}) {
    std::vector<double> v{0,0,0,1,3};
    for (auto& value : v) value *= sign;
    const auto y = mltest::as_span(v);
    const auto face = cppunivariate::hyperbolic_mle(y,2,sign*.5,NAN,0);
    REQUIRE(face.status == cppunivariate::HyperbolicStatus::LaplaceLimit);
    CHECK_FALSE(cppunivariate::outcome(face).certified);
    CHECK(face.stop_detail.limit_model == cppunivariate::StopModel::AsymmetricLaplace);
    CHECK(face.stop_detail.limit_coef == std::vector<double>{0,2+sign*.5,2-sign*.5});
    CHECK(std::abs(face.stop_detail.limit_loglik-(5*std::log(.9375)-6)) < 1e-10);

    const auto gig = cppunivariate::hyperbolic_mle(y,NAN,NAN,NAN,-sign*.1);
    REQUIRE(gig.status == cppunivariate::HyperbolicStatus::GigLimit);
    CHECK_FALSE(cppunivariate::outcome(gig).certified);
    CHECK(gig.stop_detail.limit_model == (sign > 0 ? cppunivariate::StopModel::TranslatedGigOne
                                                    : cppunivariate::StopModel::ReflectedGigOne));
    const auto& coefficients = gig.stop_detail.limit_coef;
    REQUIRE(coefficients.size() == 3);
    CHECK(coefficients[0] == -sign*.1);
    CHECK(std::abs(coefficients[1]-2.237771297456) < 1e-10);
    CHECK(std::abs(coefficients[2]-.07080579029412) < 1e-10);
    CHECK(std::abs(gig.stop_detail.limit_loglik+4.467197973592) < 1e-10);

    // A threshold just outside the support admits a positive GIG
    // improvement smaller than binary64 resolution over the exponential.
    const auto edge = cppunivariate::hyperbolic_mle(y,NAN,NAN,NAN,-sign*1e-6);
    CHECK(edge.status == cppunivariate::HyperbolicStatus::Unresolved);
    CHECK_FALSE(cppunivariate::outcome(edge).certified);
  }
}

TEST_CASE("hyperbolic: exact conditional decisions for constants and equal radii") {
  const std::vector<double> constant{2,2,2}, levels{-1,1};
  const auto x = mltest::as_span(constant), y = mltest::as_span(levels);
  const auto fixed = cppunivariate::hyperbolic_mle(x,2,NAN,1);
  REQUIRE(fixed.status == cppunivariate::HyperbolicStatus::Ok);
  CHECK(fixed.beta == 0);
  CHECK(fixed.mu == 2);
  CHECK(cppunivariate::outcome(fixed).certified);
  const auto limit = cppunivariate::hyperbolic_mle(x,2);
  CHECK(cppunivariate::outcome(limit).certified);
  CHECK(limit.stop_detail.limit_model == cppunivariate::StopModel::Laplace);
  CHECK(limit.stop_detail.limit_coef == std::vector<double>{2,.5});
  CHECK(limit.stop_detail.limit_loglik == 0);
  const auto scale = cppunivariate::hyperbolic_mle(y,2,.5,NAN,0);
  REQUIRE(scale.status == cppunivariate::HyperbolicStatus::Ok);
  CHECK(cppunivariate::outcome(scale).certified);
  CHECK(std::abs(scale.delta-1.521814564676) < 1e-10);
  const auto normal = cppunivariate::hyperbolic_mle(y,NAN,.5,NAN,0);
  CHECK(cppunivariate::outcome(normal).certified);
  CHECK(normal.stop_detail.limit_model == cppunivariate::StopModel::Norm);
  const double variance = 2/(1+std::sqrt(2.));
  REQUIRE(normal.stop_detail.limit_coef.size() == 2);
  CHECK(std::abs(normal.stop_detail.limit_coef[0]-.5*variance) < 1e-12);
  CHECK(std::abs(normal.stop_detail.limit_coef[1]-std::sqrt(variance)) < 1e-12);
  const auto symmetric = cppunivariate::hyperbolic_mle(y,NAN,0);
  CHECK(cppunivariate::outcome(symmetric).certified);
  CHECK(symmetric.stop_detail.limit_coef == std::vector<double>{0,1});
}
