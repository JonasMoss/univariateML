#include "cppunivariate/distributions/qgauss/mle.hpp"
#include "test_support.hpp"
#include "cppunivariate/distributions/qgauss/dpqr.hpp"

TEST_CASE("qgauss: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("qgauss",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dqgauss(x,p[0],p[1],p[2],log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::pqgauss(x,p[0],p[1],p[2],lower,log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qqgauss(x,p[0],p[1],p[2],lower,log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rqgauss(rng,p[0],p[1],p[2]); });
}

TEST_CASE("qgauss: endpoint density depends on the bounded shape") {
  namespace d = cppunivariate::distributions;
  for (double eta : {-4.,-1.,-.25}) {
    const double h = 2/std::sqrt(-eta);
    for (int side : {-1,1}) {
      const double edge = 1+side*h;
      CHECK(d::dqgauss(edge,1,2,eta,false) == (eta < -1 ? INFINITY : eta == -1 ? .25 : 0));
      CHECK(d::dqgauss(std::nextafter(edge,side*INFINITY),1,2,eta,true) == -INFINITY);
      CHECK(std::isfinite(d::dqgauss(std::nextafter(edge,1.),1,2,eta,true)));
      CHECK(d::pqgauss(edge,1,2,eta,side<0,true) == -INFINITY);
      CHECK(d::qqgauss(-INFINITY,1,2,eta,side<0,true) == edge);
    }
  }
}

TEST_CASE("qgauss: continuous normal limit and symmetric log tails") {
  namespace d = cppunivariate::distributions;
  for (double eta : {-1e-20,0.,1e-20}) {
    CHECK(d::dqgauss(3,1,2,eta,true) == doctest::Approx(d::dnorm(3,1,2,true)).epsilon(1e-14));
    CHECK(d::pqgauss(21,1,2,eta,false,true) == doctest::Approx(d::pnorm(21,1,2,false,true)).epsilon(1e-14));
  }
  for (double eta : {-1e-9,-1e-14,0.,1e-14,1e-9,.25}) {
    CAPTURE(eta);
    CHECK(d::qqgauss(.5,1,2,eta,true,false) == 1.);
    for (double lp : {-10.,-100.,-800.}) {
      const double r = d::qqgauss(lp,0,1,eta,false,true);
      CHECK(d::qqgauss(lp,0,1,eta,true,true) == -r);
      CHECK(d::pqgauss(r,0,1,eta,false,true) == doctest::Approx(lp).epsilon(1e-11));
    }
  }
}

TEST_CASE("qgauss: small quantiles near a zero support endpoint") {
  namespace d = cppunivariate::distributions;
  for (double eta : {-4.,-1.,-.25}) {
    const double mu = 1/std::sqrt(-eta);
    for (double lp : {-30.,-100.,-300.}) {
      const double q = d::qqgauss(lp,mu,1,eta,true,true);
      CHECK(q > 0);
      CHECK(d::pqgauss(q,mu,1,eta,true,true) == doctest::Approx(lp).epsilon(1e-11));
    }
  }
}

TEST_CASE("qgauss: invalid parameters and probabilities") {
  namespace d = cppunivariate::distributions;
  cppunivariate::distributions::StdRng<> rng(91);
  CHECK(std::isnan(d::dqgauss(0,0,0,-1,false)));
  CHECK(std::isnan(d::pqgauss(0,0,1,INFINITY,false,true)));
  CHECK(std::isnan(d::qqgauss(1.1,0,1,-.25,true,false)));
  CHECK(std::isnan(d::qqgauss(.1,0,1,-.25,true,true)));
  CHECK(std::isnan(d::rqgauss(rng,NAN,1,-1)));
}

TEST_CASE("qgauss: fixed bounded shapes solve each inverse-affine block") {
  const std::vector<double> x{-5,-2,0,1,2,3,7,8,15};
  const auto y = mltest::as_span(x);
  // 50-digit mpmath roots of sum(r/(s^2+eta*r^2)) and
  // sum((r^2-s^2)/(s^2+eta*r^2)), r=x-mu. Delete held equations.
  for (double e : {-.5, -.98}) {
    const auto joint = cppunivariate::qgauss_fixed(y, e, NAN, NAN, 1e-10, 200);
    const auto scale = cppunivariate::qgauss_fixed(y, e, 0, NAN, 1e-10, 200);
    const auto location = cppunivariate::qgauss_fixed(y, e, NAN, 13, 1e-10, 200);
    for (const auto& r : {joint, scale, location}) {
      REQUIRE(r.status == cppunivariate::QgaussStatus::Ok);
      CHECK(r.eta == e);
      CHECK(r.certified);
      CHECK(r.restricted == 0);
      CHECK(cppunivariate::outcome(r).unique);
      const auto held = cppunivariate::qgauss_fixed(y, e, r.mu, r.sigma, 1e-10, 0);
      CHECK(held.logLik == r.logLik);
    }
    CHECK(joint.mu == doctest::Approx(e == -.5 ? 4.768126082108186 : 4.99987089675436).epsilon(1e-11));
    CHECK(joint.sigma == doctest::Approx(e == -.5 ? 7.953376913752426 : 9.922007474187201).epsilon(1e-11));
    CHECK(scale.mu == 0);
    CHECK(scale.sigma == doctest::Approx(e == -.5 ? 11.23207733493342 : 14.86610239775693).epsilon(1e-11));
    CHECK(location.sigma == 13);
    CHECK(location.mu == doctest::Approx(e == -.5 ? 3.668144337000135 : 4.293642160836063).epsilon(1e-11));
  }
  const auto normal = cppunivariate::norm_mle(y);
  for (double e : {-1e-40, 0., 1e-40}) {
    const auto fit = cppunivariate::qgauss_fixed(y, e, NAN, NAN, 1e-10, 200);
    REQUIRE(fit.status == cppunivariate::QgaussStatus::Ok);
    CHECK(fit.eta == e);
    CHECK(fit.mu == doctest::Approx(normal.mean).epsilon(1e-11));
    CHECK(fit.sigma == doctest::Approx(normal.sd).epsilon(1e-11));
  }
  CHECK(cppunivariate::qgauss_fixed(y, -.5, NAN, NAN, 1e-10, 1).status ==
        cppunivariate::QgaussStatus::IterationFailure);
}

TEST_CASE("qgauss: fixed uniform plateaus, incompatible supports and endpoint spikes") {
  const std::vector<double> x{-1, 1};
  const auto fit = [&](double eta, double mu, double sigma) {
    return cppunivariate::qgauss_fixed(mltest::as_span(x), eta, mu, sigma, 1e-10, 200);
  };
  const auto uniform = fit(-1, NAN, NAN);
  CHECK(uniform.mu == 0);
  CHECK(uniform.sigma == 1);
  CHECK(fit(-1, 5, NAN).sigma == 6);
  const auto plateau = fit(-1, NAN, 3);
  REQUIRE(plateau.status == cppunivariate::QgaussStatus::Ok);
  CHECK(plateau.mu == 0);
  CHECK_FALSE(cppunivariate::outcome(plateau).unique);
  CHECK(plateau.maximizers.contains({{-2, 3, -1}}));
  CHECK(plateau.maximizers.contains({{2, 3, -1}}));
  CHECK_FALSE(plateau.maximizers.contains({{3, 3, -1}}));
  CHECK(cppunivariate::outcome(fit(-1, NAN, 1)).unique);
  CHECK(fit(-1, NAN, .99).status == cppunivariate::QgaussStatus::OutsideSupport);
  CHECK(fit(-.25, NAN, .5).status == cppunivariate::QgaussStatus::OutsideSupport);
  CHECK(fit(-4, NAN, 2).status == cppunivariate::QgaussStatus::SingularEndpoint);
  CHECK(fit(-4, 0, 2).status == cppunivariate::QgaussStatus::SingularEndpoint);
  CHECK(fit(-4, NAN, 1).status == cppunivariate::QgaussStatus::OutsideSupport);
  CHECK(fit(-4, .5, 1).status == cppunivariate::QgaussStatus::OutsideSupport);
  CHECK(fit(-4, NAN, 3).status == cppunivariate::QgaussStatus::Unbounded);
  CHECK(fit(-4, 0, NAN).status == cppunivariate::QgaussStatus::Unbounded);
  CHECK(fit(-4, 0, 3).status == cppunivariate::QgaussStatus::Ok);
  CHECK(fit(-4, 0, 0).status == cppunivariate::QgaussStatus::InvalidArgument);
}

TEST_CASE("qgauss: exact location ties survive a rounded half-range") {
  namespace q = cppunivariate;
  for (double scale : {0x1p-900, 1., 0x1p900}) {
    const auto fit = [&](double first, double eta) {
      const double x[]{first*scale,2*scale};
      return q::qgauss_mle({x,2},1e-10,200,NAN,scale,eta);
    };
    // [scale, scale*(1+2^-80)] has positive length although both ends
    // round to scale. The mode bound also settles the free shape.
    for (double eta : {-1.,double(NAN)}) {
      const auto plateau = fit(0x1p-80,eta);
      REQUIRE(plateau.status == q::QgaussStatus::Ok);
      CHECK_FALSE(q::outcome(plateau).unique);
      CHECK_FALSE(plateau.maximizers.singleton());
      CHECK(plateau.maximizers.contains({{scale,scale,-1}}));
    }
    CHECK(fit(-0x1p-80,-1).status == q::QgaussStatus::OutsideSupport);
    for (double eta : {-1.,1.}) {
      const auto coalesced = fit(0,eta);
      REQUIRE(coalesced.status == q::QgaussStatus::Ok);
      CHECK(q::outcome(coalesced).unique);
    }
    const auto single = fit(0x1p-80,1);
    REQUIRE(single.status == q::QgaussStatus::Ok);
    CHECK(q::outcome(single).unique);
    // h^2 - sigma^2 = scale^2 * (2^-80 + 2^-162).
    const auto pair = fit(-0x1p-80,1);
    REQUIRE(pair.status == q::QgaussStatus::Ok);
    CHECK_FALSE(q::outcome(pair).unique);
    CHECK(pair.maximizers.contains({{scale*(1-0x1p-40),scale,1}}));
    CHECK(pair.maximizers.contains({{scale*(1+0x1p-40),scale,1}}));
    const double tiny = std::max(0x1p-220,std::numeric_limits<double>::denorm_min()/scale);
    CHECK(fit(-tiny,1).status == q::QgaussStatus::NumericalFailure);
  }
  // sqrt(eta) rounds to one in binary64 even though there are two modes.
  const double x[]{-1,1};
  const double eta = std::nextafter(1.,2.);
  const auto split = q::qgauss_fixed({x,2},eta,NAN,1,1e-10,200);
  REQUIRE(split.status == q::QgaussStatus::Ok);
  CHECK_FALSE(q::outcome(split).unique);
  CHECK(split.mu == doctest::Approx(-0x1p-26).epsilon(1e-14));
}

TEST_CASE("qgauss: held Cauchy curve and separated Student location modes") {
  const std::vector<double> pair{-5, -5, 5, 5};
  const auto y = mltest::as_span(pair);
  const auto curve = cppunivariate::qgauss_fixed(y, 1, NAN, NAN, 1e-10, 200);
  REQUIRE(curve.status == cppunivariate::QgaussStatus::Ok);
  CHECK(curve.maximizers.contains({{0,5,1}}));
  CHECK(curve.maximizers.contains({{3,4,1}}));
  CHECK_FALSE(curve.maximizers.contains({{3,4,2}}));
  CHECK_FALSE(cppunivariate::outcome(curve).unique);
  const auto modes = cppunivariate::qgauss_fixed(y, 4, NAN, 6, 1e-10, 200);
  REQUIRE(modes.status == cppunivariate::QgaussStatus::Ok);
  CHECK(modes.maximizers.contains({{-4,6,4}}));
  CHECK(modes.maximizers.contains({{4,6,4}}));
  CHECK_FALSE(cppunivariate::outcome(modes).unique);
  const auto center = cppunivariate::qgauss_fixed(y, 4, NAN, 10, 1e-10, 200);
  CHECK(center.mu == 0);
  CHECK(cppunivariate::outcome(center).unique);
  const std::vector<double> x{-5,-2,0,1,2,3,7,8,15};
  const auto fit = cppunivariate::qgauss_fixed(mltest::as_span(x), 2, NAN, 1, 1e-10, 200);
  REQUIRE(fit.status == cppunivariate::QgaussStatus::Ok);
  CHECK(fit.certified);
  CHECK(fit.mu == doctest::Approx(1.4239592343965396).epsilon(1e-11));
}

TEST_CASE("qgauss: held Student collapse uses the supplied eta before reciprocal rounding") {
  const std::vector<double> x{0, 0, 2};
  const auto y = mltest::as_span(x);
  for (double m : {0., std::numeric_limits<double>::quiet_NaN()}) {
    const auto tie = cppunivariate::qgauss_fixed(y, .5, m, NAN, 1e-10, 200);
    CHECK(tie.status == cppunivariate::QgaussStatus::ScaleBoundary);
    CHECK(tie.stop_detail.limit_model == cppunivariate::StopModel::TCollapsePath);
    CHECK(tie.stop_detail.limit_coef == std::vector<double>{0, 2});
    CHECK(tie.logLik == doctest::Approx(3*cppunivariate::qgauss_log_mode(.5) - 1.5*std::log(2.)));
    const auto above = cppunivariate::qgauss_fixed(y, std::nextafter(.5, 1.), m, NAN, 1e-10, 200);
    CHECK(above.status == cppunivariate::QgaussStatus::Unbounded);
    const auto below = cppunivariate::qgauss_fixed(y, std::nextafter(.5, 0.), m, NAN, 1e-10, 200);
    CHECK(below.status == cppunivariate::QgaussStatus::Ok);
    CHECK(below.sigma > 0);
  }
  const std::vector<double> three{0,0,0,1};
  const auto fit = cppunivariate::qgauss_fixed(mltest::as_span(three), 1./3, 0., NAN, 1e-10, 200);
  // The floating 1/3 lies below 1/3, but its reciprocal rounds to exactly 3.
  REQUIRE(fit.status == cppunivariate::QgaussStatus::Ok);
  CHECK(fit.sigma == doctest::Approx(std::sqrt(cppunivariate::libm::fma(-3., 1./3, 1.))/2).epsilon(1e-12));
}

TEST_CASE("qgauss: reflected isolated roots and unrepresentable intervals") {
  const std::vector<double> x{-4,-3,3,4};
  const auto fit = cppunivariate::qgauss_fixed(mltest::as_span(x), 2, NAN, 1, 1e-10, 200);
  REQUIRE(fit.status == cppunivariate::QgaussStatus::Ok);
  CHECK(fit.certified);
  CHECK_FALSE(cppunivariate::outcome(fit).unique);
  CHECK(fit.mu < -3);
  CHECK(fit.maximizers.contains({{fit.mu,1,2}}));
  const std::vector<double> close{1, std::nextafter(1., 2.)};
  for (double eta : {-1., 1.})
    CHECK(cppunivariate::qgauss_fixed(mltest::as_span(close), eta, NAN, NAN, 1e-10, 200).status ==
          cppunivariate::QgaussStatus::NumericalFailure);
}

TEST_CASE("qgauss: held subunit df covers both reflected joint maxima") {
  const std::vector<double> x{-4,-3,3,4};
  const auto fit = cppunivariate::qgauss_fixed(mltest::as_span(x), 2, NAN, NAN, 1e-10, 200);
  REQUIRE(fit.status == cppunivariate::QgaussStatus::Ok);
  CHECK(fit.certified);
  CHECK_FALSE(cppunivariate::outcome(fit).unique);
  CHECK(fit.mu < -3);
  CHECK(fit.maximizers.contains({{fit.mu,fit.sigma,2}}));
  CHECK(fit.maximizers.contains({{-fit.mu,fit.sigma,2}}));
  CHECK(fit.restricted == 0);
}

TEST_CASE("qgauss: all eight hold subsets at the frozen sample") {
  const auto g = mltest::load_distribution_golden("qgauss");
  const auto x = mltest::as_span(g.data);
  for (int mask = 0; mask < 8; ++mask) {
    CAPTURE(mask);
    const auto r = cppunivariate::qgauss_mle(x,1e-10,200,
        mask & 1 ? 0. : NAN, mask & 2 ? 1. : NAN, mask & 4 ? .2 : NAN);
    REQUIRE(r.status == cppunivariate::QgaussStatus::Ok);
    CHECK(r.certified);
    CHECK(cppunivariate::outcome(r).unique);
    CHECK(r.restricted == 0);
    if (mask & 1) CHECK(r.mu == 0);
    if (mask & 2) CHECK(r.sigma == 1);
    if (mask & 4) CHECK(r.eta == .2);
    const auto p = cppunivariate::qgauss_mle(x,1e-10,200,r.mu,r.sigma,r.eta);
    CHECK(r.logLik == doctest::Approx(p.logLik).epsilon(1e-13));
    if (mask == 0) {
      CHECK(r.mu == doctest::Approx(g.estimates.at("mu")).epsilon(mltest::kGolden_qgauss).scale(0));
      CHECK(r.sigma == doctest::Approx(g.estimates.at("sigma")).epsilon(mltest::kGolden_qgauss).scale(0));
      CHECK(r.eta == doctest::Approx(g.estimates.at("eta")).epsilon(mltest::kGolden_qgauss).scale(0));
      CHECK(r.logLik == doctest::Approx(g.logLik).epsilon(mltest::kGolden_qgauss).scale(0));
    }
  }
}

TEST_CASE("qgauss: half-mass collapse needs a comparison with actual members") {
  const auto fit = [](const std::vector<double>& v) { return cppunivariate::qgauss_mle(mltest::as_span(v)); };
  for (const auto& r : {fit({0,0,1,2}),fit({0,0,2,2}),fit({0,1,2,3,4})}) {
    REQUIRE(r.status == cppunivariate::QgaussStatus::Ok);
    CHECK(r.certified);
    CHECK(r.eta == -1);
    CHECK(r.restricted == 16u);
    CHECK(cppunivariate::outcome(r).unique);
  }
  const auto escaped = fit({0,0,1,100});
  CHECK(escaped.status == cppunivariate::QgaussStatus::ScaleBoundary);
  CHECK(escaped.logLik == doctest::Approx(-4*std::log(cppunivariate::pi)-2*std::log(100.)));
  CHECK(fit({0,0,0,1}).status == cppunivariate::QgaussStatus::Unbounded);
  CHECK(fit({}).status == cppunivariate::QgaussStatus::InvalidInput);
  CHECK(fit({1,NAN,2}).status == cppunivariate::QgaussStatus::InvalidInput);
}

TEST_CASE("qgauss: a negative normal score can coexist with a winning Student peak") {
  const std::vector<double> x{-.04,-.03,-.02,-.01,.01,.02,.03,.04,-1.01,-.99,.99,1.01};
  const auto r = cppunivariate::qgauss_mle(mltest::as_span(x));
  REQUIRE(r.status == cppunivariate::QgaussStatus::Ok);
  CHECK(r.eta == 1);
  CHECK(r.restricted == 32u);
  CHECK(r.certified);
  const auto witness = cppunivariate::qgauss_mle(mltest::as_span(x),1e-10,200,0,1./3,1./3);
  CHECK(r.logLik > witness.logLik);
}

TEST_CASE("qgauss: either nuisance hold removes the upper shape bound") {
  const std::vector<double> x{.1,.5,1,2,10,20,40,100};
  const auto y = mltest::as_span(x);
  for (auto r : {cppunivariate::qgauss_mle(y,1e-10,200,0),
                 cppunivariate::qgauss_mle(y,1e-10,200,NAN,.3),
                 cppunivariate::qgauss_mle(y,1e-10,200,0,.4)}) {
    REQUIRE(r.status == cppunivariate::QgaussStatus::Ok);
    CHECK(r.eta > 1);
    CHECK(r.restricted == 0);
    CHECK(r.logLik > cppunivariate::qgauss_mle(y,1e-10,200,r.mu,r.sigma,1).logLik);
  }
  const std::vector<double> twins{-2,2};
  const auto r = cppunivariate::qgauss_mle(mltest::as_span(twins),1e-10,200,NAN,.3);
  REQUIRE(r.status == cppunivariate::QgaussStatus::Ok);
  CHECK(r.certified);
  CHECK_FALSE(cppunivariate::outcome(r).unique);
  CHECK(r.maximizers.contains({{-r.mu,.3,r.eta}}));
  CHECK(r.maximizers.contains({{r.mu,.3,r.eta}}));
}

TEST_CASE("qgauss: a bounded interior peak beats the uniform and both Student faces") {
  std::vector<double> x;
  for (double v : {1,2,3,4,5,6,7,8,9,10,11,16}) {
    x.push_back(v);
    x.push_back(-v);
  }
  const auto y = mltest::as_span(x);
  const auto r = cppunivariate::qgauss_mle(y);
  REQUIRE(r.status == cppunivariate::QgaussStatus::Ok);
  CHECK(r.certified);
  // Independent 60-digit root of the symmetric beta likelihood in sigma and eta.
  CHECK(std::abs(r.mu) < 1e-12);
  CHECK(r.sigma == doctest::Approx(10.662230167564368).epsilon(1e-12));
  CHECK(r.eta == doctest::Approx(-.36615529384218406).epsilon(1e-12));
  CHECK(r.logLik == doctest::Approx(-82.99164917830031).epsilon(1e-13));
  for (double e : {-1.,0.,1.})
    CHECK(r.logLik > cppunivariate::qgauss_mle(y,1e-10,200,NAN,NAN,e).logLik);
  for (double& v : x) v = 3+2*v;
  const auto shifted = cppunivariate::qgauss_mle(y);
  REQUIRE(shifted.status == cppunivariate::QgaussStatus::Ok);
  CHECK(shifted.mu == doctest::Approx(3).epsilon(1e-12));
  CHECK(shifted.sigma == doctest::Approx(2*r.sigma).epsilon(1e-12));
  CHECK(shifted.eta == doctest::Approx(r.eta).epsilon(1e-12));
  CHECK(shifted.logLik == doctest::Approx(r.logLik-x.size()*std::log(2.)).epsilon(1e-12));
  CHECK(cppunivariate::qgauss_mle(y,1e-10,1).status == cppunivariate::QgaussStatus::IterationFailure);
}

TEST_CASE("qgauss: analytic normal information agrees with both shape branches") {
  namespace qp = cppunivariate::qgauss_profile;
  const std::vector<double> x{-.5,.1,1.};
  for (double e : {-.95,-.45,-.01,-1e-8,0.,1e-8,.01,.2,1.,2.,8.}) {
    CAPTURE(e);
    const auto eta = cppunivariate::local_accuracy::Jet::variable(e,2);
    auto j = -static_cast<double>(x.size())*qp::log_mode(eta);
    for (double v : x) j = j+qp::kernel(v,eta);
    cppunivariate::t_cert_detail::System bounds;
    REQUIRE(qp::enclose(mltest::as_span(x),0,1,0,0,e,true,true,bounds));
    CHECK(bounds.g[2].lo <= j.g[2]);
    CHECK(bounds.g[2].hi >= j.g[2]);
    CHECK(bounds.h[2][2].lo <= j.h[10]);
    CHECK(bounds.h[2][2].hi >= j.h[10]);
  }
}

TEST_CASE("qgauss: resolve the shape score near a steep bounded endpoint") {
  // Equal probability bins from the semicircle density. Near the peak
  // endpoint sensitivity makes separate shape and scale bounds too wide.
  std::vector<double> x;
  for (int i = 0; i < 40; ++i) {
    const double v = cppunivariate::distributions::qqgauss((i+.5)/80,0,1,-.5,true,false);
    x.push_back(v);
    x.push_back(-v);
  }
  for (double mu : {0.,static_cast<double>(NAN)}) {
    const auto r = cppunivariate::qgauss_mle(mltest::as_span(x),1e-10,200,mu);
    REQUIRE(r.status == cppunivariate::QgaussStatus::Ok);
    CHECK(r.certified);
    CHECK(r.eta == doctest::Approx(-.637986962702264).epsilon(1e-11));
    CHECK(r.sigma == doctest::Approx(1.087741263660425).epsilon(1e-11));
  }
}
