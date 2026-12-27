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
  CHECK(fit.sigma == doctest::Approx(std::sqrt(std::fma(-3., 1./3, 1.))/2).epsilon(1e-12));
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
