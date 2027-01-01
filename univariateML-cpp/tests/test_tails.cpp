#include "doctest_main.hpp"
#include "cppunivariate/special/tails.hpp"
#include <cmath>
#include <limits>

TEST_CASE("tail helpers: log complement extremes and domain") {
  CHECK(cppunivariate::special::log1mexp(-1) == doctest::Approx(-0.4586751453870819).epsilon(2e-15));
  CHECK(cppunivariate::special::log_neg_log1mexp(-1) == doctest::Approx(std::log(-std::log1p(-std::exp(-1.0)))));
  CHECK(cppunivariate::special::log1mexp(-1e-300) == doctest::Approx(-690.7755278982137).epsilon(2e-15));
  // exp(-745) rounds to denorm_min; std::exp gives 0 on some Windows versions.
  CHECK(cppunivariate::special::log1mexp(-745.0) == -std::numeric_limits<double>::denorm_min());
  CHECK(cppunivariate::special::log1mexp(-1e4) == 0.0);
  CHECK(cppunivariate::special::log1mexp(-std::numeric_limits<double>::infinity()) == 0.0);
  CHECK(cppunivariate::special::log1mexp(0.0) == -std::numeric_limits<double>::infinity());
  CHECK(std::isnan(cppunivariate::special::log1mexp(0.1)));
  CHECK(std::isnan(cppunivariate::special::log1mexp(std::numeric_limits<double>::quiet_NaN())));
  for (double x : {-1e-300, -0.6931471805599453, -1.0, -745.0, -1e4}) {
    const auto t = cppunivariate::special::tails_from_log(x, false);
    CHECK(t.valid);
    CHECK(t.upper == x);
    CHECK(cppunivariate::special::tail_probability(t, false, true) == x);
    CHECK(cppunivariate::special::tail_probability(t, true, false) == doctest::Approx(-std::expm1(x)).epsilon(2e-13));
  }
}
TEST_CASE("tail helpers: log arithmetic infinities and cancellation") {
  const double inf = std::numeric_limits<double>::infinity();
  CHECK(cppunivariate::special::log_sum_exp(-inf, -inf) == -inf);
  CHECK(cppunivariate::special::log_sum_exp(inf, inf) == inf);
  CHECK(cppunivariate::special::log_sum_exp(-1e4, -1e4) == doctest::Approx(-1e4+std::log(2.0)));
  CHECK(cppunivariate::special::log_diff_exp(-1e4, -1e4) == -inf);
  CHECK(cppunivariate::special::log_diff_exp(-inf, -inf) == -inf);
  CHECK(cppunivariate::special::log_diff_exp(0.0, -1e-300) == doctest::Approx(-690.7755278982137));
  CHECK(cppunivariate::special::log_diff_exp(0.0, -inf) == 0.0);
  CHECK(cppunivariate::special::log_diff_exp(inf, 0.0) == inf);
  CHECK(std::isnan(cppunivariate::special::log_diff_exp(inf, inf)));
  CHECK(std::isnan(cppunivariate::special::log_diff_exp(-2.0, -1.0)));
  CHECK(std::isnan(cppunivariate::special::log_sum_exp(0.0, std::numeric_limits<double>::quiet_NaN())));
}
TEST_CASE("tail helpers: stable nested log and quantile input") {
  const double inf = std::numeric_limits<double>::infinity();
  CHECK(cppunivariate::special::log_neg_log1mexp(-1e4) == -1e4);
  CHECK(cppunivariate::special::log_neg_log1mexp(-745.0) == -745.0);
  CHECK(cppunivariate::special::log_neg_log1mexp(-inf) == -inf);
  CHECK(cppunivariate::special::log_neg_log1mexp(0.0) == inf);
  CHECK(std::isnan(cppunivariate::special::log_neg_log1mexp(1.0)));
  for (bool lower : {false, true}) {
    for (double p : {0.0, 1e-300, 0.5, std::nextafter(1.0, 0.0), 1.0}) {
      const auto t = cppunivariate::special::quantile_log_tails(p, lower, false);
      REQUIRE(t.valid);
      CHECK((lower ? t.lower : t.upper) == std::log(p));
      CHECK((lower ? t.upper : t.lower) == std::log1p(-p));
    }
    for (double p : {-inf, -1e4, -745.0, -1e-300, 0.0}) {
      const auto t = cppunivariate::special::quantile_log_tails(p, lower, true);
      CHECK(t.valid);
      CHECK((lower ? t.lower : t.upper) == p);
    }
    for (double p : {-1.0, 1.01, inf, -inf, std::numeric_limits<double>::quiet_NaN()}) {
      const auto t = cppunivariate::special::quantile_log_tails(p, lower, false);
      CHECK_FALSE(t.valid);
      CHECK(std::isnan(t.lower));
      CHECK(std::isnan(t.upper));
      CHECK(std::isnan(cppunivariate::special::tail_probability(t, lower, true)));
    }
    CHECK_FALSE(cppunivariate::special::quantile_log_tails(0.01, lower, true).valid);
  }
}

TEST_CASE("tail helpers: portable product and affine range guards") {
  CHECK(cppunivariate::special::log1p_product(1e200,1e200) == doctest::Approx(921.03403719761827361).epsilon(2e-15));
  CHECK(cppunivariate::special::log_log1p_product(1e-200,1e-200) == doctest::Approx(-921.03403719761827361).epsilon(2e-15));
  CHECK(cppunivariate::special::log1p_product(2,3) == doctest::Approx(std::log(7.0)).epsilon(2e-15));
  CHECK(cppunivariate::special::log_log1p_product(2,3) == doctest::Approx(std::log(std::log(7.0))).epsilon(2e-15));
  CHECK(cppunivariate::special::log1p_product(1,0) == 0);
  CHECK(cppunivariate::special::log_log1p_product(1,0) == cppunivariate::special::kNegInf);
  CHECK(cppunivariate::special::scaled_difference(1e308,-1e308,1e308) == 2);
  CHECK(cppunivariate::special::scaled_difference(-1e308,1e308,1e308) == -2);
  CHECK(cppunivariate::special::scaled_difference(cppunivariate::special::kPosInf,1e308,1e-308) == cppunivariate::special::kPosInf);
  CHECK(cppunivariate::special::scaled_difference(3,1,2) == 1);
}

TEST_CASE("discrete inversion: failed comparisons, overflowing widths and stagnation") {
  const auto target=cppunivariate::special::discrete_log_tails(.5,true,false);
  for(int failed_at : {0,1,2,3,4,5}) {
    int calls=0;
    const double q=cppunivariate::special::discrete_quantile(target,0,16,[&](double x) {
      if(calls++==failed_at) return cppunivariate::special::LogTails{NAN,NAN,false};
      return cppunivariate::special::tails_from_log(x<7 ? -2.0 : -.1,true);
    });
    CHECK(std::isnan(q));
    CHECK(calls<=failed_at+1);
  }
  int calls=0;
  const double largest=std::numeric_limits<double>::max();
  CHECK(cppunivariate::special::discrete_bisect(-largest,largest,[&](double x) {
    ++calls;return int(x>=7);
  })==7);
  CHECK(calls<=std::numeric_limits<double>::max_exponent+5);
  CHECK(cppunivariate::special::discrete_bisect(1e308,largest,
      [](double x){return int(x>=1.5e308);})==1.5e308);
  calls=0;
  CHECK(std::isnan(cppunivariate::special::discrete_search(0,INFINITY,[&](double) {
    ++calls;return 0;
  })));
  CHECK(calls<=std::numeric_limits<double>::max_exponent+3);
  CHECK(std::isnan(cppunivariate::special::discrete_signed_search(0,1,
      [](double){return -1;})));
}

TEST_CASE("gamma ratio recurrence: cancellation cannot stall a discrete CDF") {
  CHECK(std::isnan(cppunivariate::special::log_gamma_ratio(300,1,1e308)));
  CHECK(std::isfinite(cppunivariate::special::log_gamma_ratio(1,.5,1)));
}

TEST_CASE("discrete inversion certifies adjacent doubles across the integer boundary") {
  for (double h : {9007199254740991.0,9007199254740992.0,
                   9007199254740994.0,1e30,1e308,-1e30}) {
    const double before=std::abs(h)<=9007199254740992.0 ? h-1 : std::nextafter(h,-INFINITY);
    int calls=0;
    const double q=cppunivariate::special::discrete_bisect(before,
        std::nextafter(h,INFINITY),[&](double x) {++calls;return int(x>=h);});
    CHECK(q==h);
    CHECK(calls<60);
  }
}

TEST_CASE("discrete inversion checks overflow against the last finite predecessor") {
  const double largest=std::numeric_limits<double>::max();
  CHECK(cppunivariate::special::discrete_search(0,INFINITY,
      [=](double x) {return int(x>=largest);})==largest);
  CHECK(cppunivariate::special::discrete_search(0,INFINITY,
      [](double x) {return int(x==INFINITY);})==INFINITY);
  CHECK(std::isnan(cppunivariate::special::discrete_search(0,INFINITY,
      [](double x) {return x==INFINITY ? -1 : 0;})));
  CHECK(cppunivariate::special::discrete_signed_search(-largest,1,
      [](double x) {return int(x!=-INFINITY);})==-largest);
}

TEST_CASE("signed expansion keeps progressing when the seed step is below one ULP") {
  const double centre=1e30;
  for (double h : {centre-1e16,centre+1e16}) {
    CHECK(cppunivariate::special::discrete_signed_search(centre,1,
        [=](double x) {return int(x>=h);})==h);
  }
}

TEST_CASE("signed expansion crosses zero even when its step reaches DBL_MAX") {
  const double largest=std::numeric_limits<double>::max();
  for (double centre : {-largest,largest}) for (double h : {-largest/2,largest/2}) {
    CHECK(cppunivariate::special::discrete_signed_search(centre,1,
        [=](double x) {return int(x>=h);})==h);
  }
}

TEST_CASE("tail helpers: guard softplus product overflow before multiplication") {
  // Once a*b is enormous and positive, log(softplus(a*b)) = log(a)+log(b)
  // to binary64 precision. A finite-input guard exposed GCC 15's inference
  // b=Inf inside the old a*b==Inf branch when this helper was inlined.
  for (double a : {1e307, 1e308, std::numeric_limits<double>::max()}) {
    REQUIRE(std::isfinite(a));
    for (double b : {2.0, 230.25850929940458}) {
      CHECK(cppunivariate::special::log_softplus_product(a,b) ==
            doctest::Approx(std::log(a)+std::log(b)).epsilon(2e-15));
    }
  }
  CHECK(cppunivariate::special::log_softplus_product(2,3) ==
        doctest::Approx(std::log(std::log1p(std::exp(6.0)))));
  CHECK(cppunivariate::special::log_softplus_product(1e308,-230) ==
        cppunivariate::special::kNegInf);
  CHECK(cppunivariate::special::log_softplus_product(1e308,0) ==
        doctest::Approx(std::log(std::log(2.0))));
}

// Expected values: 60-digit mpmath at the exact binary64 arguments.
TEST_CASE("tail helpers: powers and quotients avoid the exp of log sums") {
  using namespace cppunivariate::special;
  const auto near=[](double got,double want) {
    CAPTURE(got); CAPTURE(want);
    CHECK(std::abs(got-want)<=4*std::numeric_limits<double>::epsilon()*std::abs(want));
  };
  near(ratio_power(1e+300,3.0,1.0),3.3333333333333335e+299);
  near(ratio_power(1e+100,0.7,3.0),2.915451895043732e+300);
  near(ratio_power(1e-200,3.0,1.5),1.9245008972987523e-301);
  near(ratio_power(1.1,1.3,1000.0),2.8140567496857013e-73);
  near(ratio_power(7.0,3.0,-300.0),4.045427399753372e-111);
  near(ratio_power(1.0000001,1.0,1000000000.0),2.6881038582144647e+43);
  near(root_power(1e-300,3.0),1e-100);
  near(root_power(1e-300,-7.0),7.19685673001152e+42);
  near(root_power(1e-300,0.99),9.32603346883214e-304);
  near(root_power(0.3,0.01),5.153775207320107e-53);
  near(root_power(5.0,100000000.0),1.0000000160943792);
  near(exp_quotient(-690.7755278982137,1.3),1.701254279852651e-231);
  near(exp_quotient(690.7755278982137,3.0),9.99999999999992e+99);
  near(exp_quotient(0.001,7.0),1.0001428673474246);
  near(exp_quotient(-2000.0,3.0),2.9535572802661007e-290);
  near(log_product(1e-08,100000000.0),2.0922560830128473e-17);
  near(log_product(3.0,0.3333333333333333),-5.551115123125783e-17);
  near(log_product(1e+200,1e-150),115.12925464970229);
  near(log_product(1e-200,1e-200),-921.0340371976183);
  near(log_product(1e+200,1e+200),921.0340371976183);
  // Outside the normal range the logarithmic route still applies.
  CHECK(ratio_power(1e-200,1e200,1)==0);
  CHECK(std::isinf(ratio_power(1e200,1e-200,2)));
  CHECK(ratio_power(1e200,1e-200,0.5)==doctest::Approx(1e200).epsilon(1e-12));
}

TEST_CASE("tail helpers: natural normal, power and scaled tails") {
  using namespace cppunivariate::special;
  const auto near=[](double got,double want) {
    CAPTURE(got); CAPTURE(want);
    CHECK(std::abs(got-want)<=8*std::numeric_limits<double>::epsilon()*std::abs(want));
  };
  near(normal_upper(0.0),0.5);
  near(normal_upper(0.3),0.3820885778110474);
  near(normal_upper(1.1),0.13566606094638264);
  near(normal_upper(7.7),6.803311540773961e-15);
  near(normal_upper(20.3),6.429244467698346e-92);
  near(normal_upper(37.1),1.4047119663106221e-301);
  near(power_tail_exp(1e-09,3.0),0.999999997);
  near(power_tail_exp(0.7,300.0),7.333707535320771e-70);
  near(power_tail_exp(1e+80,2.5),1e-200);
  near(power_tail_exp(3000000000000000.0,7.0),4.572473708276167e-109);
  near(scaled_exp(1e-300,3.0),2.008553692318767e-299);
  near(scaled_exp(1e+200,-600.0),2.6503965530043108e-61);
  near(scaled_exp(1e-200,600.0),3.77302030092994e+60);
  near(root_excess(1e-300,std::log(1e-300),true,3.0),1e+100);
  near(root_excess(0.999,std::log(0.999),true,2.0),0.0005003753127736843);
  near(root_excess(0.3,std::log(0.3),true,7.0),0.18767321898011996);
  CHECK(smaller_probability(0.75,false,true,false)==0.25);
}

// Inputs where a large first-order correction, a subnormal residual or a
// squared ratio used to break the natural-scale route.
TEST_CASE("tail helpers: powers survive huge exponents and subnormal ratios") {
  using namespace cppunivariate::special;
  const auto near=[](double got,double want) {
    CAPTURE(got); CAPTURE(want);
    CHECK(std::abs(got-want)<=1e-11*std::abs(want));
  };
  near(power_tail_exp(1.2e-16,5e+18),2.650396553004374e-261);
  near(power_tail_exp(8.419014269893759e-17,4.3727832370050406e+17),1.0272003723123175e-16);
  CHECK(power_tail_exp(1.2e-16,1e19)==0);
  CHECK(power_tail_exp(1e-3,1e300)==0);
  near(ratio_power(4.704674781783368e-20,4.7046747817833696e-20,6.084795774277217e+17),3.824723538988824e-102);
  near(ratio_power(1e-307,1.0000001e-307,10000000.0),0.36787945903343133);
  near(ratio_power(1.4570384586205125e-308,1.457038778684635e-308,81900000.0),1.5371150825401083e-08);
  near(ratio_power(5e-324,1e-323,3.0),0.125);
}
