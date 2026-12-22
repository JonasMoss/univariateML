#include "test_support.hpp"
#include "cppunivariate/distributions/binom/mle.hpp"
#include "cppunivariate/distributions/binom/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <cmath>
#include <limits>
#include <vector>
namespace dist = cppunivariate::distributions;
#define D_APPROX(x) doctest::Approx(x).epsilon(mltest::kTol)
#define D_APPROX_FD(x) doctest::Approx(x).epsilon(mltest::kFdTol)
namespace {
 std::vector<int> as_ints(const std::vector<double> &v) {
   std::vector<int> out;
   for (double x : v) out.push_back(static_cast<int>(x));
   return out;
 }
 cppunivariate::ispan as_ispan(const std::vector<int> &v) { return {v.data(), v.size()}; }
 }
 TEST_CASE("binom") {
  auto g = mltest::load_distribution_golden("binom");
  auto v = as_ints(g.data);
  // size_or_nan: estimate size when NaN. Wrapper passes NaN by default.
  auto r = cppunivariate::binom_mle(as_ispan(v),
                             std::numeric_limits<double>::quiet_NaN(),
                             mltest::kFitTol, mltest::kFitMaxit);
  CHECK(r.size == doctest::Approx(g.estimates.at("size")).epsilon(mltest::kGolden_binom).scale(0));
  CHECK(r.prob == doctest::Approx(g.estimates.at("prob")).epsilon(mltest::kGolden_binom).scale(0));
  CHECK(r.logLik == doctest::Approx(g.logLik).epsilon(mltest::kGolden_binom).scale(0));
}

TEST_CASE("binom probability boundaries") {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  for (const double size : {nan, 5.0}) {
    const std::vector<int> v{5, 5, 5};
    const auto r = cppunivariate::binom_mle(as_ispan(v), size, mltest::kFitTol, mltest::kFitMaxit);
    REQUIRE(r.status == cppunivariate::BinomStatus::Ok);
    CHECK(r.size == 5.0);
    CHECK(r.prob == 1.0);
    CHECK(r.logLik == 0.0);
  }
  for (const double size : {nan, 0.0, 5.0}) {
    const std::vector<int> v{0, 0, 0};
    const auto r = cppunivariate::binom_mle(as_ispan(v), size, mltest::kFitTol, mltest::kFitMaxit);
    REQUIRE(r.status == cppunivariate::BinomStatus::Ok);
    CHECK(r.size == (std::isnan(size) ? 0.0 : size));
    CHECK(r.prob == 0.0);
    CHECK(r.logLik == 0.0);
  }
}

TEST_CASE("binom dpqr: trivial trial size, CDF endpoints") {
  // Bernoulli(0.5): P(X=0) = P(X=1) = 0.5.
  CHECK(dist::dbinom(0.0, 1.0, 0.5, false) == doctest::Approx(0.5));
  CHECK(dist::dbinom(1.0, 1.0, 0.5, false) == doctest::Approx(0.5));
  // CDF endpoint.
  CHECK(dist::pbinom(10.0, 10.0, 0.3, true, false) == doctest::Approx(1.0));
  // Round-trip.
  const double k = dist::qbinom(0.7, 20.0, 0.4, true, false);
  CHECK(dist::pbinom(k, 20.0, 0.4, true, false) >= 0.7);
}

// Independent high-precision oracle; see quality/truth.py.
// Extreme-tail and quantile references are independent of the C++ backend.
TEST_CASE("binom: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("binom",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dbinom(x, p[0], p[1], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::pbinom(x, p[0], p[1], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qbinom(x, p[0], p[1], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rbinom(rng, p[0], p[1]); });
}

TEST_CASE("binom: free size brackets the integer profile maximum") {
 const double nan=std::numeric_limits<double>::quiet_NaN();
 for (auto x : {std::vector<int>{2,6,6},std::vector<int>{1,2,3,4,5},std::vector<int>{1,3,3,4}}) {
   const auto f=cppunivariate::binom_mle(as_ispan(x),nan,1e-10,100);
   REQUIRE(f.status==cppunivariate::BinomStatus::Ok);
   for(int k=*std::max_element(x.begin(),x.end()); k<=500; ++k)
     CHECK(f.logLik>=cppunivariate::binom_mle(as_ispan(x),k,1e-10,100).logLik-1e-10);
 }
 const std::vector<int> x{2,6,6};
 CHECK(cppunivariate::binom_mle(as_ispan(x),nan,1e-10,100).size==13);
}

TEST_CASE("binom: held probability profiles every integer and endpoint") {
 const double nan=std::numeric_limits<double>::quiet_NaN();
 for(auto x:{std::vector<int>{1,2,2,4},std::vector<int>{0,0},std::vector<int>{3,3}}) {
  const auto f=cppunivariate::binom_mle({x.data(),x.size()},nan,1e-10,100,.4);
  REQUIRE(f.status==cppunivariate::BinomStatus::Ok);CHECK(f.prob==.4);
  for(int k=*std::max_element(x.begin(),x.end());k<100;++k) {
   const auto o=cppunivariate::binom_mle({x.data(),x.size()},k,1e-10,100,.4);
   CHECK(f.logLik>=o.logLik-1e-10);
  }
 }
 const std::vector<int> x{2,2};
 CHECK(cppunivariate::binom_mle({x.data(),x.size()},nan,1e-10,100,1).size==2);
 CHECK(cppunivariate::binom_mle({x.data(),x.size()},nan,1e-10,100,0).status==cppunivariate::BinomStatus::InvalidInput);
}


TEST_CASE("binom: extreme tails and discrete support") {
  // mpmath snippet (parameters converted from the binary64 inputs):
  // from mpmath import *; mp.dps=500
  // n=mpf(9.0); p=mpf(0.5)
  // d=lambda k:binomial(n,k)*p**k*(1-p)**(n-k); S=lambda k:fsum(d(j) for j in range(int(k)+1,int(n)+1))
  // print(log(d(mpf(4.0)))); print(log(S(mpf(4.0))))
  // lo,hi=0,9
  // while hi-lo>1:
  //     k=(lo+hi)//2
  //     if log(S(k))>-10000: lo=k
  //     else: hi=k
  // print(hi)
  CHECK(cppunivariate::distributions::dbinom(4.0, 9.0, 0.5, true) == doctest::Approx(-1.4020427180880297).epsilon(1e-10));
  CHECK(cppunivariate::distributions::pbinom(4.0, 9.0, 0.5, false, true) == doctest::Approx(-0.6931471805599453).epsilon(1e-10));
  CHECK(cppunivariate::distributions::qbinom(-10000, 9.0, 0.5, false, true) == 9.0);
  CHECK(cppunivariate::distributions::dbinom(0.5, 9.0, 0.5, false) == 0);
}

TEST_CASE("binom: exact and rounded half probabilities") {
  // mp.dps=100; print(fsum(binomial(9,k) for k in range(5,10))/2**9)
  // Exactly 0.5, including the upper-tail equality at x=4.
  CHECK(cppunivariate::distributions::qbinom(0.5,9,0.5,false,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-0.6931471805599453,9,0.5,true,true)==4);
}

// TASK-85/87: the free-size search used to hard-fail once its bracket
// reached 1,000,000, regardless of how much of the iteration budget
// (`maxit`) was left. These samples (one 0, v copies of v) push x_bar
// just barely below the population variance -- DeRiggi (1983) still
// guarantees a unique finite maximizer there -- and have a true optimal
// size far past that old cap. See test.R for an independent R-side
// lgamma profile cross-check; here we check self-consistency (status,
// no cap, and the found size beating coarse alternatives) and that the
// iteration budget, not a magnitude, is the only limit.
TEST_CASE("binom: free size has no magnitude cap at very large optimal sizes") {
  for (long long v : {1000LL, 5000LL}) {
    std::vector<int> x;
    x.reserve(static_cast<std::size_t>(v) + 1);
    x.push_back(0);
    for (long long i = 0; i < v; ++i) x.push_back(static_cast<int>(v));
    const auto f = cppunivariate::binom_mle(as_ispan(x), std::numeric_limits<double>::quiet_NaN(), 1e-10, 1000);
    REQUIRE(f.status == cppunivariate::BinomStatus::Ok);
    CHECK(f.size > 1e5);
    // Coarse, far-off alternatives are unambiguously worse (the profile
    // is far too flat near the true optimum itself for an adjacent- or
    // even nearby-integer comparison to be numerically meaningful at
    // this scale; see the report).
    for (double factor : {0.01, 0.1, 0.5, 2.0, 10.0, 100.0}) {
      const double alt_size = std::max<double>(v, std::floor(f.size * factor));
      const auto alt = cppunivariate::binom_mle(as_ispan(x), alt_size, 1e-10, 1000);
      REQUIRE(alt.status == cppunivariate::BinomStatus::Ok);
      CHECK(f.logLik + 1e-6 >= alt.logLik);
    }
    // The pre-TASK-85/87 cap: still dramatically worse once v is large
    // enough that it actually bites.
    if (f.size > 1e6) {
      const auto at_cap = cppunivariate::binom_mle(as_ispan(x), 1e6, 1e-10, 1000);
      REQUIRE(at_cap.status == cppunivariate::BinomStatus::Ok);
      CHECK(f.logLik > at_cap.logLik + 1e-3);
    }
  }
}

TEST_CASE("binom: free size search does not hang at an astronomically large optimum") {
  // v = 1e6 pushes the true optimal size to roughly 3e11: the search
  // must terminate (within a generous but fixed iteration budget -- the
  // bracket doubles, so this is O(log2(size)), never a function of a
  // hardcoded magnitude) and land far above any size the old 1e6 cap
  // could reach.
  const long long v = 1000000LL;
  std::vector<int> x;
  x.reserve(static_cast<std::size_t>(v) + 1);
  x.push_back(0);
  for (long long i = 0; i < v; ++i) x.push_back(static_cast<int>(v));
  const auto f = cppunivariate::binom_mle(as_ispan(x), std::numeric_limits<double>::quiet_NaN(), 1e-10, 1000);
  REQUIRE(f.status == cppunivariate::BinomStatus::Ok);
  CHECK(f.size > 1e8);
  const auto at_cap = cppunivariate::binom_mle(as_ispan(x), 1e6, 1e-10, 1000);
  REQUIRE(at_cap.status == cppunivariate::BinomStatus::Ok);
  CHECK(f.logLik > at_cap.logLik + 1e6);
}

TEST_CASE("binom: free size search budget is iterations, not a magnitude cap") {
  // A tiny iteration budget fails cleanly (IterationFailure, not a
  // wrong answer) rather than silently returning a capped/truncated
  // size; the same sample succeeds once the budget is large enough for
  // its O(log2(size)) requirement, with no change needed to any fixed
  // magnitude.
  const long long v = 5000LL;
  std::vector<int> x;
  x.reserve(static_cast<std::size_t>(v) + 1);
  x.push_back(0);
  for (long long i = 0; i < v; ++i) x.push_back(static_cast<int>(v));
  const auto starved = cppunivariate::binom_mle(as_ispan(x), std::numeric_limits<double>::quiet_NaN(), 1e-10, 2);
  CHECK(starved.status == cppunivariate::BinomStatus::IterationFailure);
  const auto ok = cppunivariate::binom_mle(as_ispan(x), std::numeric_limits<double>::quiet_NaN(), 1e-10, 1000);
  CHECK(ok.status == cppunivariate::BinomStatus::Ok);
}

TEST_CASE("binom attained point sampler ignores zero uniform") {
  // At success probability one the (possibly truncated) law is delta_size.
  struct ZeroRng { double runif(double,double) { return 0; } } rng;
  CHECK(cppunivariate::distributions::rbinom(rng,5,1)==5);
}

TEST_CASE("binom: TASK-132 negative counts never report success") {
  const std::vector<int> data{-1,-2,-3};
  for (double size : {double(NAN),10.0})
    CHECK(cppunivariate::binom_mle(cppunivariate::ispan{data.data(),data.size()},size,1e-8,200).status == cppunivariate::BinomStatus::InvalidInput);
}

TEST_CASE("binom: structured stop payloads") {
  const std::vector<int> x{0,0,6};
  const auto r=cppunivariate::binom_mle({x.data(),x.size()},NAN,1e-8,100);
  REQUIRE(r.status==cppunivariate::BinomStatus::Underdispersed);
  REQUIRE(r.stop_detail.limit_coef.size()==1);
  CHECK(r.stop_detail.limit_coef[0]==2);
  CHECK(r.stop_detail.limit_loglik==doctest::Approx(6*std::log(2.)-6-std::lgamma(7.)));
}

#include "cppunivariate/distributions/binom/dpqr.hpp"
TEST_CASE("binom: quantile search guards and representability") {
  CHECK(mltest::truth_lattice_quantile(cppunivariate::special::binomial_quantile(.5,1e308,.9,true),.5,true,
      [](double x) {return cppunivariate::special::binomial_cdf(x,1e308,.9,true);}));
  // The mean lies between this double and the one below, each more than 1e137
  // standard deviations away, so the median is this one.
  CHECK(cppunivariate::distributions::qbinom(.5,1e308,.9,true,false)==9.0000000000000005e307);
}

TEST_CASE("binom: exact-input density from likelihood seam replay") {
 CHECK(cppunivariate::distributions::dbinom(1000000,1000023.0,0.9999816004231903,true)==doctest::Approx(-3.0226093617274734).epsilon(1e-10));
}

TEST_CASE("binom: held probability large-count logLik uses the accurate density") {
  const std::vector<int> x{1000000,1000001,1000003,1000008,1000011};
  const auto r=cppunivariate::binom_mle({x.data(),x.size()},NAN,1.490116e-8,100,0.5022);
  REQUIRE(r.status==cppunivariate::BinomStatus::Ok);
  double ll=0;
  for(int v:x)ll+=cppunivariate::distributions::dbinom(v,r.size,r.prob,true);
  CHECK(std::abs(r.logLik-ll)<=1e-10*std::max(1.,std::abs(ll)));
  CHECK(r.logLik==doctest::Approx(-37.389678299088466).epsilon(1e-12));
}

// Independent 100/150-digit PMF sum; also exercises double-only intermediates.
TEST_CASE("binom: large-count free-size final likelihood avoids gamma cancellation") {
  const std::vector<int> x{1000000,1000001,1000003,1000008,1000011};
  const auto r=cppunivariate::binom_mle({x.data(),x.size()},NAN,1e-10,1000);
  REQUIRE(r.status==cppunivariate::BinomStatus::Ok);
  CHECK(r.size==1000023);
  CHECK(r.prob==0.9999816004231903);
  CHECK(r.logLik==doctest::Approx(-14.363696715670825).epsilon(1e-12));
}

TEST_CASE("binom: slow reference discrete quantile round trips on every truth point") {
  mltest::discrete_roundtrips("binom",
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::pbinom(x,t[0], t[1],l,g);},
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::qbinom(x,t[0], t[1],l,g);});
}

TEST_CASE("binom: rational jump ties") {
  // Expected indices computed with Fraction in 2026-11-13-qtie-data/exact.py.
  CHECK(cppunivariate::distributions::qbinom(0.75,1.0,0.25,true,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-0.2876820724517809,1.0,0.25,true,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.25,1.0,0.25,false,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-1.3862943611198906,1.0,0.25,false,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.5,1.0,0.5,true,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-0.6931471805599453,1.0,0.5,true,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.5,1.0,0.5,false,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-0.6931471805599453,1.0,0.5,false,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.25,1.0,0.75,true,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-1.3862943611198906,1.0,0.75,true,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.75,1.0,0.75,false,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-0.2876820724517809,1.0,0.75,false,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.5625,2.0,0.25,true,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-0.5753641449035618,2.0,0.25,true,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.4375,2.0,0.25,false,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-0.8266785731844679,2.0,0.25,false,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.9375,2.0,0.25,true,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-0.06453852113757118,2.0,0.25,true,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.0625,2.0,0.25,false,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-2.772588722239781,2.0,0.25,false,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.25,2.0,0.5,true,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-1.3862943611198906,2.0,0.5,true,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.75,2.0,0.5,false,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-0.2876820724517809,2.0,0.5,false,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.75,2.0,0.5,true,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-0.2876820724517809,2.0,0.5,true,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.25,2.0,0.5,false,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-1.3862943611198906,2.0,0.5,false,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.0625,2.0,0.75,true,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-2.772588722239781,2.0,0.75,true,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.9375,2.0,0.75,false,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-0.06453852113757118,2.0,0.75,false,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.4375,2.0,0.75,true,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-0.8266785731844679,2.0,0.75,true,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.5625,2.0,0.75,false,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-0.5753641449035618,2.0,0.75,false,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.1001129150390625,8.0,0.25,true,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-2.301456579614247,8.0,0.25,true,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.8998870849609375,8.0,0.25,false,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-0.10548598468324917,8.0,0.25,false,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.3670806884765625,8.0,0.25,true,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-1.0021735954839865,8.0,0.25,true,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.6329193115234375,8.0,0.25,false,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-0.4574123349101212,8.0,0.25,false,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.6785430908203125,8.0,0.25,true,false)==2);
  CHECK(cppunivariate::distributions::qbinom(-0.38780729277715553,8.0,0.25,true,true)==2);
  CHECK(cppunivariate::distributions::qbinom(0.3214569091796875,8.0,0.25,false,false)==2);
  CHECK(cppunivariate::distributions::qbinom(-1.1348917748326546,8.0,0.25,false,true)==2);
  CHECK(cppunivariate::distributions::qbinom(0.8861846923828125,8.0,0.25,true,false)==3);
  CHECK(cppunivariate::distributions::qbinom(-0.12082989368706583,8.0,0.25,true,true)==3);
  CHECK(cppunivariate::distributions::qbinom(0.1138153076171875,8.0,0.25,false,false)==3);
  CHECK(cppunivariate::distributions::qbinom(-2.173178253003962,8.0,0.25,false,true)==3);
  CHECK(cppunivariate::distributions::qbinom(0.9727020263671875,8.0,0.25,true,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-0.027677485869282956,8.0,0.25,true,true)==4);
  CHECK(cppunivariate::distributions::qbinom(0.0272979736328125,8.0,0.25,false,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-3.600942805450406,8.0,0.25,false,true)==4);
  CHECK(cppunivariate::distributions::qbinom(0.9957733154296875,8.0,0.25,true,false)==5);
  CHECK(cppunivariate::distributions::qbinom(-0.004235642251312865,8.0,0.25,true,true)==5);
  CHECK(cppunivariate::distributions::qbinom(0.0042266845703125,8.0,0.25,false,false)==5);
  CHECK(cppunivariate::distributions::qbinom(-5.466337382771786,8.0,0.25,false,true)==5);
  CHECK(cppunivariate::distributions::qbinom(0.9996185302734375,8.0,0.25,true,false)==6);
  CHECK(cppunivariate::distributions::qbinom(-0.00038154250464765446,8.0,0.25,true,true)==6);
  CHECK(cppunivariate::distributions::qbinom(0.0003814697265625,8.0,0.25,false,false)==6);
  CHECK(cppunivariate::distributions::qbinom(-7.8714790640909245,8.0,0.25,false,true)==6);
  CHECK(cppunivariate::distributions::qbinom(0.9999847412109375,8.0,0.25,true,false)==7);
  CHECK(cppunivariate::distributions::qbinom(-1.5258905479006077e-05,8.0,0.25,true,true)==7);
  CHECK(cppunivariate::distributions::qbinom(1.52587890625e-05,8.0,0.25,false,false)==7);
  CHECK(cppunivariate::distributions::qbinom(-11.090354888959125,8.0,0.25,false,true)==7);
  CHECK(cppunivariate::distributions::qbinom(0.00390625,8.0,0.5,true,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-5.545177444479562,8.0,0.5,true,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.99609375,8.0,0.5,false,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-0.003913899321136329,8.0,0.5,false,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.03515625,8.0,0.5,true,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-3.347952867143343,8.0,0.5,true,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.96484375,8.0,0.5,false,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-0.03578910785158528,8.0,0.5,false,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.14453125,8.0,0.5,true,false)==2);
  CHECK(cppunivariate::distributions::qbinom(-1.934259531835338,8.0,0.5,true,true)==2);
  CHECK(cppunivariate::distributions::qbinom(0.85546875,8.0,0.5,false,false)==2);
  CHECK(cppunivariate::distributions::qbinom(-0.15610571466306167,8.0,0.5,false,true)==2);
  CHECK(cppunivariate::distributions::qbinom(0.36328125,8.0,0.5,true,false)==3);
  CHECK(cppunivariate::distributions::qbinom(-1.0125779513263065,8.0,0.5,true,true)==3);
  CHECK(cppunivariate::distributions::qbinom(0.63671875,8.0,0.5,false,false)==3);
  CHECK(cppunivariate::distributions::qbinom(-0.4514272436728001,8.0,0.5,false,true)==3);
  CHECK(cppunivariate::distributions::qbinom(0.63671875,8.0,0.5,true,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-0.4514272436728001,8.0,0.5,true,true)==4);
  CHECK(cppunivariate::distributions::qbinom(0.36328125,8.0,0.5,false,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-1.0125779513263065,8.0,0.5,false,true)==4);
  CHECK(cppunivariate::distributions::qbinom(0.85546875,8.0,0.5,true,false)==5);
  CHECK(cppunivariate::distributions::qbinom(-0.15610571466306167,8.0,0.5,true,true)==5);
  CHECK(cppunivariate::distributions::qbinom(0.14453125,8.0,0.5,false,false)==5);
  CHECK(cppunivariate::distributions::qbinom(-1.934259531835338,8.0,0.5,false,true)==5);
  CHECK(cppunivariate::distributions::qbinom(0.96484375,8.0,0.5,true,false)==6);
  CHECK(cppunivariate::distributions::qbinom(-0.03578910785158528,8.0,0.5,true,true)==6);
  CHECK(cppunivariate::distributions::qbinom(0.03515625,8.0,0.5,false,false)==6);
  CHECK(cppunivariate::distributions::qbinom(-3.347952867143343,8.0,0.5,false,true)==6);
  CHECK(cppunivariate::distributions::qbinom(0.99609375,8.0,0.5,true,false)==7);
  CHECK(cppunivariate::distributions::qbinom(-0.003913899321136329,8.0,0.5,true,true)==7);
  CHECK(cppunivariate::distributions::qbinom(0.00390625,8.0,0.5,false,false)==7);
  CHECK(cppunivariate::distributions::qbinom(-5.545177444479562,8.0,0.5,false,true)==7);
  CHECK(cppunivariate::distributions::qbinom(1.52587890625e-05,8.0,0.75,true,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-11.090354888959125,8.0,0.75,true,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.9999847412109375,8.0,0.75,false,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-1.5258905479006077e-05,8.0,0.75,false,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.0003814697265625,8.0,0.75,true,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-7.8714790640909245,8.0,0.75,true,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.9996185302734375,8.0,0.75,false,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-0.00038154250464765446,8.0,0.75,false,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.0042266845703125,8.0,0.75,true,false)==2);
  CHECK(cppunivariate::distributions::qbinom(-5.466337382771786,8.0,0.75,true,true)==2);
  CHECK(cppunivariate::distributions::qbinom(0.9957733154296875,8.0,0.75,false,false)==2);
  CHECK(cppunivariate::distributions::qbinom(-0.004235642251312865,8.0,0.75,false,true)==2);
  CHECK(cppunivariate::distributions::qbinom(0.0272979736328125,8.0,0.75,true,false)==3);
  CHECK(cppunivariate::distributions::qbinom(-3.600942805450406,8.0,0.75,true,true)==3);
  CHECK(cppunivariate::distributions::qbinom(0.9727020263671875,8.0,0.75,false,false)==3);
  CHECK(cppunivariate::distributions::qbinom(-0.027677485869282956,8.0,0.75,false,true)==3);
  CHECK(cppunivariate::distributions::qbinom(0.1138153076171875,8.0,0.75,true,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-2.173178253003962,8.0,0.75,true,true)==4);
  CHECK(cppunivariate::distributions::qbinom(0.8861846923828125,8.0,0.75,false,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-0.12082989368706583,8.0,0.75,false,true)==4);
  CHECK(cppunivariate::distributions::qbinom(0.3214569091796875,8.0,0.75,true,false)==5);
  CHECK(cppunivariate::distributions::qbinom(-1.1348917748326546,8.0,0.75,true,true)==5);
  CHECK(cppunivariate::distributions::qbinom(0.6785430908203125,8.0,0.75,false,false)==5);
  CHECK(cppunivariate::distributions::qbinom(-0.38780729277715553,8.0,0.75,false,true)==5);
  CHECK(cppunivariate::distributions::qbinom(0.6329193115234375,8.0,0.75,true,false)==6);
  CHECK(cppunivariate::distributions::qbinom(-0.4574123349101212,8.0,0.75,true,true)==6);
  CHECK(cppunivariate::distributions::qbinom(0.3670806884765625,8.0,0.75,false,false)==6);
  CHECK(cppunivariate::distributions::qbinom(-1.0021735954839865,8.0,0.75,false,true)==6);
  CHECK(cppunivariate::distributions::qbinom(0.8998870849609375,8.0,0.75,true,false)==7);
  CHECK(cppunivariate::distributions::qbinom(-0.10548598468324917,8.0,0.75,true,true)==7);
  CHECK(cppunivariate::distributions::qbinom(0.1001129150390625,8.0,0.75,false,false)==7);
  CHECK(cppunivariate::distributions::qbinom(-2.301456579614247,8.0,0.75,false,true)==7);
  CHECK(cppunivariate::distributions::qbinom(0.010022595757618546,16.0,0.25,true,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-4.602913159228494,16.0,0.25,true,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.9899774042423815,16.0,0.25,false,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-0.01007316011156733,16.0,0.25,false,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.0634764397982508,16.0,0.25,true,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-2.757086468730164,16.0,0.25,true,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.9365235602017492,16.0,0.25,false,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-0.0655805996976802,16.0,0.25,false,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.19711104989983141,16.0,0.25,true,false)==2);
  CHECK(cppunivariate::distributions::qbinom(-1.6239880039908852,16.0,0.25,true,true)==2);
  CHECK(cppunivariate::distributions::qbinom(0.8028889501001686,16.0,0.25,false,false)==2);
  CHECK(cppunivariate::distributions::qbinom(-0.21953886837198094,16.0,0.25,false,true)==2);
  CHECK(cppunivariate::distributions::qbinom(0.4049871100578457,16.0,0.25,true,false)==3);
  CHECK(cppunivariate::distributions::qbinom(-0.903900039399753,16.0,0.25,true,true)==3);
  CHECK(cppunivariate::distributions::qbinom(0.5950128899421543,16.0,0.25,false,false)==3);
  CHECK(cppunivariate::distributions::qbinom(-0.5191722099028367,16.0,0.25,false,true)==3);
  CHECK(cppunivariate::distributions::qbinom(0.6301861752290279,16.0,0.25,true,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-0.461739987016329,16.0,0.25,true,true)==4);
  CHECK(cppunivariate::distributions::qbinom(0.36981382477097213,16.0,0.25,false,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-0.9947555762742104,16.0,0.25,false,true)==4);
  CHECK(cppunivariate::distributions::qbinom(0.8103454273659736,16.0,0.25,true,false)==5);
  CHECK(cppunivariate::distributions::qbinom(-0.21029466868288002,16.0,0.25,true,true)==5);
  CHECK(cppunivariate::distributions::qbinom(0.1896545726340264,16.0,0.25,false,false)==5);
  CHECK(cppunivariate::distributions::qbinom(-1.6625509002281829,16.0,0.25,false,true)==5);
  CHECK(cppunivariate::distributions::qbinom(0.9204427481163293,16.0,0.25,true,false)==6);
  CHECK(cppunivariate::distributions::qbinom(-0.08290047674917624,16.0,0.25,true,true)==6);
  CHECK(cppunivariate::distributions::qbinom(0.07955725188367069,16.0,0.25,false,false)==6);
  CHECK(cppunivariate::distributions::qbinom(-2.531278367024927,16.0,0.25,false,true)==6);
  CHECK(cppunivariate::distributions::qbinom(0.9728700437117368,16.0,0.25,true,false)==7);
  CHECK(cppunivariate::distributions::qbinom(-0.0275047681914843,16.0,0.25,true,true)==7);
  CHECK(cppunivariate::distributions::qbinom(0.0271299562882632,16.0,0.25,false,false)==7);
  CHECK(cppunivariate::distributions::qbinom(-3.607116763508201,16.0,0.25,false,true)==7);
  CHECK(cppunivariate::distributions::qbinom(0.9925302795600146,16.0,0.25,true,false)==8);
  CHECK(cppunivariate::distributions::qbinom(-0.007497758513351829,16.0,0.25,true,true)==8);
  CHECK(cppunivariate::distributions::qbinom(0.0074697204399853945,16.0,0.25,false,false)==8);
  CHECK(cppunivariate::distributions::qbinom(-4.8968977049037985,16.0,0.25,false,true)==8);
  CHECK(cppunivariate::distributions::qbinom(0.998355534626171,16.0,0.25,true,false)==9);
  CHECK(cppunivariate::distributions::qbinom(-0.0016458189912000078,16.0,0.25,true,true)==9);
  CHECK(cppunivariate::distributions::qbinom(0.0016444653738290071,16.0,0.25,false,false)==9);
  CHECK(cppunivariate::distributions::qbinom(-6.4103399483008285,16.0,0.25,false,true)==9);
  CHECK(cppunivariate::distributions::qbinom(0.9997147608082741,16.0,0.25,true,false)==10);
  CHECK(cppunivariate::distributions::qbinom(-0.0002852798801615733,16.0,0.25,true,true)==10);
  CHECK(cppunivariate::distributions::qbinom(0.0002852391917258501,16.0,0.25,false,false)==10);
  CHECK(cppunivariate::distributions::qbinom(-8.162182460471591,16.0,0.25,false,true)==10);
  CHECK(cppunivariate::distributions::qbinom(0.9999618928413838,16.0,0.25,true,false)==11);
  CHECK(cppunivariate::distributions::qbinom(-3.810788471240045e-05,16.0,0.25,true,true)==11);
  CHECK(cppunivariate::distributions::qbinom(3.810715861618519e-05,16.0,0.25,false,false)==11);
  CHECK(cppunivariate::distributions::qbinom(-10.175108403292182,16.0,0.25,false,true)==11);
  CHECK(cppunivariate::distributions::qbinom(0.9999962167348713,16.0,0.25,true,false)==12);
  CHECK(cppunivariate::distributions::qbinom(-3.783272285297295e-06,16.0,0.25,true,true)==12);
  CHECK(cppunivariate::distributions::qbinom(3.7832651287317276e-06,16.0,0.25,false,false)==12);
  CHECK(cppunivariate::distributions::qbinom(-12.484923130515474,16.0,0.25,false,true)==12);
  CHECK(cppunivariate::distributions::qbinom(0.9999997371342033,16.0,0.25,true,false)==13);
  CHECK(cppunivariate::distributions::qbinom(-2.628658312344384e-07,16.0,0.25,true,true)==13);
  CHECK(cppunivariate::distributions::qbinom(2.628657966852188e-07,16.0,0.25,false,false)==13);
  CHECK(cppunivariate::distributions::qbinom(-15.151622213768588,16.0,0.25,false,true)==13);
  CHECK(cppunivariate::distributions::qbinom(0.9999999885912985,16.0,0.25,true,false)==14);
  CHECK(cppunivariate::distributions::qbinom(-1.1408701604118847e-08,16.0,0.25,true,true)==14);
  CHECK(cppunivariate::distributions::qbinom(1.1408701539039612e-08,16.0,0.25,false,false)==14);
  CHECK(cppunivariate::distributions::qbinom(-18.288889479807622,16.0,0.25,false,true)==14);
  CHECK(cppunivariate::distributions::qbinom(0.9999999997671694,16.0,0.25,true,false)==15);
  CHECK(cppunivariate::distributions::qbinom(-2.328306436809747e-10,16.0,0.25,true,true)==15);
  CHECK(cppunivariate::distributions::qbinom(2.3283064365386963e-10,16.0,0.25,false,false)==15);
  CHECK(cppunivariate::distributions::qbinom(-22.18070977791825,16.0,0.25,false,true)==15);
  CHECK(cppunivariate::distributions::qbinom(1.52587890625e-05,16.0,0.5,true,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-11.090354888959125,16.0,0.5,true,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.9999847412109375,16.0,0.5,false,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-1.5258905479006077e-05,16.0,0.5,false,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.0002593994140625,16.0,0.5,true,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-8.25714154490291,16.0,0.5,true,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.9997406005859375,16.0,0.5,false,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-0.0002594330639098009,16.0,0.5,false,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.0020904541015625,16.0,0.5,true,false)==2);
  CHECK(cppunivariate::distributions::qbinom(-6.170373963131,16.0,0.5,true,true)==2);
  CHECK(cppunivariate::distributions::qbinom(0.9979095458984375,16.0,0.5,false,false)==2);
  CHECK(cppunivariate::distributions::qbinom(-0.002092642150613748,16.0,0.5,false,true)==2);
  CHECK(cppunivariate::distributions::qbinom(0.0106353759765625,16.0,0.5,true,false)==3);
  CHECK(cppunivariate::distributions::qbinom(-4.543569478198601,16.0,0.5,true,true)==3);
  CHECK(cppunivariate::distributions::qbinom(0.9893646240234375,16.0,0.5,false,false)==3);
  CHECK(cppunivariate::distributions::qbinom(-0.010692335807096885,16.0,0.5,false,true)==3);
  CHECK(cppunivariate::distributions::qbinom(0.0384063720703125,16.0,0.5,true,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-3.259531893823809,16.0,0.5,true,true)==4);
  CHECK(cppunivariate::distributions::qbinom(0.9615936279296875,16.0,0.5,false,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-0.0391633417521766,16.0,0.5,false,true)==4);
  CHECK(cppunivariate::distributions::qbinom(0.1050567626953125,16.0,0.5,true,false)==5);
  CHECK(cppunivariate::distributions::qbinom(-2.2532544777963697,16.0,0.5,true,true)==5);
  CHECK(cppunivariate::distributions::qbinom(0.8949432373046875,16.0,0.5,false,false)==5);
  CHECK(cppunivariate::distributions::qbinom(-0.1109949847244779,16.0,0.5,false,true)==5);
  CHECK(cppunivariate::distributions::qbinom(0.2272491455078125,16.0,0.5,true,false)==6);
  CHECK(cppunivariate::distributions::qbinom(-1.4817083060732574,16.0,0.5,true,true)==6);
  CHECK(cppunivariate::distributions::qbinom(0.7727508544921875,16.0,0.5,false,false)==6);
  CHECK(cppunivariate::distributions::qbinom(-0.2577985921896266,16.0,0.5,false,true)==6);
  CHECK(cppunivariate::distributions::qbinom(0.4018096923828125,16.0,0.5,true,false)==7);
  CHECK(cppunivariate::distributions::qbinom(-0.9117767044860402,16.0,0.5,true,true)==7);
  CHECK(cppunivariate::distributions::qbinom(0.5981903076171875,16.0,0.5,false,false)==7);
  CHECK(cppunivariate::distributions::qbinom(-0.513846335496644,16.0,0.5,false,true)==7);
  CHECK(cppunivariate::distributions::qbinom(0.5981903076171875,16.0,0.5,true,false)==8);
  CHECK(cppunivariate::distributions::qbinom(-0.513846335496644,16.0,0.5,true,true)==8);
  CHECK(cppunivariate::distributions::qbinom(0.4018096923828125,16.0,0.5,false,false)==8);
  CHECK(cppunivariate::distributions::qbinom(-0.9117767044860402,16.0,0.5,false,true)==8);
  CHECK(cppunivariate::distributions::qbinom(0.7727508544921875,16.0,0.5,true,false)==9);
  CHECK(cppunivariate::distributions::qbinom(-0.2577985921896266,16.0,0.5,true,true)==9);
  CHECK(cppunivariate::distributions::qbinom(0.2272491455078125,16.0,0.5,false,false)==9);
  CHECK(cppunivariate::distributions::qbinom(-1.4817083060732574,16.0,0.5,false,true)==9);
  CHECK(cppunivariate::distributions::qbinom(0.8949432373046875,16.0,0.5,true,false)==10);
  CHECK(cppunivariate::distributions::qbinom(-0.1109949847244779,16.0,0.5,true,true)==10);
  CHECK(cppunivariate::distributions::qbinom(0.1050567626953125,16.0,0.5,false,false)==10);
  CHECK(cppunivariate::distributions::qbinom(-2.2532544777963697,16.0,0.5,false,true)==10);
  CHECK(cppunivariate::distributions::qbinom(0.9615936279296875,16.0,0.5,true,false)==11);
  CHECK(cppunivariate::distributions::qbinom(-0.0391633417521766,16.0,0.5,true,true)==11);
  CHECK(cppunivariate::distributions::qbinom(0.0384063720703125,16.0,0.5,false,false)==11);
  CHECK(cppunivariate::distributions::qbinom(-3.259531893823809,16.0,0.5,false,true)==11);
  CHECK(cppunivariate::distributions::qbinom(0.9893646240234375,16.0,0.5,true,false)==12);
  CHECK(cppunivariate::distributions::qbinom(-0.010692335807096885,16.0,0.5,true,true)==12);
  CHECK(cppunivariate::distributions::qbinom(0.0106353759765625,16.0,0.5,false,false)==12);
  CHECK(cppunivariate::distributions::qbinom(-4.543569478198601,16.0,0.5,false,true)==12);
  CHECK(cppunivariate::distributions::qbinom(0.9979095458984375,16.0,0.5,true,false)==13);
  CHECK(cppunivariate::distributions::qbinom(-0.002092642150613748,16.0,0.5,true,true)==13);
  CHECK(cppunivariate::distributions::qbinom(0.0020904541015625,16.0,0.5,false,false)==13);
  CHECK(cppunivariate::distributions::qbinom(-6.170373963131,16.0,0.5,false,true)==13);
  CHECK(cppunivariate::distributions::qbinom(0.9997406005859375,16.0,0.5,true,false)==14);
  CHECK(cppunivariate::distributions::qbinom(-0.0002594330639098009,16.0,0.5,true,true)==14);
  CHECK(cppunivariate::distributions::qbinom(0.0002593994140625,16.0,0.5,false,false)==14);
  CHECK(cppunivariate::distributions::qbinom(-8.25714154490291,16.0,0.5,false,true)==14);
  CHECK(cppunivariate::distributions::qbinom(0.9999847412109375,16.0,0.5,true,false)==15);
  CHECK(cppunivariate::distributions::qbinom(-1.5258905479006077e-05,16.0,0.5,true,true)==15);
  CHECK(cppunivariate::distributions::qbinom(1.52587890625e-05,16.0,0.5,false,false)==15);
  CHECK(cppunivariate::distributions::qbinom(-11.090354888959125,16.0,0.5,false,true)==15);
  CHECK(cppunivariate::distributions::qbinom(2.3283064365386963e-10,16.0,0.75,true,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-22.18070977791825,16.0,0.75,true,true)==0);
  CHECK(cppunivariate::distributions::qbinom(0.9999999997671694,16.0,0.75,false,false)==0);
  CHECK(cppunivariate::distributions::qbinom(-2.328306436809747e-10,16.0,0.75,false,true)==0);
  CHECK(cppunivariate::distributions::qbinom(1.1408701539039612e-08,16.0,0.75,true,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-18.288889479807622,16.0,0.75,true,true)==1);
  CHECK(cppunivariate::distributions::qbinom(0.9999999885912985,16.0,0.75,false,false)==1);
  CHECK(cppunivariate::distributions::qbinom(-1.1408701604118847e-08,16.0,0.75,false,true)==1);
  CHECK(cppunivariate::distributions::qbinom(2.628657966852188e-07,16.0,0.75,true,false)==2);
  CHECK(cppunivariate::distributions::qbinom(-15.151622213768588,16.0,0.75,true,true)==2);
  CHECK(cppunivariate::distributions::qbinom(0.9999997371342033,16.0,0.75,false,false)==2);
  CHECK(cppunivariate::distributions::qbinom(-2.628658312344384e-07,16.0,0.75,false,true)==2);
  CHECK(cppunivariate::distributions::qbinom(3.7832651287317276e-06,16.0,0.75,true,false)==3);
  CHECK(cppunivariate::distributions::qbinom(-12.484923130515474,16.0,0.75,true,true)==3);
  CHECK(cppunivariate::distributions::qbinom(0.9999962167348713,16.0,0.75,false,false)==3);
  CHECK(cppunivariate::distributions::qbinom(-3.783272285297295e-06,16.0,0.75,false,true)==3);
  CHECK(cppunivariate::distributions::qbinom(3.810715861618519e-05,16.0,0.75,true,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-10.175108403292182,16.0,0.75,true,true)==4);
  CHECK(cppunivariate::distributions::qbinom(0.9999618928413838,16.0,0.75,false,false)==4);
  CHECK(cppunivariate::distributions::qbinom(-3.810788471240045e-05,16.0,0.75,false,true)==4);
  CHECK(cppunivariate::distributions::qbinom(0.0002852391917258501,16.0,0.75,true,false)==5);
  CHECK(cppunivariate::distributions::qbinom(-8.162182460471591,16.0,0.75,true,true)==5);
  CHECK(cppunivariate::distributions::qbinom(0.9997147608082741,16.0,0.75,false,false)==5);
  CHECK(cppunivariate::distributions::qbinom(-0.0002852798801615733,16.0,0.75,false,true)==5);
  CHECK(cppunivariate::distributions::qbinom(0.0016444653738290071,16.0,0.75,true,false)==6);
  CHECK(cppunivariate::distributions::qbinom(-6.4103399483008285,16.0,0.75,true,true)==6);
  CHECK(cppunivariate::distributions::qbinom(0.998355534626171,16.0,0.75,false,false)==6);
  CHECK(cppunivariate::distributions::qbinom(-0.0016458189912000078,16.0,0.75,false,true)==6);
  CHECK(cppunivariate::distributions::qbinom(0.0074697204399853945,16.0,0.75,true,false)==7);
  CHECK(cppunivariate::distributions::qbinom(-4.8968977049037985,16.0,0.75,true,true)==7);
  CHECK(cppunivariate::distributions::qbinom(0.9925302795600146,16.0,0.75,false,false)==7);
  CHECK(cppunivariate::distributions::qbinom(-0.007497758513351829,16.0,0.75,false,true)==7);
  CHECK(cppunivariate::distributions::qbinom(0.0271299562882632,16.0,0.75,true,false)==8);
  CHECK(cppunivariate::distributions::qbinom(-3.607116763508201,16.0,0.75,true,true)==8);
  CHECK(cppunivariate::distributions::qbinom(0.9728700437117368,16.0,0.75,false,false)==8);
  CHECK(cppunivariate::distributions::qbinom(-0.0275047681914843,16.0,0.75,false,true)==8);
  CHECK(cppunivariate::distributions::qbinom(0.07955725188367069,16.0,0.75,true,false)==9);
  CHECK(cppunivariate::distributions::qbinom(-2.531278367024927,16.0,0.75,true,true)==9);
  CHECK(cppunivariate::distributions::qbinom(0.9204427481163293,16.0,0.75,false,false)==9);
  CHECK(cppunivariate::distributions::qbinom(-0.08290047674917624,16.0,0.75,false,true)==9);
  CHECK(cppunivariate::distributions::qbinom(0.1896545726340264,16.0,0.75,true,false)==10);
  CHECK(cppunivariate::distributions::qbinom(-1.6625509002281829,16.0,0.75,true,true)==10);
  CHECK(cppunivariate::distributions::qbinom(0.8103454273659736,16.0,0.75,false,false)==10);
  CHECK(cppunivariate::distributions::qbinom(-0.21029466868288002,16.0,0.75,false,true)==10);
  CHECK(cppunivariate::distributions::qbinom(0.36981382477097213,16.0,0.75,true,false)==11);
  CHECK(cppunivariate::distributions::qbinom(-0.9947555762742104,16.0,0.75,true,true)==11);
  CHECK(cppunivariate::distributions::qbinom(0.6301861752290279,16.0,0.75,false,false)==11);
  CHECK(cppunivariate::distributions::qbinom(-0.461739987016329,16.0,0.75,false,true)==11);
  CHECK(cppunivariate::distributions::qbinom(0.5950128899421543,16.0,0.75,true,false)==12);
  CHECK(cppunivariate::distributions::qbinom(-0.5191722099028367,16.0,0.75,true,true)==12);
  CHECK(cppunivariate::distributions::qbinom(0.4049871100578457,16.0,0.75,false,false)==12);
  CHECK(cppunivariate::distributions::qbinom(-0.903900039399753,16.0,0.75,false,true)==12);
  CHECK(cppunivariate::distributions::qbinom(0.8028889501001686,16.0,0.75,true,false)==13);
  CHECK(cppunivariate::distributions::qbinom(-0.21953886837198094,16.0,0.75,true,true)==13);
  CHECK(cppunivariate::distributions::qbinom(0.19711104989983141,16.0,0.75,false,false)==13);
  CHECK(cppunivariate::distributions::qbinom(-1.6239880039908852,16.0,0.75,false,true)==13);
  CHECK(cppunivariate::distributions::qbinom(0.9365235602017492,16.0,0.75,true,false)==14);
  CHECK(cppunivariate::distributions::qbinom(-0.0655805996976802,16.0,0.75,true,true)==14);
  CHECK(cppunivariate::distributions::qbinom(0.0634764397982508,16.0,0.75,false,false)==14);
  CHECK(cppunivariate::distributions::qbinom(-2.757086468730164,16.0,0.75,false,true)==14);
  CHECK(cppunivariate::distributions::qbinom(0.9899774042423815,16.0,0.75,true,false)==15);
  CHECK(cppunivariate::distributions::qbinom(-0.01007316011156733,16.0,0.75,true,true)==15);
  CHECK(cppunivariate::distributions::qbinom(0.010022595757618546,16.0,0.75,false,false)==15);
  CHECK(cppunivariate::distributions::qbinom(-4.602913159228494,16.0,0.75,false,true)==15);
}

TEST_CASE("binom: inverse sampler retains the unfuzzed backend jump") {
  struct FixedRng {
    double runif(double,double) {return .5*(1+32*std::numeric_limits<double>::epsilon());}
  } rng;
  const double p=.5*(1+32*std::numeric_limits<double>::epsilon());
  CHECK(cppunivariate::distributions::qbinom(p,1,.5,true,false)==0);
  CHECK(cppunivariate::distributions::rbinom(rng,1,.5)==1);
}

#include "cppunivariate/distributions/binom/tbinom_mle.hpp"
TEST_CASE("binomial singleton window exposes nonidentification") {
  const std::vector<int> x{2,2};
  const auto r=cppunivariate::tbinom_design_mle({x.data(),x.size()},1,2,4,NAN,1e-10,200);
  REQUIRE(r.status==cppunivariate::TbinomStatus::Ok);
  CHECK_FALSE(cppunivariate::outcome(r).unique);
  CHECK_FALSE(cppunivariate::outcome(cppunivariate::tbinom_mle({x.data(),x.size()},1,2,4)).unique);
}

#include "cppunivariate/distributions/binom/zmbinom_mle.hpp"
#include "cppunivariate/distributions/binom/zib_mle.hpp"
TEST_CASE("binomial point laws carry hold-sensitive identification") {
  const std::vector<int> z{0,0},o{1,1};const cppunivariate::ispan x{z.data(),z.size()},ones{o.data(),o.size()};
  CHECK_FALSE(cppunivariate::outcome(cppunivariate::binom_mle(x,NAN,1e-10,200)).unique);
  CHECK(cppunivariate::outcome(cppunivariate::binom_mle(x,2,1e-10,200)).unique);
  CHECK_FALSE(cppunivariate::outcome(cppunivariate::binom_mle(x,0,1e-10,200)).unique);
  CHECK_FALSE(cppunivariate::outcome(cppunivariate::zmbinom_mle(x)).unique);
  const auto held=cppunivariate::zmbinom_mle(x,1e-10,200,2,.5);
  REQUIRE(held.status==cppunivariate::ZmbinomStatus::Ok);
  CHECK(cppunivariate::outcome(held).unique);
  CHECK_FALSE(cppunivariate::outcome(cppunivariate::ztbinom_mle(ones,1e-10,200,1)).unique);
  CHECK(cppunivariate::outcome(cppunivariate::ztbinom_mle(ones,1e-10,200,1,.5)).unique);
  CHECK_FALSE(cppunivariate::outcome(cppunivariate::zib_mle(x)).unique);
  const auto inflated=cppunivariate::zib_mle(x,1e-10,200,2,.5);
  REQUIRE(inflated.status==cppunivariate::ZibStatus::Ok);
  CHECK(cppunivariate::outcome(inflated).unique);
}

#include "cppunivariate/distributions/binom/zib_mle.hpp"
TEST_CASE("held binomial point likelihood outside binary64 is a core evaluation failure") {
  const std::vector<int> zeros{0};const cppunivariate::ispan x{zeros.data(),zeros.size()};
  // log P(0) = N log(1-p) < -2e308, below -DBL_MAX. The observation
  // is within support and the held model is proper; this is not invalid data.
  const auto base=cppunivariate::binom_mle(x,1e308,1e-10,200,.9);
  CHECK(cppunivariate::outcome(base).kind==cppunivariate::OutcomeKind::Failure);
  CHECK(cppunivariate::outcome(base).reason==cppunivariate::OutcomeReason::Evaluation);
  const auto inflated=cppunivariate::zib_mle(x,1e-10,200,1e308,.9,0);
  CHECK(cppunivariate::outcome(inflated).kind==cppunivariate::OutcomeKind::Failure);
  CHECK(cppunivariate::outcome(inflated).reason==cppunivariate::OutcomeReason::Evaluation);
  CHECK(inflated.stop_detail.loglik_upper==INFINITY);
}

#include "cppunivariate/distributions/binom/held_window.hpp"
TEST_CASE("held binomial windows retain proper atoms and report numerical range failures") {
  const std::vector<int> zeros{0};const cppunivariate::ispan x{zeros.data(),zeros.size()};
  const auto point=cppunivariate::held_binom_window_mle(x,0,.5,0,0);
  CHECK(cppunivariate::outcome(point).kind==cppunivariate::OutcomeKind::Estimate);
  CHECK(point.logLik==0);
  const auto range=cppunivariate::held_binom_window_mle(x,1e308,.9,0,INFINITY);
  CHECK(cppunivariate::outcome(range).kind==cppunivariate::OutcomeKind::Failure);
  CHECK(cppunivariate::outcome(range).reason==cppunivariate::OutcomeReason::Evaluation);
}

// TASK-214.27: mean = variance = 158/3 exactly (n S + S^2 = n Q), so the
// Poisson limit is the answer; the binary64 ratio x_bar/var_pop is
// 1.0000000000000002 and used to send the sample to the finite-size search.
TEST_CASE("binom: an exact mean-variance tie is the Poisson limit") {
  const std::vector<int> x{68,56,51,51,44,43,49,59,53};
  const auto r=cppunivariate::binom_mle(as_ispan(x),std::numeric_limits<double>::quiet_NaN(),1e-10,100);
  CHECK(r.status==cppunivariate::BinomStatus::Underdispersed);
  const auto o=cppunivariate::outcome(r);
  CHECK(o.kind==cppunivariate::OutcomeKind::Limit);
  CHECK(o.certified);
}

// delta = n S + S^2 - n Q is an integer; at |delta| = 1 for large counts the binary64
// ratio is wrong in both directions. Shifting a tie by t adds n^2 t to delta.
TEST_CASE("binom: the Poisson limit is decided on the exact integer comparison") {
  const std::vector<int> tie{68,56,51,51,44,43,49,59,53};
  for(int t:{0,1,1000,100000000}) {
    std::vector<int> x(tie);
    for(int &v:x) v+=t;
    const auto r=cppunivariate::binom_mle(as_ispan(x),std::numeric_limits<double>::quiet_NaN(),1e-10,100);
    // delta = 81 t > 0 for t > 0: a finite maximum exists (possibly at an enormous size).
    if(t==0) CHECK(r.status==cppunivariate::BinomStatus::Underdispersed);
    else CHECK(r.status!=cppunivariate::BinomStatus::Underdispersed);
  }
  const std::vector<int> two{0,2}; // mean 1 = population variance 1
  CHECK(cppunivariate::binom_mle(as_ispan(two),std::numeric_limits<double>::quiet_NaN(),1e-10,100).status==cppunivariate::BinomStatus::Underdispersed);
}

TEST_CASE("large-count tbinom free window keeps its better Poisson face") {
  const std::vector<int> x{1000000,1000001,1000003,1000008,1000011};
  const cppunivariate::ispan sample{x.data(),x.size()};
  const auto free=cppunivariate::tbinom_design_mle(sample,NAN,NAN,NAN,NAN,1e-10,512);
  REQUIRE(free.status==cppunivariate::TbinomStatus::TpoisLimit);
  CHECK(cppunivariate::outcome(free).certified);
  CHECK(free.stop_detail.limit_model==cppunivariate::StopModel::Tpois);
  CHECK(std::abs(free.stop_detail.limit_loglik+12.2534307)<1e-6);
  const auto held=cppunivariate::tbinom_design_mle(sample,0,NAN,NAN,NAN,1e-10,512);
  REQUIRE(held.status==cppunivariate::TbinomStatus::Ok);
  CHECK(held.logLik<=free.stop_detail.limit_loglik);
}

TEST_CASE("zib: an invalid finite-size witness preserves the unresolved comparison") {
  const auto check_invalid_witness = [](double size, double ll) {
    cppunivariate::ZibResult result{size, .1, .25, ll, 0, cppunivariate::ZibStatus::ZipLimit};
    result.stop_detail = cppunivariate::discrete_face(cppunivariate::StopModel::Zip, {2., .25}, -10.);
    cppunivariate::binomial_certificate_detail::witness(
        result.stop_detail, {result.size, result.prob, result.pi}, result.logLik, false, true);
    CHECK(result.stop_detail.comparison_tie);
    CHECK(result.stop_detail.candidates.size() == 1);
    const auto out = cppunivariate::outcome(result);
    CHECK(out.kind == cppunivariate::OutcomeKind::Failure);
    CHECK(out.reason == cppunivariate::OutcomeReason::Unresolved);
    CHECK_FALSE(out.certified);

    result.stop_detail.comparison_tie = false;
    const auto missing_bound = cppunivariate::outcome(result);
    CHECK(missing_bound.kind == cppunivariate::OutcomeKind::Failure);
    CHECK(missing_bound.reason == cppunivariate::OutcomeReason::Unresolved);
  };
  check_invalid_witness(42, -INFINITY);
  check_invalid_witness(INFINITY, -11.);

  const std::vector<int> x{1, 8};
  const auto certified = cppunivariate::zib_mle(as_ispan(x));
  const auto certified_out = cppunivariate::outcome(certified);
  REQUIRE(certified_out.kind == cppunivariate::OutcomeKind::Limit);
  CHECK(certified_out.reason == cppunivariate::OutcomeReason::None);
  CHECK(certified_out.certified);
  CHECK(certified.stop_detail.limit_coef[0] == doctest::Approx(4.5).epsilon(mltest::kFitReferenceTol).scale(0));
  CHECK(certified.stop_detail.limit_coef[1] == 0);
  CHECK(std::isfinite(certified.stop_detail.loglik_upper));
}

TEST_CASE("binom: zero atoms and exact constant-sample size ties") {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const std::vector<int> zero(4,0), one(4,1), five(4,5);
  const auto check = [](const cppunivariate::BinomResult& result, int x,
                        const std::vector<double>& second) {
    const auto o = cppunivariate::outcome(result);
    CHECK(o.kind == cppunivariate::OutcomeKind::Estimate);
    CHECK(o.certified);
    CHECK_FALSE(o.unique);
    const auto& set = result.maximizers;
    REQUIRE(set.size > 0);
    const cppunivariate::Coordinates first{{result.size, result.prob}}, rival{{second[0], second[1]}};
    const auto contains = [&](const cppunivariate::Coordinates& value) {
      for (std::size_t i = 0; i < set.size; ++i) {
        const auto& piece = set.pieces[i].value;
        if (const auto* box = std::get_if<cppunivariate::Box>(&piece)) {
          if (cppunivariate::contains(*box, value, set.dimension)) return true;
        } else if (const auto* points = std::get_if<cppunivariate::Points>(&piece)) {
          for (std::size_t j = 0; j < points->size; ++j)
            if (points->values[j].estimate.values == value.values) return true;
        }
      }
      return false;
    };
    CHECK(contains(first));
    CHECK(contains(rival));
    CHECK(first.values != rival.values);
    for (const auto& row : {first, rival})
      CHECK(4*dist::dbinom(x,row.values[0],row.values[1],true) == doctest::Approx(result.logLik));
  };
  check(cppunivariate::binom_mle(as_ispan(zero),nan),0,{1,0});
  check(cppunivariate::binom_mle(as_ispan(zero),0),0,{0,1});
  check(cppunivariate::binom_mle(as_ispan(zero),nan,1e-10,100,0),0,{1,0});
  check(cppunivariate::binom_mle(as_ispan(one),nan,1e-10,100,.5),1,{2,.5});
  for (const auto& result : {
      cppunivariate::binom_mle(as_ispan(zero),12),
      cppunivariate::binom_mle(as_ispan(zero),nan,1e-10,100,.5),
      cppunivariate::binom_mle(as_ispan(five),nan),
      cppunivariate::binom_mle(as_ispan(one),nan,1e-10,100,std::nextafter(.5,1.))}) {
    const auto o = cppunivariate::outcome(result);
    CHECK(o.kind == cppunivariate::OutcomeKind::Estimate);
    CHECK(o.certified);
    CHECK(o.unique);
    CHECK(result.stop_detail.candidates.empty());
  }
}

TEST_CASE("binom: held probability checks both neighbors by exact ratios") {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const auto check_pair = [&](const std::vector<int>& x, double p, double lower, double ll) {
    const auto result = cppunivariate::binom_mle(as_ispan(x), nan, 1e-10, 100, p);
    const auto o = cppunivariate::outcome(result);
    REQUIRE(result.status == cppunivariate::BinomStatus::Ok);
    CHECK(o.certified);
    CHECK(o.uniqueness_known);
    CHECK_FALSE(o.unique);
    CHECK(result.size == lower);
    CHECK(result.prob == p);
    REQUIRE(result.maximizers.size == 1);
    const auto* pair = std::get_if<cppunivariate::Points>(&result.maximizers.pieces[0].value);
    REQUIRE(pair != nullptr);
    REQUIRE(pair->size == 2);
    for (std::size_t i = 0; i < pair->size; ++i) {
      CHECK(pair->values[i].estimate.values[0] == lower + i);
      CHECK(pair->values[i].estimate.values[1] == p);
      double value = 0;
      for (int v : x) value += dist::dbinom(v, lower + i, p, true);
      CHECK(value == doctest::Approx(ll).epsilon(1e-13));
    }
    CHECK(result.logLik == doctest::Approx(ll).epsilon(1e-13));
  };
  // Exact masses, mpmath 100 dps. Digits shown at the two tied sizes.
  check_pair({0, 6}, .5, 7, -7.758150378783921026735896956971292);
  check_pair({0, 0, 7}, .5, 7, -14.556090791758851497761874550621708);
  check_pair({0, 7}, .25, 15, -7.551241074199968625436606011670816);
  check_pair({1, 1, 1, 1}, .5, 1, -2.772588722239781237668928485832706);
  std::vector<int> repeated;
  for (int i = 0; i < 64; ++i) {
    repeated.push_back(0);
    repeated.push_back(6);
  }
  check_pair(repeated, .5, 7, 64 * -7.758150378783921026735896956971292);
  const auto unresolved = cppunivariate::binom_mle(as_ispan(repeated), nan, 1e-10, 5, .5);
  const auto pending = cppunivariate::outcome(unresolved);
  REQUIRE(unresolved.status == cppunivariate::BinomStatus::Ok);
  CHECK_FALSE(pending.certified);
  CHECK_FALSE(pending.uniqueness_known);
  CHECK((unresolved.size == 7 || unresolved.size == 8));

  const auto check_single = [&](const std::vector<int>& x, double p, double size, double ll) {
    const auto result = cppunivariate::binom_mle(as_ispan(x), nan, 1e-10, 100, p);
    const auto o = cppunivariate::outcome(result);
    REQUIRE(result.status == cppunivariate::BinomStatus::Ok);
    CHECK(o.certified);
    CHECK(o.uniqueness_known);
    CHECK(o.unique);
    CHECK(result.size == size);
    CHECK(result.prob == p);
    CHECK(result.maximizers.size == 0);
    CHECK(result.logLik == doctest::Approx(ll).epsilon(1e-13));
  };
  // Winners from exact binary64 rational holds, mpmath 100 dps.
  check_single({0, 6}, std::nextafter(.5, 0.), 8, -7.758150378783920582646687106908775);
  check_single({0, 6}, std::nextafter(.5, 1.), 7, -7.758150378783921470825106807034254);
  check_single({0, 1, 6}, 1. / 3., 9, -9.171546806660522314667972576844090);
}

TEST_CASE("positive binomial moment escape needs no finite size scan") {
  const std::vector<int> values{1, 1, 1, 6};
  const cppunivariate::ispan x{values.data(), values.size()};
  const auto face = cppunivariate::ztpois_mle(x);
  REQUIRE(face.status == cppunivariate::ZtpoisStatus::Ok);
  REQUIRE(cppunivariate::binomial_certificate_detail::positive_poisson_moment_sign(x) == 1);

  const auto zero = cppunivariate::ztbinom_mle(x);
  REQUIRE(zero.status == cppunivariate::ZtbinomStatus::PoissonLimit);
  CHECK(cppunivariate::outcome(zero).certified);
  CHECK(zero.iterations == face.iterations);
  CHECK(zero.stop_detail.limit_coef == std::vector<double>{face.lambda});
  CHECK(zero.stop_detail.limit_loglik == face.logLik);
  REQUIRE(zero.stop_detail.candidates.size() == 2);
  CHECK(zero.stop_detail.candidates.front().model == cppunivariate::StopModel::Ztpois);
  CHECK(zero.stop_detail.candidates.back().coef.front() == 6);

  const auto window = cppunivariate::tbinom_design_mle(x, 0.5, INFINITY, NAN);
  REQUIRE(window.status == cppunivariate::TbinomStatus::TpoisLimit);
  CHECK(cppunivariate::outcome(window).certified);
  CHECK(window.stop_detail.limit_coef == std::vector<double>{face.lambda, .5, INFINITY});
  CHECK(window.stop_detail.limit_loglik == face.logLik);
  REQUIRE(window.stop_detail.candidates.size() == 1);
}

TEST_CASE("lower-only binomial small-rate adjacent steps certify a unique size") {
  const std::vector<int> values{1, 1, 1, 1, 1, 1, 2, 2, 2, 3};
  const cppunivariate::ispan x{values.data(), values.size()};
  REQUIRE(cppunivariate::binomial_certificate_detail::positive_poisson_moment_sign(x) == -1);
  const auto zero = cppunivariate::ztbinom_mle(x);
  REQUIRE(zero.status == cppunivariate::ZtbinomStatus::Ok);
  CHECK(cppunivariate::outcome(zero).unique);
  CHECK(cppunivariate::outcome(zero).certified);
  CHECK(zero.size == 3);

  std::vector<int> shifted(28, 2);
  shifted.insert(shifted.end(), {3, 3, 3, 3, 3, 3, 4});
  const cppunivariate::ispan y{shifted.data(), shifted.size()};
  const auto window = cppunivariate::tbinom_design_mle(y, 1, INFINITY, NAN);
  REQUIRE(window.status == cppunivariate::TbinomStatus::Ok);
  CHECK(cppunivariate::outcome(window).unique);
  CHECK(cppunivariate::outcome(window).certified);
  CHECK(window.size == 6);
}

TEST_CASE("adjacent-count binomial window reports all mean-matched integer sizes") {
  const std::vector<int> x{1,1,2};
  for (const auto& cuts : std::vector<std::pair<double,double>>{{NAN,2},{0,NAN},{NAN,NAN}}) {
    const auto r = cppunivariate::tbinom_design_mle(as_ispan(x),cuts.first,cuts.second,NAN);
    REQUIRE(r.status == cppunivariate::TbinomStatus::Ok);
    CHECK(cppunivariate::outcome(r).certified);
    CHECK_FALSE(cppunivariate::outcome(r).unique);
    const auto set = cppunivariate::tbinom_adjacent_maximizers(r,false);
    REQUIRE(set.size == 1);
    for (double size : {2.,3.,17.,1000.}) CHECK((set.contains({{size,1/size}})));
    CHECK_FALSE(set.contains({{1.,1.}}));
    CHECK_FALSE(set.contains({{2.5,.4}}));
    CHECK_FALSE(set.contains({{3.,.5}}));
  }
}

TEST_CASE("binom: finite profile scan certifies ordinary joint fits") {
  const auto golden = mltest::load_distribution_golden("binom");
  for (const auto& x : {as_ints(golden.data), std::vector<int>{2,6,6},
                       std::vector<int>{1,2,3,4,5}, std::vector<int>{1,3,3,4},
                       std::vector<int>{1,4,4,4}}) {
    const auto fit = cppunivariate::binom_mle(as_ispan(x), NAN);
    REQUIRE(fit.status == cppunivariate::BinomStatus::Ok);
    CHECK(cppunivariate::outcome(fit).certified);
    CHECK(fit.singleton_proved);
  }
}

TEST_CASE("binom: the finite scan keeps looking after it finds a better size") {
  const std::vector<int> values{2,6}, counts{1,2};
  // Start above the Poisson height at size 30, away from the actual maximum.
  const auto scan = cppunivariate::binom_detail::scan_profile(
      as_ispan(values), as_ispan(counts), 3, 14, 30, cppunivariate::certificate_budget(100));
  REQUIRE(scan.complete);
  CHECK(scan.size == 13);
  CHECK(scan.ties.size == 0);
}

TEST_CASE("binom: a starved certificate retains the bisection estimate") {
  // One zero and 178 copies of 100 needs no search iterations, and at
  // iterlim=1 both certificates run out of work (TASK-599).
  std::vector<int> x(179, 100);
  x[0] = 0;
  const auto starved = cppunivariate::binom_mle(as_ispan(x), NAN, 1e-10, 1);
  const auto full = cppunivariate::binom_mle(as_ispan(x), NAN);
  REQUIRE(starved.status == cppunivariate::BinomStatus::Ok);
  REQUIRE(full.status == cppunivariate::BinomStatus::Ok);
  CHECK(starved.size == 100);
  CHECK(starved.size == full.size);
  CHECK(starved.prob == full.prob);
  CHECK(starved.logLik == full.logLik);
  CHECK_FALSE(cppunivariate::outcome(starved).certified);
  CHECK_FALSE(cppunivariate::outcome(starved).uniqueness_known);
  CHECK_FALSE(starved.singleton_proved);
  CHECK(cppunivariate::outcome(full).certified);
  CHECK(full.singleton_proved);
  // The former starved fixture, one zero and twenty 20s, now certifies at iterlim=11.
  std::vector<int> y(21, 20);
  y[0] = 0;
  const auto small = cppunivariate::binom_mle(as_ispan(y), NAN, 1e-10, 11);
  REQUIRE(small.status == cppunivariate::BinomStatus::Ok);
  CHECK(small.size == 136);
  CHECK(cppunivariate::outcome(small).certified);
  CHECK(small.singleton_proved);
}

TEST_CASE("binom: large joint sizes retain a flagged search candidate") {
  // The Taylor certificate proves 8334166 in both builds; the double-only
  // search alone proposed 8333985 (2026-11-29-binom-fastcert-report.md).
  std::vector<int> x(5001, 5000);
  x[0] = 0;
  const auto fit = cppunivariate::binom_mle(as_ispan(x), NAN);
  REQUIRE(fit.status == cppunivariate::BinomStatus::Ok);
  CHECK(fit.size == 8334166);
  CHECK(fit.prob == (25000000.0 / 5001) / 8334166);
  const auto claim = cppunivariate::outcome(fit);
  CHECK(claim.certified);
  CHECK(claim.uniqueness_known);
  CHECK(claim.unique);
  CHECK(fit.singleton_proved);
}

TEST_CASE("binom: a second profile peak beyond the first nonpositive increment") {
  // One zero and 177 copies of 100 (TASK-589): the size profile has strict local
  // maxima at 100 and 103 and the unique global size is 103 (exact rational
  // comparison: l(103) - l(100) = 0.6197673...). The first increment at size 100
  // is negative, so a search that stops there returns the wrong size.
  std::vector<int> x(178, 100);
  x[0] = 0;
  const auto fit = cppunivariate::binom_mle(as_ispan(x), NAN);
  REQUIRE(fit.status == cppunivariate::BinomStatus::Ok);
  CHECK(fit.size == 103);
  CHECK(cppunivariate::outcome(fit).certified);
  CHECK(fit.singleton_proved);
  // With one more copy of 100 the endpoint 100 beats the interior peak at 102.
  std::vector<int> y(179, 100);
  y[0] = 0;
  const auto endpoint = cppunivariate::binom_mle(as_ispan(y), NAN);
  REQUIRE(endpoint.status == cppunivariate::BinomStatus::Ok);
  CHECK(endpoint.size == 100);
  CHECK(cppunivariate::outcome(endpoint).certified);
  CHECK(endpoint.singleton_proved);
}

TEST_CASE("binom: full truncation and held zero inflation inherit the joint certificate") {
  const auto check = [](const std::vector<int>& x, int maxit, double size, bool certified) {
    const auto base = cppunivariate::binom_mle(as_ispan(x), NAN, 1e-10, maxit);
    REQUIRE(base.status == cppunivariate::BinomStatus::Ok);
    REQUIRE(base.certified == certified);
    REQUIRE(base.size == size);
    const auto window = cppunivariate::tbinom_design_mle(
        as_ispan(x), -0.5, INFINITY, NAN, NAN, 1e-10, maxit);
    const auto inflated = cppunivariate::zib_mle(as_ispan(x), 1e-10, maxit, NAN, NAN, 0);
    REQUIRE(window.status == cppunivariate::TbinomStatus::Ok);
    REQUIRE(inflated.status == cppunivariate::ZibStatus::Ok);
    CHECK(window.size == size);
    CHECK(window.prob == base.prob);
    CHECK(window.logLik == base.logLik);
    CHECK(inflated.size == size);
    CHECK(inflated.prob == base.prob);
    CHECK(inflated.pi == 0);
    CHECK(inflated.logLik == doctest::Approx(base.logLik).epsilon(1e-12));
    for (const auto claim : {cppunivariate::outcome(window), cppunivariate::outcome(inflated)}) {
      CHECK(claim.kind == cppunivariate::OutcomeKind::Estimate);
      CHECK(claim.certified == certified);
      CHECK(claim.uniqueness_known == certified);
      CHECK(claim.unique == certified);
    }
  };
  std::vector<int> starved(179, 100);
  starved[0] = 0;
  check(starved, 1, 100, false);

  std::vector<int> two_peaks(178, 100);
  two_peaks[0] = 0;
  check(two_peaks, 100, 103, true);

  std::vector<int> small(21, 20);
  small[0] = 0;
  check(small, 11, 136, true);
}

TEST_CASE("zib: the no-zero reduction preserves the binomial singleton with an inflation shift") {
  const std::vector<int> x{2,6,6};
  const auto base = cppunivariate::binom_mle(as_ispan(x), NAN);
  for (const double held_pi : {double(NAN), 0.25}) {
    const auto fit = cppunivariate::zib_mle(as_ispan(x), 1e-10, 100, NAN, NAN, held_pi);
    REQUIRE(fit.status == cppunivariate::ZibStatus::Ok);
    const double pi = std::isnan(held_pi) ? 0 : held_pi;
    CHECK(fit.size == base.size);
    CHECK(fit.prob == base.prob);
    CHECK(fit.pi == pi);
    CHECK(fit.logLik == doctest::Approx(base.logLik + x.size() * std::log1p(-pi)));
    const auto claim = cppunivariate::outcome(fit);
    CHECK(claim.certified);
    CHECK(claim.uniqueness_known);
    CHECK(claim.unique);
  }
}

TEST_CASE("binomial delegate maps preserve co-winner points and their enclosures") {
  cppunivariate::MaximizerSet base;
  base.dimension = 2;
  const std::array<cppunivariate::Point, 2> points{{
      {{{3., .5}}, {}},
      {{{4., .375}}, cppunivariate::Enclosure{{{4., .374}}, {{4., .376}}}}
  }};
  REQUIRE(base.add_points({points.data(), points.size()}) == cppunivariate::MaxsetStatus::Ok);
  auto window = cppunivariate::tbinom_detail::full_window_maximizers(base);
  auto inflated = cppunivariate::zib_fit_detail::binomial_maximizers(base, .25);
  REQUIRE(window.seal() == cppunivariate::MaxsetStatus::Ok);
  REQUIRE(inflated.seal() == cppunivariate::MaxsetStatus::Ok);
  CHECK(window.dimension == 2);
  CHECK(inflated.dimension == 3);
  CHECK(window.contains({{.5, 3.}}));
  CHECK(window.contains({{.374, 4.}}));
  CHECK_FALSE(window.contains({{.374, 3.}}));
  CHECK_FALSE(window.contains({{.377, 4.}}));
  CHECK(inflated.contains({{3., .5, .25}}));
  CHECK(inflated.contains({{4., .374, .25}}));
  CHECK_FALSE(inflated.contains({{4., .374, 0.}}));
}

TEST_CASE("zib: held zero inflation inherits the base all-zero maximizing set") {
  const std::vector<int> x{0, 0};
  const auto fit = cppunivariate::zib_mle(as_ispan(x), 1e-10, 100, NAN, NAN, 0);
  REQUIRE(fit.status == cppunivariate::ZibStatus::Ok);
  const auto claim = cppunivariate::outcome(fit);
  CHECK(claim.certified);
  CHECK(claim.uniqueness_known);
  CHECK_FALSE(claim.unique);
  CHECK(fit.maximizers.contains({{0., .5, 0.}}));
  CHECK(fit.maximizers.contains({{8., 0., 0.}}));
  CHECK_FALSE(fit.maximizers.contains({{8., 0., 1.}}));
}

namespace {
cppunivariate::binom_detail::TaylorScan taylor_run(std::vector<int> values, std::vector<int> counts,
                                                   std::uint64_t hint, std::int64_t budget =
                                                       cppunivariate::certificate_budget(100)) {
  std::uint64_t n = 0, sum = 0;
  for (std::size_t i = 0; i < values.size(); ++i) {
    n += static_cast<std::uint64_t>(counts[i]);
    sum += static_cast<std::uint64_t>(values[i]) * static_cast<std::uint64_t>(counts[i]);
  }
  return cppunivariate::binom_detail::taylor_certificate(as_ispan(values), as_ispan(counts), n,
                                                         sum, hint, budget);
}
}  // namespace

TEST_CASE("binom: the Taylor certificate closes joint sizes above a million") {
  // TASK-597. Each size is confirmed at 80 digits by an argument independent of
  // the certificate (2026-11-29-binom-fastcert-data/verify_large.py): a one-zero
  // gate, or m <= mean + 1 with a positive endpoint increment, plus the signs of
  // the two increments at the crossing. The hint m forces a full bisection.
  const struct { std::vector<int> values, counts; std::uint64_t size; } cases[] = {
      {{1000000, 1000001, 1000003, 1000008, 1000011}, {1, 1, 1, 1, 1}, 1000023},
      {{0, 1000}, {1, 1000}, 333500},
      {{0, 5000}, {1, 5000}, 8334166},
      {{0, 1000000}, {1, 1000000}, 333333500000ULL},
  };
  for (const auto& c : cases) {
    const auto scan = taylor_run(c.values, c.counts, static_cast<std::uint64_t>(c.values.back()));
    CHECK(scan.complete);
    CHECK(scan.size == c.size);
    CHECK(scan.used <= cppunivariate::certificate_budget(100));
  }
}

TEST_CASE("binom: the Taylor certificate on the peak witnesses and a wrong hint") {
  // One zero and 177 copies of 100: the search stops at 100, the global size is 103.
  const auto w177 = taylor_run({0, 100}, {1, 177}, 100);
  REQUIRE(w177.complete);
  CHECK(w177.size == 103);
  CHECK(w177.heights == 2);
  const auto w178 = taylor_run({0, 100}, {1, 178}, 100);
  REQUIRE(w178.complete);
  CHECK(w178.size == 100);
  CHECK(w178.heights == 2);
  // Two strict interior peaks at 2001 and 2003.
  const auto interior = taylor_run({0, 1999, 2000}, {1, 3766, 150}, 2001);
  REQUIRE(interior.complete);
  CHECK(interior.size == 2003);
  CHECK(interior.heights == 2);
  // A hint far from the maximum only costs bisection steps.
  const auto repaired = taylor_run({2, 6}, {1, 2}, 30);
  REQUIRE(repaired.complete);
  CHECK(repaired.size == 13);
  // A starved ledger declines instead of guessing.
  CHECK_FALSE(taylor_run({2, 6}, {1, 2}, 13, 40).complete);
  CHECK_FALSE(taylor_run({0, 100}, {1, 177}, 100, 120).complete);
}

TEST_CASE("binom: the Taylor certificate agrees with the finite scan on ordinary fits") {
  const auto golden = mltest::load_distribution_golden("binom");
  for (const auto& x : {as_ints(golden.data), std::vector<int>{2,6,6},
                       std::vector<int>{1,2,3,4,5}, std::vector<int>{1,3,3,4},
                       std::vector<int>{1,4,4,4}, std::vector<int>{0,20,20,20,20,20,20,20,
                       20,20,20,20,20,20,20,20,20,20,20,20,20}}) {
    const auto fit = cppunivariate::binom_mle(as_ispan(x), NAN);
    REQUIRE(fit.status == cppunivariate::BinomStatus::Ok);
    REQUIRE(fit.certified);
    std::map<int, int> histogram;
    for (int v : x) ++histogram[v];
    std::vector<int> values, counts;
    for (const auto& kv : histogram) {
      values.push_back(kv.first);
      counts.push_back(kv.second);
    }
    const auto scan = taylor_run(values, counts, static_cast<std::uint64_t>(fit.size));
    REQUIRE(scan.complete);
    CHECK(static_cast<double>(scan.size) == fit.size);
  }
}

TEST_CASE("binom: model enclosures inflate the rounded coefficient-error sums") {
  // TASK-598 review reproducer: unit top coefficient, all other radii 3 eps/8
  // and zero centres at v = 1. Each radius rounds away when added to 1 in
  // Horner order, so the exact upper value 1 + 64 * (3 eps/8) must come from
  // the degree-dependent inflation of the error sum.
  using Real = cppunivariate::ExtendedReal;
  constexpr int degree = 64;
  constexpr Real eps = std::numeric_limits<Real>::epsilon();
  std::array<Real, degree + 1> c{}, e{};
  e.fill(eps * Real(0.375));
  e[degree] = 1;
  const auto box = cppunivariate::binom_detail::enclose_model(c, e, degree, 1, 1, 0, 0);
  CHECK(Real(1) + degree * e[0] <= box.value.upper());
  CHECK(-(Real(1) + degree * e[0]) >= box.value.lower());
}

TEST_CASE("binom: the integer near grid keeps the model count within its bound") {
  // At most max(1, ceil(log2(2m+4)) - 4) model builds, including the far
  // model. The first histogram (m = 2^30 - 23, m < mean + 1 < m + 1) took 28
  // models on the former rounded grid in the double-only build.
  const auto bound = [](std::uint64_t m) {
    int bits = 0;
    while ((std::uint64_t{1} << bits) < 2 * m + 4) ++bits;
    return std::max<std::int64_t>(1, bits - 4);
  };
  const int m = (1 << 30) - 23;
  const auto grid = taylor_run({m - 1, m}, {15, (1 << 23) - 15}, static_cast<std::uint64_t>(m));
  REQUIRE(grid.complete);
  CHECK(grid.size == static_cast<std::uint64_t>(m));
  CHECK(grid.models <= bound(static_cast<std::uint64_t>(m)));
  const struct { std::vector<int> values, counts; } cases[] = {
      {{8, 10, 12}, {1, 2, 1}}, {{0, 100}, {1, 177}}, {{0, 1999, 2000}, {1, 3766, 150}},
      {{0, 5000}, {1, 5000}}, {{0, 1000000}, {1, 1000000}},
      {{1000000, 1000001, 1000003, 1000008, 1000011}, {1, 1, 1, 1, 1}}};
  for (const auto& c : cases) {
    const auto scan = taylor_run(c.values, c.counts, static_cast<std::uint64_t>(c.values.back()));
    CHECK(scan.complete);
    CHECK(scan.models <= bound(static_cast<std::uint64_t>(c.values.back())));
  }
}

TEST_CASE("binom: the Taylor certificate debits its ledger before each step") {
  // Every budget either completes with the global size or declines, and the
  // recorded work never exceeds the ledger.
  for (std::int64_t budget = 0; budget <= 260; ++budget) {
    const auto scan = taylor_run({0, 100}, {1, 177}, 100, budget);
    CHECK(scan.used <= budget);
    if (scan.complete) CHECK(scan.size == 103);
  }
}

TEST_CASE("binom: the Taylor certificate agrees with the independent finite scan") {
  const auto golden = mltest::load_distribution_golden("binom");
  for (const auto& x : {as_ints(golden.data), std::vector<int>{2,6,6},
                       std::vector<int>{1,2,3,4,5}, std::vector<int>{1,3,3,4},
                       std::vector<int>{1,4,4,4}}) {
    std::map<int, int> histogram;
    std::uint64_t sum = 0;
    for (int v : x) {
      ++histogram[v];
      sum += static_cast<std::uint64_t>(v);
    }
    std::vector<int> values, counts;
    for (const auto& kv : histogram) {
      values.push_back(kv.first);
      counts.push_back(kv.second);
    }
    const auto taylor = taylor_run(values, counts, static_cast<std::uint64_t>(values.back()));
    const auto scan = cppunivariate::binom_detail::scan_profile(
        as_ispan(values), as_ispan(counts), x.size(), sum, taylor.size,
        cppunivariate::certificate_budget(100));
    REQUIRE(taylor.complete);
    REQUIRE(scan.complete);
    CHECK(scan.size == taylor.size);
    CHECK(scan.ties.size == 0);
  }
}

TEST_CASE("binom: the joint fit certifies one zero and a million copies of a million") {
  // The bisection candidate is wrong in both builds (fastcert report,
  // benchmark table); the Taylor certificate proves 333333500000 in both,
  // confirmed at 80 digits (2026-11-29-binom-fastcert-data/verify_large.py).
  std::vector<int> x(1000001, 1000000);
  x[0] = 0;
  const auto fit = cppunivariate::binom_mle(as_ispan(x), NAN);
  REQUIRE(fit.status == cppunivariate::BinomStatus::Ok);
  CHECK(fit.size == 333333500000.0);
  CHECK(fit.prob == (1e12 / 1000001) / 333333500000.0);
  const auto claim = cppunivariate::outcome(fit);
  CHECK(claim.certified);
  CHECK(claim.uniqueness_known);
  CHECK(claim.unique);
}

#include "cppunivariate/distributions/binom/dpqr.hpp"
// References: dev/validation/silent-failures/counts-b.py, 20 and 30 digits.
TEST_CASE("binom: tails at large sizes match independent integrals") {
  struct {double x,a,b,lower,upper;} const cases[]={
    {4999998418861.0,10000000000000.0,0.5, -1.8410213266165933, -0.17275383906385514},
    {9900249739.0,33000000000.0,0.3, -0.001350857836527168, -6.607690806754453},
    {30,1e+18,1e-17, -7.9837949786161e-08, -16.343266924222938},
    {20,1000000000000.0,1e-11, -0.0015895232848230514, -6.4451157849393335},
    {5,1000000000.0,1e-12, -1.3876989125691119e-21, -48.026640036101455},
    {2400000000000000.0,5000000000000000.0,0.48, -0.6931471671105353, -0.6931471940093555},
    {4.999999996e+17,1e+18,0.5, -1.5518513178203743, -0.23807370199088948},
    // size-count loses several standard deviations here.
    {2.4631332224017707e+34,8.22315780066614e+40,2.995361735855583e-07, -7.6142799027757295, -0.0004934775585719187},
    {5.679207864026345e+34,3.4533770804107186e+35,0.1644537428664148, -2.530358871730405e-09, -19.794904698997673},
    {1.0557311613447138e+33,4.858384268224674e+33,0.21730087680579735, -2.363745734272624, -0.09879016077560654}};
  for(const auto &c:cases) {
    CAPTURE(c.x);CAPTURE(c.a);CAPTURE(c.b);
    for(bool lower:{true,false}) {
      const double reference=lower?c.lower:c.upper;
      CHECK(cppunivariate::distributions::pbinom(c.x,c.a,c.b,lower,true)==doctest::Approx(reference).epsilon(1e-11).scale(std::abs(reference)<1?1:0));
      if(std::exp(reference)>1e-300)
        CHECK(cppunivariate::distributions::pbinom(c.x,c.a,c.b,lower,false)==doctest::Approx(std::exp(reference)).epsilon(1e-10).scale(0));
    }
  }
  // An odd size at one half has an exact tie at the lower middle count.
  for(double size:{1000001.,10000000000001.,1000000000000001.})
    CHECK(cppunivariate::distributions::qbinom(.5,size,.5,true,false)==(size-1)/2);
  for(double size:{1e13,1e15}) for(double p:{1e-6,.1,.9}) {
    const double q=cppunivariate::distributions::qbinom(p,size,.5,true,false);
    CHECK(cppunivariate::distributions::pbinom(q,size,.5,true,false)>=p*(1-1e-12));
    CHECK(cppunivariate::distributions::pbinom(q-1,size,.5,true,false)<p);
  }
  // One shape beyond the range of the beta continued fraction.
  CHECK(cppunivariate::distributions::pbinom(3,1e200,.3,true,true)==doctest::Approx(1e200*std::log1p(-.3)).epsilon(1e-13));
}
