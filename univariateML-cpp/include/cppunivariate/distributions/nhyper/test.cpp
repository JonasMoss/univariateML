#include "test_support.hpp"
#include "cppunivariate/distributions/nhyper/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
#include <vector>
#include <limits>

TEST_CASE("nhyper: exhaustive small urns and independent likelihood grid") {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  for (int N=1;N<=20;++N) for (int r=1;r<=N;++r)
    for (int x=r;x<=N;++x) {
      const std::vector<double> data{static_cast<double>(x)};
      const auto a = cppunivariate::nhyper_mle(mltest::as_span(data),r,N,nan);
      long double best=-1e100L;
      for (int m=r;m<=N-x+r;++m) {
        const long double ll = std::lgamma(static_cast<long double>(x)) - std::lgamma(static_cast<long double>(r)) - std::lgamma(static_cast<long double>(x-r+1)) +
          std::lgamma(static_cast<long double>(N-x+1)) - std::lgamma(static_cast<long double>(m-r+1)) - std::lgamma(static_cast<long double>(N-m-x+r+1)) -
          std::lgamma(static_cast<long double>(N+1)) + std::lgamma(static_cast<long double>(N-m+1)) + std::lgamma(static_cast<long double>(m+1));
        best=std::max(best,ll);
      }
      CHECK(std::fabs(a.logLik-best)<1e-12);
      CHECK(a.m>=r);
      CHECK(a.m<=N-x+r);
    }
}
TEST_CASE("nhyper: golden and large populations") {
  const auto g=mltest::load_distribution_golden("nhyper");
  const auto a=cppunivariate::nhyper_mle(mltest::as_span(g.data),3,50,std::numeric_limits<double>::quiet_NaN());
  CHECK(a.m==g.estimates.at("m"));
  CHECK(a.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_nhyper).scale(0));
  CHECK(cppunivariate::nhyper_log_pmf(3,1e12,1e12,3)==doctest::Approx(std::log(.125)).epsilon(1e-11));
}
TEST_CASE("nhyper: scalar tails, quantiles, RNG and invalid inputs") {
  namespace d=cppunivariate::distributions;
  for (double x=2;x<=14;++x) {
    const double p=d::pnhyper(x,8,20,2,true,false);
    CHECK(p+d::pnhyper(x,8,20,2,false,false)==doctest::Approx(1).epsilon(1e-13));
    CHECK(d::qnhyper(p,8,20,2,true,false)==x);
  }
  CHECK(d::qnhyper(-1e-100,8,20,2,true,true)==14);
  CHECK(d::qnhyper(-1e-100,8,20,2,false,true)==2);
  CHECK(d::qnhyper(-1000,8,20,2,true,true)==2);
  CHECK(d::qnhyper(-1000,8,20,2,false,true)==14);
  CHECK(d::dnhyper(2,20,20,2,false)==1);
  CHECK(d::qnhyper(.5,20,20,2,true,false)==2);
  CHECK(d::dnhyper(0,0,0,0,false)==1);
  CHECK(std::isnan(d::dnhyper(0,1,2,2,false)));
  CHECK(std::isnan(d::qnhyper(2,1,2,1,true,false)));
  cppunivariate::distributions::StdRng<> rng(42);
  for (int i=0;i<50;++i) {
    const double v=d::rnhyper(rng,8,20,2);
    CHECK(v>=2); CHECK(v<=14);
  }
}

TEST_CASE("nhyper: statuses, held composition and boundary identification") {
  const double nan=std::numeric_limits<double>::quiet_NaN();
  const std::vector<double> x{3,4,5}, zero{0}, low{1}, two{2,2};
  const auto fit=[&](double r,double N,double m) {
    return cppunivariate::nhyper_mle(mltest::as_span(x),r,N,m);
  };
  CHECK(fit(2,20,8).status==cppunivariate::NhyperStatus::Ok);
  CHECK(fit(2,20,19).status==cppunivariate::NhyperStatus::Infeasible);
  CHECK(fit(2,4,nan).status==cppunivariate::NhyperStatus::Infeasible);
  CHECK(fit(-1,20,nan).status==cppunivariate::NhyperStatus::InvalidInput);
  CHECK(fit(2,1,nan).status==cppunivariate::NhyperStatus::InvalidInput);
  CHECK(fit(2,20,1).status==cppunivariate::NhyperStatus::InvalidInput);
  CHECK(fit(2,20,21).status==cppunivariate::NhyperStatus::InvalidInput);
  CHECK(fit(2,9007199254740992.0,nan).status==cppunivariate::NhyperStatus::InvalidInput);
  CHECK(cppunivariate::nhyper_mle(mltest::as_span(zero),0,20,nan).status==cppunivariate::NhyperStatus::Unidentified);
  CHECK(cppunivariate::nhyper_mle(mltest::as_span(zero),0,0,nan).status==cppunivariate::NhyperStatus::Ok);
  CHECK(cppunivariate::nhyper_mle(mltest::as_span(low),0,20,nan).status==cppunivariate::NhyperStatus::Infeasible);
  CHECK(cppunivariate::nhyper_mle(mltest::as_span(two),2,20,nan).m==20);
  const std::vector<double> six{6};
  const auto tied=cppunivariate::nhyper_mle(mltest::as_span(six),2,20,nan);
  CHECK(tied.status==cppunivariate::NhyperStatus::Tie);
  CHECK(tied.m==6); CHECK(tied.tie==7);
  const auto large=fit(2,9007199254740991.0,nan);
  CHECK(std::isfinite(large.logLik));
  CHECK(large.iterations<60);
}

// Independent high-precision oracle; see quality/truth.py.
TEST_CASE("nhyper: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("nhyper",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dnhyper(x, p[0], p[1], p[2], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::pnhyper(x, p[0], p[1], p[2], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qnhyper(x, p[0], p[1], p[2], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rnhyper(rng, p[0], p[1], p[2]); });
}

TEST_CASE("nhyper: population size is returned unchanged as a coefficient") {
  const std::vector<double> x{3,4,5};
  const auto a = cppunivariate::nhyper_mle(mltest::as_span(x),2,20,
      std::numeric_limits<double>::quiet_NaN());
  CHECK(a.N == 20);
  CHECK(a.m >= 2);
  const auto b = cppunivariate::nhyper_mle(mltest::as_span(x),2,20,8);
  CHECK(b.m == 8);
  CHECK(b.N == 20);
}

TEST_CASE("nhyper: README total population validation") {
  cppunivariate::distributions::StdRng<> rng(94);
  for (double N : {3.0, 10.5, double(INFINITY), double(NAN)}) {
    CHECK(std::isnan(cppunivariate::distributions::dnhyper(0.5, 4.0, N, 2.0, true)));
    CHECK(std::isnan(cppunivariate::distributions::pnhyper(0.5, 4.0, N, 2.0, false, true)));
    CHECK(std::isnan(cppunivariate::distributions::qnhyper(0.5, 4.0, N, 2.0, false, true)));
    CHECK(std::isnan(cppunivariate::distributions::rnhyper(rng, 4.0, N, 2.0)));
  }
}

TEST_CASE("nhyper: free stopping count agrees with a complete finite grid") {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  for (int N = 1; N <= 20; ++N) for (int m = 1; m <= N; ++m)
    for (int x = 1; x <= N; ++x) {
      const std::vector<double> data{double(x), double(x)};
      const auto fit = cppunivariate::nhyper_mle(mltest::as_span(data), nan, N, m);
      double best = -std::numeric_limits<double>::infinity();
      for (int r = std::max(1, x - (N - m)); r <= std::min(m, x); ++r)
        best = std::max(best, 2 * cppunivariate::nhyper_log_pmf(x, N - m, m, r));
      CHECK(fit.m == m);
      CHECK(fit.N == N);
      CHECK(std::fabs(fit.logLik - best) < 1e-11);
    }
}

TEST_CASE("nhyper: all three new finite grids versus inline enumeration") {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  for (int a=1; a<=6; ++a) for (int b=a; b<=8; ++b) {
    const std::vector<double> x{double(a),double(b),double(b)};
    for (int mode=0; mode<3; ++mode) {
      const int held_m=7, held_N=12, held_r=1;
      const auto f=cppunivariate::nhyper_mle(mltest::as_span(x),mode==2?held_r:nan,mode==0?held_N:nan,mode==0?nan:held_m);
      long double best=-1e100L;
      for (int r=1;r<=a;++r) {
        if(mode==2 && r!=held_r) continue;
        for(int m=r;m<= (mode==0?held_N:held_m);++m) {
          if(mode!=0 && m!=held_m) continue;
          const int lo=mode==0?held_N:m+b-r;
          const int hi=mode==0?held_N:std::max(lo,m*b/r);
          for(int N=lo;N<=hi;++N) {
            if(m>N-b+r) continue;
            long double ll=0;
            for(double v:x) ll+=std::lgamma(v)-std::lgamma(double(r))-std::lgamma(v-r+1)+std::lgamma(double(N)-v+1)-std::lgamma(double(m-r+1))-std::lgamma(double(N-m)-v+r+1)-std::lgamma(double(N+1))+std::lgamma(double(N-m+1))+std::lgamma(double(m+1));
            best=std::max(best,ll);
          }
        }
      }
      CHECK(f.status==cppunivariate::NhyperStatus::Ok);
      CHECK(std::fabs(f.logLik-best)<1e-10);
      CHECK(f.m==std::floor(f.m)); CHECK(f.N==std::floor(f.N)); CHECK(f.r==std::floor(f.r));
    }
  }
  const std::vector<double> x{1,100}, mixed{0,1}, zero{0,0};
  CHECK(cppunivariate::nhyper_mle(mltest::as_span(x),1,nan,1e7).status==cppunivariate::NhyperStatus::Ok);
  CHECK_FALSE(cppunivariate::nhyper_mle(mltest::as_span(x),1,nan,1e7).certified);
  CHECK(cppunivariate::nhyper_mle(mltest::as_span(mixed),nan,nan,7).status==cppunivariate::NhyperStatus::Infeasible);
  const auto z=cppunivariate::nhyper_mle(mltest::as_span(zero),nan,nan,7);
  CHECK(z.N==7); CHECK(z.r==0); CHECK(z.logLik==0);
}

// The third of five successes in ten draws is a symmetric order statistic.
// Reversing the urn sends T to 11-T, so F(5)=1/2 exactly.
TEST_CASE("nhyper: symmetric lattice median allows adjacent log-half answers") {
  const auto adjacent=[](double x,double lo) {return x==lo || x==lo+1;};
  CHECK(cppunivariate::distributions::qnhyper(.31,5,10,3,true,false)==5);
  CHECK(cppunivariate::distributions::qnhyper(.31,5,10,3,false,false)==6);

  CHECK(adjacent(cppunivariate::distributions::qnhyper(.5,5,10,3,true,false),5));
  CHECK(adjacent(cppunivariate::distributions::qnhyper(.5,5,10,3,false,false),5));
  CHECK(adjacent(cppunivariate::distributions::qnhyper(-0.6931471805599453,5,10,3,true,true),5));
  CHECK(adjacent(cppunivariate::distributions::qnhyper(-0.6931471805599453,5,10,3,false,true),5));
}

TEST_CASE("nhyper: joint composition profiles preserve scalar crossings, ties and work") {
  for (const std::vector<double>& x : {std::vector<double>{2,2}, {3,3,4,4,7}, {6,7,8,9,9,9}}) {
    const auto c = cppunivariate::hyper_detail::tabulate(mltest::as_span(x));
    cppunivariate::nhyper_detail::JointProfiles profiles(c);
    const auto compare = [&](double N) {
      for (double r = 1; r <= c.min; ++r) {
        const auto a = profiles.peak(N, r);
        const auto b = cppunivariate::nhyper_detail::composition_peak(c, N, r);
        CHECK(a.at == b.at);
        CHECK((a.tie == b.tie || (std::isnan(a.tie) && std::isnan(b.tie))));
        CHECK(a.evaluations == b.evaluations);
        double A = 0;
        for (double v : x) A += std::lgamma(v) - std::lgamma(r) - std::lgamma(v - r + 1);
        const double ll = cppunivariate::nhyper_detail::log_likelihood(c, N, b.at, r);
        CHECK_FALSE(profiles.discard(N, a.at, r, A, ll, ll - 1, 1e-9));
        CHECK_FALSE(profiles.discard(N, a.at, r, A, ll + 1, ll, 1e-9));
        CHECK(profiles.discard(N, a.at, r, A, ll + 1, ll - 1, 1e-9));
      }
    };
    for (double N = c.max; N <= c.max + 64; ++N) compare(N);
    // Revisit old keys after reusing their cache slots.
    compare(c.max + 131072);
    compare(c.max + 3);
  }
}

TEST_CASE("nhyper: a wide joint profile still flags an unfinished search") {
  std::vector<double> x;
  for (int i = 500; i <= 550; ++i) x.push_back(i);
  const auto f = cppunivariate::nhyper_mle(mltest::as_span(x), NAN, NAN, NAN);
  REQUIRE(f.status == cppunivariate::NhyperStatus::Ok);
  CHECK_FALSE(f.certified);
  CHECK(f.stop_detail.budget_exhausted);
  CHECK(f.stop_detail.limit_model == cppunivariate::StopModel::ShiftedNbinom);
  CHECK(f.m == 179);
  CHECK(f.N == 629);
  CHECK(f.r == 150);
  CHECK(f.logLik == doctest::Approx(-209.45513643956153).epsilon(1e-12));
}

TEST_CASE("nhyper: certified joint population profiles and unresolved face") {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const std::vector<double> x{3,3,3,4,4,4};
  for (double rr : {2.0, nan}) {
    const auto f = cppunivariate::nhyper_mle(mltest::as_span(x),rr,nan,nan);
    REQUIRE(f.status == cppunivariate::NhyperStatus::Ok);
    double best = -INFINITY;
    for (int N=4; N<=300; ++N) for (int r=1; r<=3; ++r) {
      if (!std::isnan(rr) && r!=rr) continue;
      for (int m=r; m<=N-4+r; ++m) {
        double ll=0; for (double v:x) ll+=cppunivariate::nhyper_log_pmf(v,N-m,m,r);
        best=std::max(best,ll);
      }
    }
    CHECK(f.logLik == doctest::Approx(best).epsilon(1e-10));
  }
  const std::vector<double> tie{2,2};
  CHECK(cppunivariate::nhyper_mle(mltest::as_span(tie),2,nan,nan).status == cppunivariate::NhyperStatus::Ok);
  const std::vector<double> spread{1,1,1,1,1,30};
  // Every urn visited loses to the growing-urn limit.
  for (double rr : {1.0, nan}) {
    const auto f = cppunivariate::nhyper_mle(mltest::as_span(spread),rr,nan,nan);
    CHECK(f.status == cppunivariate::NhyperStatus::FaceUnresolved);
    CHECK(cppunivariate::outcome(f).kind == cppunivariate::OutcomeKind::Budget);
  }
  const std::vector<double> large{1,100001};
  CHECK(cppunivariate::nhyper_mle(mltest::as_span(large),1,nan,nan).status==cppunivariate::NhyperStatus::Ok);
  CHECK_FALSE(cppunivariate::nhyper_mle(mltest::as_span(large),1,nan,nan).certified);
}

TEST_CASE("nhyper: structured stop payloads") {
  const std::vector<double> x{1,1,1,1,1,30};
  const auto r=cppunivariate::nhyper_mle({x.data(),x.size()},1,NAN,NAN);
  REQUIRE(r.stop_detail.limit_model==cppunivariate::StopModel::ShiftedNbinom);
  REQUIRE(r.stop_detail.limit_coef.size()==3);
  CHECK(std::isfinite(r.stop_detail.limit_loglik));
  CHECK(r.stop_detail.candidates.size()>=2);
  CHECK(r.stop_detail.loglik_upper==INFINITY);
}

TEST_CASE("nhyper: explicit growing-urn work preflight has an empty budget payload") {
  const std::vector<double> x{1,100001};
  const auto r=cppunivariate::nhyper_mle({x.data(),x.size()},1,NAN,NAN);
  CHECK(r.status==cppunivariate::NhyperStatus::Ok);
  CHECK_FALSE(r.certified);
  CHECK(r.stop_detail.budget_exhausted);
  CHECK_FALSE(r.stop_detail.candidates.empty());
  CHECK(r.stop_detail.loglik_upper==INFINITY);
}

#include "cppunivariate/distributions/nhyper/dpqr.hpp"
TEST_CASE("nhyper: quantile search guards and representability") {
  CHECK(cppunivariate::distributions::qnhyper(.5,9007199254740991.,9007199254740991.,9007199254740990.,true,false)==9007199254740990.);
}

TEST_CASE("nhyper: an unfinished urn search reports heights of the urns it names") {
  const std::vector<double> x{1,1,1,1,1,30};
  const auto f=cppunivariate::nhyper_mle({x.data(),x.size()},1,NAN,NAN);
  REQUIRE(f.status==cppunivariate::NhyperStatus::FaceUnresolved);CHECK_FALSE(f.certified);CHECK(f.r==1);
  double ll=0;for(double v:x)ll+=cppunivariate::nhyper_log_pmf(v,f.N-f.m,f.m,f.r);
  CHECK(f.logLik==doctest::Approx(ll).epsilon(1e-10));
  CHECK(f.logLik<f.stop_detail.limit_loglik);
}

TEST_CASE("nhyper: the first representable free stopping count is feasible") {
  const std::vector<double>x{2,2};
  const auto f=cppunivariate::nhyper_mle({x.data(),x.size()},NAN,NAN,cppunivariate::hyper_detail::kMaxCount);
  REQUIRE(f.status==cppunivariate::NhyperStatus::Ok);
  CHECK(f.r==2);CHECK(f.N==f.m);CHECK(f.logLik==0);
}

TEST_CASE("nhyper: few marked positions retain an extreme endpoint survival") {
  const double got=cppunivariate::distributions::pnhyper(99999997.99999999,5,1e8,3,false,false);
  CHECK(std::abs(got/6.000000180000012e-23-1)<1e-10);
}

// Independent 100/150-digit exact-input PMF sums for audit rows 5175/5230.
TEST_CASE("nhyper: large-count grid winners report the stable final likelihood") {
  const std::vector<double> x{1000000,1000001,1000003,1000008,1000011};
  for(double r : {std::numeric_limits<double>::quiet_NaN(),3.}) {
    const auto f=cppunivariate::nhyper_mle(mltest::as_span(x),r,NAN,20);
    REQUIRE(f.status==cppunivariate::NhyperStatus::Ok);
    CHECK(f.m==20);
    double sum=0;for(double v:x)sum+=cppunivariate::nhyper_log_pmf(v,f.N-f.m,f.m,f.r);
    CHECK(f.logLik==doctest::Approx(sum).epsilon(1e-12));
    // Fixed-point reference, independent of future improvements to the grid.
    const double population=std::isnan(r)?6000029.:6000027.,stopping=std::isnan(r)?1.:3.;
    double reference=0;for(double v:x)reference+=cppunivariate::nhyper_log_pmf(v,population-20,20,stopping);
    CHECK(reference==doctest::Approx(std::isnan(r)?-80.37826906358457:-70.76431387220237).epsilon(1e-12));
  }
}

TEST_CASE("nhyper: slow reference discrete quantile round trips on every truth point") {
  mltest::discrete_roundtrips("nhyper",
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::pnhyper(x,t[0], t[1], t[2],l,g);},
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::qnhyper(x,t[0], t[1], t[2],l,g);});
}

TEST_CASE("nhyper counts below a held stopping count are invalid data") {
  const std::vector<double> x={0,0};
  const auto r=cppunivariate::nhyper_mle(mltest::as_span(x),1,10,NAN);
  CHECK(cppunivariate::outcome(r).reason==cppunivariate::OutcomeReason::InvalidInput);
}

TEST_CASE("nhyper: constant sample with all coefficients free is not unique (TASK-214.36)") {
  // Archive 005151: (c, c, c) and (c + 1, c + 1, c) both have likelihood one.
  const double nan=std::numeric_limits<double>::quiet_NaN();
  const std::vector<double> x{8,8};
  const auto r=cppunivariate::nhyper_mle(mltest::as_span(x),nan,nan,nan);
  CHECK(r.status==cppunivariate::NhyperStatus::Ok);
  CHECK(cppunivariate::outcome(r).kind==cppunivariate::OutcomeKind::Estimate);
  CHECK_FALSE(cppunivariate::outcome(r).unique);
  CHECK(cppunivariate::nhyper_log_pmf(8,0,8,8)==0);
  CHECK(cppunivariate::nhyper_log_pmf(8,0,9,8)==0);
}

TEST_CASE("nhyper: large waiting counts follow the population likelihood ratios") {
  const std::vector<double> x{1000000, 1000001, 1000003, 1000008, 1000011};
  const auto data = mltest::as_span(x);
  const auto held_mr = cppunivariate::nhyper_mle(data, 3, NAN, 20);
  const auto held_m = cppunivariate::nhyper_mle(data, NAN, NAN, 20);
  const auto held_r = cppunivariate::nhyper_mle(data, 3, NAN, NAN);
  const auto free = cppunivariate::nhyper_mle(data, NAN, NAN, NAN);
  for (const auto& f : {held_mr, held_m, held_r})
    REQUIRE(f.status == cppunivariate::NhyperStatus::Ok);
  // The best stopping count is close to the counts themselves, and every urn
  // stays below the growing-urn limit. Reference: 60 digits (fits.py).
  CHECK(cppunivariate::outcome(free).kind == cppunivariate::OutcomeKind::Budget);
  CHECK(free.stop_detail.limit_loglik == doctest::Approx(-14.20051494642565).epsilon(1e-10));

  CHECK(held_mr.N == 6666697);
  CHECK(held_m.N == 1000011);
  CHECK(held_m.r == 20);
  CHECK(held_m.certified);
  CHECK(held_r.N == 1000011);
  CHECK(held_r.m == 3);
  CHECK(held_r.certified);
  CHECK(held_m.logLik > held_mr.logLik);
  CHECK(held_r.logLik > held_mr.logLik);
  CHECK(free.logLik > std::max(held_m.logLik, held_r.logLik));

  const auto exhausted = cppunivariate::nhyper_mle(data, 3, NAN, 20, 1);
  CHECK(exhausted.status == cppunivariate::NhyperStatus::NumericalFailure);
}

TEST_CASE("nhyper: all-zero maximum sets by held counts") {
  const double free = std::numeric_limits<double>::quiet_NaN();
  const double cap = cppunivariate::hyper_detail::kMaxCount;
  const std::vector<double> data{0, 0};
  struct Route {
    const char* name;
    double m, N, r;
    double first_m, first_N, last_m, last_N;
  };
  const Route routes[] = {
    {"none", free, free, free, 0, 0, cap, cap},
    {"r", free, free, 0, 0, 0, cap, cap},
    {"m", 2, free, free, 2, 2, 2, cap},
    {"m and r", 2, free, 0, 2, 2, 2, cap},
    {"N", free, 5, free, 0, 5, 5, 5},
    {"N and r", free, 5, 0, 0, 5, 5, 5},
    {"m and N", 2, 5, free, 2, 5, 2, 5},
    {"all", 2, 5, 0, 2, 5, 2, 5},
    {"N = 0", free, 0, free, 0, 0, 0, 0},
    {"N = 0 and r", free, 0, 0, 0, 0, 0, 0},
    {"m at count limit", cap, free, free, cap, cap, cap, cap},
    {"m at count limit and r", cap, free, 0, cap, cap, cap, cap},
  };
  for (const auto& route : routes) {
    CAPTURE(route.name);
    const auto fit = cppunivariate::nhyper_mle(mltest::as_span(data), route.r, route.N, route.m);
    const auto result = cppunivariate::outcome(fit);
    const bool singleton = route.first_m == route.last_m && route.first_N == route.last_N;
    CHECK(result.kind == cppunivariate::OutcomeKind::Estimate);
    CHECK(result.certified);
    CHECK(result.unique == singleton);
    CHECK(fit.unique == singleton);
    CHECK(fit.m == route.first_m);
    CHECK(fit.N == route.first_N);
    CHECK(fit.r == 0);
    CHECK(fit.logLik == 0);

    const auto endpoint = cppunivariate::nhyper_mle(mltest::as_span(data), 0, route.last_N, route.last_m);
    CHECK(cppunivariate::outcome(endpoint).kind == cppunivariate::OutcomeKind::Estimate);
    CHECK(endpoint.logLik == fit.logLik);
  }
  for (int N = 0; N <= 5; ++N) {
    for (int m = 0; m <= N; ++m) {
      CHECK(cppunivariate::nhyper_log_pmf(0, N - m, m, 0) == 0);
      for (int r = 1; r <= m; ++r)
        CHECK(cppunivariate::nhyper_log_pmf(0, N - m, m, r) ==
              -std::numeric_limits<double>::infinity());
    }
  }
}

TEST_CASE("nhyper: exact adjacent populations with composition and stopping count held") {
  const double nan = std::numeric_limits<double>::quiet_NaN();
  const std::vector<double> data(4,2);
  const auto result = cppunivariate::nhyper_mle(mltest::as_span(data),1,nan,2);
  const auto o = cppunivariate::outcome(result);
  CHECK(o.kind == cppunivariate::OutcomeKind::Estimate);
  CHECK(o.certified);
  CHECK_FALSE(o.unique);
  CHECK(result.N == 3);
  CHECK(result.tie == 4);
  const auto& rows = result.stop_detail.candidates;
  REQUIRE(rows.size() == 2);
  CHECK(rows[0].coef == std::vector<double>{2,3,1});
  CHECK(rows[1].coef == std::vector<double>{2,4,1});
  for (const auto& row : rows)
    CHECK(4*cppunivariate::nhyper_log_pmf(2,row.coef[1]-row.coef[0],row.coef[0],1)
          == doctest::Approx(result.logLik));
}

// References: dev/validation/silent-failures/counts-a.py, at two precisions.
TEST_CASE("nhyper: wide tails at bounded cost") {
  struct Row {double x,m,N,r,mass,lower,upper;};
  const std::vector<Row> rows{
      {9000,5000,20000,2200,-7.0908518147013914437,-0.049867618457221030749,-3.023213611151705632},
      {799999960000000,1e15,8e15,1e14,-19.155759882296261829,-1.2497760423363899894,-0.33766950965367856591}};
  for(const auto &t:rows) {
    CHECK(std::abs(cppunivariate::distributions::dnhyper(t.x,t.m,t.N,t.r,true)-t.mass)<=1e-12*std::abs(t.mass));
    CHECK(std::abs(cppunivariate::distributions::pnhyper(t.x,t.m,t.N,t.r,true,true)-t.lower)<=1e-12*std::max(1.,-t.lower));
    CHECK(std::abs(cppunivariate::distributions::pnhyper(t.x,t.m,t.N,t.r,false,true)-t.upper)<=1e-12*std::max(1.,-t.upper));
    CHECK(cppunivariate::distributions::qnhyper(t.lower,t.m,t.N,t.r,true,true)==t.x);
  }
}
