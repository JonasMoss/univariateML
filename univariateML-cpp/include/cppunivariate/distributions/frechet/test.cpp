#include "test_support.hpp"
#include "cppunivariate/distributions/frechet/dpqr.hpp"
#include "cppunivariate/distributions/frechet/mle.hpp"
TEST_CASE("frechet: held location and free location restrictions") {
 std::vector<double> x{.2,.4,.7,1,2,4,10};
 auto r=cppunivariate::frechet_mle(cppunivariate::span{x.data(),x.size()},1e-10,100,0);
 auto b=cppunivariate::invweibull_mle(cppunivariate::span{x.data(),x.size()},1e-10,100);
 CHECK(r.lambda == doctest::Approx(b.shape));
 CHECK(r.sigma == doctest::Approx(b.scale));
 CHECK(r.logLik == doctest::Approx(b.logLik));
 auto f=cppunivariate::frechet_mle(cppunivariate::span{x.data(),x.size()});
 CHECK(f.status == cppunivariate::FrechetStatus::Ok);
 CHECK(f.lambda>=1);
 std::vector<double> ties{1,1,1,2};
 CHECK(cppunivariate::frechet_mle(cppunivariate::span{ties.data(),ties.size()}).status == cppunivariate::FrechetStatus::InvalidData);
}

TEST_CASE("frechet: scalar density parameter mapping") {
 CHECK(cppunivariate::distributions::dfrechet(1,2,0,1,false) == doctest::Approx(2/std::exp(1.)));
}

#include "cppunivariate/distributions/frechet/dpqr.hpp"
#include "cppunivariate/distributions/rng_std.hpp"
TEST_CASE("frechet: probability endpoints and sampler CDF") {
  CHECK(cppunivariate::distributions::qfrechet(0,2,0,1,true,false)==0);
  CHECK(std::isinf(cppunivariate::distributions::qfrechet(0,2,0,1,false,false))==true);
  CHECK(cppunivariate::distributions::pfrechet(-1,2,0,1,true,false)==0);
  CHECK(cppunivariate::distributions::pfrechet(std::numeric_limits<double>::infinity(),2,0,1,true,false)==1);
  CHECK(std::isnan(cppunivariate::distributions::qfrechet(.1,2,0,1,true,true)));
  cppunivariate::distributions::StdRng<> rng(7813);
  std::vector<double> samples;
  for(int i=0;i<20000;++i) samples.push_back(cppunivariate::distributions::rfrechet(rng,2,0,1));
  for(double point:{.5,1.,2.}) {
    int count=0;for(double x:samples) if(x<=point) ++count;
    const double prob=cppunivariate::distributions::pfrechet(point,2,0,1,true,false);
    CHECK(std::abs(count/20000.-prob)<=5*std::sqrt(prob*(1-prob)/20000.));
  }
}
// from mpmath import mp; mp.dps=100; float(mp.log(2)-3*mp.log(mp.mpf(".01"))-10000)
TEST_CASE("frechet: independent extreme value") {
 CHECK(cppunivariate::distributions::dfrechet(.01,2,0,1,true)==doctest::Approx(-9985.4913422614754).epsilon(2e-13));
}

TEST_CASE("frechet: ties above the minimum are admissible") {
  const std::vector<double> x{0,1,2,2,2};
  const auto r=cppunivariate::frechet_gev_mle(mltest::as_span(x),1e-10,100,.3);
  CHECK(r.status==cppunivariate::GevStatus::Ok);
}

TEST_CASE("frechet: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("frechet",
      [](double x,const std::vector<double>& p,bool log) { return cppunivariate::distributions::dfrechet(x,p[0],p[1],p[2],log); },
      [](double x,const std::vector<double>& p,bool lower,bool log) { return cppunivariate::distributions::pfrechet(x,p[0],p[1],p[2],lower,log); },
      [](double x,const std::vector<double>& p,bool lower,bool log) { return cppunivariate::distributions::qfrechet(x,p[0],p[1],p[2],lower,log); },
      [](cppunivariate::distributions::StdRng<>& rng,const std::vector<double>& p) { return cppunivariate::distributions::rfrechet(rng,p[0],p[1],p[2]); });
}

// mpmath reproduction: import mpmath as m; m.mp.dps=100
// F=lambda x:m.exp(-1/x**2); Q=lambda l:1/m.sqrt(-l)
TEST_CASE("frechet: extreme tail regressions") {
  CHECK(cppunivariate::distributions::pfrechet(1e300,2,0,1,false,true) == doctest::Approx(-2*std::log(1e300)).epsilon(1e-12).scale(1e-300));
  CHECK(cppunivariate::distributions::qfrechet(-10000,2,0,1,true,true) == doctest::Approx(0.01).epsilon(1e-12).scale(1e-300));
  CHECK(cppunivariate::distributions::qfrechet(-INFINITY,2,3,1,true,true) == doctest::Approx(3).epsilon(1e-12).scale(1e-300));
}


TEST_CASE("frechet: all new holds and exceptional constant likelihoods") {
 const double nan=std::numeric_limits<double>::quiet_NaN();
 const std::vector<double> x{.2,.4,.7,1,2,4,10};const auto data=mltest::as_span(x);
 for(int mask:{1,4,3,5,6,7}) {
   const double a=mask&1 ? 2 : nan,m=mask&2 ? 0 : nan,s=mask&4 ? 1 : nan;
   const auto f=cppunivariate::frechet_mle(data,1e-10,150,m,a,s);
   CAPTURE(mask);
   REQUIRE(f.status==cppunivariate::FrechetStatus::Ok);
   if(mask&1) CHECK(f.lambda==a);
   if(mask&2) CHECK(f.mu==m);
   if(mask&4) CHECK(f.sigma==s);
   for(int j=0;j<3;++j) if(!(mask&(1<<j))) {
     if(j==0 && f.lambda==1) continue;
     double p[3]={f.lambda,f.mu,f.sigma};const double h=1e-5;
     p[j]+=h;const double plus=cppunivariate::frechet_loglik(data,p[0],p[1],p[2]);
     p[j]-=2*h;const double minus=cppunivariate::frechet_loglik(data,p[0],p[1],p[2]);
     CHECK(std::abs((plus-minus)/(2*h))<1e-3);
   }
 }
 const std::vector<double> one{2};const auto d=mltest::as_span(one);
 CHECK(cppunivariate::frechet_mle(d,1e-10,100,0,nan,2).status==cppunivariate::FrechetStatus::InvalidData);
 CHECK(cppunivariate::frechet_mle(d,1e-10,100,0,nan,1).status==cppunivariate::FrechetStatus::Ok);
 const auto f=cppunivariate::frechet_mle(d,1e-10,100,0,.5);
 CHECK(f.status==cppunivariate::FrechetStatus::Ok);CHECK(f.sigma==2);
 CHECK(cppunivariate::frechet_mle(d,1e-10,100,nan,.5,1).status==cppunivariate::FrechetStatus::Ok);
 CHECK(cppunivariate::frechet_mle(d,1e-10,100,nan,nan,1).status==cppunivariate::FrechetStatus::InvalidData);
 CHECK(cppunivariate::frechet_mle(data,1e-10,1,0,nan,1).status==cppunivariate::FrechetStatus::IterationFailure);
 const std::vector<double> ties{1,1,2,3};
 CHECK(cppunivariate::frechet_mle(mltest::as_span(ties),1e-10,100,nan,1).status==cppunivariate::FrechetStatus::InvalidData);
}

TEST_CASE("frechet: tiny held shape retains the exact geometric-mean scale limit") {
 const std::vector<double> x{1,4};
 const auto f=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100,0,1e-20);
 CHECK(f.status==cppunivariate::FrechetStatus::Ok);
 CHECK(f.lambda==1e-20);
 CHECK(f.sigma==doctest::Approx(2).epsilon(1e-14));
}

TEST_CASE("frechet: P3 restrictions and closed faces") {
 const std::vector<double> x{.01,.02,.1,1,10,100,1000};
 const auto f=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,200,NAN,NAN,1);
 REQUIRE(f.status==cppunivariate::FrechetStatus::Ok);CHECK(f.lambda==1);CHECK(f.restricted==1u);
 const auto h=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,200,0,1,1);CHECK(h.restricted==0u);
}

// TASK-85/87: with mu, lambda and sigma all free, a minimum tied
// exactly at n/2 used to be rejected outright, conflated with a strict
// majority tie. Mirrors gev/test.cpp's identical fix and its finding:
// the lambda->1 collapse face has a finite but unattained supremum
// (A_free, same closed form as GEV's since Frechet's log-likelihood at
// a point is the GEV log-likelihood at the corresponding reparametrized
// point); in 3000+ random trials for this report, no interior point
// ever beat it, so the check below accepts either outcome rather than
// asserting one.
TEST_CASE("frechet: free fit compares half-minimum ties with the free collapse face") {
  for (auto x : {std::vector<double>{1,1,2,3}, std::vector<double>{0,0,.01,100},
                 std::vector<double>{1,1,1,2,5,20}}) {
    const double m = *std::min_element(x.begin(), x.end());
    double sum_log_d = 0;
    for (double v : x) if (v > m) sum_log_d += std::log(v - m);
    const double a_free = x.size()*std::log(2.0) - static_cast<double>(x.size()) - 2.0*sum_log_d;
    const auto f = cppunivariate::frechet_mle(mltest::as_span(x));
    CAPTURE(m);
    if (f.status == cppunivariate::FrechetStatus::Ok) {
      CHECK(f.logLik > a_free);
      double norm = 0, h = 1e-5;
      for (int j = 0; j < 3; ++j) {
        double p[3] = {f.lambda, f.mu, f.sigma}; p[j] += h;
        const double plus = cppunivariate::frechet_loglik(mltest::as_span(x), p[0], p[1], p[2]);
        p[j] -= 2*h;
        const double minus = cppunivariate::frechet_loglik(mltest::as_span(x), p[0], p[1], p[2]);
        const double score = (plus - minus) / (2*h);
        norm += score*score;
      }
      CHECK(std::sqrt(norm) < 1e-3);
    } else {
      CHECK(f.status == cppunivariate::FrechetStatus::NoMLE);
    }
  }
  // A strict majority still diverges outright, unaffected by this fix.
  const std::vector<double> majority{1,1,1,2};
  CHECK(cppunivariate::frechet_mle(mltest::as_span(majority)).status == cppunivariate::FrechetStatus::InvalidData);
}

TEST_CASE("Frechet held location subsets inherit inverse Weibull") {
 const std::vector<double> x{2,3,4,7,12},y{1,2,3,6,11};
 for(double shape:{double(NAN),2.})for(double scale:{double(NAN),3.}) {
  const auto r=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,1000,1,shape,scale);
  const auto p=cppunivariate::invweibull_mle(mltest::as_span(y),1e-10,1000,shape,scale);
  CHECK(r.status==cppunivariate::FrechetStatus::Ok);
  CHECK(r.logLik==doctest::Approx(p.logLik));CHECK(r.lambda==doctest::Approx(p.shape));
  CHECK(r.sigma==doctest::Approx(p.scale));
 }
}

TEST_CASE("frechet: fixed-shape certificates cover profiled scale and monotone location") {
 const std::vector<double> x{0,.2,.5,1,3,20};const auto d=mltest::as_span(x);
 for(double a:{.5,1.,2.,10.})for(double scale:{double(NAN),.7}) {
   const auto f=cppunivariate::frechet_mle(d,1e-11,1000,NAN,a,scale);
   CAPTURE(a);CAPTURE(scale);
   REQUIRE(f.status==cppunivariate::FrechetStatus::Ok);
   // Independent dense feasible competitors, including the old search edges.
   for(int j=-400;j<=400;++j) {
     const double gap=std::exp(j*.1);
     const double s=std::isnan(scale)?cppunivariate::frechet_scale(d,a,-gap):scale;
     CHECK(cppunivariate::frechet_loglik(d,a,-gap,s)<=f.logLik+1e-8);
   }
   std::vector<double> y;for(double v:x)y.push_back(3+v*1e50);
   const auto g=cppunivariate::frechet_mle(mltest::as_span(y),1e-11,1000,NAN,a,std::isnan(scale)?NAN:scale*1e50);
   REQUIRE(g.status==cppunivariate::FrechetStatus::Ok);
   CHECK(g.mu/1e50==doctest::Approx(f.mu).epsilon(1e-8));
   CHECK(g.sigma/1e50==doctest::Approx(f.sigma).epsilon(1e-8));
 }
 const auto b=cppunivariate::frechet_mle(d,1e-10,1,NAN,2);
 CHECK(b.status==cppunivariate::FrechetStatus::IterationFailure);
 CHECK_FALSE(b.stop_detail.budget_exhausted);
 REQUIRE(!b.stop_detail.candidates.empty());
 CHECK(std::isinf(b.stop_detail.loglik_upper));
 const std::vector<double> ties{0,0,1,2};
 const auto c=cppunivariate::frechet_mle(mltest::as_span(ties),1e-10,100,NAN,1);
 CHECK(c.status==cppunivariate::FrechetStatus::InvalidData);
 CHECK(c.stop_detail.loglik_upper==doctest::Approx(4*std::log(2.)-4-2*std::log(2.)));
}

TEST_CASE("frechet: near-collapse exponent is evaluated without a rounded false equality") {
 const std::vector<double> x{0,1,2,3};
 const double a=1./3.;
 // This double lies below the exact rational boundary; its ordinary
 // product by 3 rounds to 1, whereas fma retains the negative exponent.
 REQUIRE(cppunivariate::libm::fma(a,3.,-1.)<0);
 const auto f=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100,NAN,a);
 CHECK(f.status==cppunivariate::FrechetStatus::InvalidData);
 CHECK(std::isinf(f.stop_detail.loglik_upper));
}

TEST_CASE("frechet: the double above the collapse ratio is not classified as nonexistence") {
 const std::vector<double> x{0,1,2,3};
 const double a=std::nextafter(1./3.,1.);
 REQUIRE(cppunivariate::libm::fma(a,3.,-1.)>0);
 const auto f=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100,NAN,a);
 CHECK(f.status!=cppunivariate::FrechetStatus::InvalidData);
 CHECK(f.status!=cppunivariate::FrechetStatus::NoMLE);
}

TEST_CASE("frechet: unrepresentable stopped witnesses are removed") {
 const std::vector<double> x{-1e308,-.9e308,0};
 const auto f=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,1,NAN,2);
 CHECK(f.status==cppunivariate::FrechetStatus::NumericalFailure);
 CHECK(f.stop_detail.candidates.empty());
}

TEST_CASE("frechet: finite collapse bound survives an overflowing observation range") {
 const std::vector<double> x{-1e308,1e308};
 const auto f=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100,NAN,1);
 CHECK(f.status==cppunivariate::FrechetStatus::InvalidData);
 CHECK(std::isfinite(f.stop_detail.loglik_upper));
 CHECK(f.stop_detail.loglik_upper==doctest::Approx(-2-2*std::log(1e308)).epsilon(1e-12));
}

TEST_CASE("frechet: overflowing positive-exponent normalization is numerical, not nonexistence") {
 const std::vector<double> x{-1e308,1e308};
 const auto f=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100,NAN,2);
 CHECK(f.status==cppunivariate::FrechetStatus::NumericalFailure);
}

TEST_CASE("frechet: enormous held powers do not return a rounded-log point fit") {
 const std::vector<double> x{0,.2,.5,1,3,20};
 const auto f=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100,NAN,1e100);
 CHECK(f.status==cppunivariate::FrechetStatus::NumericalFailure);
}

TEST_CASE("frechet: half-minimum pair bound is the global unattained supremum") {
 for(auto x:{std::vector<double>{0,0,1,2},std::vector<double>{0,0,2,2},std::vector<double>{-1e308,-1e308,0,1e308}}) {
   const auto data=mltest::as_span(x);const auto f=cppunivariate::frechet_mle(data);
   REQUIRE(f.status==cppunivariate::FrechetStatus::NoMLE);
   CHECK(std::isfinite(f.stop_detail.loglik_upper));
   CHECK(f.stop_detail.loglik_lower==f.stop_detail.loglik_upper);
   if(x.back()<1e300) {
     for(double a:{1.,1.1,2.,10.})for(double gap:{1e-5,.1,1.,100.}) {
       const double m=x.front()-gap,s=cppunivariate::frechet_scale(data,a,m);
       CHECK(cppunivariate::frechet_loglik(data,a,m,s)<f.stop_detail.loglik_upper);
     }
   }
 }
}

TEST_CASE("frechet: all-free two-point convex-shape certificate") {
 for(int k:{1,4,8,9}) {
   std::vector<double> x(20,1);std::fill_n(x.begin(),k,0.);
   const auto data=mltest::as_span(x);
   const auto f=cppunivariate::frechet_mle(data);
   CAPTURE(k);
   if(k<9) {
     REQUIRE(f.status==cppunivariate::FrechetStatus::GumbelLimit);
     REQUIRE(f.stop_detail.limit_coef.size()==2);
     CHECK(f.stop_detail.loglik_upper-f.stop_detail.loglik_lower<1e-7);
     const double mu=f.stop_detail.limit_coef[0],sigma=f.stop_detail.limit_coef[1];
     CHECK(cppunivariate::gev_loglik(data,mu,sigma,0)==doctest::Approx(f.stop_detail.limit_loglik).epsilon(1e-12));
     for(double a:{10.,100.,1000.}) {
       const double ll=cppunivariate::frechet_loglik(data,a,mu-a*sigma,a*sigma);
       CHECK(ll<f.stop_detail.loglik_upper);
     }
   } else {
     REQUIRE(f.status==cppunivariate::FrechetStatus::Ok);
     CHECK(f.lambda==1);CHECK(f.restricted==1u);
     const double p=k/20.,h=p*(1-2*p)/(std::sqrt(p*(1-p))+p);
     CHECK(f.mu==doctest::Approx(-h).epsilon(1e-12));
     CHECK(f.sigma==doctest::Approx(h*(1+h)/(p+h)).epsilon(1e-12));
   }
   const double upper=f.status==cppunivariate::FrechetStatus::Ok?f.logLik+1e-8:f.stop_detail.loglik_upper;
   for(double a:{1.,1.01,1.2,2.,5.,20.,100.})for(int j=-100;j<=100;++j) {
     const double m=-std::exp(j*.1),s=cppunivariate::frechet_scale(data,a,m);
     CHECK(cppunivariate::frechet_loglik(data,a,m,s)<=upper);
   }
 }
}

TEST_CASE("frechet: two-point certificate preserves precision and solve stops") {
 std::vector<double> x(20,1);std::fill_n(x.begin(),9,0.);
 CHECK(cppunivariate::frechet_mle(mltest::as_span(x),1e-15).status==cppunivariate::FrechetStatus::NumericalFailure);
 std::fill_n(x.begin(),9,1.);x[0]=0;
 const auto low=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,1);
 CHECK(low.status==cppunivariate::FrechetStatus::IterationFailure);
 CHECK_FALSE(low.stop_detail.budget_exhausted);
 CHECK(std::isinf(low.stop_detail.loglik_upper));
 for(double scale:{1e-100,1.,1e100}) {
   std::vector<double> y(20,3*scale);std::fill_n(y.begin(),9,2*scale);
   const auto f=cppunivariate::frechet_mle(mltest::as_span(y));
   REQUIRE(f.status==cppunivariate::FrechetStatus::Ok);
   CHECK(f.lambda==1);CHECK(f.mu>scale);CHECK(f.sigma>0);
 }
 // Constraints not containing the unconstrained winner use their own route.
 std::vector<double> y(20,1);std::fill_n(y.begin(),9,0.);
 const auto held=cppunivariate::frechet_mle(mltest::as_span(y),1e-10,100,-1);
 REQUIRE(held.status==cppunivariate::FrechetStatus::Ok);CHECK(held.mu== -1);
}

TEST_CASE("frechet: exact public scale hold preserves the certified two-point winner") {
 std::vector<double> x(16,1);std::fill_n(x.begin(),7,0.);
 const auto f=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100,NAN,NAN,.125);
 REQUIRE(f.status==cppunivariate::FrechetStatus::Ok);
 CHECK(f.sigma==.125);CHECK(f.lambda==1);CHECK(f.restricted==1u);
}

TEST_CASE("frechet: two-point Gumbel witness lost on translation stops numerically") {
 const double m=1e300,M=std::nextafter(m,INFINITY);
 std::vector<double> x(20,M);x[0]=m;
 const auto f=cppunivariate::frechet_mle(mltest::as_span(x));
 CHECK(f.status==cppunivariate::FrechetStatus::NumericalFailure);
 CHECK(f.stop_detail.limit_coef.empty());
}

TEST_CASE("frechet: two-point solver cap retains a finite global upper bound") {
 std::vector<double> x(20,1);x[0]=0;
 const auto f=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,10);
 CHECK(f.status==cppunivariate::FrechetStatus::IterationFailure);
 CHECK(std::isfinite(f.stop_detail.loglik_upper));
 CHECK_FALSE(f.stop_detail.candidates.empty());
}

TEST_CASE("frechet: tight Gumbel root precision is numerical rather than a face tie") {
 std::vector<double> x(20,1);x[0]=0;
 const auto f=cppunivariate::frechet_mle(mltest::as_span(x),1e-15,100);
 CHECK(f.status==cppunivariate::FrechetStatus::NumericalFailure);
 CHECK_FALSE(f.stop_detail.comparison_tie);
}

TEST_CASE("frechet: compatible hold failures preserve only feasible lower witnesses") {
 std::vector<double> x(16,1);std::fill_n(x.begin(),7,0.);
 const auto tight=cppunivariate::frechet_mle(mltest::as_span(x),1e-15,100,NAN,NAN,.125);
 CHECK(tight.status==cppunivariate::FrechetStatus::NumericalFailure);
 x.assign(16,1);x[0]=0;
 const auto low=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,10,NAN,NAN,.875);
 CHECK(low.status==cppunivariate::FrechetStatus::IterationFailure);
 REQUIRE(low.stop_detail.candidates.size()==1);
 CHECK(low.stop_detail.candidates[0].coef[2]==.875);
 CHECK(low.stop_detail.loglik_lower==low.stop_detail.candidates[0].loglik_lower);
 CHECK_FALSE(low.stop_detail.comparison_tie);
}

TEST_CASE("frechet: general all-free cover checks public coefficients and proper Gumbel face") {
 const auto g=mltest::load_distribution_golden("frechet");
 const auto fit=cppunivariate::frechet_mle(mltest::as_span(g.data));
 REQUIRE(fit.status==cppunivariate::FrechetStatus::Ok);
 CHECK(fit.iterations>0);
 CHECK(fit.iterations<=cppunivariate::certificate_budget(100));
 CHECK(fit.lambda==doctest::Approx(g.estimates.at("lambda")).epsilon(mltest::kGolden_frechet).scale(0));
 CHECK(fit.mu==doctest::Approx(g.estimates.at("mu")).epsilon(mltest::kGolden_frechet).scale(0));
 CHECK(fit.sigma==doctest::Approx(g.estimates.at("sigma")).epsilon(mltest::kGolden_frechet).scale(0));
 std::vector<double> x;
 for(int j=0;j<80;++j)x.push_back(-std::log(-std::log((j+.5)/80)));
 const auto face=cppunivariate::frechet_mle(mltest::as_span(x));
 REQUIRE(face.status==cppunivariate::FrechetStatus::GumbelLimit);
 REQUIRE(face.stop_detail.limit_coef.size()==2);
 CHECK(face.stop_detail.limit_coef[1]>0);
 CHECK(std::isfinite(face.stop_detail.loglik_lower));
 CHECK(std::isfinite(face.stop_detail.loglik_upper));
 CHECK(face.stop_detail.loglik_lower<=face.stop_detail.loglik_upper);
 CHECK(face.stop_detail.limit_loglik==doctest::Approx(cppunivariate::gev_loglik(mltest::as_span(x),face.stop_detail.limit_coef[0],face.stop_detail.limit_coef[1],0)).epsilon(1e-12));
 const auto stopped=cppunivariate::frechet_mle(mltest::as_span(g.data),1e-16,100);
 CHECK(stopped.status!=cppunivariate::FrechetStatus::Ok);
 CHECK_FALSE(stopped.stop_detail.comparison_tie);
 for(const auto& c:stopped.stop_detail.candidates) {
   REQUIRE(c.coef.size()==3);
   CHECK(c.coef[0]>=1);CHECK(c.coef[2]>0);
   CHECK(c.loglik_lower==doctest::Approx(cppunivariate::frechet_loglik(mltest::as_span(g.data),c.coef[0],c.coef[1],c.coef[2])).epsilon(1e-10));
 }
}

TEST_CASE("frechet: held-location delegate failures preserve numerical status") {
  const std::vector<double> data{1,2,4};
  const auto fit=cppunivariate::frechet_mle(mltest::as_span(data),1e-10,1,0);
  CHECK(fit.status==cppunivariate::FrechetStatus::IterationFailure);
}

TEST_CASE("frechet: held-location delegate preserves the uncertified restoration flag") {
  const double eps=std::numeric_limits<double>::epsilon();
  const std::vector<double> data{1,1+eps,1+2*eps,1+3*eps,1+4*eps};
  const auto fit=cppunivariate::frechet_mle(mltest::as_span(data),1.220703e-4,100,0);
  REQUIRE(fit.status==cppunivariate::FrechetStatus::Ok);
  CHECK_FALSE(fit.certified);
}

TEST_CASE("frechet: held public scale has a constrained global certificate") {
  std::vector<double> x;
  for(int i=0;i<50;++i)x.push_back(std::pow(-std::log((i+.5)/50),-.5));
  const auto r=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100,NAN,NAN,1);
  REQUIRE(r.status==cppunivariate::FrechetStatus::Ok);
  REQUIRE(r.certified);
  CHECK(r.sigma==1);
  const double h=1e-5;
  const double ga=(cppunivariate::frechet_loglik(mltest::as_span(x),r.lambda+h,r.mu,1)-cppunivariate::frechet_loglik(mltest::as_span(x),r.lambda-h,r.mu,1))/(2*h);
  const double gm=(cppunivariate::frechet_loglik(mltest::as_span(x),r.lambda,r.mu+h,1)-cppunivariate::frechet_loglik(mltest::as_span(x),r.lambda,r.mu-h,1))/(2*h);
  CHECK(std::abs(ga)<1e-3);CHECK(std::abs(gm)<1e-3);
  const double minimum=x.front();for(double& v:x)v-=minimum;
  auto fallback=r;fallback.mu-=minimum;fallback.certified=false;
  auto edge=fallback;
  const auto result=cppunivariate::frechet_held_scale_certificate(mltest::as_span(x),1e-25,1,fallback,edge);
  CHECK(result.status==fallback.status);CHECK_FALSE(result.certified);
  CHECK(result.lambda==fallback.lambda);CHECK(result.mu==fallback.mu);
  CHECK_FALSE(result.stop_detail.budget_exhausted);
}

TEST_CASE("frechet: held-scale certificate covers shape-one boundary") {
  std::vector<double> x;
  for(int i=0;i<50;++i)x.push_back(1/-std::log((i+.5)/50));
  const auto r=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100,NAN,NAN,1);
  REQUIRE(r.status==cppunivariate::FrechetStatus::Ok);
  CHECK(r.certified);CHECK(r.lambda==1);CHECK(r.sigma==1);CHECK((r.restricted&1u)!=0);
}

TEST_CASE("frechet: held-scale profile cover contracts a root at the slab midpoint") {
  std::vector<double> x;
  for(int j=0;j<500;++j)x.push_back(std::pow(-std::log((j+.5)/500),-.5));
  const auto fit=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100,NAN,NAN,1);
  REQUIRE(fit.status==cppunivariate::FrechetStatus::Ok);
  CHECK(fit.certified);
  CHECK(fit.sigma==1);
}

TEST_CASE("frechet: failed all-free coefficient inclusion retains a successful search") {
  const auto g=mltest::load_distribution_golden("frechet");
  std::vector<double> x=g.data;std::sort(x.begin(),x.end());
  const double m=x.front(),d=x.back()-m;for(double& v:x)v=(v-m)/d;
  const auto fit=cppunivariate::gev_joint_certificate(mltest::as_span(x),1e-16,100,true);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  CHECK_FALSE(fit.certified);
  CHECK(fit.xi>0);
  CHECK_FALSE(fit.stop_detail.budget_exhausted);
}

TEST_CASE("frechet: cancellation in a finite two-point location retains an uncertified fit") {
  const double p=.45,m=p*.1/(std::sqrt(p*(1-p))+p);
  std::vector<double> x(20,m+1);std::fill_n(x.begin(),9,m);
  const auto fit=cppunivariate::frechet_mle(mltest::as_span(x));
  REQUIRE(fit.status==cppunivariate::FrechetStatus::Ok);
  CHECK_FALSE(fit.certified);CHECK(fit.lambda==1);
  CHECK(std::abs(fit.mu)<1e-12);CHECK(std::isfinite(fit.logLik));
}

TEST_CASE("frechet: an unordered Gumbel comparison retains the finite stationary proposal") {
  const double generating_shape=.0041309589552387081;
  std::vector<double> x;
  for(int j=0;j<80;++j)x.push_back(std::expm1(-generating_shape*std::log(-std::log((j+.5)/80)))/generating_shape);
  const auto fit=cppunivariate::frechet_mle(mltest::as_span(x));
  REQUIRE(fit.status==cppunivariate::FrechetStatus::Ok);
  CHECK_FALSE(fit.certified);CHECK(fit.lambda>1e5);CHECK(std::isfinite(fit.logLik));
  const auto profile=cppunivariate::gev_profile(mltest::as_span(x),1/fit.lambda,1e-12,100);
  CHECK(std::abs(profile.score)<1e-3);
}

TEST_CASE("frechet: held-scale certificate closes n=500 within the default allowance") {
  // Uncertified before the cover's excluded basin was enlarged: the default
  // allowance went to zooming in on a basin of relative radius 2e-6.
  std::vector<double> x;
  for(int i=0;i<500;++i)x.push_back(std::pow(-std::log((i+.5)/500),-.5));
  const auto r=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100,NAN,NAN,1);
  REQUIRE(r.status==cppunivariate::FrechetStatus::Ok);
  CHECK(r.certified);CHECK(r.sigma==1);CHECK(r.restricted==0u);
  const double h=1e-5;
  const double ga=(cppunivariate::frechet_loglik(mltest::as_span(x),r.lambda+h,r.mu,1)-cppunivariate::frechet_loglik(mltest::as_span(x),r.lambda-h,r.mu,1))/(2*h);
  const double gm=(cppunivariate::frechet_loglik(mltest::as_span(x),r.lambda,r.mu+h,1)-cppunivariate::frechet_loglik(mltest::as_span(x),r.lambda,r.mu-h,1))/(2*h);
  CHECK(std::abs(ga)<1e-2);CHECK(std::abs(gm)<1e-2);
}

TEST_CASE("frechet: held-scale local refinement is independent of global coverage") {
  std::vector<double> x;for(int i=0;i<20;++i)x.push_back(std::pow(-std::log((i+.5)/20),-.5));
  const double minimum=x.front();for(double& d:x)d-=minimum;
  auto fit=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100,NAN,NAN,1);
  REQUIRE(fit.status==cppunivariate::FrechetStatus::Ok);
  fit.lambda*=1+1e-8;fit.mu*=1-1e-8;
  REQUIRE(cppunivariate::frechet_held_detail::polish(mltest::as_span(x),fit,1e-10,100));
  const auto first=fit;fit.lambda*=1+1e-8;fit.mu*=1-1e-8;
  REQUIRE(cppunivariate::frechet_held_detail::polish(mltest::as_span(x),fit,1e-10,100));
  CHECK(std::abs(fit.lambda-first.lambda)<1e-11*fit.lambda);
  CHECK(std::abs(fit.mu-first.mu)<1e-11);
  CHECK_FALSE(cppunivariate::frechet_held_detail::polish(mltest::as_span(x),fit,1e-17,100));
}

#include "cppunivariate/distributions/gev/dpqr.hpp"
TEST_CASE("frechet: uncertified near-Gumbel coefficients meet the local accuracy contract") {
  // Independent 70-digit roots on these exact binary64 quantile samples:
  // combination-seam-reference-{native,double}.jsonl in TASK-174 evidence.
  // Point j is expm1(s*g)/s with g=-log(-log((j+.5)/80)) and s=.0041309589552387081
  // or .0041302801977122581. The values are written out because one-ulp changes in
  // the data move the root by 3e-9 here, and maths libraries differ by that much (#127).
  const std::vector<std::pair<double,std::vector<double>>> cases={
      {1440050.7584512701,{
      -1.6189230764809039,-1.3764890989936269,-1.2397395641516866,-1.1381138888787685,-1.0547733307980507,
      -0.98280035359354911,-0.91862475327220883,-0.8601437841106534,-0.80600587810266477,-0.75528618939615222,
      -0.70732123358904442,-0.66161701669957917,-0.61779450115236478,-0.57555548876378637,-0.53466034333442847,
      -0.49491291667904463,-0.45615003649854502,-0.41823398293631653,-0.38104698101451889,-0.34448708753514184,
      -0.30846506408510482,-0.27290196100615138,-0.23772722278484595,-0.2028771816528859,-0.16829384407073214,
      -0.13392390073726562,-0.099717908881418807,-0.065629608422501165,-0.031615342801100052,0.0023664380182889283,
      0.03635560995076588,0.070390756533386681,0.10450951122310989,0.13874886943814055,0.17314547801811403,
      0.20773590866194061,0.24255692109559354,0.27764572116537606,0.31304021870379312,0.34877928984796663,
      0.38490304848911189,0.42145313169024673,0.45847300423147869,0.49600828794033658,0.53410712216082867,
      0.57282056264269976,0.61220302733878507,0.65231279914793627,0.69321259762084375,0.73497023417336005,
      0.77765936858462237,0.82136038870911521,0.86616144069405443,0.91215964396639959,0.9594625343924279,
      1.0081897910953854,1.0584753185466811,1.1104697773080745,1.1643436865030978,1.2202912621434709,
      1.2785352129467942,1.339332797071429,1.4029835614337749,1.469839359313827,1.5403175032834393,
      1.6149183116630692,1.6942489379743793,1.7790563941954929,1.8702743840497329,1.9690915149559804,
      2.0770537863540026,2.1962243532495056,2.3294438565826785,2.4807783545816071,2.656344789245376,
      2.865974629284294,3.1270034156466675,3.4746037454406737,3.9997972283573699,5.1255493964841445}},
      {1440049688.4791629,{
      -1.6189239679526011,-1.3764897432445962,-1.2397400866541737,-1.1381143291678366,-1.0547737089224816,
      -0.98280068184291547,-0.91862504002726897,-0.86014403549709428,-0.80600609882368834,-0.75528638319891739,
      -0.70732140354701112,-0.661617165393797,-0.61779463079342301,-0.57555560127701422,-0.53466044042132821,
      -0.49491299986278731,-0.45615010715845705,-0.41823404233455896,-0.3810470303171099,-0.34448712782880014,
      -0.30846509639095737,-0.27290198629105272,-0.23772724197085882,-0.20287719562533213,-0.16829385368512373,
      -0.13392390682535418,-0.099717912256549857,-0.065629609884420959,-0.03161534314033404,0.0023664380163884034,
      0.036355609502221116,0.070390754851975879,0.1045095075168677,0.13874886290592367,0.17314546784618237,
      0.20773589402050721,0.2425569011352976,0.27764569501363351,0.31304018546097861,0.34877924858337694,
      0.38490299823665841,0.42145307144381883,0.45847293293991298,0.49600820450191874,0.53410702541724342,
      0.57282045137233328,0.6122029002492626,0.65231265486776335,0.69321243468999139,0.7349700510326006,
      0.77765916356338682,0.82136016001159373,0.86616118638319428,0.91215936194538039,0.95946222238309042,
      1.0081894466129566,1.0584749388699657,1.1104693594440593,1.1643432271446059,1.2202907576180964,
      1.2785346591547904,1.3393321894094445,1.402982894700243,1.4698386275902517,1.5403166997835462,
      1.6149174285384063,1.6942479660597805,1.779055322669753,1.8702731999738298,1.9690902026294774,
      2.0770523263926224,2.1962227212184202,2.3294420208885107,2.4807762730556058,2.6563424032448766,
      2.865971852629527,3.1270001113497559,3.4745996676316238,3.9997918285118268,5.1255405428566885}}};
  for(const auto& c:cases) {
    const std::vector<double>& x=c.second;
    const auto fit=cppunivariate::frechet_mle(mltest::as_span(x),1e-10,100);
    REQUIRE(fit.status==cppunivariate::FrechetStatus::Ok);CHECK_FALSE(fit.certified);
    CHECK(std::abs(fit.lambda/c.first-1)<1e-10);
    CHECK(std::isfinite(fit.logLik));
  }
}

TEST_CASE("frechet: restoration retains an explicit internal GEV shape hold") {
  std::vector<double> x;
  for(int j=0;j<80;++j)x.push_back(cppunivariate::distributions::qgev((j+.5)/80,0,1,.5,true,false));
  const auto fit=cppunivariate::frechet_gev_mle(mltest::as_span(x),1e-10,100,.3);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  CHECK(fit.xi==.3);
}

TEST_CASE("frechet: held scale keeps coefficient accuracy for a large shape") {
  std::vector<double> x;
  for(int j=0;j<80;++j)x.push_back(std::pow(-std::log((j+.5)/80),-1e-9));
  const double minimum=x.front();for(double& d:x)d-=minimum;
  cppunivariate::FrechetResult fit{1e9,-minimum,1,0,0,cppunivariate::FrechetStatus::Ok};
  REQUIRE(cppunivariate::frechet_held_detail::polish(mltest::as_span(x),fit,1e-10,100));
  // Independent 70-digit score root on the exact doubles, not on their
  // generating distribution (combination-held-reference-*.jsonl).
  CHECK(std::abs(fit.lambda/1008905594.239193-1)<1e-10);
  CHECK(std::abs(fit.mu+.99999999837500435)<1e-10);
}

TEST_CASE("frechet: local log ratio avoids overflow across a finite extreme gap") {
  const std::vector<double> x{0,1e308};
  cppunivariate::FrechetResult fit{1,-.5,1,0,0,cppunivariate::FrechetStatus::Ok};
  REQUIRE(cppunivariate::frechet_held_detail::polish(mltest::as_span(x),fit,1e-10,100));
  CHECK(fit.lambda==1);CHECK(fit.mu==-.5);CHECK(std::isfinite(fit.logLik));
}

TEST_CASE("frechet: centered d/p/q near the Gumbel limit on exact doubles") {
  // Independent 100-digit mpmath values on the exact binary64 inputs.
  const double rows[][8] = {
    {1000000,-1000000,1000000,0.50000012500002078,-1.1065311597126335,-0.60653065971263342,-0.7879837387044486,0.36651298774753299},
    {1000000,-999999.75,1000000,0.75000012500002078,-1.1065311597126335,-0.60653065971263342,-0.7879837387044486,0.61651298774753305},
    {1000000,-999998,1000000,2.500000125000021,-1.1065311597126335,-0.60653065971263331,-0.78798373870444882,2.3665129877475328},
    {1000000000,-1000000000,1000000000,0.50000000012500001,-1.1065306602126335,-0.60653065971263342,-0.78798373870444871,0.36651292064883018},
    {1000000000,-999999999.75,1000000000,0.75000000012500001,-1.1065306602126335,-0.60653065971263342,-0.78798373870444871,0.61651292064883023},
    {1000000000,-999999998,1000000000,2.500000000125,-1.1065306602126335,-0.60653065971263342,-0.78798373870444871,2.3665129206488302},
    {1000000000000,-1000000000000,1000000000000,0.50000000000012501,-1.1065306597131335,-0.60653065971263342,-0.78798373870444871,0.36651292058173152},
    {1000000000000,-999999999999.75,1000000000000,0.75000000000012501,-1.1065306597131335,-0.60653065971263342,-0.78798373870444871,0.61651292058173146},
    {1000000000000,-999999999998,1000000000000,2.5000000000001248,-1.1065306597131332,-0.60653065971263354,-0.78798373870444849,2.3665129205817315},
    {1000000000000000,-1000000000000000,1000000000000000,0.50000000000000011,-1.1065306597126339,-0.60653065971263342,-0.7879837387044486,0.3665129205816644},
    {1000000000000000,-999999999999999.75,1000000000000000,0.75000000000000011,-1.1065306597126339,-0.60653065971263342,-0.7879837387044486,0.6165129205816644},
    {1000000000000000,-999999999999998,1000000000000000,2.5,-1.1065306597126339,-0.60653065971263354,-0.7879837387044486,2.3665129205816644},
  };
  for(const auto& r:rows) {
    CHECK(std::abs(cppunivariate::distributions::dfrechet(r[3],r[0],r[1],r[2],true)-r[4])<4e-15*std::max(1.,std::abs(r[4])));
    for(bool lower:{false,true}) CHECK(std::abs(cppunivariate::distributions::pfrechet(r[3],r[0],r[1],r[2],lower,true)-r[lower ? 5 : 6])<4e-15);
    CHECK(std::abs(cppunivariate::distributions::qfrechet(.5,r[0],r[1],r[2],true,false)-r[7])<4e-15*std::max(1.,std::abs(r[7])));
  }
}

TEST_CASE("frechet: finite extreme distances and quantile range rescue") {
  CHECK(std::isfinite(cppunivariate::distributions::dfrechet(1e308,1,-1e308,1e308,true)));
  CHECK(std::isfinite(cppunivariate::distributions::pfrechet(1e300,1e15,-1e15,1e15,false,true)));
  CHECK(cppunivariate::distributions::dfrechet(std::nextafter(-1.,0.),1e15,-1,1,true)==-INFINITY);
  const double q=cppunivariate::distributions::qfrechet(-1000.,1,0,1e-300,false,true);
  CHECK(std::isfinite(q));
  CHECK(std::abs(std::log(q)-(1000+std::log(1e-300)))<2e-13);
}

TEST_CASE("frechet: centered quantile rescues an underflowed exponent") {
  const double p=std::nextafter(-1.,0.);
  const double q=cppunivariate::distributions::qfrechet(p,1e308,-1e308,1e308,true,true);
  CHECK(std::abs(q/(-std::log(-p))-1)<5e-16);
}

TEST_CASE("frechet: distance overflow preserves the scaled log ratio") {
  const double actual=cppunivariate::distributions::pfrechet(1e308,1e15,-1e308,1e308,false,true);
  CHECK(std::abs(actual+1e15*std::log(2.))<.25);
}

TEST_CASE("frechet: exact center quantile avoids an overflowing scale-shape ratio") {
  CHECK(cppunivariate::distributions::qfrechet(-1.,1e-300,-1e300,1e300,true,true)==0.);
}

TEST_CASE("frechet: probability rounding does not erase a near-zero quantile") {
  for(double a:{1e6,1e9,1e12,1e15}) {
    const double reference=3.3784855259134225844e-17;
    const double lower=cppunivariate::distributions::qfrechet(0.36787944117144233,a,-a,a,true,false);
    const double upper=cppunivariate::distributions::qfrechet(0.6321205588285577,a,-a,a,false,false);
    const double log_upper=cppunivariate::distributions::qfrechet(-0.4586751453870819,a,-a,a,false,true);
    CHECK(std::abs(lower/reference-1)<1e-15);
    CHECK(std::abs(upper/reference-1)<1e-15);
    CHECK(std::abs(log_upper/(-3.1167176815514802952e-17)-1)<1e-15);
  }
}

TEST_CASE("frechet: virtual distance subtraction overflow stays finite") {
  const double x=-std::ldexp(3.,970), mu=-std::numeric_limits<double>::max();
  CHECK(std::isfinite(cppunivariate::distributions::dfrechet(x,1,mu,1e308,true)));
  CHECK(std::isfinite(cppunivariate::distributions::pfrechet(x,1,mu,1e308,true,true)));
}

TEST_CASE("frechet: extreme scale rescues a multiplier beyond the half-exponent range") {
  const double scale=std::numeric_limits<double>::denorm_min();
  const double q=cppunivariate::distributions::qfrechet(-1450.,1.,0.,scale,false,true);
  CHECK(std::isnormal(q));
  CHECK(std::abs(std::log(q)-(1450.+std::log(scale)))<2e-13);
}

TEST_CASE("frechet: canceled quantile meets the backward probability contract") {
  const double input=-7.3890561137087625, mu=-999999998., sigma=1e9;
  const double center=mu+sigma;
  const double expected=-1.9991476033510408592152e-18;
  const double q=cppunivariate::distributions::qfrechet(input,1e9,mu,sigma,true,true);
  REQUIRE(std::isfinite(q));
  const double at=cppunivariate::distributions::pfrechet(q,1e9,mu,sigma,true,true);
  CHECK(std::abs(at-input)<=1e-12*std::max(1.,std::abs(input)));
  CHECK(std::abs(q-expected)<=4*std::numeric_limits<double>::epsilon()*std::max(1.,std::abs(center)));
}

TEST_CASE("frechet core classifies small samples and minimum majorities") {
  for(const std::vector<double>& x : {std::vector<double>{2},std::vector<double>{2,2,2},std::vector<double>{1,1,1,2}}) {
    const auto r=cppunivariate::frechet_mle(mltest::as_span(x));
    CHECK(cppunivariate::outcome(r).kind==cppunivariate::OutcomeKind::Nonexistence);
    CHECK(cppunivariate::outcome(r).reason==cppunivariate::OutcomeReason::Unbounded);
  }
  const std::vector<double> pair{1,2};
  const auto r=cppunivariate::frechet_mle(mltest::as_span(pair));
  CHECK(cppunivariate::outcome(r).kind==cppunivariate::OutcomeKind::Nonexistence);
  CHECK(cppunivariate::outcome(r).reason==cppunivariate::OutcomeReason::Unattained);
}

TEST_CASE("frechet a rounded held-threshold equality is not a collapse proof") {
  const std::vector<double> distinct{.1,.2},one{.1},exact{1};
  const auto a=cppunivariate::frechet_mle(mltest::as_span(distinct),1e-10,100,-1e16);
  CHECK(cppunivariate::outcome(a).reason==cppunivariate::OutcomeReason::Evaluation);
  const auto b=cppunivariate::frechet_mle(mltest::as_span(one),1e-10,100,-1e16,NAN,1e16);
  CHECK(cppunivariate::outcome(b).reason==cppunivariate::OutcomeReason::Evaluation);
  const auto c=cppunivariate::frechet_mle(mltest::as_span(exact),1e-10,100,0,NAN,1);
  CHECK(cppunivariate::outcome(c).reason==cppunivariate::OutcomeReason::Unbounded);
}

TEST_CASE("frechet underflowed normalization cannot prove a new minimum majority") {
  const std::vector<double> x{0,std::numeric_limits<double>::denorm_min(),1e308};
  const auto r=cppunivariate::frechet_mle(mltest::as_span(x));
  CHECK(cppunivariate::outcome(r).kind!=cppunivariate::OutcomeKind::Nonexistence);
  CHECK(cppunivariate::outcome(r).reason!=cppunivariate::OutcomeReason::InvalidInput);
}

TEST_CASE("frechet: held scale compares the attained edge and interior") {
  // Independent 80-decimal-digit solve on binary64 inputs, rounded to 17
  // significant digits in reference.py under the TASK-299 evaluation data.
  const std::vector<double> x39{0,0,0,.05,.05,.05,.05,39};
  const auto interior=cppunivariate::frechet_mle(mltest::as_span(x39),1e-10,100,NAN,NAN,1);
  REQUIRE(interior.status==cppunivariate::FrechetStatus::Ok);
  CHECK(interior.restricted==0);
  CHECK(interior.sigma==1);
  CHECK(interior.lambda==doctest::Approx(1.5749138895275251).epsilon(1e-10).scale(0));
  CHECK(interior.mu==doctest::Approx(-0.70401871932422438).epsilon(1e-10).scale(0));
  CHECK(interior.logLik==doctest::Approx(-11.683597333939747).epsilon(1e-12));

  const std::vector<double> x40{0,0,0,.05,.05,.05,.05,40};
  const auto edge=cppunivariate::frechet_mle(mltest::as_span(x40),1e-10,100,NAN,NAN,1);
  REQUIRE(edge.status==cppunivariate::FrechetStatus::Ok);
  const auto outcome=cppunivariate::outcome(edge);
  CHECK(outcome.certified);
  CHECK(outcome.uniqueness_known);
  CHECK(outcome.unique);
  CHECK(edge.restricted==1);
  CHECK(edge.sigma==1);
  CHECK(edge.lambda==1);
  CHECK(edge.mu==doctest::Approx(-0.47304591074665926).epsilon(1e-10).scale(0));
  CHECK(edge.logLik==doctest::Approx(-11.739306349287975).epsilon(1e-12));
}
