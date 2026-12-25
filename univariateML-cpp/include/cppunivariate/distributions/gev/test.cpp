#include "test_support.hpp"
#include "cppunivariate/distributions/gev/dpqr.hpp"
#include <vector>
#include <random>
#include <cmath>
TEST_CASE("gev: golden and independent scores") {
  const auto g=mltest::load_distribution_golden("gev");
  const auto r=cppunivariate::gev_mle(mltest::as_span(g.data));
  REQUIRE(r.status==cppunivariate::GevStatus::Ok);
  CHECK(r.mu==doctest::Approx(g.estimates.at("mu")).epsilon(mltest::kGolden_gev).scale(0));
  CHECK(r.sigma==doctest::Approx(g.estimates.at("sigma")).epsilon(mltest::kGolden_gev).scale(0));
  CHECK(r.xi==doctest::Approx(g.estimates.at("xi")).epsilon(mltest::kGolden_gev).scale(0));
  CHECK(r.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_gev).scale(0));
  double norm=0,h=1e-5;
  for(int j=0;j<3;++j) {
    double p[3]={r.mu,r.sigma,r.xi};p[j]+=h;
    double ll=cppunivariate::gev_loglik(mltest::as_span(g.data),p[0],p[1],p[2]);p[j]-=2*h;
    double score=(ll-cppunivariate::gev_loglik(mltest::as_span(g.data),p[0],p[1],p[2]))/(2*h);
    norm+=score*score;
  }
  CHECK(std::sqrt(norm)<1e-3);
}
TEST_CASE("gev: attained bounds, fixed shape and Gumbel continuity") {
  for(double k:{-.9,-.3,0.,.3,2.}) {
    std::vector<double>x;
    for(int i=0;i<400;++i)x.push_back(cppunivariate::distributions::qgev((i+.5)/400,0,2,k,true,false));
    const auto r=cppunivariate::gev_mle(mltest::as_span(x));
    REQUIRE(r.status==cppunivariate::GevStatus::Ok);
    if(k==-.9) CHECK(r.xi<-.5);
    if(k==2) CHECK(r.xi==1);
    const double h=r.xi<-.5 ? 1e-7 : 1e-5;
    auto ll=[&](double m,double s,double a){return cppunivariate::gev_loglik(mltest::as_span(x),m,s,a);};
    CHECK(std::abs((ll(r.mu+h,r.sigma,r.xi)-ll(r.mu-h,r.sigma,r.xi))/(2*h))<1e-3);
    CHECK(std::abs((ll(r.mu,r.sigma+h,r.xi)-ll(r.mu,r.sigma-h,r.xi))/(2*h))<1e-3);
    if(r.xi==-.5) CHECK(ll(r.mu,r.sigma,r.xi+h)<r.logLik);
    else if(r.xi==1) CHECK(ll(r.mu,r.sigma,r.xi-h)<r.logLik);
    else CHECK(std::abs((ll(r.mu,r.sigma,r.xi+h)-ll(r.mu,r.sigma,r.xi-h))/(2*h))<1e-3);
    for(double a:{-.5,-1e-16,0.,1e-16,1.}) {
      const auto fixed=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,a);
      CHECK(fixed.status==cppunivariate::GevStatus::Ok);
      CHECK(fixed.xi==a);
      CHECK(fixed.logLik<=r.logLik+1e-7);
    }
  }
}
TEST_CASE("gev: validation and stable dpqr") {
  std::vector<double>x{0,1,2,3,4};
  CHECK(cppunivariate::gev_mle(mltest::as_span(x),1e-10,1).status==cppunivariate::GevStatus::IterationFailure);
  CHECK(cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,1.1).status==cppunivariate::GevStatus::Ok);
  CHECK(cppunivariate::gev_mle(mltest::as_span(std::vector<double>{1,2})).status==cppunivariate::GevStatus::Ok);
  for(auto y:{std::vector<double>{1,1,2},std::vector<double>{0,0,0,1,2},std::vector<double>{1,1,1}})
    CHECK(cppunivariate::gev_mle(mltest::as_span(y)).status==cppunivariate::GevStatus::NoMLE);
  x={0,0,1,2,3};CHECK(cppunivariate::gev_mle(mltest::as_span(x)).status==cppunivariate::GevStatus::Ok);
  CHECK(cppunivariate::distributions::qgev(.5,0,1,1e-16,true,false)==doctest::Approx(.3665129205816643));
  CHECK(cppunivariate::distributions::qgev(1,0,1,-.5,true,false)==2);
  CHECK(cppunivariate::distributions::pgev(1000,0,1,0,false,true)==-1000);
}

// Dense profile oracle checks root discovery independently of the fast mesh.
// R tests separately check the analytic location/scale reduction against dgev.
TEST_CASE("gev: seeded dense-profile oracle") {
  std::mt19937_64 engine(20261029);
  for(double shape:{-.9,-.6,-.3,0.,.1,.3,.7,1.,2.})
    for(int n:{3,4,5,10,30,100,500})
      for(int replicate=0;replicate<3;++replicate) {
        std::vector<double>x;
        for(int i=0;i<n;++i) {
          const double p=(static_cast<double>(engine()>>11)+.5)/9007199254740992.;
          x.push_back(cppunivariate::distributions::qgev(p,0,1,shape,true,false));
        }
        std::sort(x.begin(),x.end());
        const double origin=x.front(),range=x.back()-origin;
        for(double &v:x) v=(v-origin)/range;
        const auto data=mltest::as_span(x);
        const auto fit=cppunivariate::gev_mle(data);
        CAPTURE(shape);CAPTURE(n);CAPTURE(replicate);
        REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
        const int cells=256;
        double best=-std::numeric_limits<double>::infinity();
        auto evaluate=[&](double k){return cppunivariate::gev_profile(data,k,1e-12,150).fit.logLik;};
        double before=evaluate(-1),prev=evaluate(-1+2.0/cells);
        best=std::max(before,prev);
        for(int j=2;j<=cells;++j) {
          const double k=-1+2.0*j/cells,next=evaluate(k);
          best=std::max(best,next);
          if(prev>before && prev>next) {
            double lo=k-4./cells,hi=k;
            for(int step=0;step<50;++step) {
              const double a=lo+(hi-lo)*.3819660112501051,b=hi-(hi-lo)*.3819660112501051;
              if(evaluate(a)>evaluate(b)) hi=b; else lo=a;
            }
            best=std::max(best,evaluate((lo+hi)/2));
          }
          before=prev;prev=next;
        }
        CHECK(std::abs(fit.logLik-best)<1e-7);
      }
}
TEST_CASE("gev: clustered samples and affine equivariance") {
  for(auto x:{std::vector<double>{0,1e-12,1},std::vector<double>{0,0,1,2,3},
              std::vector<double>{0,1,2,3,3},std::vector<double>{0,1,1,1,2,3,4}}) {
    const auto fit=cppunivariate::gev_mle(mltest::as_span(x));
    REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
    const auto data=mltest::as_span(x);
    for(double k:{-.5,-.3,0.,.3,1.}) {
      const auto fixed=cppunivariate::gev_mle(data,1e-10,100,k);
      CHECK(fixed.status==cppunivariate::GevStatus::Ok);
      CHECK(fit.logLik>=fixed.logLik-1e-7);
    }
  }
  std::vector<double>x{-2,-.4,0,.3,1,4};
  const auto fit=cppunivariate::gev_mle(mltest::as_span(x));
  for(double scale:{1e-100,1e100}) {
    auto y=x;for(double &v:y)v=scale*(10+v);
    const auto other=cppunivariate::gev_mle(mltest::as_span(y));
    REQUIRE(other.status==cppunivariate::GevStatus::Ok);
    CHECK(other.mu/scale-10==doctest::Approx(fit.mu).epsilon(1e-7));
    CHECK(other.sigma/scale==doctest::Approx(fit.sigma).epsilon(1e-7));
    CHECK(other.xi==doctest::Approx(fit.xi).epsilon(1e-7));
    CHECK(other.logLik+x.size()*std::log(scale)==doctest::Approx(fit.logLik).epsilon(1e-7));
  }
}

// Independent high-precision oracle; see quality/truth.py.
// Current failures: notes/evaluations/2026-10-29-dpqr-truth/summary.csv.
TEST_CASE("gev: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("gev",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dgev(x, p[0], p[1], p[2], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::pgev(x, p[0], p[1], p[2], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qgev(x, p[0], p[1], p[2], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rgev(rng, p[0], p[1], p[2]); });
}

TEST_CASE("gev: only minimum ties control fixed-shape collapse") {
  for (auto x : {std::vector<double>{0,1,1,2}, std::vector<double>{0,1,2,2,2}, std::vector<double>{0,0,1,2}}) {
    for(double xi:{-.5,0.,.3})
      CHECK(cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,xi).status==cppunivariate::GevStatus::Ok);
  }
  const std::vector<double> x{0,0,0,1};
  CHECK(cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,.5).status==cppunivariate::GevStatus::NoMLE);
  CHECK(cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,0).status==cppunivariate::GevStatus::Ok);
}

TEST_CASE("gev: all new hold subsets preserve held coefficients and scores") {
 const double nan=std::numeric_limits<double>::quiet_NaN();
 const std::vector<double> x{-.7,-.2,0,.4,.8,1.5,3};
 const auto data=mltest::as_span(x);
 for(int mask:{1,2,3,5,6,7}) {
   const double mu=mask&1 ? .1 : nan,sigma=mask&2 ? 1.3 : nan,xi=mask&4 ? .2 : nan;
   const auto f=cppunivariate::gev_mle(data,1e-10,150,xi,mu,sigma);
   CAPTURE(mask);
   REQUIRE(f.status==cppunivariate::GevStatus::Ok);
   if(mask&1) CHECK(f.mu==mu);
   if(mask&2) CHECK(f.sigma==sigma);
   if(mask&4) CHECK(f.xi==xi);
   CHECK(f.logLik==doctest::Approx(cppunivariate::gev_loglik(data,f.mu,f.sigma,f.xi)));
   for(int j=0;j<3;++j) if(!(mask&(1<<j))) {
     if(j==2 && (f.xi==-.5 || f.xi==1)) continue;
     double p[3]={f.mu,f.sigma,f.xi};const double h=1e-5;
     p[j]+=h;const double plus=cppunivariate::gev_loglik(data,p[0],p[1],p[2]);
     p[j]-=2*h;const double minus=cppunivariate::gev_loglik(data,p[0],p[1],p[2]);
     CHECK(std::abs((plus-minus)/(2*h))<1e-3);
   }
 }
 const std::vector<double> one{1};
 const auto f=cppunivariate::gev_mle(mltest::as_span(one),1e-10,100,0,nan,2);
 CHECK(f.status==cppunivariate::GevStatus::Ok);
 CHECK(f.mu==1);
 CHECK(cppunivariate::gev_mle(data,1e-10,1,nan,0,1).status==cppunivariate::GevStatus::IterationFailure);
 CHECK(cppunivariate::gev_mle(data,1e-10,100,.3,0,-1).status==cppunivariate::GevStatus::InvalidData);
}


// Generating mpmath snippet (binary64 inputs retained exactly):
// import mpmath as mp; mp.mp.dps=100
// xi=mp.mpf(0.3)
// for lp in [-800,-10000]:
//     y=-mp.log(-mp.log1p(-mp.exp(lp)))
//     print(mp.expm1(xi*y)/xi)
TEST_CASE("gev: targeted tail and endpoint regressions") {
  CHECK(cppunivariate::distributions::qgev(-800.0, 0.0, 1.0, 0.3, false, true) == doctest::Approx(5.669625878558571e+104).epsilon(1e-10));
  CHECK(cppunivariate::distributions::qgev(-10000.0, 0.0, 1.0, 0.3, false, true) == INFINITY);
}

// Generating mpmath snippet at the exact binary64 endpoint neighbour:
// import mpmath as mp; mp.mp.dps=100
// m,s,a=map(mp.mpf,[0.0, 0.1, 0.3]); x=mp.mpf(-0.3333333333333333)
// y=mp.log1p(a*(x-m)/s)/a
// print(-mp.log(s)-(1+a)*y-mp.exp(-y), -mp.exp(-y))
TEST_CASE("gev: exact binary64 finite-endpoint neighbour") {
  CHECK(cppunivariate::distributions::dgev(-0.3333333333333333, 0.0, 0.1, 0.3, true) == doctest::Approx(-5.827783979826188e+52).epsilon(1e-10));
  CHECK(cppunivariate::distributions::pgev(-0.3333333333333333, 0.0, 0.1, 0.3, true, true) == doctest::Approx(-5.827783979826188e+52).epsilon(1e-10));
}


TEST_CASE("gev: P3 restrictions and closed faces") {
 const std::vector<double> x{0,1,2,3,4};const auto data=mltest::as_span(x);
 const double nan=std::numeric_limits<double>::quiet_NaN();
 const auto h=cppunivariate::gev_mle(data,1e-10,100,-1);
 REQUIRE(h.status==cppunivariate::GevStatus::Ok); CHECK(h.mu==2);CHECK(h.sigma==2);
 CHECK(h.logLik==doctest::Approx(-5*(std::log(2.0)+1)));CHECK(h.restricted==0u);
 const auto s=cppunivariate::gev_mle(data,1e-10,100,-1,nan,3);
 CHECK(s.mu==doctest::Approx(1));CHECK(std::isfinite(s.logLik));
 const auto m=cppunivariate::gev_mle(data,1e-10,100,-1,0,nan);
 CHECK(m.sigma==4);CHECK(std::isfinite(m.logLik));
 const auto f=cppunivariate::gev_mle(data);REQUIRE(f.status==cppunivariate::GevStatus::Ok);
 CHECK(f.xi==-1);CHECK(f.restricted==16u);
}
TEST_CASE("gev: held shapes outside free restrictions retain proper finite laws") {
 const std::vector<double> x{0,1,2,3,4};
 const auto r=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,-2,10,5);
 CHECK(r.status==cppunivariate::GevStatus::Ok);CHECK(r.xi==-2);
 CHECK(std::isfinite(r.logLik));CHECK(r.restricted==0u);
}

// TASK-85/87: with mu and sigma both free, a minimum tied exactly at
// n/2 used to be rejected outright (InvalidData), the same as a strict
// majority tie -- conservative, since unlike a strict majority this is
// a genuinely data-dependent case: the xi->1 collapse face has a finite
// but unattained supremum (A_free = n*log(2) - n - 2*sum_{x_i>m} log(x_i-m),
// m=min(x); notes/evaluations/2026-10-29-p0-extreme.md), and an interior
// (mu, sigma, xi) point can in principle beat it (the mu-held analogue,
// "gev: only minimum ties control fixed-shape collapse" above, does
// allow both outcomes). In extensive testing for this report (>7000
// samples: every case below, plus random and handcrafted datasets
// spanning several orders of magnitude and shapes, free mu/sigma/xi),
// the interior search never once beat A_free -- every k=n/2 sample
// gave NoMLE, with the found optimum converging to A_free as xi->1 to
// within this search's own approach tolerance. No proof that A_free is
// *always* the free-location supremum at this exact tie fraction was
// found or attempted; this records strong, not conclusive, evidence
// for it. The check below is therefore written to accept either
// outcome (AGENTS.md: claims name their evidence),
// not because both are expected to occur in practice.
TEST_CASE("gev: free fit compares half-minimum ties with the free collapse face") {
  for (auto x : {std::vector<double>{0,0,1,2}, std::vector<double>{0,0,.01,100},
                 std::vector<double>{0,0,0,1,2,5}}) {
    const double m = *std::min_element(x.begin(), x.end());
    double sum_log_d = 0;
    for (double v : x) if (v > m) sum_log_d += std::log(v - m);
    const double a_free = x.size()*std::log(2.0) - static_cast<double>(x.size()) - 2.0*sum_log_d;
    const auto f = cppunivariate::gev_mle(mltest::as_span(x));
    CAPTURE(m);
    if (f.status == cppunivariate::GevStatus::Ok) {
      CHECK(f.logLik > a_free);
      // Score check (dev/validation/diagnostics.md): a genuinely interior maximum has a
      // near-zero free-coordinate gradient, not just a logLik that
      // happens to beat the face.
      double norm = 0, h = 1e-5;
      for (int j = 0; j < 3; ++j) {
        double p[3] = {f.mu, f.sigma, f.xi}; p[j] += h;
        const double plus = cppunivariate::gev_loglik(mltest::as_span(x), p[0], p[1], p[2]);
        p[j] -= 2*h;
        const double minus = cppunivariate::gev_loglik(mltest::as_span(x), p[0], p[1], p[2]);
        const double score = (plus - minus) / (2*h);
        norm += score*score;
      }
      CHECK(std::sqrt(norm) < 1e-3);
    } else {
      CHECK(f.status == cppunivariate::GevStatus::NoMLE);
    }
  }
  // A strict majority (k=3 of n=4) still diverges outright, unaffected.
  const std::vector<double> majority{0,0,0,1};
  CHECK(cppunivariate::gev_mle(mltest::as_span(majority)).status == cppunivariate::GevStatus::NoMLE);
  // Odd n: k=n/2 is never an integer, so the ordinary (strict) test
  // applies throughout; confirm the free fit still succeeds for a
  // nonconstant odd-n sample with fewer than half the points tied.
  const std::vector<double> odd{0,0,1,2,5};
  CHECK(cppunivariate::gev_mle(mltest::as_span(odd)).status == cppunivariate::GevStatus::Ok);
}

TEST_CASE("gev R7a finite endpoint closed form") {
  // xi=-1: GPD is uniform [mu,mu+sigma]; GEV has
  // f(x)=exp((x-mu)/sigma-1)/sigma for x<=mu+sigma.
  for (bool logarithm : {false,true}) {
    CHECK(cppunivariate::distributions::dgev(5,2,3,-1,logarithm) ==
          doctest::Approx(logarithm ? -std::log(3.0) : 1.0/3));
    CHECK(cppunivariate::distributions::dgev(5,2,3,-0.5,logarithm) ==
          doctest::Approx(logarithm ? -std::log(3.0)-std::log(2.0)-0.25 : 1.0/6*std::exp(-0.25)));
    for (bool lower : {false,true}) {
      CHECK(cppunivariate::distributions::pgev(5,2,3,-1,lower,logarithm) ==
            (logarithm ? (lower ? 0 : -INFINITY) : (lower ? 1 : 0)));
      CHECK(cppunivariate::distributions::qgev(logarithm ? (lower ? 0 : -INFINITY) : (lower ? 1 : 0),2,3,-1,lower,logarithm) == 5);
    }
  }
}

TEST_CASE("gev xi minus one is the closed form limit law") {
  // 0.1+0.7 rounds inside the exact binary64 support: the declared endpoint
  // still has F=1 and S=0, including on the log scale.
  for (bool lower : {false,true}) for (bool log : {false,true})
    CHECK(cppunivariate::distributions::pgev(.1+.7,.1,.7,-1,lower,log)==
          (log ? (lower?0:-INFINITY) : (lower?1:0)));

  // GPD xi=-1 is uniform; GEV xi=-1 is mu+sigma-sigma*Exp(1).
  struct HalfRng { double runif(double,double) { return .5; } } rng;
  CHECK(cppunivariate::distributions::rgev(rng,2,3,-1)==doctest::Approx(5+3*std::log(.5)));
  for (double lp : {-10000.,-10.,-1.,-.1}) {
    const double x=cppunivariate::distributions::qgev(lp,2,3,-1,true,true);
    CHECK(x==doctest::Approx(5+3*lp));
    if (lp > -100) CHECK(cppunivariate::distributions::pgev(x,2,3,-1,true,true)==doctest::Approx(lp));
  }
  for (bool log : {false,true}) {
    CHECK(cppunivariate::distributions::dgev(8,2,3,-.5,log)==(log?-INFINITY:0));
    CHECK(cppunivariate::distributions::dgev(3.5,2,3,-2,log)==INFINITY);
  }
}

#include "cppunivariate/core/inference_join.hpp"
TEST_CASE("gev: analytic covariance derivatives and subset projection") {
  const std::array<double,8> theta{0,1,0};
  const std::vector<double> x{-2,-1,-.2,0,.2,1,2};
  const auto full=cppunivariate::join_family_inference({x.data(),x.size()},"gev",theta,7);
  REQUIRE(full.status==cppunivariate::InferenceStatus::Ok);
  for(unsigned mask=0;mask<(1u<<3);++mask) {
    std::size_t emitted=0;
    const auto r=cppunivariate::join_family_inference({x.data(),x.size()},"gev",theta,mask,[&](const auto&){++emitted;});
    REQUIRE(r.status==cppunivariate::InferenceStatus::Ok);
    CHECK(emitted==x.size());
    for(std::size_t i=0;i<r.dimension;++i) {
      const auto a=r.free_indices[i];CHECK(r.score[i]==doctest::Approx(full.score[a]));
      for(std::size_t j=0;j<r.dimension;++j) {
        const auto b=r.free_indices[j];
        CHECK(r.observed[i*r.dimension+j]==doctest::Approx(full.observed[a*3+b]));
        CHECK(r.opg[i*r.dimension+j]==doctest::Approx(full.opg[a*3+b]));
      }
    }
  }
  auto bad=theta;bad[1]=0;
  CHECK(cppunivariate::join_family_inference({x.data(),x.size()},"gev",bad,1).status==cppunivariate::InferenceStatus::BoundaryOrLimit);
  CHECK(cppunivariate::join_family_inference({x.data(),x.size()},"gev",theta,1u<<3).status==cppunivariate::InferenceStatus::InvalidSubset);
}

TEST_CASE("gev: nonpositive held-shape location certificate") {
 const std::vector<double> x{-2,0,.3,1,5};const auto d=mltest::as_span(x);
 for(double a:{-1.,-.99,-.5,-.01,-1e-16,0.}) {
   const auto f=cppunivariate::gev_mle(d,1e-11,1000,a,NAN,2);
   CAPTURE(a);REQUIRE(f.status==cppunivariate::GevStatus::Ok);
   for(int j=-1000;j<=1000;++j)
     CHECK(cppunivariate::gev_loglik(d,f.mu+j*.01,2,a)<=f.logLik+1e-8);
 }
 const auto b=cppunivariate::gev_mle(d,1e-10,1,-.3,NAN,2);
 CHECK(b.status==cppunivariate::GevStatus::IterationFailure);
 CHECK_FALSE(b.stop_detail.budget_exhausted);
 const std::vector<double> one{2};
 const auto c=cppunivariate::gev_mle(mltest::as_span(one),1e-10,100,-.5,NAN,2);
 CHECK(c.status==cppunivariate::GevStatus::Ok);
 CHECK(c.mu==doctest::Approx(2+2*(1-std::sqrt(.5))/(-.5)).epsilon(1e-9));
}

TEST_CASE("gev: location budget witness is restored to original units") {
 const std::vector<double> x{100,102,102.3,103,107};
 const auto f=cppunivariate::gev_mle(mltest::as_span(x),1e-10,1,-.3,NAN,2);
 REQUIRE(f.status==cppunivariate::GevStatus::IterationFailure);
 REQUIRE(f.stop_detail.candidates.size()==1);
 const auto c=f.stop_detail.candidates[0];
 CHECK(c.coef[1]==2);
 CHECK(c.loglik_lower==doctest::Approx(cppunivariate::gev_loglik(mltest::as_span(x),c.coef[0],c.coef[1],c.coef[2])).epsilon(1e-12));
}

TEST_CASE("gev: unrepresentable restored location stops numerically") {
 const std::vector<double> x{1e300};
 const auto f=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,-.3,NAN,1);
 CHECK(f.status==cppunivariate::GevStatus::NumericalFailure);
}

TEST_CASE("gev: certified location can lie outside the legacy transformed search window") {
 const auto g=mltest::load_distribution_golden("frechet");
 const auto d=mltest::as_span(g.data);
 const auto f=cppunivariate::gev_mle(d,1e-10,100,-.3,NAN,2);
 REQUIRE(f.status==cppunivariate::GevStatus::Ok);
 const double M=*std::max_element(g.data.begin(),g.data.end());
 const double t=1+f.xi*(M-f.mu)/f.sigma;
 CHECK(std::log(t)/f.xi>32);
 double score=0;
 for(double v:g.data) {
   const double z=(v-f.mu)/f.sigma,ti=1+f.xi*z;
   score+=(1+f.xi-std::exp(-cppunivariate::gev_log_ratio(z,f.xi)))/ti;
 }
 CHECK(std::abs(score)<1e-3);
}

TEST_CASE("gev: rounded solver witness bounds include its original-coordinate likelihood") {
 const double origin=1e300,next=std::nextafter(origin,INFINITY),last=std::nextafter(next,INFINITY);
 const std::vector<double> x{origin,next,last};
 const auto f=cppunivariate::gev_mle(mltest::as_span(x),1e-10,1,-.3,NAN,next-origin);
 REQUIRE(f.status==cppunivariate::GevStatus::IterationFailure);
 REQUIRE(f.stop_detail.candidates.size()==1);
 const auto& c=f.stop_detail.candidates[0];
 const double ll=cppunivariate::gev_loglik(mltest::as_span(x),c.coef[0],c.coef[1],c.coef[2]);
 CHECK(std::isfinite(ll));CHECK(c.loglik_lower<=ll);CHECK(c.loglik_upper>=ll);
}

TEST_CASE("gev: half-minimum pair bound distinguishes attainment") {
 for(auto x:{std::vector<double>{0,0,1,2},std::vector<double>{0,0,.01,100},std::vector<double>{-1e308,-1e308,0,1e308}}) {
   const auto f=cppunivariate::gev_mle(mltest::as_span(x));
   CHECK(f.status==cppunivariate::GevStatus::NoMLE);
   CHECK(std::isfinite(f.stop_detail.loglik_upper));
   CHECK(f.stop_detail.loglik_lower==f.stop_detail.loglik_upper);
 }
 for(double scale:{1e-100,1.,1e100}) {
   const std::vector<double> x{2*scale,2*scale,6*scale,6*scale};
   const auto f=cppunivariate::gev_mle(mltest::as_span(x));
   REQUIRE(f.status==cppunivariate::GevStatus::Ok);
   CHECK(f.xi== -1);CHECK(f.mu==4*scale);CHECK(f.sigma==doctest::Approx(2*scale).epsilon(1e-15));
   CHECK(f.restricted==16u);
 }
}

TEST_CASE("gev: shape-only global coverage and nonunique flat likelihood") {
 for(auto x:{std::vector<double>{.1,.2,.3},std::vector<double>{-.3,-.2,-.1},
             std::vector<double>{-.5,-.3,0,.2,.5},std::vector<double>{-.7,-.2,0,.4,.8,1.5,3}}) {
   const auto data=mltest::as_span(x);
   const auto f=cppunivariate::gev_mle(data,1e-10,1000,NAN,.1,1.3);
   REQUIRE(f.status==cppunivariate::GevStatus::Ok);
   CHECK(f.mu==.1);CHECK(f.sigma==1.3);
   for(int j=0;j<=4000;++j)
     CHECK(cppunivariate::gev_loglik(data,.1,1.3,-1+j/2000.)<=f.logLik+1e-10);
 }
 const std::vector<double> x{4,4,4};
 const auto f=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,NAN,4,2);
 REQUIRE(f.status==cppunivariate::GevStatus::Ok);
 CHECK(f.xi==0);
 for(double xi:{-1.,-.5,0.,.5,1.})CHECK(cppunivariate::gev_loglik(mltest::as_span(x),4,2,xi)==f.logLik);
 const std::vector<double> y{-.5,-.3,0,.2,.5};
 const auto stop=cppunivariate::gev_mle(mltest::as_span(y),1e-10,1,NAN,0,1);
 CHECK(stop.status==cppunivariate::GevStatus::IterationFailure);
 CHECK(std::isinf(stop.stop_detail.loglik_upper));
}

TEST_CASE("gev: half-tie attained maximum survives an overflowing data range") {
 const std::vector<double> x{-1e308,-1e308,1e308,1e308};
 const auto f=cppunivariate::gev_mle(mltest::as_span(x));
 REQUIRE(f.status==cppunivariate::GevStatus::Ok);
 CHECK(f.mu==0);CHECK(f.sigma==1e308);CHECK(f.xi== -1);
 CHECK(std::isfinite(f.logLik));
}

TEST_CASE("gev: shape-only common reverse endpoint attains the uniform density bound") {
 const std::vector<double> x{6,6,6};
 const auto f=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,NAN,4,2);
 REQUIRE(f.status==cppunivariate::GevStatus::Ok);
 CHECK(f.xi== -1);CHECK(f.logLik==doctest::Approx(-3*std::log(2.)));
}

TEST_CASE("gev: held-minimum half ties use the sharp tail bound and retain attainment") {
 const std::vector<double> unequal{0,0,1,2},equal{0,0,2,2};
 const auto a=cppunivariate::gev_mle(mltest::as_span(unequal),1e-10,100,NAN,0);
 REQUIRE(a.status==cppunivariate::GevStatus::NoMLE);
 CHECK(a.stop_detail.loglik_upper==doctest::Approx(-2-2*std::log(2.)));
 CHECK(a.stop_detail.loglik_lower==a.stop_detail.loglik_upper);
 for(double scale:{std::numeric_limits<double>::quiet_NaN(),2.}) {
   const auto f=cppunivariate::gev_mle(mltest::as_span(equal),1e-10,100,NAN,0,scale);
   REQUIRE(f.status==cppunivariate::GevStatus::Ok);
   CHECK(f.mu==0);CHECK(f.sigma==2);CHECK(f.xi== -1);
   CHECK(f.logLik==doctest::Approx(-2-4*std::log(2.)));
 }
 const std::vector<double> wide{-1e308,-1e308,0,1e308};
 const auto w=cppunivariate::gev_mle(mltest::as_span(wide),1e-10,100,NAN,-1e308);
 CHECK(w.status==cppunivariate::GevStatus::NoMLE);
 CHECK(std::isfinite(w.stop_detail.loglik_upper));
}

TEST_CASE("gev: two-point certificate uses counts and a stable midpoint") {
 std::vector<double> x(10001,1);x[0]=0;
 const auto f=cppunivariate::gev_mle(mltest::as_span(x));
 REQUIRE(f.status==cppunivariate::GevStatus::Ok);
 CHECK(f.xi== -1);
 CHECK(f.sigma==doctest::Approx(1./10001).epsilon(1e-10));
 CHECK(f.mu==doctest::Approx(1-1./10001).epsilon(1e-10));
 for(double M:{1e300,1e308}) {
   const double m=std::nextafter(-M,0.);
   const std::vector<double> y{m,m,M,M};
   const auto h=cppunivariate::gev_mle(mltest::as_span(y));
   REQUIRE(h.status==cppunivariate::GevStatus::Ok);
   CHECK(h.mu==(m+M)/2);CHECK(h.mu!=0);
 }
 const double normal=std::numeric_limits<double>::min(),tiny=std::numeric_limits<double>::denorm_min();
 const std::vector<double> y{-normal+tiny,-normal+tiny,normal,normal};
 const auto h=cppunivariate::gev_mle(mltest::as_span(y));
 CHECK(h.status==cppunivariate::GevStatus::NumericalFailure);
 const std::vector<double> centered{-9,1,1,1,1,1,1,1,1,1};
 const auto centered_fit=cppunivariate::gev_mle(mltest::as_span(centered));
 CHECK(centered_fit.status==cppunivariate::GevStatus::Ok);
 CHECK_FALSE(centered_fit.certified);
}

TEST_CASE("gev: two-point global member certifies compatible public holds") {
 const std::vector<double> x{0,2,2,2};const auto data=mltest::as_span(x);
 for(bool hm:{false,true})for(bool hs:{false,true}) {
   const auto f=cppunivariate::gev_mle(data,1e-10,100,NAN,hm?1.5:NAN,hs?.5:NAN);
   REQUIRE(f.status==cppunivariate::GevStatus::Ok);
   CHECK(f.mu==1.5);CHECK(f.sigma==.5);CHECK(f.xi== -1);CHECK(f.restricted==16u);
 }
}

TEST_CASE("gev: compatible holds require the exact count identity") {
 CHECK(cppunivariate::extreme_detail::exact_count_scale(0,2,1,4,.5));
 CHECK(cppunivariate::extreme_detail::exact_count_scale(0,1,2,16,.125));
 CHECK_FALSE(cppunivariate::extreme_detail::exact_count_scale(0,1,2,20,.1));
 CHECK_FALSE(cppunivariate::extreme_detail::exact_count_scale(0,2,1,4,std::nextafter(.5,INFINITY)));
 CHECK_FALSE(cppunivariate::extreme_detail::exact_count_scale(-1e308,1e308,1,4,5e307));
}

TEST_CASE("gev: compatible hold precision failure remains a certificate stop") {
 const std::vector<double> x{0,2,2,2};
 const auto f=cppunivariate::gev_mle(mltest::as_span(x),1e-15,100,NAN,1.5,.5);
 CHECK(f.status==cppunivariate::GevStatus::NumericalFailure);
 CHECK(std::isfinite(f.stop_detail.loglik_upper));
}

TEST_CASE("gev: joint certificate retains inner roots across the Gumbel seam") {
  std::vector<double> x{0,.03,.11,.2,.31,.6,1};
  const auto data=mltest::as_span(x);
  auto get=[&](double xi){return cppunivariate::gev_joint_detail::inner(data,xi,100);};
  for(const auto slab:{std::pair<double,double>{-.001,.001},{0,1e-12},{1e-18,2e-18}}) {
    const auto box=cppunivariate::gev_joint_detail::region(data,slab.first,slab.second,100,get,false);
    REQUIRE(box.ok);
    const auto jet=cppunivariate::gev_joint_detail::evaluate(data,{slab.first,slab.second},box.v,100);
    REQUIRE(jet.ok);
    for(double fraction:{0.,.25,.5,.75,1.}) {
      const double xi=slab.first+(slab.second-slab.first)*fraction;
      const auto root=get(xi);REQUIRE(root.ok);
      CHECK(root.v.lo>=box.v.lo-1e-13);
      CHECK(root.v.hi<=box.v.hi+1e-13);
      const auto point=cppunivariate::gev_joint_detail::evaluate(data,{xi,xi},root.v,100);
      CHECK(point.value.lo>=jet.value.lo-1e-12);
      CHECK(point.value.hi<=jet.value.hi+1e-12);
    }
  }
}

TEST_CASE("gev: joint certificate compares the closed face and isolates public coefficients") {
  std::vector<double> face{0,1,2,3,3};
  const auto f=cppunivariate::gev_mle(mltest::as_span(face));
  REQUIRE(f.status==cppunivariate::GevStatus::Ok);
  CHECK(f.xi== -1);
  CHECK((f.restricted&16u)!=0);
  const auto g=mltest::load_distribution_golden("gev");
  const auto r=cppunivariate::gev_mle(mltest::as_span(g.data));
  REQUIRE(r.status==cppunivariate::GevStatus::Ok);
  CHECK(r.iterations>0);
  CHECK(r.iterations<=cppunivariate::certificate_budget(100));
  CHECK(r.mu==doctest::Approx(g.estimates.at("mu")).epsilon(mltest::kGolden_gev).scale(0));
  CHECK(r.sigma==doctest::Approx(g.estimates.at("sigma")).epsilon(mltest::kGolden_gev).scale(0));
  CHECK(r.xi==doctest::Approx(g.estimates.at("xi")).epsilon(mltest::kGolden_gev).scale(0));
  const auto tight=cppunivariate::gev_mle(mltest::as_span(g.data),1e-16,100);
  CHECK(tight.status!=cppunivariate::GevStatus::Ok);
  CHECK_FALSE(tight.stop_detail.comparison_tie);
  CHECK_FALSE(tight.stop_detail.candidates.empty());
  for(const auto& c:tight.stop_detail.candidates) {
    REQUIRE(c.coef.size()==3);
    CHECK(c.loglik_lower==doctest::Approx(cppunivariate::gev_loglik(mltest::as_span(g.data),c.coef[0],c.coef[1],c.coef[2])).epsilon(1e-10));
  }
}

TEST_CASE("gev: negative-shape public corners retain the endpoint-gap dependency") {
  const std::vector<double> x{0,.22725282343514291,.56276665892011701,.58275143915118077,1};
  const auto fit=cppunivariate::gev_mle(mltest::as_span(x));
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  CHECK(fit.mu==doctest::Approx(.35972611509033436).epsilon(1e-10));
  CHECK(fit.sigma==doctest::Approx(.33733043138434093).epsilon(1e-10));
  CHECK(fit.xi==doctest::Approx(-.31554486140157456).epsilon(1e-10));
  CHECK_FALSE(fit.stop_detail.budget_exhausted);
}

TEST_CASE("gev: positive pivot slabs expand the nuisance bracket inside support") {
  const std::vector<double> x{0,.001,.01,.03,1};
  const auto data=mltest::as_span(x);
  auto get=[&](double xi){return cppunivariate::gev_joint_detail::inner(data,xi,100);};
  const auto region=cppunivariate::gev_joint_detail::region(data,.001,.25,100,get,false);
  REQUIRE(region.ok);
  CHECK(region.v.lo>0);
  for(double xi:{.001,.05,.15,.25}) {
    const auto root=get(xi);REQUIRE(root.ok);
    CHECK(root.v.lo>=region.v.lo);
    CHECK(root.v.hi<=region.v.hi);
  }
}

TEST_CASE("gev: nuisance-only bounds contain independently accumulated scores and curvature") {
  const std::vector<double> x{0,.000001,.03,.2,.7,1};
  const auto data=mltest::as_span(x);
  for(double left:{-.8,-.001,0.,.2,.9}) {
    const double right=left+.001;
    const double low=1.2,high=1.21;
    const auto box=cppunivariate::gev_joint_detail::nuisance_evaluate(data,{left,right},{low,high},100);
    REQUIRE(box.ok);
    for(double xi:{left,(left+right)/2,right})for(double v:{low,(low+high)/2,high}) {
      long double E=0,A=0,B=0,C=0,S=0,T=0;
      for(double d:x) {
        const long double k=xi,u=v,t=u+k*d;
        const long double L=k==0?d/u:std::log1p(k*d/u)/k;
        const long double lv=-d/(u*t),lvv=d*(2*u+k*d)/(u*u*t*t),e=std::exp(-L);
        E+=e;A+=e*lv;B+=e*lvv;C+=e*lv*lv;S+=lv;T+=lvv;
      }
      const long double score=-1/static_cast<long double>(v)+A/E-(1+static_cast<long double>(xi))*S/x.size();
      const long double curvature=1/(static_cast<long double>(v)*v)+(B-C)/E+(A/E)*(A/E)
          -(1+static_cast<long double>(xi))*T/x.size();
      CHECK(score>=box.v.lo);CHECK(score<=box.v.hi);
      CHECK(curvature>=box.vv.lo);CHECK(curvature<=box.vv.hi);
    }
  }
}

TEST_CASE("gev: audit-support case 2682 public coordinates") {
  const std::vector<double> x{-0.6514892575075315,0.7190118994986324,1.1956145927670203};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,NAN,0.006623074223695902,NAN);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  if(fit.status==cppunivariate::GevStatus::Ok) {
    double raw=0;
    for(double z:x) {
      const double residual=cppunivariate::special::support_residual(z,fit.mu,fit.sigma,fit.xi);
      CHECK((residual>0 || (fit.xi== -1 && residual==0)));
      raw+=cppunivariate::distributions::dgev(z,fit.mu,fit.sigma,fit.xi,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("gev: audit-support case 2695 public coordinates") {
  const std::vector<double> x{0.7950005938035326,0.7950013888057164,0.7950021838079002,0.795002978810084,0.7950037738122678};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,NAN,0.006623074223695902,NAN);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  if(fit.status==cppunivariate::GevStatus::Ok) {
    double raw=0;
    for(double z:x) {
      const double residual=cppunivariate::special::support_residual(z,fit.mu,fit.sigma,fit.xi);
      CHECK((residual>0 || (fit.xi== -1 && residual==0)));
      raw+=cppunivariate::distributions::dgev(z,fit.mu,fit.sigma,fit.xi,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("gev: audit-support case 2707 public coordinates") {
  const std::vector<double> x{-6.514892575075315e-151,7.190118994986324e-151,1.1956145927670203e-150,2.1354437992679257e-152,1.33255002155901e-150,9.99055037892868e-151,4.443082381781675e-151,1.784490546684275e-150,7.950021838079003e-151,1.1415363726467913e-150,-6.653630472986568e-151,-8.686654093177045e-151};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,NAN,NAN,0.9955800131732704);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  if(fit.status==cppunivariate::GevStatus::Ok) {
    double raw=0;
    for(double z:x) {
      const double residual=cppunivariate::special::support_residual(z,fit.mu,fit.sigma,fit.xi);
      CHECK((residual>0 || (fit.xi== -1 && residual==0)));
      raw+=cppunivariate::distributions::dgev(z,fit.mu,fit.sigma,fit.xi,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("gev: audit-support case 10949 public coordinates") {
  const std::vector<double> x{-3.2212091334838218,-3.221208133483822,-3.221207133483822,-3.221205133483822,-3.221201133483822};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,NAN,NAN,0.9955800131732704);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  if(fit.status==cppunivariate::GevStatus::Ok) {
    double raw=0;
    for(double z:x) {
      const double residual=cppunivariate::special::support_residual(z,fit.mu,fit.sigma,fit.xi);
      CHECK((residual>0 || (fit.xi== -1 && residual==0)));
      raw+=cppunivariate::distributions::dgev(z,fit.mu,fit.sigma,fit.xi,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("gev: audit-support case 10957 public coordinates") {
  const std::vector<double> x{-3.221210133483815,-3.2212101334838077,-3.2212101334838006,-3.2212101334837864,-3.221210133483758};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,0.30843601546572924,NAN,NAN);
  REQUIRE(fit.status==cppunivariate::GevStatus::NumericalFailure);
  if(fit.status==cppunivariate::GevStatus::Ok) {
    double raw=0;
    for(double z:x) {
      const double residual=cppunivariate::special::support_residual(z,fit.mu,fit.sigma,fit.xi);
      CHECK((residual>0 || (fit.xi== -1 && residual==0)));
      raw+=cppunivariate::distributions::dgev(z,fit.mu,fit.sigma,fit.xi,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("gev: audit-support case 10965 public coordinates") {
  const std::vector<double> x{-3.221210133482822,-3.2212101334818217,-3.221210133480822,-3.221210133478822,-3.221210133474822};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,0.30843601546572924,0.006623074223695902,0.9955800131732704);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  if(fit.status==cppunivariate::GevStatus::Ok) {
    double raw=0;
    for(double z:x) {
      const double residual=cppunivariate::special::support_residual(z,fit.mu,fit.sigma,fit.xi);
      CHECK((residual>0 || (fit.xi== -1 && residual==0)));
      raw+=cppunivariate::distributions::dgev(z,fit.mu,fit.sigma,fit.xi,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("gev: audit-support case 10966 public coordinates") {
  const std::vector<double> x{-3.221210133483815,-3.2212101334838077,-3.2212101334838006,-3.2212101334837864,-3.221210133483758};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,0.30843601546572924,0.006623074223695902,0.9955800131732704);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  if(fit.status==cppunivariate::GevStatus::Ok) {
    double raw=0;
    for(double z:x) {
      const double residual=cppunivariate::special::support_residual(z,fit.mu,fit.sigma,fit.xi);
      CHECK((residual>0 || (fit.xi== -1 && residual==0)));
      raw+=cppunivariate::distributions::dgev(z,fit.mu,fit.sigma,fit.xi,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("gev: audit-support case 2708 public coordinates") {
  const std::vector<double> x{-6.514892575075315e+149,7.190118994986324e+149,1.1956145927670203e+150,2.1354437992679258e+148,1.33255002155901e+150,9.99055037892868e+149,4.443082381781675e+149,1.784490546684275e+150,7.950021838079002e+149,1.1415363726467912e+150,-6.653630472986568e+149,-8.686654093177046e+149};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,NAN,NAN,0.9955800131732704);
  REQUIRE(fit.status==cppunivariate::GevStatus::NumericalFailure);
  if(fit.status==cppunivariate::GevStatus::Ok) {
    double raw=0;
    for(double z:x) {
      const double residual=cppunivariate::special::support_residual(z,fit.mu,fit.sigma,fit.xi);
      CHECK((residual>0 || (fit.xi== -1 && residual==0)));
      raw+=cppunivariate::distributions::dgev(z,fit.mu,fit.sigma,fit.xi,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("gev: audit-support case 2772 public coordinates") {
  const std::vector<double> x{-6.514892575075315e+149,7.190118994986324e+149,1.1956145927670203e+150,2.1354437992679258e+148,1.33255002155901e+150,9.99055037892868e+149,4.443082381781675e+149,1.784490546684275e+150,7.950021838079002e+149,1.1415363726467912e+150,-6.653630472986568e+149,-8.686654093177046e+149};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,0.30843601546572924,NAN,0.9955800131732704);
  REQUIRE(fit.status==cppunivariate::GevStatus::NumericalFailure);
  if(fit.status==cppunivariate::GevStatus::Ok) {
    double raw=0;
    for(double z:x) {
      const double residual=cppunivariate::special::support_residual(z,fit.mu,fit.sigma,fit.xi);
      CHECK((residual>0 || (fit.xi== -1 && residual==0)));
      raw+=cppunivariate::distributions::dgev(z,fit.mu,fit.sigma,fit.xi,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("gev: audit-support case 2788 public coordinates") {
  const std::vector<double> x{-6.514892575075315e+149,7.190118994986324e+149,1.1956145927670203e+150,2.1354437992679258e+148,1.33255002155901e+150,9.99055037892868e+149,4.443082381781675e+149,1.784490546684275e+150,7.950021838079002e+149,1.1415363726467912e+150,-6.653630472986568e+149,-8.686654093177046e+149};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,0.30843601546572924,0.006623074223695902,0.9955800131732704);
  REQUIRE(fit.status==cppunivariate::GevStatus::InvalidData);
  if(fit.status==cppunivariate::GevStatus::Ok) {
    double raw=0;
    for(double z:x) {
      const double residual=cppunivariate::special::support_residual(z,fit.mu,fit.sigma,fit.xi);
      CHECK((residual>0 || (fit.xi== -1 && residual==0)));
      raw+=cppunivariate::distributions::dgev(z,fit.mu,fit.sigma,fit.xi,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("gev: audit-support case 10964 public coordinates") {
  const std::vector<double> x{-3.2212091334838218,-3.221208133483822,-3.221207133483822,-3.221205133483822,-3.221201133483822};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,0.30843601546572924,0.006623074223695902,0.9955800131732704);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  if(fit.status==cppunivariate::GevStatus::Ok) {
    double raw=0;
    for(double z:x) {
      const double residual=cppunivariate::special::support_residual(z,fit.mu,fit.sigma,fit.xi);
      CHECK((residual>0 || (fit.xi== -1 && residual==0)));
      raw+=cppunivariate::distributions::dgev(z,fit.mu,fit.sigma,fit.xi,true);
    }
    CHECK(std::isfinite(raw));
    CHECK(fit.logLik==doctest::Approx(raw).epsilon(1e-12));
  }
}

TEST_CASE("gev: public likelihood margin scales with its operands") {
  const std::vector<double> x{0,1e150,2e150,3e150,4e150};
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,-1,NAN,1);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  CHECK(fit.sigma==1);
  CHECK(fit.mu==4e150);
  CHECK(fit.logLik==doctest::Approx(-1e151).epsilon(1e-14));
}

TEST_CASE("gev: support repair can preserve a small scale after translation") {
  const std::vector<double> x{std::nextafter(1e8+.1,INFINITY)};
  cppunivariate::GevResult fit{1e8,.1,-1,0,0,cppunivariate::GevStatus::Ok};
  REQUIRE(cppunivariate::gev_restore_support(mltest::as_span(x),fit,false,false,1e-10,100));
  CHECK(fit.sigma==.1);
  CHECK(fit.mu==std::nextafter(1e8,INFINITY));
  CHECK(cppunivariate::special::support_residual(x[0],fit.mu,fit.sigma,fit.xi)>0);
}

TEST_CASE("gev: translated reverse exponential retains its accurate scale") {
  std::vector<double> x{1e8,1e8+.1,1e8+.2,1e8+.3,1e8+.4};
  x[1]+=std::ldexp(1.,-25);
  double scale=0;for(double v:x)scale+=(x.back()-v)/x.size();
  const auto fit=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,-1);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  CHECK(fit.sigma==doctest::Approx(scale).epsilon(1e-14));
  double ll=0;for(double v:x)ll+=cppunivariate::distributions::dgev(v,fit.mu,fit.sigma,fit.xi,true);
  CHECK(std::isfinite(ll));
  CHECK(fit.logLik==doctest::Approx(ll).epsilon(1e-12));
}

TEST_CASE("gev: closed endpoint excludes a negative residual rounded to zero") {
  const std::vector<double> x{-1,0,std::numeric_limits<double>::denorm_min()};
  const auto fit=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,-1,NAN,2);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  CHECK(fit.sigma==2);
  CHECK(fit.mu+fit.sigma>0);
  double ll=0;
  for(double v:x) {
    CHECK(cppunivariate::gev_public_contains(v,fit.mu,fit.sigma,fit.xi));
    ll+=cppunivariate::distributions::dgev(v,fit.mu,fit.sigma,fit.xi,true);
  }
  CHECK(fit.logLik==doctest::Approx(ll).epsilon(1e-12));
  const auto held=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,-1,-2,2);
  CHECK(held.status==cppunivariate::GevStatus::InvalidData);
}

TEST_CASE("gev: held nuisance global cover encloses interior maxima") {
  std::vector<double> x;
  for(int i=0;i<50;++i)x.push_back(cppunivariate::distributions::qgev((i+.5)/50,0,1,.5,true,false));
  for(bool scale:{false,true}) {
    const auto r=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,NAN,scale?NAN:0,scale?1:NAN);
    REQUIRE(r.status==cppunivariate::GevStatus::Ok);
    REQUIRE(r.certified);
    CHECK((scale?r.sigma:r.mu)==(scale?1:0));
    // Independent central differences of the public likelihood.
    const double h=1e-5;
    const double shape=(cppunivariate::gev_loglik(mltest::as_span(x),r.mu,r.sigma,r.xi+h)-cppunivariate::gev_loglik(mltest::as_span(x),r.mu,r.sigma,r.xi-h))/(2*h);
    CHECK(std::abs(shape)<1e-3);
    const double nuisance=scale?
      (cppunivariate::gev_loglik(mltest::as_span(x),r.mu+h,r.sigma,r.xi)-cppunivariate::gev_loglik(mltest::as_span(x),r.mu-h,r.sigma,r.xi))/(2*h):
      (cppunivariate::gev_loglik(mltest::as_span(x),r.mu,r.sigma+h,r.xi)-cppunivariate::gev_loglik(mltest::as_span(x),r.mu,r.sigma-h,r.xi))/(2*h);
    CHECK(std::abs(nuisance)<1e-3);
    auto fallback=r;fallback.certified=false;
    const auto unclosed=cppunivariate::gev_held_certificate(mltest::as_span(x),scale?NAN:0,scale?1:NAN,1e-25,1,fallback);
    CHECK_FALSE(unclosed.certified);
    CHECK(unclosed.status==fallback.status);
    CHECK(unclosed.mu==fallback.mu);
    CHECK(unclosed.sigma==fallback.sigma);
    CHECK(unclosed.xi==fallback.xi);
    CHECK_FALSE(unclosed.stop_detail.budget_exhausted);
  }
}

TEST_CASE("gev: constrained jets contain point jets and independent differences") {
  const std::vector<double> data{-.7,-.2,0,.1,.4,1.5};
  for(double xi:{-.3,0.,.4})for(bool hm:{false,true}) {
    const double y=hm?std::log(1.7):.1,h=1e-4;
    const auto box=cppunivariate::gev_held_detail::gev_evaluate(mltest::as_span(data),{{xi-h,xi+h},{y-h,y+h}},hm,hm?.1:1.7,100);
    REQUIRE(box.ok);
    for(double a:{xi-h,xi,xi+h})for(double b:{y-h,y,y+h}) {
      const auto p=cppunivariate::gev_held_detail::gev_evaluate(mltest::as_span(data),{{a,a},{b,b}},hm,hm?.1:1.7,100);
      REQUIRE(p.ok);
      CHECK(p.jet.v.lo>=box.jet.v.lo);CHECK(p.jet.v.hi<=box.jet.v.hi);
      for(int i=0;i<2;++i) {CHECK(p.jet.g[i].lo>=box.jet.g[i].lo);CHECK(p.jet.g[i].hi<=box.jet.g[i].hi);}
      for(int i=0;i<3;++i) {CHECK(p.jet.h[i].lo>=box.jet.h[i].lo);CHECK(p.jet.h[i].hi<=box.jet.h[i].hi);}
    }
    auto value=[&](double a,double b) {return cppunivariate::gev_loglik(mltest::as_span(data),hm?.1:b,hm?std::exp(b):1.7,a)/data.size();};
    const double g0=(value(xi+h,y)-value(xi-h,y))/(2*h),g1=(value(xi,y+h)-value(xi,y-h))/(2*h);
    CHECK(g0>=box.jet.g[0].lo);CHECK(g0<=box.jet.g[0].hi);
    CHECK(g1>=box.jet.g[1].lo);CHECK(g1<=box.jet.g[1].hi);
    const double h0=(value(xi+h,y)-2*value(xi,y)+value(xi-h,y))/(h*h);
    const double h2=(value(xi,y+h)-2*value(xi,y)+value(xi,y-h))/(h*h);
    const double h1=(value(xi+h,y+h)-value(xi+h,y-h)-value(xi-h,y+h)+value(xi-h,y-h))/(4*h*h);
    for(int i=0;i<3;++i) {const double v=i==0?h0:(i==1?h1:h2);CHECK(v>=box.jet.h[i].lo);CHECK(v<=box.jet.h[i].hi);}
  }
}

TEST_CASE("gev: moving support value envelope includes reverse exponential face") {
  const std::vector<double> data{0,.2,.7,1};
  const auto b=cppunivariate::gev_held_detail::gev_evaluate(mltest::as_span(data),{{-1,-.99},{-.001,.001}},false,1,100);
  CHECK_FALSE(b.ok);
  CHECK(b.upper>=cppunivariate::gev_loglik(mltest::as_span(data),0,1,-1)/data.size());
}

TEST_CASE("gev: constrained cover cannot certify a losing stationary maximum") {
  auto evaluate=[](cppunivariate::gev_held_detail::Box b) {
    const auto x=cppunivariate::gev_held_detail::variable(b.x,0),y=cppunivariate::gev_held_detail::variable(b.y,1);
    const auto q=cppunivariate::gev_held_detail::add(cppunivariate::gev_held_detail::mul(x,x),cppunivariate::gev_held_detail::constant(-1));
    const auto value=cppunivariate::gev_held_detail::margin(cppunivariate::gev_held_detail::add(
      cppunivariate::gev_held_detail::scale(cppunivariate::gev_held_detail::add(cppunivariate::gev_held_detail::mul(q,q),cppunivariate::gev_held_detail::mul(y,y)),-1),cppunivariate::gev_held_detail::scale(x,.1)));
    return cppunivariate::gev_held_detail::Evaluation{value,value.v.hi,true};
  };
  auto precise=[](cppunivariate::gev_held_detail::Box b,double tol) {return b.x.hi-b.x.lo<tol&&b.y.hi-b.y.lo<tol;};
  const auto result=cppunivariate::gev_held_detail::cover({{-2,2},{-2,2}},-1,0,1e-10,100,evaluate,precise);
  CHECK_FALSE(result.certified);
  REQUIRE(result.contradicted);
  CHECK(evaluate(result.competitor).jet.v.lo>evaluate(result.root).jet.v.hi);
  CHECK(result.evaluations<=cppunivariate::certificate_budget(100));
}

TEST_CASE("gev: active support face has a one-sided held-nuisance isolator") {
  const std::vector<double> x{0,1,2,3,3};
  for(bool held_mu:{false,true}) {
    const auto fit=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,NAN,held_mu?2:NAN,held_mu?NAN:1);
    REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
    CHECK(fit.certified);
    CHECK(fit.xi== -1);
    CHECK(fit.mu==doctest::Approx(2).epsilon(mltest::kFitReferenceTol).scale(0));
    CHECK(fit.sigma==doctest::Approx(1).epsilon(mltest::kFitReferenceTol).scale(0));
  }
}

TEST_CASE("gev: failed all-free coefficient inclusion retains a successful search") {
  const std::vector<double> x{0,.22725282343514291,.56276665892011701,.58275143915118077,1};
  const auto fit=cppunivariate::gev_joint_certificate(mltest::as_span(x),1e-16,100);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  CHECK_FALSE(fit.certified);
  CHECK(std::isfinite(fit.logLik));
  CHECK_FALSE(fit.stop_detail.budget_exhausted);
}

TEST_CASE("gev: held-location majority at an interior observation has a compact scale region") {
  const std::vector<double> x{-1,0,0,0,1};
  const auto fit=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,NAN,0,NAN);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  CHECK(std::isfinite(fit.logLik));
  CHECK(fit.mu==0);
}

TEST_CASE("gev: a held maximum with a tied majority has a finite scale superlevel region") {
  const std::vector<double> x{-1,0,0,0,0};
  const auto fit=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,NAN,0,NAN);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  CHECK(fit.mu==0);CHECK(fit.sigma>0);CHECK(std::isfinite(fit.logLik));
}

TEST_CASE("gev: all-free fallback rejection rechecks feasible public witnesses") {
  const std::vector<double> x{0,1,2};
  cppunivariate::GevResult r{1,1,0,0,0,cppunivariate::GevStatus::SearchContradicted};
  r.stop_detail.candidates={{{1,1,0},0,0},{{0,1,0},0,0}};
  cppunivariate::gev_verify_contradiction(mltest::as_span(x),r);
  CHECK(r.status==cppunivariate::GevStatus::SearchContradicted);
  r.stop_detail.candidates={{{1e-15,1,0},0,0},{{0,1,0},0,0}};
  cppunivariate::gev_verify_contradiction(mltest::as_span(x),r);
  CHECK(r.status==cppunivariate::GevStatus::Ok);
  CHECK_FALSE(r.certified);CHECK(r.mu==0);
}

TEST_CASE("gev: one-sided corners survive normalized support rounding and outer-cover boundaries") {
  const std::vector<std::vector<double>> cases{
    {-.55225555774106538,1.2538261877399721,.35823280453135459},
    {1.696102873837644,-1.2511415791724954,-1.142128614350542},
    {36.78357020148276,62.016500801895056,79.137895173444065},
    {.47613503331464652,2.0186627711562051,1.3293650873876488}};
  for(const auto& x:cases) {
    const auto fit=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,NAN,0,NAN);
    REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
    CHECK(fit.certified);CHECK(fit.xi== -1);CHECK(fit.mu==0);
    CHECK(fit.sigma==*std::max_element(x.begin(),x.end()));
  }
}

TEST_CASE("gev: lower-tail values exclude remote held-scale boxes across the Gumbel seam") {
  std::vector<double> x(500);
  for(std::size_t i=0;i<x.size();++i)x[i]=static_cast<double>(i)/5000;
  const auto e=cppunivariate::gev_held_detail::gev_evaluate(mltest::as_span(x),
    {{-1e-16,0},{704,705}},false,1,100);
  REQUIRE(std::isfinite(e.upper));
  CHECK(e.upper< -200);
  for(double shape:{-1e-16,0.}) {
    double value=0;
    for(double v:x)value+=cppunivariate::distributions::dgev(v,704,1,shape,true)/x.size();
    REQUIRE(std::isfinite(value));
    CHECK(value<=e.upper);
  }
}

TEST_CASE("gev: constrained cover excludes an enlarged concave basin") {
  // A strictly concave quadratic: the piecewise Hessian check covers the
  // whole domain, so no zoom toward the root is needed (251 evaluations
  // before the basin was enlarged, 28 after).
  auto quadratic=[](cppunivariate::gev_held_detail::Box b) {
    const auto x=cppunivariate::gev_held_detail::variable(b.x,0),y=cppunivariate::gev_held_detail::variable(b.y,1);
    const auto form=cppunivariate::gev_held_detail::add(cppunivariate::gev_held_detail::add(
      cppunivariate::gev_held_detail::mul(x,x),cppunivariate::gev_held_detail::mul(x,y)),cppunivariate::gev_held_detail::mul(y,y));
    const auto value=cppunivariate::gev_held_detail::margin(cppunivariate::gev_held_detail::add(
      cppunivariate::gev_held_detail::scale(form,-1),cppunivariate::gev_held_detail::scale(x,.3)));
    return cppunivariate::gev_held_detail::Evaluation{value,value.v.hi,true};
  };
  auto precise=[](cppunivariate::gev_held_detail::Box b,double tol) {return b.x.hi-b.x.lo<tol&&b.y.hi-b.y.lo<tol;};
  const auto closed=cppunivariate::gev_held_detail::cover({{-2,2},{-2,2}},1,1,1e-10,100,quadratic,precise);
  REQUIRE(closed.certified);
  CHECK(closed.root.x.lo<=.2);CHECK(closed.root.x.hi>=.2);
  CHECK(closed.root.y.lo<=-.1);CHECK(closed.root.y.hi>=-.1);
  CHECK(closed.evaluations<=100);
  // The enlarged basin must stop where concavity fails. Two wells: started at
  // the winner the cover closes on it; started at the loser it is refuted.
  auto wells=[](cppunivariate::gev_held_detail::Box b) {
    const auto x=cppunivariate::gev_held_detail::variable(b.x,0),y=cppunivariate::gev_held_detail::variable(b.y,1);
    const auto q=cppunivariate::gev_held_detail::add(cppunivariate::gev_held_detail::mul(x,x),cppunivariate::gev_held_detail::constant(-1));
    const auto value=cppunivariate::gev_held_detail::margin(cppunivariate::gev_held_detail::add(
      cppunivariate::gev_held_detail::scale(cppunivariate::gev_held_detail::add(cppunivariate::gev_held_detail::mul(q,q),cppunivariate::gev_held_detail::mul(y,y)),-1),cppunivariate::gev_held_detail::scale(x,.1)));
    return cppunivariate::gev_held_detail::Evaluation{value,value.v.hi,true};
  };
  const auto winner=cppunivariate::gev_held_detail::cover({{-2,2},{-2,2}},1,0,1e-10,100,wells,precise);
  REQUIRE(winner.certified);
  CHECK(winner.root.x.lo>1);CHECK(winner.root.x.hi<1.02);
  const auto loser=cppunivariate::gev_held_detail::cover({{-2,2},{-2,2}},-1,0,1e-10,100,wells,precise);
  CHECK_FALSE(loser.certified);CHECK(loser.contradicted);
}

TEST_CASE("gev: one-sided face basin is independent of smooth enlargement") {
  int face_queries=0;
  auto objective=[&](cppunivariate::gev_held_detail::Box b) {
    if(b.x.lo== -1) {++face_queries;return cppunivariate::gev_held_detail::Evaluation{};}
    const auto x=cppunivariate::gev_held_detail::variable(b.x,0),y=cppunivariate::gev_held_detail::variable(b.y,1);
    const auto v=cppunivariate::gev_held_detail::margin(cppunivariate::gev_held_detail::scale(
      cppunivariate::gev_held_detail::add(cppunivariate::gev_held_detail::add(x,cppunivariate::gev_held_detail::constant(1)),
        cppunivariate::gev_held_detail::mul(y,y)),-1));
    return cppunivariate::gev_held_detail::Evaluation{v,v.v.hi,true};
  };
  auto precise=[](cppunivariate::gev_held_detail::Box,double) {return true;};
  const auto result=cppunivariate::gev_held_detail::cover({{-1,1},{-2,2}},-1,0,1e-10,100,
    objective,precise,false,{{-1,-.5},{-2,2}},0);
  CHECK(result.certified);CHECK_FALSE(result.contradicted);CHECK(face_queries==0);
}

TEST_CASE("gev: numerical fallback refinement resolves coefficient error") {
  // Deliberately perturb the local solution; this test exercises the local
  // rule independently of whether the global cover closes on this sample.
  std::vector<double> x;
  for(int j=0;j<80;++j)x.push_back(cppunivariate::distributions::qgev((j+.5)/80,0,1,.3,true,false));
  auto fit=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,NAN,NAN,1);
  REQUIRE(fit.status==cppunivariate::GevStatus::Ok);
  fit.mu+=1e-7;fit.xi+=1e-7;
  REQUIRE(cppunivariate::gev_accuracy_detail::polish(mltest::as_span(x),fit,false,true,1e-10,100));
  const auto first=fit;fit.mu+=1e-8;fit.xi-=1e-8;
  REQUIRE(cppunivariate::gev_accuracy_detail::polish(mltest::as_span(x),fit,false,true,1e-10,100));
  CHECK(std::abs(fit.mu-first.mu)<1e-11);CHECK(std::abs(fit.xi-first.xi)<1e-11);
  CHECK_FALSE(cppunivariate::gev_accuracy_detail::polish(mltest::as_span(x),fit,false,true,1e-17,100));
}

TEST_CASE("gev: inactive reverse-exponential support uses the smooth edge refinement") {
  const std::vector<double> x{-.17938596721603867,.1130377306010223,-.4313460426939293};
  const double scale=-(x[0]+x[1]+x[2])/3;
  cppunivariate::GevResult fit{0,scale*(1+1e-8),-1,0,0,cppunivariate::GevStatus::Ok};
  REQUIRE(fit.sigma>x[1]);
  REQUIRE(cppunivariate::gev_accuracy_detail::polish(mltest::as_span(x),fit,true,false,1e-10,100));
  CHECK(fit.mu==0);CHECK(fit.xi== -1);
  CHECK(std::abs(fit.sigma/scale-1)<1e-11);
}

TEST_CASE("gev rejects a subnormal restoration outside coefficient tolerance") {
  const double unit=200000*std::numeric_limits<double>::denorm_min();
  const std::vector<double> x{-unit,unit,-4*unit};
  const auto all=cppunivariate::gev_mle(mltest::as_span(x));
  const auto held=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,NAN,0);
  CHECK(all.status==cppunivariate::GevStatus::NumericalFailure);
  CHECK_FALSE(all.certified);
  CHECK(held.status==cppunivariate::GevStatus::NumericalFailure);
  CHECK_FALSE(held.certified);
}

TEST_CASE("gev: singleton collapse is a core statistical outcome") {
  const std::vector<double> x{2};const auto data=mltest::as_span(x);
  const auto r=cppunivariate::gev_mle(data);
  const auto o=cppunivariate::outcome(r);
  CHECK(o.kind==cppunivariate::OutcomeKind::Nonexistence);
  CHECK(o.reason==cppunivariate::OutcomeReason::Unbounded);
}

TEST_CASE("gev: critical fixed-shape collapse has a finite unattained supremum") {
  CHECK(cppunivariate::gev_collapse_order(.3,10,3)<0);
  CHECK(cppunivariate::gev_collapse_order(std::nextafter(.3,INFINITY),10,3)>0);
  CHECK(cppunivariate::gev_collapse_order(.5,4,2)==0);
  const std::vector<double> x{0,0,0,0,1,3};
  for(double mu:std::vector<double>{NAN,0}) {
    const auto r=cppunivariate::gev_mle(mltest::as_span(x),1e-10,100,.5,mu,NAN);
    REQUIRE(r.status==cppunivariate::GevStatus::NoMLE);
    CHECK(cppunivariate::outcome(r).reason==cppunivariate::OutcomeReason::Unattained);
    CHECK(std::isfinite(r.stop_detail.loglik_lower));
    CHECK(r.finite_collapse);
    CHECK(r.stop_detail.loglik_lower<=r.stop_detail.loglik_upper);
  }
  const std::vector<double> majority{0,0,0,0,0,3};
  CHECK(cppunivariate::outcome(cppunivariate::gev_mle(mltest::as_span(majority),1e-10,100,.5)).reason==cppunivariate::OutcomeReason::Unbounded);
}

TEST_CASE("gev: structural non-uniqueness and the fully held singleton") {
  const std::vector<double> x(4, 2.0);
  const auto data=mltest::as_span(x);
  const auto fit=cppunivariate::gev_mle(data,1e-10,100,NAN,2,3);
  const auto singleton=cppunivariate::gev_mle(data,1e-10,100,0,2,3);
  const auto outcome=cppunivariate::outcome(fit);
  CHECK(outcome.kind==cppunivariate::OutcomeKind::Estimate);
  CHECK(outcome.certified);
  CHECK_FALSE(outcome.unique);
  REQUIRE(fit.maximizers.size==1);
  CHECK(std::holds_alternative<cppunivariate::Box>(fit.maximizers.pieces[0].value));
  for(double shape:{-1.,1.}) {
    const cppunivariate::Coordinates point{{2,3,shape}};
    CHECK(fit.maximizers.contains(point));
    const auto& p=point.values;
    CHECK(p[0]==2);
    CHECK(p[1]==3);
    CHECK(p[2]>=-1);
    CHECK(p[2]<=1);
    CHECK(4*cppunivariate::distributions::dgev(2,p[0],p[1],p[2],true)==doctest::Approx(fit.logLik));
  }
  CHECK(cppunivariate::outcome(singleton).kind==cppunivariate::OutcomeKind::Estimate);
  CHECK(cppunivariate::outcome(singleton).unique);
}

TEST_CASE("gev: the rounded upper endpoint at xi=-1 belongs to the support (#126)") {
  // 0.1+0.7 rounds inside the exact support and 0.1+0.2 outside it.
  for(double sigma:{.7,.2}) {
    const double top=cppunivariate::distributions::qgev(1,.1,sigma,-1,true,false);
    CHECK(top==.1+sigma);
    CHECK(cppunivariate::distributions::dgev(top,.1,sigma,-1,false)==std::exp(-std::log(sigma)));
    CHECK(cppunivariate::distributions::pgev(top,.1,sigma,-1,true,false)==1);
    const double above=std::nextafter(top,INFINITY);
    CHECK(cppunivariate::distributions::dgev(above,.1,sigma,-1,false)==0);
    CHECK(cppunivariate::distributions::pgev(above,.1,sigma,-1,false,false)==0);
  }
}
