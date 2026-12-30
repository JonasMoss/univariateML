#include "test_support.hpp"
#include "cppunivariate/distributions/cmb/mle.hpp"
#include <cstdint>
#include <vector>
#include <random>
TEST_CASE("cmb golden and moment score") {
  const auto g=mltest::load_distribution_golden("cmb");
  std::vector<int> x; for (double v:g.data) x.push_back(static_cast<int>(v));
  const auto f=cppunivariate::cmb_mle({x.data(),x.size()},10);
  REQUIRE(f.status==cppunivariate::CmbStatus::Ok);
  CHECK(f.prob==doctest::Approx(g.estimates.at("prob")).epsilon(mltest::kGolden_cmb).scale(0));
  CHECK(f.nu==doctest::Approx(g.estimates.at("nu")).epsilon(mltest::kGolden_cmb).scale(0));
  CHECK(f.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_cmb).scale(0));
  const auto t=cppunivariate::cmb_detail::Table(10,std::log(f.prob/(1-f.prob)),f.nu);
  double m=0,h=0; for (int v:x) {m+=v; h+=cppunivariate::cmb_detail::logchoose(10,v);}
  CHECK(std::abs(m/x.size()-t.mean)<1e-8);
  CHECK(std::abs(h/x.size()-t.mh)<1e-8);
}
TEST_CASE("cmb binomial and all finite-family faces") {
  for (int N:{1,5,20}) for (double p:{.01,.3,.99}) {
    double sum=0;
    for (int k=0;k<=N;++k) {
      const double lp=cppunivariate::cmb_detail::logchoose(N,k)+k*std::log(p)+(N-k)*std::log1p(-p);
      const double w=cppunivariate::distributions::dcmb(k,N,p,1);
      CHECK(w==doctest::Approx(std::exp(lp)).epsilon(1e-11)); sum+=w;
    }
    CHECK(sum==doctest::Approx(1).epsilon(1e-12));
  }
  const std::vector<int> a{2,2},b{2,3},c{0,5},d{0,1,4,5};
  CHECK(cppunivariate::cmb_mle({a.data(),a.size()},5).status==cppunivariate::CmbStatus::PointMass);
  CHECK(cppunivariate::cmb_mle({b.data(),b.size()},5).status==cppunivariate::CmbStatus::AdjacentLimit);
  CHECK(cppunivariate::cmb_mle({c.data(),c.size()},5).status==cppunivariate::CmbStatus::EndpointLimit);
  CHECK(cppunivariate::cmb_mle({d.data(),d.size()},5).status==cppunivariate::CmbStatus::Ok);
}

#include "cppunivariate/distributions/cmb/dpqr.hpp"

// Independent high-precision oracle; see quality/truth.py.
TEST_CASE("cmb: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("cmb",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dcmb(x, p[0], p[1], p[2], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::pcmb(x, p[0], p[1], p[2], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qcmb(x, p[0], p[1], p[2], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rcmb(rng, p[0], p[1], p[2]); });
}

TEST_CASE("CMB P3 endpoint and zero-size members are attained") {
 const std::vector<int> z{0,0}, top{5,5}, bad{0,1};
 const double nan=std::numeric_limits<double>::quiet_NaN();
 for(double nu:{-2.0,0.0,2.0,nan}) {
   auto r=cppunivariate::cmb_mle({z.data(),z.size()},5,1e-10,100,nan,nu);
   CHECK(r.status==cppunivariate::CmbStatus::Ok); CHECK(r.prob==0); CHECK(r.logLik==0);
   r=cppunivariate::cmb_mle({top.data(),top.size()},5,1e-10,100,nan,nu);
   CHECK(r.status==cppunivariate::CmbStatus::Ok); CHECK(r.prob==1);
 }
 CHECK(cppunivariate::cmb_mle({z.data(),z.size()},0).status==cppunivariate::CmbStatus::Ok);
 CHECK(cppunivariate::cmb_mle({bad.data(),bad.size()},5,1e-10,100,0).status==cppunivariate::CmbStatus::InvalidInput);
}

TEST_CASE("cmb: certified free-size enumeration with canonical holds") {
  const std::vector<int> x{0,1,2,2,3,5};
  for(double p : {.2,.6})for(double nu : {-2.,0.,.5,1.5}) {
    const auto f=cppunivariate::cmb_size_mle({x.data(),x.size()},p,nu);
    REQUIRE(f.fit.status==cppunivariate::CmbStatus::Ok);
    CHECK(f.fit.prob==p);CHECK(f.fit.nu==nu);
    double best=-INFINITY;int arg=0;
    for(int N=5;N<=120;++N) {
      const auto candidate=cppunivariate::cmb_mle({x.data(),x.size()},N,1e-10,100,p,nu);
      REQUIRE(candidate.status==cppunivariate::CmbStatus::Ok);
      if(candidate.logLik>best){best=candidate.logLik;arg=N;}
    }
    CHECK(f.size==arg);
    CHECK(f.fit.logLik==doctest::Approx(best).epsilon(1e-12));
  }
}

TEST_CASE("cmb: free-size endpoints, invalid controls and work exhaustion") {
  const std::vector<int> x{0,1},zero{0,0},constant{3,3},expensive{0,100};
  const double nan=std::numeric_limits<double>::quiet_NaN();
  CHECK(cppunivariate::cmb_size_mle({zero.data(),zero.size()},.3,-2).size==0);
  CHECK(cppunivariate::cmb_size_mle({constant.data(),constant.size()},1,-2).size==3);
  CHECK(cppunivariate::cmb_size_mle({x.data(),x.size()},0,1).fit.status==cppunivariate::CmbStatus::InvalidInput);
  CHECK(cppunivariate::cmb_size_mle({x.data(),x.size()},1,1).fit.status==cppunivariate::CmbStatus::InvalidInput);
  CHECK(cppunivariate::cmb_size_mle({x.data(),x.size()},nan,1).fit.status==cppunivariate::CmbStatus::InvalidInput);
  CHECK(cppunivariate::cmb_size_mle({x.data(),x.size()},.3,INFINITY).fit.status==cppunivariate::CmbStatus::InvalidInput);
  CHECK(cppunivariate::cmb_size_mle({x.data(),x.size()},.3,1,1e-10,0).fit.status==cppunivariate::CmbStatus::InvalidInput);
  CHECK(cppunivariate::cmb_size_mle({expensive.data(),expensive.size()},1e-8,1).fit.status==cppunivariate::CmbStatus::IterationFailure);
}

TEST_CASE("cmb attained point sampler ignores zero uniform") {
  // At success probability one the (possibly truncated) law is delta_size.
  struct ZeroRng { double runif(double,double) { return 0; } } rng;
  CHECK(cppunivariate::distributions::rcmb(rng,5,1,2)==5);
}

TEST_CASE("cmb TASK-134 size-cap atoms and binomial submodel") {
  for(double p:{0.,1.}) {
    const double atom=p==0?0:1e7;
    CHECK(cppunivariate::distributions::dcmb(atom,1e7,p,2)==1);
    CHECK(cppunivariate::distributions::pcmb(atom,1e7,p,2)==1);
    CHECK(cppunivariate::distributions::qcmb(.5,1e7,p,2)==atom);
    CHECK(cppunivariate::distributions::qcmb(1,1e7,p,2)==1e7);
    CHECK(cppunivariate::distributions::qcmb(0,1e7,p,2)==0);
  }
  CHECK(cppunivariate::distributions::dcmb(3,10,.3,1)==cppunivariate::distributions::dbinom(3,10,.3,false));
}

TEST_CASE("cmb TASK-134 finite geometric shortcut agrees with enumeration") {
  for(double p:{1e-12,.2,.5,.8,1-1e-12}) {
    const auto t=cppunivariate::cmb_detail::table(20,p,0);
    for(int k=0;k<=20;++k) {
      CHECK(cppunivariate::distributions::dcmb(k,20,p,0,true)==doctest::Approx(t.density(k,true)).epsilon(1e-12));
      for(bool lower:{false,true}) {
        const double actual=cppunivariate::distributions::pcmb(k,20,p,0,lower,true);
        const double expected=t.cdf(k,lower,true);
        if(std::isinf(expected)) CHECK(actual==expected);
        else CHECK(actual==doctest::Approx(expected).epsilon(1e-12));
      }
    }
    CHECK(cppunivariate::distributions::qcmb(.3,20,p,0)==t.quantile(.3,true,false));
  }
}

TEST_CASE("cmb free size with fixed dispersion bounds the full tail") {
  const std::vector<int> x{0,0,1,1,2,2,2,3,3,4};
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(double nu:{-1.,0.,.5}) {
    const auto fit=cppunivariate::cmb_size_fixed_nu_mle({x.data(),x.size()},nu);
    REQUIRE(fit.fit.status==cppunivariate::CmbStatus::Ok);
    double best=-INFINITY;int arg=-1;
    for(int N=4;N<=300;++N) {
      const auto f=cppunivariate::cmb_mle({x.data(),x.size()},N,1e-10,100,nan,nu);
      REQUIRE(f.status==cppunivariate::CmbStatus::Ok);
      if(f.logLik>best){best=f.logLik;arg=N;}
    }
    CHECK(fit.size==arg);
    CHECK(fit.fit.logLik==doctest::Approx(best).epsilon(1e-10));
    CHECK(fit.fit.nu==nu);
  }
  const std::vector<int> face{0,2}, huge{0,10000000}, constant{3,3};
  CHECK(cppunivariate::cmb_size_fixed_nu_mle({face.data(),face.size()},1).fit.status==cppunivariate::CmbStatus::FaceUnresolved);
  const std::vector<int> tie{0,0,0,0,0,0,0,0,0,6};
  CHECK(cppunivariate::cmb_size_fixed_nu_mle({tie.data(),tie.size()},0.0030483655389936895).fit.status==cppunivariate::CmbStatus::FaceTie);
  CHECK(cppunivariate::cmb_size_fixed_nu_mle({huge.data(),huge.size()},1,1e-10,1).fit.status==cppunivariate::CmbStatus::IterationFailure);
  CHECK(cppunivariate::cmb_size_fixed_nu_mle({constant.data(),constant.size()},-1).size==3);
}

TEST_CASE("cmb fixed dispersion seeded size grid") {
  std::mt19937 rng(1142026);
  std::binomial_distribution<int> draw(4,.4);
  std::vector<int> x(100);
  for(int& v:x)v=draw(rng);
  const double nan=std::numeric_limits<double>::quiet_NaN();
  const auto fit=cppunivariate::cmb_size_fixed_nu_mle({x.data(),x.size()},.5);
  REQUIRE(fit.fit.status==cppunivariate::CmbStatus::Ok);
  double best=-INFINITY;int arg=0;
  for(int N=*std::max_element(x.begin(),x.end());N<=300;++N) {
    const auto f=cppunivariate::cmb_mle({x.data(),x.size()},N,1e-10,100,nan,.5);
    REQUIRE(f.status==cppunivariate::CmbStatus::Ok);
    if(f.logLik>best){best=f.logLik;arg=N;}
  }
  CHECK(fit.size==arg);
  CHECK(fit.fit.logLik==doctest::Approx(best).epsilon(1e-10));
}

TEST_CASE("cmb free dispersion constant samples") {
  const std::vector<int> z{0,0}, c{3,3}, mixed{1,2};
  const double nan=std::numeric_limits<double>::quiet_NaN();
  auto f=cppunivariate::cmb_size_free_nu_mle({c.data(),c.size()});
  CHECK(f.fit.status==cppunivariate::CmbStatus::Ok);
  CHECK(f.size==3); CHECK(f.fit.prob==1); CHECK(f.fit.logLik==0);
  f=cppunivariate::cmb_size_free_nu_mle({z.data(),z.size()},.4);
  CHECK(f.fit.status==cppunivariate::CmbStatus::Ok); CHECK(f.size==0);
  CHECK(f.fit.prob==.4);
  CHECK(cppunivariate::cmb_size_free_nu_mle({c.data(),c.size()},.4).fit.status==cppunivariate::CmbStatus::PointMass);
  CHECK(cppunivariate::cmb_size_free_nu_mle({c.data(),c.size()},0).fit.status==cppunivariate::CmbStatus::InvalidInput);
  CHECK(cppunivariate::cmb_size_free_nu_mle({mixed.data(),mixed.size()},nan).fit.status==cppunivariate::CmbStatus::AdjacentLimit);
  CHECK(cppunivariate::cmb_size_free_nu_mle({c.data(),c.size()},nan,1e-10,0).fit.status==cppunivariate::CmbStatus::InvalidInput);
}

TEST_CASE("cmb free size and dispersion adjacent samples") {
  const std::vector<int> bernoulli{0,0,1}, adjacent{2,2,3};
  const auto fit=cppunivariate::cmb_size_free_nu_mle({bernoulli.data(),bernoulli.size()});
  CHECK(fit.fit.status==cppunivariate::CmbStatus::FaceTie);
  CHECK(cppunivariate::cmb_size_free_nu_mle({adjacent.data(),adjacent.size()}).fit.status==cppunivariate::CmbStatus::AdjacentLimit);
}

TEST_CASE("cmb free size and dispersion endpoint samples") {
  const std::vector<int> endpoints{0,0,4};
  CHECK(cppunivariate::cmb_size_free_nu_mle({endpoints.data(),endpoints.size()}).fit.status==cppunivariate::CmbStatus::EndpointLimit);
}

TEST_CASE("cmb free size symmetric held probability faces") {
  const std::vector<int> bernoulli{0,1}, adjacent{2,3}, endpoints{0,4};
  const auto fit=cppunivariate::cmb_size_free_nu_mle({bernoulli.data(),bernoulli.size()},.5);
  CHECK(fit.fit.status==cppunivariate::CmbStatus::Ok);
  CHECK(fit.size==1);
  CHECK(fit.fit.prob==.5);
  CHECK(fit.fit.logLik==doctest::Approx(-2*std::log(2.)));
  CHECK(cppunivariate::cmb_size_free_nu_mle({adjacent.data(),adjacent.size()},.5).fit.status==cppunivariate::CmbStatus::AdjacentLimit);
  CHECK(cppunivariate::cmb_size_free_nu_mle({endpoints.data(),endpoints.size()},.5).fit.status==cppunivariate::CmbStatus::EndpointLimit);
}

TEST_CASE("cmb truncated entropy dual bounds a two-coordinate grid") {
  const std::vector<int> x{0,1,2,2,3,4};
  double upper=0;std::uint64_t work=0;
  REQUIRE(cppunivariate::cmb_detail::truncated_upper({x.data(),x.size()},8,upper,work,1000000));
  for(int ia=-12;ia<=12;++ia)for(int iv=-4;iv<=12;++iv) {
    const double a=ia*.25,nu=iv*.25;
    double peak=-INFINITY;
    for(int k=0;k<=8;++k)peak=std::max(peak,k*a-nu*std::lgamma(k+1.));
    double z=0,ll=0;
    for(int k=0;k<=8;++k)z+=std::exp(k*a-nu*std::lgamma(k+1.)-peak);
    for(int v:x)ll+=v*a-nu*std::lgamma(v+1.)-peak-std::log(z);
    CHECK(ll<=upper+1e-9);
  }
  work=1000000;
  CHECK_FALSE(cppunivariate::cmb_detail::truncated_upper({x.data(),x.size()},8,upper,work,1000000));
}

TEST_CASE("cmb uniform empirical support attains the saturated likelihood") {
  const std::vector<int> x{0,0,1,1,2,2,3,3,4,4};
  const double nan=std::numeric_limits<double>::quiet_NaN();
  // Both fitted routes compare against the same fixed-parameter grid.
  std::vector<cppunivariate::CmbResult> grid;
  for(double p:{nan,.5}) {
    const auto fit=cppunivariate::cmb_size_free_nu_mle({x.data(),x.size()},p);
    REQUIRE(fit.fit.status==cppunivariate::CmbStatus::Ok);
    CHECK(fit.size==4);
    CHECK(fit.fit.prob==.5);
    CHECK(fit.fit.nu==0);
    CHECK(fit.fit.logLik==doctest::Approx(-10*std::log(5.)));
    std::size_t index = 0;
    for(int N=4;N<=30;++N)for(int i=1;i<10;++i)for(int j=-4;j<=4;++j) {
      if (index == grid.size())
        grid.push_back(cppunivariate::cmb_mle({x.data(),x.size()},N,1e-10,100,i/10.,j*.5));
      const auto& f = grid[index++];
      REQUIRE(f.status==cppunivariate::CmbStatus::Ok);
      CHECK(f.logLik<=fit.fit.logLik+1e-9);
    }
  }
}

TEST_CASE("cmb free dispersion does not return a capped size") {
  const std::vector<int> x{1,10000000};
  CHECK(cppunivariate::cmb_size_free_nu_mle({x.data(),x.size()},NAN,1e-10,1).fit.status==cppunivariate::CmbStatus::IterationFailure);
  CHECK(cppunivariate::cmb_size_free_nu_mle({x.data(),x.size()},.3,1e-10,1).fit.status==cppunivariate::CmbStatus::IterationFailure);
}

TEST_CASE("cmb fixed-size entropy dual certifies moment solves") {
  const std::vector<int> x{0,1,2,2,3,4};
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(double p:{nan,.3}) {
    const auto fit=cppunivariate::cmb_mle({x.data(),x.size()},7,1e-10,100,p,nan);
    REQUIRE(fit.status==cppunivariate::CmbStatus::Ok);
    std::uint64_t work=0;
    const auto candidate=cppunivariate::cmb_detail::size_candidate({x.data(),x.size()},7,p,1e-10,100,work,1000000);
    REQUIRE(candidate.status==cppunivariate::CmbStatus::Ok);
    CHECK(candidate.logLik==doctest::Approx(fit.logLik).epsilon(1e-8));
    double upper=0;
    REQUIRE(cppunivariate::cmb_detail::fixed_profile_upper({x.data(),x.size()},7,candidate,!std::isnan(p),upper));
    CHECK(upper>=candidate.logLik-1e-8);
    CHECK(upper-candidate.logLik<1e-7);
    work=1000000;
    CHECK(cppunivariate::cmb_detail::size_candidate({x.data(),x.size()},7,p,1e-10,100,work,1000000).status==cppunivariate::CmbStatus::IterationFailure);
  }
}

TEST_CASE("cmb adjacent observations with held symmetric probability") {
  const std::vector<int> small{0,0,1}, large{0,1,1,1,1,1,1,1,1,1};
  const auto a=cppunivariate::cmb_size_free_nu_mle({small.data(),small.size()},.5);
  const auto b=cppunivariate::cmb_size_free_nu_mle({large.data(),large.size()},.5);
  REQUIRE(a.fit.status==cppunivariate::CmbStatus::Ok);
  REQUIRE(b.fit.status==cppunivariate::CmbStatus::Ok);
  CHECK(a.size==1);CHECK(b.size==2);
  CHECK(b.fit.nu==doctest::Approx(std::log(18.)/std::log(2.)).epsilon(mltest::kFitReferenceTol).scale(0));
  for(int N=2;N<=80;++N)for(int j=-20;j<=20;++j) {
    const auto f=cppunivariate::cmb_mle({large.data(),large.size()},N,1e-10,100,.5,j*.5);
    REQUIRE(f.status==cppunivariate::CmbStatus::Ok);
    CHECK(f.logLik<=b.fit.logLik+1e-8);
  }
}

TEST_CASE("cmb adjacent held-probability face tie") {
  const std::vector<int> x{1,2};
  // The root equates the size-two profile with the size-three central face.
  const double p=.69830412636804606;
  CHECK(cppunivariate::cmb_size_free_nu_mle({x.data(),x.size()},p).fit.status==cppunivariate::CmbStatus::FaceTie);
}

TEST_CASE("cmb nonuniform free-dispersion fits agree with a size grid") {
  std::vector<int> x{0,0,1,2,3,4};
  std::mt19937 rng(1142026);
  std::shuffle(x.begin(),x.end(),rng);
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(double p:{nan,.5}) {
    const auto fit=cppunivariate::cmb_size_free_nu_mle({x.data(),x.size()},p);
    REQUIRE(fit.fit.status==cppunivariate::CmbStatus::Ok);
    double best=-INFINITY;int arg=-1;
    for(int N=4;N<=100;++N) {
      const auto f=cppunivariate::cmb_mle({x.data(),x.size()},N,1e-10,100,p,nan);
      REQUIRE(f.status==cppunivariate::CmbStatus::Ok);
      if(f.logLik>best){best=f.logLik;arg=N;}
    }
    CHECK(fit.size==arg);
    CHECK(fit.fit.logLik==doctest::Approx(best).epsilon(1e-8));
  }
}

TEST_CASE("cmb superlevel probability bounds are conservative") {
  const std::vector<int> x{0,0,1,2,3,4};
  const double B=-10;
  for(int category:{0,4}) {
    const double lower=cppunivariate::cmb_detail::observed_log_lower({x.data(),x.size()},category,B);
    const double upper_log=cppunivariate::cmb_detail::observed_log_upper({x.data(),x.size()},category,B);
    REQUIRE(std::isfinite(lower));
    const double n=double(x.size()),count=category==0?2.:1.,f=count/n;
    double saturated=2*std::log(2./6)+4*std::log(1./6);
    for(int j=1;j<1000;++j) {
      const double p=j/1000.;
      const double upper=saturated+count*std::log(p/f)+(n-count)*(std::log1p(-p)-std::log1p(-f));
      if(upper>=B) {
        CHECK(std::log(p)>=lower-1e-12);
        CHECK(std::log(p)<=upper_log+1e-12);
      }
    }
  }
}

TEST_CASE("cmb fixed-odds solver handles a near-endpoint starting step") {
  const std::vector<int> x{0,0,1,2,3,4};
  std::uint64_t work=0;
  const auto f=cppunivariate::cmb_detail::size_candidate_rescue({x.data(),x.size()},101,.5,1e-10,100,work,10000000);
  REQUIRE(f.status==cppunivariate::CmbStatus::Ok);
  double upper=0;
  REQUIRE(cppunivariate::cmb_detail::fixed_profile_upper({x.data(),x.size()},101,f,true,upper));
  CHECK(std::abs(upper-f.logLik)<1e-8*(1+std::abs(f.logLik)));
  const auto reference=cppunivariate::cmb_mle({x.data(),x.size()},101,1e-10,100,.5);
  REQUIRE(reference.status==cppunivariate::CmbStatus::Ok);
  CHECK(f.logLik==doctest::Approx(reference.logLik).epsilon(1e-8));
}

TEST_CASE("cmb golden free size is certified and agrees with dense profiles") {
  const auto golden=mltest::load_distribution_golden("cmb");
  std::vector<int> x;for(double v:golden.data)x.push_back(int(v));
  const cppunivariate::ispan data{x.data(),x.size()};
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(double prob:{nan,golden.estimates.at("prob")}) {
    const auto fit=cppunivariate::cmb_size_free_nu_mle(data,prob);
    REQUIRE(fit.fit.status==cppunivariate::CmbStatus::Ok);
    CHECK(fit.size==(std::isnan(prob)?16.:10.));
    double best=-INFINITY;
    for(int N=7;N<=300;++N) {
      std::uint64_t work=0;
      const auto f=cppunivariate::cmb_detail::size_candidate_rescue(data,N,prob,1e-10,100,work,10000000);
      REQUIRE(f.status==cppunivariate::CmbStatus::Ok);
      double upper=0;
      REQUIRE(cppunivariate::cmb_detail::fixed_profile_upper(data,N,f,!std::isnan(prob),upper));
      CHECK(upper-f.logLik<1e-8*(1+std::abs(f.logLik)));
      best=std::max(best,f.logLik);
    }
    CHECK(fit.fit.logLik==doctest::Approx(best).epsilon(1e-10));
  }
}

TEST_CASE("cmb: structured stop payloads") {
  const std::vector<int> x{0,0,5};
  const auto r=cppunivariate::cmb_mle({x.data(),x.size()},5);
  REQUIRE(r.stop_detail.limit_coef.size()==3);
  CHECK(r.stop_detail.limit_coef[2]==doctest::Approx(1./3));
  const auto held=cppunivariate::cmb_mle({x.data(),x.size()},5,1e-10,100,.4);
  const double p=1/(1+std::pow(1.5,5));
  CHECK(held.stop_detail.limit_coef[2]==doctest::Approx(p));
  const std::vector<int> spread{0,2};
  const auto f=cppunivariate::cmb_size_fixed_nu_mle({spread.data(),spread.size()},1);
  REQUIRE(f.fit.status==cppunivariate::CmbStatus::FaceUnresolved);
  REQUIRE(f.fit.stop_detail.limit_coef.size()==2);
  CHECK(f.fit.stop_detail.limit_coef[0]==doctest::Approx(1));
  CHECK(f.fit.stop_detail.candidates.size()>=2);
  CHECK(f.fit.stop_detail.loglik_upper==INFINITY);
  const std::vector<int> tie{0,1};
  const auto t=cppunivariate::cmb_size_free_nu_mle({tie.data(),tie.size()});
  REQUIRE(t.fit.status==cppunivariate::CmbStatus::FaceTie);
  CHECK(t.fit.stop_detail.limit_loglik==doctest::Approx(-2*std::log(2.)));
}

TEST_CASE("cmb: explicit work exhaustion differs from numerical iteration failure") {
  const std::vector<int> x{0,1};
  std::uint64_t work=0;
  const auto r=cppunivariate::cmb_detail::size_candidate({x.data(),x.size()},1,NAN,1e-10,100,work,0);
  CHECK(r.status==cppunivariate::CmbStatus::IterationFailure);
  CHECK(r.stop_detail.budget_exhausted);
  CHECK(r.stop_detail.loglik_upper==INFINITY);
  CHECK(r.stop_detail.candidates.empty());
}

TEST_CASE("cmb: held endpoint odds do not erase the minority likelihood") {
  const std::vector<int> x{0,1000};
  const auto r=cppunivariate::cmb_mle({x.data(),x.size()},1000,1e-10,100,.9);
  REQUIRE(r.status==cppunivariate::CmbStatus::EndpointLimit);
  const double eta=1000*(std::log(.9)-std::log1p(-.9));
  CHECK(std::isfinite(r.stop_detail.limit_loglik));
  CHECK(r.stop_detail.limit_loglik==doctest::Approx(-eta));
}

TEST_CASE("cmb: fixed-size normalizers share the iterlim cell allowance") {
  const std::vector<int> x{0,1};
  const auto stopped=cppunivariate::cmb_mle({x.data(),x.size()},100001,1e-10,1,.5,1);
  CHECK(stopped.status==cppunivariate::CmbStatus::IterationFailure);
  CHECK(stopped.stop_detail.budget_exhausted);
  CHECK(stopped.stop_detail.candidates.empty());
  CHECK(stopped.stop_detail.loglik_upper==INFINITY);
  const auto fitted=cppunivariate::cmb_mle({x.data(),x.size()},100001,1e-10,2,.5,1);
  CHECK(fitted.status==cppunivariate::CmbStatus::Ok);
  CHECK(std::isfinite(fitted.logLik));
}

TEST_CASE("cmb: fixed-design quantitative concave acceptance") {
  const std::vector<int> x{0,0,1,1,2,2,3,4};
  for(double p:{double(NAN),.3})for(double nu:{double(NAN),1.}) {
    const auto f=cppunivariate::cmb_mle({x.data(),x.size()},8,1e-10,2000,p,nu);
    REQUIRE(f.status==cppunivariate::CmbStatus::Ok);
    if(std::isnan(p) || std::isnan(nu)) {
      CHECK(std::isfinite(f.stop_detail.loglik_upper));
      CHECK(f.stop_detail.loglik_upper>=f.logLik);
      CHECK(f.stop_detail.loglik_upper-f.logLik<=1e-8*(x.size()+std::abs(f.logLik)));
    }
  }
  // Size one cannot identify dispersion: distinct nu have the same law.
  const std::vector<int> bernoulli{0,1,1};
  const auto a=cppunivariate::cmb_mle({bernoulli.data(),bernoulli.size()},1,1e-10,2000,NAN,-20);
  const auto b=cppunivariate::cmb_mle({bernoulli.data(),bernoulli.size()},1,1e-10,2000,NAN,20);
  CHECK(a.logLik==doctest::Approx(b.logLik));
}

TEST_CASE("J6: score half-spaces enclose an independently known flat quadratic maximum") {
  const auto evaluate=[](double u,double v) {
    return cppunivariate::concave_accept_detail::Evaluation{
      -.5*(100*u*u+.01*v*v),-100*u,-.01*v,true};
  };
  const auto accurate=[](const cppunivariate::concave_accept_detail::Bound& b) {
    return std::max({std::abs(b.lo1),std::abs(b.hi1),std::abs(b.lo2),std::abs(b.hi2)})<1e-8;
  };
  const auto b=cppunivariate::concave_accept_detail::certify(0,0,0,.01,0,100,
    2,false,100,evaluate,accurate);
  REQUIRE(b.ok);
  CHECK(b.upper>=0);CHECK(b.upper<1e-8);
  CHECK(b.lo1<=0);CHECK(b.hi1>=0);CHECK(b.lo2<=0);CHECK(b.hi2>=0);
  CHECK(b.evaluations<=300);
  CHECK_FALSE(cppunivariate::concave_accept_detail::certify(1,0,-50,.01,0,100,
    2,false,100,evaluate,accurate).ok);
  CHECK_FALSE(cppunivariate::concave_accept_detail::certify(0,0,0,.01,0,100,
    2,false,1,evaluate,accurate).ok);
}

TEST_CASE("J6: boundary KKT sign holds across the enclosed scalar root") {
  const auto evaluate=[](double u,double v) {
    return cppunivariate::concave_accept_detail::Evaluation{
      -.5*u*u-10*u*v-50.5*v*v-1e-6*v,-u-10*v,-10*u-101*v-1e-6,true};
  };
  const auto accurate=[](const cppunivariate::concave_accept_detail::Bound& b) {
    return std::max(std::abs(b.lo1),std::abs(b.hi1))<1e-8;
  };
  const auto b=cppunivariate::concave_accept_detail::certify(0,0,0,1,0,0,
    1,true,100,evaluate,accurate);
  REQUIRE(b.ok);
  CHECK(b.lo1<=0);CHECK(b.hi1>=0);CHECK(b.evaluations>2);
  CHECK(b.upper>=0);CHECK(b.upper<1e-8);
}

TEST_CASE("CMB CMP child allowance never shrinks when iterlim rises") {
  const std::vector<int> x{0,0,1,1,2,2,2,3,3,4};
  const auto a=cppunivariate::cmb_size_free_nu_mle({x.data(),x.size()},NAN,1e-10,100);
  const auto b=cppunivariate::cmb_size_free_nu_mle({x.data(),x.size()},NAN,1e-10,2000);
  REQUIRE(a.fit.status==cppunivariate::CmbStatus::Ok);
  REQUIRE(b.fit.status==cppunivariate::CmbStatus::Ok);
  CHECK(a.size==b.size);
  CHECK(a.fit.prob==b.fit.prob);
  CHECK(a.fit.nu==b.fit.nu);
  CHECK(a.fit.logLik==b.fit.logLik);
}

#include "cppunivariate/distributions/cmb/dpqr.hpp"
TEST_CASE("cmb: quantile search guards and representability") {
  cppunivariate::cmb_detail::Table t(10,0,1);
  t.lp[3]=NAN;
  t.cumulative();
  CHECK(std::isnan(t.quantile(.5,true,false)));
}

TEST_CASE("cmb: free-size winners enclose every free coefficient at the selected design") {
  const auto g=mltest::load_distribution_golden("cmb");
  std::vector<int> x;for(double v:g.data)x.push_back(int(v));
  const cppunivariate::ispan data{x.data(),x.size()};
  for(int mask=0;mask<4;++mask) {
    const double p=(mask&1)?g.estimates.at("prob"):NAN;
    const double nu=(mask&2)?g.estimates.at("nu"):NAN;
    const auto f=(mask&2)?((mask&1)?cppunivariate::cmb_size_mle(data,p,nu):
      cppunivariate::cmb_size_fixed_nu_mle(data,nu)):cppunivariate::cmb_size_free_nu_mle(data,p);
    REQUIRE(f.fit.status==cppunivariate::CmbStatus::Ok);
    CHECK(f.size==((mask==0)?16:10));
    std::uint64_t used=0;
    const auto check=cppunivariate::cmb_accept_work(data,int(f.size),f.fit,2000,p,nu,used);
    CHECK(check.status==cppunivariate::CmbStatus::Ok);
    const auto fixed=cppunivariate::cmb_mle(data,int(f.size),1e-12,2000,p,nu);
    REQUIRE(fixed.status==cppunivariate::CmbStatus::Ok);
    CHECK(f.fit.prob==doctest::Approx(fixed.prob).epsilon(1e-8));
    CHECK(f.fit.nu==doctest::Approx(fixed.nu).epsilon(1e-8));
  }
}

TEST_CASE("cmb: distinct finite-size ties retain both maximizing witnesses") {
  const std::vector<int> x{1,1},zero{0,0};
  // Binomial P(X=1) is 1/2 at N=1 and N=2 when p=1/2;
  // its successive ratio is (N+1)/(2*N), strictly below one for N>1.
  const auto tie=cppunivariate::cmb_size_mle({x.data(),x.size()},.5,1);
  REQUIRE(tie.fit.status==cppunivariate::CmbStatus::FaceTie);
  CHECK(tie.fit.stop_detail.comparison_tie);
  REQUIRE(tie.fit.stop_detail.candidates.size()==2);
  CHECK(tie.fit.stop_detail.candidates[0].coef[0]==1);
  CHECK(tie.fit.stop_detail.candidates[1].coef[0]==2);
  for(int mask=0;mask<3;++mask) {
    const auto z=mask==0?cppunivariate::cmb_size_free_nu_mle({zero.data(),zero.size()}):
      (mask==1?cppunivariate::cmb_size_fixed_nu_mle({zero.data(),zero.size()},2):
       cppunivariate::cmb_size_mle({zero.data(),zero.size()},0,2));
    REQUIRE(z.fit.status==cppunivariate::CmbStatus::FaceTie);
    CHECK(z.fit.stop_detail.comparison_tie);
    REQUIRE(z.fit.stop_detail.candidates.size()==2);
    CHECK(z.fit.stop_detail.candidates[0].coef[0]==0);
    CHECK(z.fit.stop_detail.candidates[1].coef[0]==1);
    CHECK(z.fit.stop_detail.loglik_lower==0);
  }
}

TEST_CASE("cmb: final acceptance preserves the size search ledger and witnesses") {
  const std::vector<int> x{0,1,2};
  const cppunivariate::ispan data{x.data(),x.size()};
  const double ll=-3*std::log(3.);
  const cppunivariate::CmbSizeResult candidate{2,{.5,0,ll,0,cppunivariate::CmbStatus::Ok}};
  cppunivariate::StopDetail evidence;
  evidence.candidates.push_back({{2,.5,0},ll,ll});evidence.loglik_lower=ll;
  std::uint64_t work=99999;
  const auto budget=cppunivariate::cmb_detail::finish_size(data,candidate,{},NAN,NAN,1e-10,1,work,evidence);
  CHECK(budget.fit.status==cppunivariate::CmbStatus::IterationFailure);
  CHECK(budget.fit.stop_detail.budget_exhausted);
  CHECK(budget.fit.stop_detail.loglik_upper==INFINITY);
  CHECK_FALSE(budget.fit.stop_detail.candidates.empty());
  CHECK(work==99999);
  auto wrong=candidate;wrong.fit.prob=.8;
  wrong.fit.logLik=0;for(int v:x)wrong.fit.logLik+=cppunivariate::distributions::dcmb(v,2,.8,0,true);
  work=0;
  const auto numerical=cppunivariate::cmb_detail::finish_size(data,wrong,{},NAN,NAN,1e-10,1,work,evidence);
  CHECK(numerical.fit.status==cppunivariate::CmbStatus::IterationFailure);
  CHECK_FALSE(numerical.fit.stop_detail.budget_exhausted);
  CHECK(numerical.fit.stop_detail.loglik_upper==INFINITY);
  CHECK_FALSE(numerical.fit.stop_detail.candidates.empty());
}

TEST_CASE("cmb: held-dispersion block anchor bounds explicit finite profiles") {
  const std::vector<int> x{0,0,1,2,3,4};
  const cppunivariate::ispan data{x.data(),x.size()};
  for(double nu:{.5,1.,2.}) {
    std::uint64_t work=0;cppunivariate::StopDetail evidence;double anchor=0;
    REQUIRE(cppunivariate::cmb_truncated_fixed_nu_upper(data,8,10,nu,100,
      work,10000000,evidence,anchor));
    CHECK(work<10000);
    double correction=0;
    for(int v:x)for(int j=0;j<v;++j)
      correction+=nu*(std::log1p(-double(j)/20)-std::log1p(-double(j)/10));
    for(int N=10;N<=20;++N) {
      const auto f=cppunivariate::cmb_mle(data,N,1e-10,100,NAN,nu);
      REQUIRE(f.status==cppunivariate::CmbStatus::Ok);
      CHECK(f.logLik<=anchor+correction);
    }
  }
}

TEST_CASE("cmb: constant beyond the central design domain keeps an unresolved face witness") {
  const std::vector<int> x{6000000,6000000};
  const auto f=cppunivariate::cmb_size_free_nu_mle({x.data(),x.size()},.5);
  CHECK(f.fit.status==cppunivariate::CmbStatus::FaceUnresolved);
  CHECK(f.fit.stop_detail.limit_model==cppunivariate::StopModel::TwoPoint);
  CHECK(f.fit.stop_detail.limit_loglik==doctest::Approx(-2*std::log(2.)));
  CHECK(f.fit.stop_detail.loglik_upper==INFINITY);
}

TEST_CASE("cmb: free-size proposals reject the unsupported allocation domain before work") {
  const std::vector<int> x{0,1,2};std::uint64_t work=0;
  const auto f=cppunivariate::cmb_detail::size_candidate({x.data(),x.size()},10000001,NAN,
    1e-10,2000,work,200000000);
  CHECK(f.status==cppunivariate::CmbStatus::IterationFailure);
  CHECK(work==0);
}

TEST_CASE("cmb: held dispersion needs only the free probability information") {
  const std::vector<int> x{0,5,0,5};
  const auto r=cppunivariate::cmb_mle({x.data(),x.size()},5,1e-10,200,NAN,-1000);
  REQUIRE(r.status==cppunivariate::CmbStatus::Ok);
  // Symmetry gives the exact probability root. The held h statistic has
  // zero represented variance here and is irrelevant to the free score.
  CHECK(r.prob==.5);
  CHECK(r.nu==-1000);
  CHECK(r.logLik==doctest::Approx(-4*std::log(2.)).epsilon(1e-14));
}

TEST_CASE("cmb: exact-input extreme arithmetic regression") {
  CHECK(cppunivariate::distributions::qcmb(-0.6931471805599453,10.0,0.5,-100000000.0,true,true) == 0.0);
}

TEST_CASE("cmb: left-continuity band covers underflowed interior masses") {
 // The adjusted target crosses at the first atom, before the exact median.
 CHECK(cppunivariate::distributions::qcmb(.5,10,.5,-1e8,true,false)==0);
 CHECK(cppunivariate::distributions::qcmb(.5,10,.5,-1e8,false,false)==0);
}

TEST_CASE("cmb: million-count searches exhaust a shared cell ledger with witnesses") {
  const std::vector<int> x{1000000,1000001,1000003,1000008,1000011};
  const cppunivariate::ispan data{x.data(),x.size()};
  for(const auto& r:{cppunivariate::cmb_size_free_nu_mle(data),
      cppunivariate::cmb_size_mle(data,.2777362750324292,1.683599466457963)}) {
    REQUIRE(r.fit.status==cppunivariate::CmbStatus::IterationFailure);
    CHECK(r.fit.stop_detail.budget_exhausted);
    REQUIRE(!r.fit.stop_detail.candidates.empty());
    CHECK(std::isfinite(r.fit.stop_detail.candidates.front().loglik_lower));
  }
  // Independent of elapsed time: a large table spends its entire support,
  // and a second table cannot spend beyond the remaining allowance.
  std::uint64_t used=0;
  const std::map<int,std::uint64_t> counts{{1000000,1}};
  cppunivariate::cmb_detail::TableWork work{used,2000024,counts};
  CHECK(std::isfinite(work.table(1000011,0,1).mean));
  CHECK(used==1000012);
  CHECK(std::isfinite(work.table(1000011,0,1).mean));
  const auto first=work.table(1000011,0,1);
  CHECK(work.exhausted);
  CHECK(used==2000024);
  CHECK(!std::isfinite(first.mean));
}

TEST_CASE("cmb: fitting-only large tables agree with dense independent tables") {
  const int N=100000;
  const std::vector<int> x{0,1,10,49999,50000,99999,100000};
  for(const auto& coordinate:std::vector<std::pair<double,double>>{{0,1},{-.95,1.68},{0,-1},{.01,-.01},{0,0}}) {
    const auto sparse=cppunivariate::cmb_detail::fit_table(N,coordinate.first,coordinate.second,{x.data(),x.size()});
    const cppunivariate::cmb_detail::Table dense(N,coordinate.first,coordinate.second);
    CHECK(sparse.lc.empty());CHECK(sparse.uc.empty());
    CHECK(sparse.logZ==doctest::Approx(dense.logZ).epsilon(1e-13));
    CHECK(sparse.mean==doctest::Approx(dense.mean).epsilon(1e-13));
    CHECK(sparse.mh==doctest::Approx(dense.mh).epsilon(1e-13));
    CHECK(sparse.vx==doctest::Approx(dense.vx).epsilon(1e-12));
    CHECK(sparse.vh==doctest::Approx(dense.vh).epsilon(1e-12));
    CHECK(sparse.cov==doctest::Approx(dense.cov).epsilon(1e-12));
    for(int k:x)CHECK(sparse.lp[k]==doctest::Approx(dense.lp[k]).epsilon(1e-12));
  }
}

TEST_CASE("cmb: public accuracy kinds exclude size and held dispersion") {
  const std::vector<int> x{0,1,1,2,4};
  for(double tol:{1e-20,1e-14}) {
    const auto fit=cppunivariate::cmb_mle({x.data(),x.size()},5,tol,2000,NAN,1.);
    REQUIRE(fit.status==cppunivariate::CmbStatus::IterationFailure);
    CHECK(fit.stop_detail.accuracy_stop==(tol<1e-16?cppunivariate::AccuracyStop::Tolerance:cppunivariate::AccuracyStop::Conditioning));
    REQUIRE(!fit.stop_detail.candidates.empty());
    const auto& c=fit.stop_detail.candidates.back();
    REQUIRE(c.coef.size()==3);CHECK(c.coef[0]==5.);CHECK(c.coef[2]==1.);
    CHECK(fit.stop_detail.attainable_tol==cppunivariate::coefficient_spacing(c.coef[1],c.coef[1]));
    double ll=0;for(int v:x)ll+=cppunivariate::distributions::dcmb(v,5,c.coef[1],1.,true);
    CHECK(c.loglik_lower==doctest::Approx(ll).epsilon(1e-13));
  }
  CHECK(cppunivariate::cmb_mle({x.data(),x.size()},5,1e-30,2000,.3,1.).status==cppunivariate::CmbStatus::Ok);
  const auto failed=cppunivariate::cmb_mle({x.data(),x.size()},5,1e-10,1);
  CHECK(failed.stop_detail.accuracy_stop==cppunivariate::AccuracyStop::None);
}

TEST_CASE("cmb: profiled size preserves the failed continuous-coordinate diagnostic") {
  const std::vector<int> x{0,1,1,2,4};
  const auto fit=cppunivariate::cmb_size_fixed_nu_mle({x.data(),x.size()},1.,1e-20);
  REQUIRE(fit.fit.status==cppunivariate::CmbStatus::IterationFailure);
  CHECK(fit.fit.stop_detail.accuracy_stop==cppunivariate::AccuracyStop::Tolerance);
  REQUIRE(!fit.fit.stop_detail.candidates.empty());
  const auto& c=fit.fit.stop_detail.candidates.back();
  CHECK(c.coef[2]==1.);
  CHECK(fit.fit.stop_detail.attainable_tol==cppunivariate::coefficient_spacing(c.coef[1],c.coef[1]));
}

TEST_CASE("cmb: an accuracy stop retains the finite search proposal") {
  const std::vector<int> x{0,1,1,2,4};
  std::uint64_t used=0;
  const auto proposed=cppunivariate::cmb_mle_work({x.data(),x.size()},5,1e-20,2000,NAN,1.,used,cppunivariate::enumeration_budget(2000));
  REQUIRE(proposed.status==cppunivariate::CmbStatus::Ok);
  const auto stopped=cppunivariate::cmb_polish_work({x.data(),x.size()},5,proposed,1e-20,2000,NAN,1.,used);
  REQUIRE(stopped.stop_detail.accuracy_stop==cppunivariate::AccuracyStop::Tolerance);
  bool retained=false;
  for(const auto& c:stopped.stop_detail.candidates)
    if(c.coef==std::vector<double>{5.,proposed.prob,proposed.nu})retained=true;
  CHECK(retained);
}

TEST_CASE("cmb: an unfinished search is numerical even below coefficient spacing") {
  const std::vector<int> x{0,1,1,2,4};
  double ll=0;for(int v:x)ll+=cppunivariate::distributions::dcmb(v,5,.9,1.,true);
  const cppunivariate::CmbResult proposed{.9,1.,ll,0,cppunivariate::CmbStatus::Ok};
  std::uint64_t used=0;
  const auto fit=cppunivariate::cmb_polish_work({x.data(),x.size()},5,proposed,1e-20,1,NAN,1.,used);
  CHECK(fit.status==cppunivariate::CmbStatus::IterationFailure);
  CHECK(fit.stop_detail.accuracy_stop==cppunivariate::AccuracyStop::None);
  CHECK_FALSE(fit.stop_detail.budget_exhausted);
}

TEST_CASE("cmb: numerical and budget refinement failures keep an earlier proper witness") {
  const std::vector<int> x{0,1,1,2,4};
  double ll=0;for(int v:x)ll+=cppunivariate::distributions::dcmb(v,5,.9,1.,true);
  const cppunivariate::CmbResult proposed{.9,1.,ll,0,cppunivariate::CmbStatus::Ok};
  for(bool budget:{false,true}) {
    std::uint64_t used=budget?cppunivariate::enumeration_budget(1):0;
    const auto fit=cppunivariate::cmb_polish_work({x.data(),x.size()},5,proposed,1e-20,budget?1:10,NAN,1.,used);
    CHECK(fit.status==cppunivariate::CmbStatus::IterationFailure);
    CHECK(fit.stop_detail.accuracy_stop==cppunivariate::AccuracyStop::None);
    CHECK(fit.stop_detail.budget_exhausted==budget);
    REQUIRE(!fit.stop_detail.candidates.empty());
    for(const auto& c:fit.stop_detail.candidates) {
      REQUIRE(c.coef.size()==3);
      CHECK(c.coef[1]>0);CHECK(c.coef[1]<1);CHECK(c.coef[2]==1.);
      CHECK(std::isfinite(c.loglik_lower));CHECK(std::isfinite(c.loglik_upper));
    }
    if(budget)CHECK(used==cppunivariate::enumeration_budget(1));
  }
}

TEST_CASE("cmb: slow reference discrete quantile round trips on every truth point") {
  mltest::discrete_roundtrips("cmb",
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::pcmb(x,t[0], t[1], t[2],l,g);},
    [](double x,const std::vector<double>& t,bool l,bool g) {return cppunivariate::distributions::qcmb(x,t[0], t[1], t[2],l,g);});
}

TEST_CASE("cmb: inverse sampling keeps unfuzzed binomial and geometric jumps") {
  struct FixedRng {
    double value;
    double runif(double,double) {return value;}
  } rng{.25*(1+32*std::numeric_limits<double>::epsilon())};
  CHECK(cppunivariate::distributions::qcmb(rng.value,3,.5,0)==0);
  CHECK(cppunivariate::distributions::rcmb(rng,3,.5,0)==1);
  rng.value=.5*(1+32*std::numeric_limits<double>::epsilon());
  CHECK(cppunivariate::distributions::qcmb(rng.value,1,.5,1)==0);
  CHECK(cppunivariate::distributions::rcmb(rng,1,.5,1)==1);
}

TEST_CASE("cmb exact unidentified coordinates retain a proper nonunique estimate") {
  const std::vector<int> zeros{0,0}, binary{0,1,1};
  const auto z=cppunivariate::cmb_mle(cppunivariate::ispan{zeros.data(),zeros.size()},0);
  CHECK(cppunivariate::outcome(z).kind==cppunivariate::OutcomeKind::Estimate);
  CHECK_FALSE(cppunivariate::outcome(z).unique);
  const auto b=cppunivariate::cmb_mle(cppunivariate::ispan{binary.data(),binary.size()},1);
  CHECK_FALSE(cppunivariate::outcome(b).unique);
  const auto held=cppunivariate::cmb_mle(cppunivariate::ispan{zeros.data(),zeros.size()},0,1e-10,2000,.5,1);
  CHECK(cppunivariate::outcome(held).unique);
}

TEST_CASE("cmb free-size Bernoulli saturation returns its attained family point") {
  for(const std::vector<int>& x : {std::vector<int>{0,1},std::vector<int>{0,0,1}}) {
    const auto r=cppunivariate::cmb_size_free_nu_mle(cppunivariate::ispan{x.data(),x.size()});
    const auto o=cppunivariate::outcome(r);
    REQUIRE(o.kind==cppunivariate::OutcomeKind::Estimate);
    CHECK(o.certified);CHECK_FALSE(o.unique);
    const auto& c=r.fit.stop_detail.candidates[cppunivariate::comparison_choice(r.fit)];
    CHECK(cppunivariate::family_point(r.fit,c));
    CHECK(c.coef[0]==1);
    double ones=0;for(int v:x)ones+=v;
    CHECK(c.coef[1]==ones/x.size());
  }
}

TEST_CASE("cmb free-size endpoint representatives retain unidentified dispersion") {
  const std::vector<int> positive{3,3},zero{0,0};
  const auto a=cppunivariate::cmb_size_free_nu_mle(cppunivariate::ispan{positive.data(),positive.size()});
  CHECK(cppunivariate::outcome(a).kind==cppunivariate::OutcomeKind::Estimate);
  CHECK_FALSE(cppunivariate::outcome(a).unique);
  const auto b=cppunivariate::cmb_size_free_nu_mle(cppunivariate::ispan{zero.data(),zero.size()},.4);
  CHECK_FALSE(cppunivariate::outcome(b).unique);
}

TEST_CASE("cmb zero probability leaves free size unidentified with held dispersion") {
  const std::vector<int> x{0,0};
  const auto r=cppunivariate::cmb_size_mle(cppunivariate::ispan{x.data(),x.size()},0,2);
  CHECK_FALSE(cppunivariate::outcome(r).unique);
  CHECK((r.fit.unidentified&4u)!=0);CHECK((r.fit.unidentified&2u)==0);
}

TEST_CASE("cmb: structural constant-sample maximizers and singleton controls") {
  const std::vector<int> zeros(4,0), ones(4,1), threes(4,3);
  const cppunivariate::ispan zero{zeros.data(),zeros.size()}, one{ones.data(),ones.size()},
    three{threes.data(),threes.size()};
  const auto check = [](const cppunivariate::CmbResult& fit, int x, double ll) {
    const auto o = cppunivariate::outcome(fit);
    CHECK(o.kind == cppunivariate::OutcomeKind::Estimate);
    CHECK(o.certified);
    CHECK_FALSE(o.unique);
    CHECK(fit.maximizers.size > 0);
    const auto& rows = fit.stop_detail.candidates;
    REQUIRE(rows.size() == 2);
    CHECK(rows[0].coef != rows[1].coef);
    for (const auto& row : rows) {
      CHECK(row.loglik_lower == doctest::Approx(ll));
      CHECK(4*cppunivariate::distributions::dcmb(x,row.coef[0],row.coef[1],row.coef[2],true)
            == doctest::Approx(ll));
    }
  };
  for (const auto& fit : {
      cppunivariate::cmb_mle(zero,10),
      cppunivariate::cmb_size_free_nu_mle(zero).fit,
      cppunivariate::cmb_mle(zero,0),
      cppunivariate::cmb_size_free_nu_mle(zero,0).fit,
      cppunivariate::cmb_size_free_nu_mle(zero,.5).fit,
      cppunivariate::cmb_size_fixed_nu_mle(zero,1).fit,
      cppunivariate::cmb_mle(zero,0,1e-10,2000,.5),
      cppunivariate::cmb_mle(zero,0,1e-10,2000,NAN,1)}) check(fit,0,0);
  for (const auto& fit : {cppunivariate::cmb_size_free_nu_mle(three).fit,
      cppunivariate::cmb_mle(three,3),
      cppunivariate::cmb_size_free_nu_mle(three,1).fit}) check(fit,3,0);
  check(cppunivariate::cmb_mle(zero,1,1e-10,2000,.5),0,-4*std::log(2.));
  check(cppunivariate::cmb_mle(one,1,1e-10,2000,.5),1,-4*std::log(2.));
  CHECK(cppunivariate::cmb_size_free_nu_mle(zero).size == 0);
  CHECK(cppunivariate::cmb_size_fixed_nu_mle(zero,1).size == 0);
  CHECK(cppunivariate::cmb_size_mle(zero,0,1).size == 0);
  const auto tie = cppunivariate::cmb_size_mle(one,.5,1);
  CHECK(tie.size == 1);
  check(tie.fit,1,-4*std::log(2.));
  CHECK(tie.fit.stop_detail.candidates[0].coef == std::vector<double>{1,.5,1});
  CHECK(tie.fit.stop_detail.candidates[1].coef == std::vector<double>{2,.5,1});
  for (const auto& fit : {cppunivariate::cmb_mle(zero,10,1e-10,2000,NAN,1),
      cppunivariate::cmb_size_mle(zero,.5,1).fit,
      cppunivariate::cmb_size_fixed_nu_mle(three,1).fit}) {
    const auto o = cppunivariate::outcome(fit);
    CHECK(o.kind == cppunivariate::OutcomeKind::Estimate);
    CHECK(o.certified);
    CHECK(o.unique);
    CHECK(fit.stop_detail.candidates.empty());
  }
}

#include "cppunivariate/distributions/cmp/dpqr.hpp"

TEST_CASE("cmb: public Cmp candidate at archive 000889") {
  const std::vector<int> x{
      1000000, 1000001, 1000003,
      1000008, 1000011};
  const cppunivariate::ispan sample{x.data(),x.size()};
  const auto fit=cppunivariate::cmb_size_fixed_nu_mle(sample,0x1.af005fe800000p+0).fit;
  const auto& candidates=fit.stop_detail.candidates;
  const auto c=std::find_if(candidates.begin(),candidates.end(),[](const auto& candidate) {
    return candidate.model==cppunivariate::StopModel::Cmp;
  });
  REQUIRE(c!=candidates.end());
  REQUIRE(c->coef.size()==2);
  double ll=0;
  for(auto v:x)ll+=cppunivariate::distributions::dcmp(v,c->coef[0],c->coef[1],true);
  REQUIRE(std::isfinite(ll));
  const double margin=1e-12*(x.size()+std::abs(ll));
  CHECK(ll >= c->loglik_lower - margin);
  CHECK(ll <= c->loglik_upper + margin);
}

TEST_CASE("cmb held probability uses both central indices for an odd size") {
  for (int observed : {1, 2}) {
    const std::vector<int> x{observed, observed};
    const auto fit = cppunivariate::cmb_mle({x.data(), x.size()}, 3, 1e-10, 2000, .75);
    CHECK(fit.status == cppunivariate::CmbStatus::AdjacentLimit);
    CHECK(cppunivariate::outcome(fit).certified);
    CHECK(fit.stop_detail.limit_coef == std::vector<double>{1, 2, .75});
    CHECK(fit.stop_detail.limit_loglik ==
          doctest::Approx(2 * std::log(observed == 2 ? .75 : .25)));
  }
}

// References: dev/validation/silent-failures/counts-a.py, at two precisions.
TEST_CASE("cmb: masses at large size and dispersion") {
  struct Row {double x,n,p,nu,mass;};
  const std::vector<Row> rows{
      {300,1000,.3,1.5,-16.378327104376568182},{5,40,.6,-.3,-18.480324302100827042},
      {520,1000,.5,20,-18.170557553705846542},{3,2000,.001,.7,-6.2232270914036885893},
      {1000,2000,.4,-1e-3,-407.9325620047917193},{501000,1000000,.5,3,-12.584238903957857784},
      {450000,1000000,.3,4.5,-91.789674343154120656}};
  for(const auto &t:rows) {
    CAPTURE(t.x);
    CHECK(std::abs(cppunivariate::distributions::dcmb(t.x,t.n,t.p,t.nu,true)-t.mass)<=2e-11*std::abs(t.mass));
  }
}

// Direct sums at 60 and 90 digits.
TEST_CASE("cmb: a huge nu does not multiply the rounding of the weights") {
  namespace d=cppunivariate::distributions;
  CHECK(d::dcmb(817,1635.0,0.2233766744667516,65704209.51703287,true)==doctest::Approx(-0.252799826682047682).epsilon(1e-13));
  CHECK(d::dcmb(2312820,4625641.0,0.0262131042176057,34281885.5925483,true)==doctest::Approx(-0.0265627921142900911).epsilon(1e-13));
  CHECK(d::dcmb(818,1635.0,0.2233766744667516,65704209.51703287,true)==doctest::Approx(-1.49889580931686813).epsilon(1e-13));
}

// References: dev/validation/dpqr-ulp/count_references.py, at two precisions.
TEST_CASE("cmb: sums from the peaks at large sizes") {
  namespace d=cppunivariate::distributions;
  struct Row {double x,n,p,nu,mass,lower,upper;};
  const std::vector<Row> rows{
    {4999000.0,10000000.0,0.5,3.0, -8.3355330194565018262,-1.9893756858128569969,-0.1470866143407387739},
    {9980000.0,10000000.0,0.999,1.1, -52.98259018556902872,-50.3376418565631042,-1.3760680445999564128e-22},
    {2312340.0,4625641.0,0.3,2000.0, -4.1755080724504160079,-0.4156370889878369554,-1.0785735691430352567},
    {1.0,1000000.0,0.5000001,-0.5, -7.8217710467624507682,-0.9130166670476294931,-0.5130143041343770755},
    {999999.0,1000000.0,0.49999995,-0.5, -7.7068948638713791041,-0.5973201343077732712,-0.7991397848892419468},
    {12000.0,20000.0,0.5,0.001, -9.0211675026938596697,-0.2003275596035553521,-1.7062936623307526668},
    {300.0,5000.0,0.49,1e-07, -15.240179887491588732,-5.8944635983366903236e-6,-12.041499967993941744},
    {4000.0,5000.0,0.5,-0.0001, -8.522135113130537272,-0.2485807171030600967,-1.5137046697165709628},
    {12.0,10000000.0,1e-09,1.3, -24.365882679462668713,-1.2243410172110303247e-12,-27.428618361810718409}};
  for(const auto &t:rows) {
    CAPTURE(t.x);CAPTURE(t.n);CAPTURE(t.nu);
    CHECK(std::abs(d::dcmb(t.x,t.n,t.p,t.nu,true)/t.mass-1)<=2e-13);
    for(bool lower:{true,false}) {
      const double reference=lower?t.lower:t.upper;
      CHECK(std::abs(d::pcmb(t.x,t.n,t.p,t.nu,lower,true)/reference-1)<=2e-12);
      const double p=d::pcmb(t.x,t.n,t.p,t.nu,lower,false);
      CHECK(std::abs(p/std::exp(reference)-1)<=2e-12);
      const double q=d::qcmb(p,t.n,t.p,t.nu,lower,false);
      CHECK(q<=t.x);
      if(q>0) CHECK(cppunivariate::special::discrete_reached(d::pcmb(q-1,t.n,t.p,t.nu,lower,false),p,lower,false)==0);
    }
  }
}
TEST_CASE("cmb: the sums agree with the table where they take over") {
  using namespace cppunivariate::cmb_detail;
  for(double n:{1.,2.,3.,40.,999.}) for(double p:{1e-9,.02,.5,.7,1-1e-9})
    for(double nu:{-1e8,-300.,-1.,-1e-3,-1e-9,1e-9,1e-3,.4,1.7,40.,3e4,1e8}) {
      CAPTURE(n);CAPTURE(p);CAPTURE(nu);
      const Peaks sums(n,p,nu);
      const Table all=table(static_cast<int>(n),p,nu);
      for(double x:{0.,1.,std::floor(.3*n),std::floor(n/2),n-1}) {
        const double mass=all.density(x,true),got=sums.log_mass(x);
        if(mass>-1e8) CHECK(got==doctest::Approx(mass).epsilon(1e-10).scale(1));
        for(bool lower:{true,false}) {
          const double f=all.cdf(x,lower,true);
          if(f>-1e8) CHECK(cppunivariate::special::tail_probability(sums.tails(x),lower,true)==doctest::Approx(f).epsilon(1e-10).scale(1));
        }
      }
    }
}
