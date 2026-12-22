#include "test_support.hpp"
#include "cppunivariate/distributions/pois/tpois_mle.hpp"
#include <vector>
TEST_CASE("tpois: unique mean solve and support errors") {
  const std::vector<int> x={1,2,3,4};
  auto f=cppunivariate::tpois_mle({x.data(),x.size()},0,10);
  CHECK(f.status==cppunivariate::truncated_detail::Status::Ok);
  CHECK(std::isfinite(f.logLik));
  CHECK(cppunivariate::tpois_mle({x.data(),x.size()},-INFINITY,INFINITY,1e12).status==cppunivariate::truncated_detail::Status::NumericalFailure);
  auto z=cppunivariate::tpois_mle({x.data(),x.size()},2,10);
  CHECK(z.status==cppunivariate::truncated_detail::Status::InvalidInput);
  const std::vector<int> constant={1,1};
  CHECK(cppunivariate::tpois_mle({constant.data(),constant.size()},0,10).status==cppunivariate::truncated_detail::Status::LowerPointMass);
}

#include "cppunivariate/distributions/pois/tpois_dpqr.hpp"
TEST_CASE("tpois: density normalization and log-tail quantiles") {
  CHECK(cppunivariate::distributions::dtpois(INFINITY,3,0,INFINITY)==0);
  CHECK(cppunivariate::distributions::qtpois(1,0,-INFINITY,INFINITY)==0);
  double total=0;
  for(int x=0;x<=200;++x)total+=cppunivariate::distributions::dtpois(x,3,0,10);
  CHECK(total==doctest::Approx(1).epsilon(1e-12));
  for(double lp : {-1.,-10.,-100.}) {
    const double q=cppunivariate::distributions::qtpois(lp,3,0,10,false,true);
    CHECK(cppunivariate::distributions::ptpois(q,3,0,10,false,true)<=lp);
    CHECK(cppunivariate::distributions::ptpois(q-1,3,0,10,false,true)>lp);
  }
}

TEST_CASE("tpois: golden regression") {
  auto g=mltest::load_distribution_golden("tpois");std::vector<int>x;
  for(double v:g.data)x.push_back(static_cast<int>(v));
  auto f=cppunivariate::tpois_mle({x.data(),x.size()},0,10);
  CHECK(f.logLik==doctest::Approx(g.logLik).epsilon(mltest::kGolden_tpois).scale(0));
  CHECK(f.parameter==doctest::Approx(g.estimates.at("lambda")).epsilon(mltest::kGolden_tpois).scale(0));
}

// Independent high-precision oracle; see quality/truth.py.
TEST_CASE("tpois: d/p/q/r against the truth table") {
  mltest::check_dpqr_truth("tpois",
      [](double x, const std::vector<double> &p, bool log) { return cppunivariate::distributions::dtpois(x, p[0], p[1], p[2], log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::ptpois(x, p[0], p[1], p[2], lower, log); },
      [](double x, const std::vector<double> &p, bool lower, bool log) { return cppunivariate::distributions::qtpois(x, p[0], p[1], p[2], lower, log); },
      [](cppunivariate::distributions::StdRng<> &rng, const std::vector<double> &p) { return cppunivariate::distributions::rtpois(rng, p[0], p[1], p[2]); });
}

TEST_CASE("tpois: all hold subsets, singleton representatives and escapes") {
  const std::vector<int> x={1,1,2,4},constant={3,3},zeros={0,0};
  const double nan=std::numeric_limits<double>::quiet_NaN();
  for(double a:{nan,-1.})for(double b:{nan,10.})for(double l:{nan,2.3}) {
    const auto f=cppunivariate::tpois_mle({x.data(),x.size()},a,b,l);
    CHECK(f.status==cppunivariate::truncated_detail::Status::Ok);
    if(!std::isnan(l))CHECK(f.parameter==l);
    double ll=0;for(int v:x)ll+=cppunivariate::distributions::dtpois(v,f.parameter,std::isnan(a)?0:a,std::isnan(b)?4:b,true);
    CHECK(f.logLik==doctest::Approx(ll).epsilon(1e-10));
  }
  const auto single=cppunivariate::tpois_mle({constant.data(),constant.size()},nan,nan);
  CHECK(single.status==cppunivariate::truncated_detail::Status::Ok);
  CHECK(single.parameter==1);
  CHECK(single.logLik==0);
  CHECK(cppunivariate::tpois_mle({constant.data(),constant.size()},nan,10).status==cppunivariate::truncated_detail::Status::LowerPointMass);
  CHECK(cppunivariate::tpois_mle({constant.data(),constant.size()},-1,nan).status==cppunivariate::truncated_detail::Status::UpperPointMass);
  CHECK(cppunivariate::tpois_mle({constant.data(),constant.size()},nan,nan,0).status==cppunivariate::truncated_detail::Status::InvalidInput);
  CHECK(cppunivariate::tpois_mle({zeros.data(),zeros.size()},nan,nan,0).status==cppunivariate::truncated_detail::Status::Ok);
}

TEST_CASE("tpois: structured stop payloads") {
  const std::vector<int> x{1,1};
  const auto r=cppunivariate::tpois_mle({x.data(),x.size()},0,10);
  REQUIRE(r.stop_detail.limit_model==cppunivariate::StopModel::PointMass);
  CHECK(r.stop_detail.limit_coef[0]==1);
  const auto f=cppunivariate::tpois_mle({x.data(),x.size()},-1,1);
  REQUIRE(f.stop_detail.limit_model==cppunivariate::StopModel::PointMass);
  CHECK(f.stop_detail.limit_loglik==0);
}

#include "cppunivariate/distributions/pois/tpois_dpqr.hpp"
TEST_CASE("tpois: quantile search guards and representability") {
  CHECK(std::isnan(cppunivariate::distributions::qtpois(.5,1e308,-INFINITY,INFINITY)));
}

TEST_CASE("tpois: conditional normalizer retains its mode anchor") {
 CHECK(cppunivariate::distributions::dtpois(1000004,926275.8860827014,999999,1000011,true)==doctest::Approx(-2.4047244421197274).epsilon(1e-10));
}

TEST_CASE("tpois: estimated large-count bounds logLik uses relative conditional masses") {
  const std::vector<int> x{1000000,1000001,1000003,1000008,1000011};
  const auto r=cppunivariate::tpois_mle({x.data(),x.size()},NAN,NAN);
  REQUIRE(r.status==cppunivariate::truncated_detail::Status::Ok);
  double ll=0;
  for(int v:x)ll+=cppunivariate::distributions::dtpois(v,r.parameter,999999,1000011,true);
  CHECK(std::abs(r.logLik-ll)<=1e-10*std::max(1.,std::abs(ll)));
  CHECK(r.logLik==doctest::Approx(-12.253430677034801).epsilon(1e-12));
}

#include "roundtrips.hpp"
TEST_CASE("tpois: modifier four-mode round trips") {
 mltest::modifier_roundtrips("tpois",
 [](double x,const std::vector<double>& p,bool l,bool g){return cppunivariate::distributions::ptpois(x,p[0],p[1],p[2],l,g);},
 [](double x,const std::vector<double>& p,bool l,bool g){return cppunivariate::distributions::qtpois(x,p[0],p[1],p[2],l,g);});
}

TEST_CASE("tpois: one-sided and whole modifier windows round trip") {
  for(const auto window : {std::pair<double,double>{1,12},{1,INFINITY},{-1,5},{-1,INFINITY}})
    mltest::modifier_roundtrips("ztpois",
      [=](double x,const std::vector<double>& p,bool l,bool g) {return cppunivariate::distributions::ptpois(x,p[0],window.first,window.second,l,g);},
      [=](double x,const std::vector<double>& p,bool l,bool g) {return cppunivariate::distributions::qtpois(x,p[0],window.first,window.second,l,g);},false,2);
}

// References: dev/validation/dpqr-ulp/count_references.py, at two precisions.
TEST_CASE("tpois: windows near counts of 1e14 and beyond") {
  namespace d=cppunivariate::distributions;
  struct Row {double x,p,a,b,mass,lower,upper;};
  const std::vector<Row> rows{
    {100000003000000.0,100000000000000.0,99999980000000.0,100000030000000.0, -17.057639010779664759,-0.4945276044430106201,-0.9412468973371292526},
    {100000210000000.0,100000000000000.0,100000200000000.0,100000400000000.0, -33.619857841464612512,-1.1909202696525308239e-9,-20.548539493446058307},
    {299999990000000.0,300000000000000.1,-1.0,300000005000000.0, -17.264570534359250163,-0.7779387041353909667,-0.6149866669676739349},
    {100000000004096.0,100000000000000.0,99999999950000.0,INFINITY, -16.347868504131457187,-5.44935674833605631,-0.0043083367536763903},
    {1.000000003e+17,1e+17,1e+17,INFINITY, -20.247764642462027396,-0.4197390643767753689,-1.0706614458017503129},
    {1.0000000000000006e+17,1e+17,1e+17,1.0000000000000051e+17, -6.2383246250390891148,-2.0794415416794036083,-0.1335313926245843831},
    {10000500000.0,10000000000.0,9999100000.0,10000700000.0, -24.931680669431818168,-2.8670237107104174153e-7,-15.064821337226067649}};
  for(const auto &t:rows) {
    CAPTURE(t.x);CAPTURE(t.a);
    CHECK(d::dtpois(t.x,t.p,t.a,t.b,true)==doctest::Approx(t.mass).epsilon(1e-12).scale(1));
    for(bool lower:{true,false}) {
      const double reference=lower?t.lower:t.upper;
      CHECK(std::abs(d::ptpois(t.x,t.p,t.a,t.b,lower,true)/reference-1)<=2e-12);
      const double p=d::ptpois(t.x,t.p,t.a,t.b,lower,false);
      CHECK(std::abs(p/std::exp(reference)-1)<=2e-12);
      if(t.lower<t.upper) CHECK(d::qtpois(p,t.p,t.a,t.b,lower,false)<=t.x);
    }
    // One cell moves these probabilities by more than the quantile's tie band.
    if(t.x<1e15 && std::max(t.lower,t.upper)<-1e-3) {
      const double p=d::ptpois(t.x,t.p,t.a,t.b,true,false);
      CHECK(std::abs(d::qtpois(p,t.p,t.a,t.b,true,false)-t.x)<=1);
    }
  }
}
