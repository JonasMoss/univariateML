#include "cppunivariate/distributions/tlambda/mle.hpp"
#include <chrono>
#include <cstdio>
#include <vector>
#include <string>
using namespace cppunivariate;
static const char* st(TlambdaStatus s){switch(s){case TlambdaStatus::Ok:return "Ok";case TlambdaStatus::InvalidData:return "InvalidData";case TlambdaStatus::InvalidShape:return "InvalidShape";case TlambdaStatus::IterationFailure:return "IterationFailure";case TlambdaStatus::Unbounded:return "Unbounded";case TlambdaStatus::CollapseLimit:return "CollapseLimit";case TlambdaStatus::InvalidSupport:return "InvalidSupport";case TlambdaStatus::CertificateFailure:return "CertificateFailure";}return "?";}
int main(int argc,char**argv){
  int n=argc>1?atoi(argv[1]):30; int asym=argc>2?atoi(argv[2]):0; double TOL=argc>3?atof(argv[3]):1e-8; int IT=argc>4?atoi(argv[4]):2000; const char* only=argc>5?argv[5]:nullptr;
  // deterministic quantile sample from tlambda(0,1,0.14), shifted so no observation equals 0.123
  std::vector<double> x;unsigned long long st_=12345;for(int i=0;i<n;++i){double u=(i+.5)/n; if(asym){st_=st_*6364136223846793005ULL+1442695040888963407ULL;u=((st_>>11)+.5)/9007199254740992.0;} x.push_back(distributions::qtlambda(u,0,1,.14));}
  span s{x.data(),x.size()};
  double MU=0.123, SIG=1.07;
  struct C{const char*lab;double l,mu,sig;};
  std::vector<C> cs={
   {"all free",NAN,NAN,NAN},
   {"mu held",NAN,MU,NAN},
   {"sigma held",NAN,NAN,SIG},
   {"mu,sigma held",NAN,MU,SIG},
  };
  double ls_all[]={-2.0,-0.5,0.0,0.5,1.0,1.5,2.0,3.0}; std::vector<double> ls(std::begin(ls_all),std::end(ls_all)); if(argc>6) ls={atof(argv[6])};
  for(double l:ls){
    cs.push_back({"lambda held",l,NAN,NAN});
    cs.push_back({"lambda,mu held",l,MU,NAN});
    cs.push_back({"lambda,sigma held",l,NAN,(l>0?l*6.0:SIG)});
  }
  for(auto&c:cs){ if(only && std::string(c.lab)!=only) continue;
    auto t0=std::chrono::steady_clock::now();
    TlambdaResult r=(std::isnan(c.mu)&&std::isnan(c.sig))?tlambda_mle(s,TOL,IT,c.l):tlambda_mle(s,TOL,IT,c.l,c.mu,c.sig);
    double dt=std::chrono::duration<double>(std::chrono::steady_clock::now()-t0).count();
    printf("%-18s lambda=%5s  %-18s budget=%d tie=%d certified=%d  mu=%.6g sigma=%.6g lambda=%.6g ll=%.10g  %.4fs\n",c.lab,
      std::isnan(c.l)?"free":std::to_string(c.l).substr(0,4).c_str(),st(r.status),(int)r.stop_detail.budget_exhausted,(int)r.stop_detail.comparison_tie,(int)r.certified,r.mu,r.sigma,r.lambda,r.logLik,dt);
    fflush(stdout);
  }
}
