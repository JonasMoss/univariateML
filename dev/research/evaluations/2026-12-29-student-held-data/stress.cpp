#include "cppunivariate/distributions/lst/mle.hpp"
#include <cmath>
#include <random>
#include <vector>
#include <iostream>
#include <iomanip>

// Compare the same location profiles across two header revisions.
int main(){
  std::mt19937 rng(162);
  for(int k=0;k<2048;++k){
    int n=2+rng()%47;
    int exponent=int(rng()%1801)-900;
    double unit=std::ldexp(1.,exponent);
    double s=unit*std::exp((int(rng()%2401)-1200)/100.);
    double df=(k%5==0 ? 1 : 2+std::exp((int(rng()%3401)-1800)/100.));
    double offset=(k%7 ? 0. : std::ldexp(unit,40));
    std::vector<double> x;
    for(int i=0;i<n;++i){
      double v=(int(rng()%4097)-2048.)/1024;
      if(k%4==0)v=std::round(v);
      if(k%4==1 && i==0)v*=1e8;
      if(k%4==2 && i%2)v*=1e-8;
      x.push_back(offset+unit*v);
    }
    auto f=cppunivariate::lst_detail::conditional({x.data(),x.size()},df,NAN,s,1e-10,k%6?200:1);
    std::cout<<k<<' '<<int(f.status)<<' '<<std::hexfloat<<f.mu<<' '<<f.sigma<<' '<<f.df<<' '<<f.logLik<<'\n';
  }
}
