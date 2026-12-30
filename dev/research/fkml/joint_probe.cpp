#include <cppunivariate/distributions/fkml/restricted.hpp>
#include <iomanip>
#include <iostream>
int main() {
  const auto sample={-2.,-1.,-.25,0.,.5,1.,3.};
  std::cout<<std::setprecision(17);
  for (double a : {0.,.14,.5,.75,1.}) for (double b : {0.,.14,.5,.75,1.}) {
    if (a==1 && b==1) continue;
    const auto v=cppunivariate::fkml::fit_restricted(
        {sample.begin(),sample.size()},{{},{},a,b},1e-10);
    std::cout<<a<<" "<<b<<" "<<v.mu<<" "<<v.sigma<<" "<<v.loglik
             <<" "<<status_name(v.status)<<"\n";
  }
}
