#include "cppunivariate/distributions/nig/mle.hpp"
#include <chrono>
#include <iomanip>
#include <iostream>

int main() {
  std::size_t n;
  unsigned mask;
  std::array<double,4> held;
  while (std::cin>>n>>mask>>held[0]>>held[1]>>held[2]>>held[3]) {
    for (unsigned i=0;i<held.size();++i) if (!(mask&(1u<<i))) held[i]=NAN;
    std::vector<double> x(n);
    for (auto& value:x) if (!(std::cin>>value)) return 1;
    const auto start=std::chrono::steady_clock::now();
    const auto r=cppunivariate::nig_mle({x.data(),x.size()},1e-10,200,held[0],held[1],held[2],held[3]);
    const double elapsed=std::chrono::duration<double>(std::chrono::steady_clock::now()-start).count();
    const auto outcome=cppunivariate::outcome(r);
    const auto model=r.stop_detail.limit_model;
    const char* name=model==cppunivariate::StopModel::TranslatedInvGauss?"translated-inverse-gaussian":
        model==cppunivariate::StopModel::ReflectedInvGauss?"reflected-inverse-gaussian":
        model==cppunivariate::StopModel::Norm?"normal":"none";
    std::cout<<std::setprecision(17)<<int(r.status)<<' '
      <<cppunivariate::outcome_kind_name(outcome.kind)<<' '
      <<cppunivariate::outcome_reason_name(outcome.reason)<<' '<<outcome.certified<<' '
      <<r.alpha<<' '<<r.beta<<' '<<r.delta<<' '<<r.mu<<' '<<r.logLik<<' '
      <<name<<' '<<r.stop_detail.limit_loglik<<' '
      <<r.iterations<<' '<<elapsed<<' '<<r.attainment_proved<<' '<<r.competing_boundary_loglik_upper;
    for (double coef:r.stop_detail.limit_coef) std::cout<<' '<<coef;
    std::cout<<'\n';
  }
}
