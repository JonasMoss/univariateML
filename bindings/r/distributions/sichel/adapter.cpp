#include "common/distributions/sichel/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlsichel_(const Rcpp::IntegerVector& x,
    Rcpp::Nullable<double> lambda=R_NilValue,
    Rcpp::Nullable<double> chi=R_NilValue,
    Rcpp::Nullable<double> psi=R_NilValue,
    double tol=1e-10,int iterlim=200) {
  return common_result(umvl_binding::fit_sichel(
      cppunivariate::ispan{x.begin(),static_cast<std::size_t>(x.size())},
      common_held(lambda),common_held(chi),common_held(psi),tol,iterlim));
}
