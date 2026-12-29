#include "common/distributions/sas/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlsas_(const Rcpp::NumericVector& x,Rcpp::Nullable<double> mu=R_NilValue,
    Rcpp::Nullable<double> sigma=R_NilValue,Rcpp::Nullable<double> epsilon=R_NilValue,
    Rcpp::Nullable<double> delta=R_NilValue,
    double tol=1e-10,int iterlim=200) {
  return common_result(umvl_binding::fit_sas(
      cppunivariate::span{x.begin(),static_cast<std::size_t>(x.size())},
      common_held(mu),common_held(sigma),common_held(epsilon),
      common_held(delta),tol,iterlim));
}
