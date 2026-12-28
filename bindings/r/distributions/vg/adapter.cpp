#include "common/distributions/vg/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlvg_(const Rcpp::NumericVector& x,Rcpp::Nullable<double> lambda=R_NilValue,
    Rcpp::Nullable<double> alpha=R_NilValue,Rcpp::Nullable<double> beta=R_NilValue,
    Rcpp::Nullable<double> mu=R_NilValue,
    double tol=1e-10,int iterlim=200) {
  return common_result(umvl_binding::fit_vg(
      cppunivariate::span{x.begin(),static_cast<std::size_t>(x.size())},
      common_held(lambda),common_held(alpha),common_held(beta),
      common_held(mu),tol,iterlim));
}
