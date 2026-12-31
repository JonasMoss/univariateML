#include "common/distributions/ferguson/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlferguson_(const Rcpp::NumericVector& x,Rcpp::Nullable<double> theta=R_NilValue,
    double tol=1e-10,int iterlim=512) {
  return common_result(umvl_binding::fit_ferguson(
      cppunivariate::span{x.begin(),static_cast<std::size_t>(x.size())},common_held(theta),tol,iterlim));
}
