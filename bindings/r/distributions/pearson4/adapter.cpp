#include "common/distributions/pearson4/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlpearson4_(const Rcpp::NumericVector& x,
    Rcpp::Nullable<double> location=R_NilValue,Rcpp::Nullable<double> scale=R_NilValue,
    Rcpp::Nullable<double> m=R_NilValue,Rcpp::Nullable<double> nu=R_NilValue,
    double tol=1e-10,int iterlim=200) {
  return common_result(umvl_binding::fit_pearson4(
      cppunivariate::span{x.begin(),static_cast<std::size_t>(x.size())},
      common_held(location),common_held(scale),common_held(m),common_held(nu),tol,iterlim));
}
