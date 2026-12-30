#include "common/distributions/gk/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlgk_(const Rcpp::NumericVector& x,Rcpp::Nullable<double> mu=R_NilValue,
    Rcpp::Nullable<double> sigma=R_NilValue,Rcpp::Nullable<double> g=R_NilValue,
    Rcpp::Nullable<double> k=R_NilValue,double tol=1e-10,int iterlim=200) {
  return common_result(umvl_binding::fit_gk(
      cppunivariate::span{x.begin(),static_cast<std::size_t>(x.size())},
      common_held(mu),common_held(sigma),common_held(g),common_held(k),tol,iterlim));
}
