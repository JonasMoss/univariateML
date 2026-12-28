#include "common/distributions/pgw/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlpgw_(const Rcpp::NumericVector &x,
    Rcpp::Nullable<Rcpp::NumericVector> scale = R_NilValue,
    Rcpp::Nullable<Rcpp::NumericVector> shape = R_NilValue,
    Rcpp::Nullable<Rcpp::NumericVector> exponent = R_NilValue,
    double tol = 1e-10, int iterlim = 200) {
  return common_result(umvl_binding::fit_pgw(
      cppunivariate::span{x.begin(), static_cast<std::size_t>(x.size())},
      common_held(scale), common_held(shape), common_held(exponent), tol, iterlim));
}
