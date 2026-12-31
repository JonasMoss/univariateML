#include "common/distributions/qgauss/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlqgauss_(const Rcpp::NumericVector &x,
    Rcpp::Nullable<Rcpp::NumericVector> mu = R_NilValue,
    Rcpp::Nullable<Rcpp::NumericVector> sigma = R_NilValue,
    Rcpp::Nullable<Rcpp::NumericVector> eta = R_NilValue,
    double tol = 1e-10, int iterlim = 200) {
  return common_result(umvl_binding::fit_qgauss(
      cppunivariate::span{x.begin(), static_cast<std::size_t>(x.size())},
      common_held(mu), common_held(sigma), common_held(eta), tol, iterlim));
}
