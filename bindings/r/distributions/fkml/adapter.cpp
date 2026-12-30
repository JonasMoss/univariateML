#include "common/distributions/fkml/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlfkml_(const Rcpp::NumericVector &x,
    Rcpp::Nullable<Rcpp::NumericVector> mu = R_NilValue,
    Rcpp::Nullable<Rcpp::NumericVector> sigma = R_NilValue,
    Rcpp::Nullable<Rcpp::NumericVector> a = R_NilValue,
    Rcpp::Nullable<Rcpp::NumericVector> b = R_NilValue,
    double tol = 1e-10, int iterlim = 2000) {
  return common_result(umvl_binding::fit_fkml(
      cppunivariate::span{x.begin(), static_cast<std::size_t>(x.size())},
      common_held(mu), common_held(sigma), common_held(a), common_held(b), tol, iterlim));
}
