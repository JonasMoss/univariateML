#include "common/distributions/zipfmand/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlzipfmand_(const Rcpp::IntegerVector &x, Rcpp::Nullable<double> N,
                       Rcpp::Nullable<double> s=R_NilValue,
                       Rcpp::Nullable<double> v=R_NilValue,
                       double tol=1e-10, int iterlim=200) {
  return common_result(umvl_binding::fit_zipfmand(
      cppunivariate::ispan{x.begin(),static_cast<std::size_t>(x.size())},
      common_held(N),common_held(s),common_held(v),tol,iterlim));
}
