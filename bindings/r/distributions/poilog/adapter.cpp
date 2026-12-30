#include "common/distributions/poilog/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlpoilog_(const Rcpp::IntegerVector& x,
    Rcpp::Nullable<double> meanlog=R_NilValue,
    Rcpp::Nullable<double> sdlog=R_NilValue,
    double tol=1e-10,int iterlim=200) {
  return common_result(umvl_binding::fit_poilog(
      cppunivariate::ispan{x.begin(),static_cast<std::size_t>(x.size())},
      common_held(meanlog),common_held(sdlog),tol,iterlim));
}
