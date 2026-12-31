#include "common/distributions/sinexp/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlsinexp_(const Rcpp::NumericVector& x,Rcpp::Nullable<double> freq=R_NilValue) {
  return common_result(umvl_binding::fit_sinexp(
      cppunivariate::span{x.begin(),static_cast<std::size_t>(x.size())},common_held(freq)));
}
