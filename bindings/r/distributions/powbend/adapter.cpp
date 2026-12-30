#include "common/distributions/powbend/fit.hpp"
#include "common_fit.h"

// [[Rcpp::export]]
Rcpp::List mlpowbend_(const Rcpp::IntegerVector &x,
                      Rcpp::Nullable<double> s=R_NilValue,
                      Rcpp::Nullable<double> omega=R_NilValue,
                      double tol=1e-10, int iterlim=200) {
  return common_result(umvl_binding::fit_powbend(
      cppunivariate::ispan{x.begin(),static_cast<std::size_t>(x.size())},
      common_held(s),common_held(omega),tol,iterlim));
}
