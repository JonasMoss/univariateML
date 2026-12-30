// [[Rcpp::plugins(cpp17)]]
#include <cppunivariate/distributions/fkml/restricted.hpp>
#include <Rcpp.h>

namespace fd = cppunivariate::distributions;
namespace fk = cppunivariate::fkml;

// [[Rcpp::export]]
Rcpp::NumericVector fkml_eval(std::string op, Rcpp::NumericVector x,
                               double mu, double sigma, double a, double b,
                               bool lower, bool logarithmic) {
  Rcpp::NumericVector y(x.size());
  for (R_xlen_t i=0; i<x.size(); ++i) {
    if (i % 1024 == 0) Rcpp::checkUserInterrupt();
    if (R_IsNA(x[i])) y[i]=NA_REAL;
    else if (op=="d") y[i]=fd::dfkml(x[i],mu,sigma,a,b,logarithmic);
    else if (op=="p") y[i]=fd::pfkml(x[i],mu,sigma,a,b,lower,logarithmic);
    else if (op=="q") y[i]=fd::qfkml(x[i],mu,sigma,a,b,lower,logarithmic);
    else Rcpp::stop("Unknown FKML operation");
  }
  return y;
}

// [[Rcpp::export]]
Rcpp::NumericVector fkml_coordinates(double median, double iqr, double a, double b) {
  const auto z=fk::from_median_iqr({median,iqr},a,b);
  if (!z) Rcpp::stop("Invalid or unrepresentable median-IQR parameters");
  return Rcpp::NumericVector::create(Rcpp::Named("mu")=z->mu,Rcpp::Named("sigma")=z->sigma);
}

// [[Rcpp::export]]
Rcpp::List fkml_search(Rcpp::NumericVector x, double tol, int iterlim, double a, double b,
                       double mu, double sigma) {
  fk::Holds holds;
  if (!std::isnan(mu)) holds.mu=mu;
  if (!std::isnan(sigma)) holds.sigma=sigma;
  if (!std::isnan(a)) holds.a=a;
  if (!std::isnan(b)) holds.b=b;
  const auto fit=fk::fit_restricted({x.begin(),static_cast<std::size_t>(x.size())},holds,tol,iterlim);
  Rcpp::List out=Rcpp::List::create(
      Rcpp::Named("status")=fk::status_name(fit.status),
      Rcpp::Named("certified")=fk::outcome(fit).certified,
      Rcpp::Named("evaluations")=fit.evaluations);
  if (fit.status==fk::FitStatus::uniform_interval) {
    out["mu_interval"]=Rcpp::NumericVector::create(fit.mu_lower,fit.mu_upper);
    out["mu_interval_error"]=Rcpp::NumericVector::create(fit.mu_lower_error,fit.mu_upper_error);
  }
  if (fit.status==fk::FitStatus::certified || fit.status==fk::FitStatus::uniform_interval ||
      fit.status==fk::FitStatus::uncertified || fit.status==fk::FitStatus::exact_uniform) {
    out["coefficients"]=Rcpp::NumericVector::create(
        Rcpp::Named("mu")=fit.mu, Rcpp::Named("sigma")=fit.sigma,
        Rcpp::Named("a")=fit.a, Rcpp::Named("b")=fit.b);
    out["logLik"]=fit.loglik;
  }
  return out;
}
