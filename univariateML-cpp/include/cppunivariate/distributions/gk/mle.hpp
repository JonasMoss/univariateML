#pragma once
#include "dpqr.hpp"
#include "conditional.hpp"

namespace cppunivariate {

typedef g_transform::Status GkStatus;

struct GkResult : g_transform::Fit {
  double k=NAN;
};

inline FitOutcome outcome(const GkResult& r) { return r.decision; }

inline GkResult gk_mle(span x,double mu=NAN,double sigma=NAN,double g=NAN,
                          double k=NAN,double tol=1e-10,int maxit=200) {
  auto fit=g_transform::conditional<false>(x,mu,sigma,g,k,tol,maxit);
  const double shape=fit.tail;
  return {std::move(fit),shape};
}

} // namespace cppunivariate
