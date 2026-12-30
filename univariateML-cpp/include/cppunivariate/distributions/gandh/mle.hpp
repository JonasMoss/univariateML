#pragma once
#include "dpqr.hpp"
#include "../gk/conditional.hpp"

namespace cppunivariate {

typedef g_transform::Status GandhStatus;

struct GandhResult : g_transform::Fit {
  double h=NAN;
};

inline FitOutcome outcome(const GandhResult& r) { return r.decision; }

inline GandhResult gandh_mle(span x,double mu=NAN,double sigma=NAN,double g=NAN,
                          double h=NAN,double tol=1e-10,int maxit=200) {
  auto fit=g_transform::conditional<true>(x,mu,sigma,g,h,tol,maxit);
  const double shape=fit.tail;
  return {std::move(fit),shape};
}

} // namespace cppunivariate
