// Ordinary power generalized Weibull on finite, strictly positive samples.
#pragma once
#include "search.hpp"

namespace cppunivariate {

inline PgwResult pgw_mle(span x, double tol=1e-10, int maxit=200,
                         double scale=NAN, double shape=NAN, double exponent=NAN) {
  namespace pg = pgw_detail;
  const bool a = std::isnan(scale), b = std::isnan(shape), c = std::isnan(exponent);
  for (double v : {scale,shape,exponent})
    if (!std::isnan(v) && !(v>0 && std::isfinite(v))) return pg::stop(PgwStatus::InvalidArgument);
  if ((a || b || c) && !(tol>0 && std::isfinite(tol) && maxit>0))
    return pg::stop(PgwStatus::InvalidArgument);
  if (x.empty()) return pg::stop(PgwStatus::InvalidInput);
  for (double v : x) if (!(v>0 && std::isfinite(v))) return pg::stop(PgwStatus::InvalidInput);
  const int cap = static_cast<int>(solver_budget(maxit));
  const pg::Data data(x,scale,shape,tol,cap,exponent);
  if (!a && !b && !c) return data.publish(scale,shape,exponent,false,0);

  if (b && data.lo==data.hi && (a || scale==data.lo || (c && scale>data.lo)))
    return pg::stop(PgwStatus::Unbounded);
  if (!c) {
    if (exponent==1) {
      const auto w = weibull_mle(x,tol,cap,shape,scale);
      if (w.status == WeibullStatus::Ok)
        return data.publish(w.scale,w.shape,1,false,w.iterations);
      auto r = pg::stop(w.status==WeibullStatus::IterationFailure ?
                        PgwStatus::IterationFailure : PgwStatus::NumericalFailure,w.iterations);
      r.stop_detail.accuracy_stop = w.stop_detail.accuracy_stop;
      r.stop_detail.attainable_tol = w.stop_detail.attainable_tol;
      return r;
    }
    const auto q = pg::conditional(data,std::log(exponent));
    if (!q.ok) return pg::stop(PgwStatus::IterationFailure,q.it);
    return data.publish(pg::scale_at(data,q),q.b,exponent,false,q.it);
  }
  if (!a && !b) {
    const auto t = pg::rate_root(data,false);
    if (!std::isfinite(t.ll)) return pg::stop(PgwStatus::IterationFailure,cap);
    return data.publish(scale,shape,t.k,true,t.it);
  }
  if (!a && scale<=data.lo)
    return pg::threshold(data,pg::rate_root(data,true));
  pg::Search search{data};
  return search.solve();
}

}  // namespace cppunivariate
