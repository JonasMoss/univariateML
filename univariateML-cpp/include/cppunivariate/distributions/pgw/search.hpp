// Global comparison over log exponent, including both noncompact ends.
#pragma once
#include "enclosure.hpp"
#include <queue>

namespace cppunivariate {
namespace pgw_detail {

inline PgwResult limit(const Data& data, StopModel model, std::vector<double> coef,
                       double ll, int iterations) {
  if (!valid_stop_coefficients(model,coef) || !std::isfinite(ll-data.logsum))
    return stop(PgwStatus::NumericalFailure,iterations);
  auto r = stop(model==StopModel::ThresholdWeibull ? PgwStatus::ThresholdBoundary :
                PgwStatus::PowerGompertzBoundary,iterations);
  r.certified = true;
  r.logLik = ll-data.logsum;
  auto& s = r.stop_detail;
  s.limit_model = model;
  s.limit_coef = coef;
  s.limit_loglik = r.logLik;
  const double pad = 512*std::numeric_limits<double>::epsilon()*
                     (data.n()+std::abs(ll)+std::abs(data.logsum));
  s.loglik_lower = r.logLik-pad;
  s.loglik_upper = r.logLik+pad;
  s.candidates.push_back({coef,s.loglik_lower,s.loglik_upper,model});
  return r;
}

inline PgwResult threshold(const Data& data, const Root& t) {
  if (!std::isfinite(t.ll)) return stop(PgwStatus::IterationFailure,data.cap);
  const double factor = data.a == data.lo ? -std::log(2.) : 0.;
  return limit(data,StopModel::ThresholdWeibull,
               {data.free_a()?data.lo:data.a,t.k,factor},t.ll+data.ties*factor,t.it);
}

inline PgwResult gompertz(const Data& data, const Point& x) {
  if (!x.ok) return stop(PgwStatus::IterationFailure,x.it);
  return limit(data,StopModel::PowerGompertz,
               {scaled_exp(data.hi,-x.w/x.b),x.b},x.ll,x.it);
}

struct Search {
  const Data& data;
  explicit Search(const Data& input) : data(input) {}
  int evaluations = 0;
  bool complete = true;
  double face = -INFINITY, second_face = -INFINITY;
  PgwResult boundary{};
  Point witness{0,0,0}, best{0,0,0};

  bool charge() {
    if (evaluations >= certificate_budget(data.cap)) return complete = false;
    ++evaluations;
    return true;
  }
  double level() const { return std::max(face,witness.ll); }
  double margin(double v) const {
    return 1024*std::numeric_limits<double>::epsilon()*(data.n()+std::abs(v));
  }
  Profile at(double p, Point guess={0,0,0}) {
    if (!charge()) return Profile(data,{p,0,0});
    Point x = conditional(data,p,guess);
    if (!x.ok && guess.b!=0) x = conditional(data,p);
    if (x.ok && x.ll>witness.ll) witness = x;
    return Profile(data,x);
  }

  Profile at(double p, const Profile& near) {
    if (!data.free_a() || !near.x.ok) return at(p);
    const double dp = p-near.x.p;
    return at(p,Point{p,near.x.w+(1+near.move_m)*dp,near.x.b*std::exp(near.move_s*dp)});
  }

  // Refine the profile score with a safeguarded Newton step. Propagate
  // both conditional sensitivities through log a=(p-w)/b+log x_max.
  void refine(Profile l, Profile r) {
    if (!(l.score>=0 && r.score<=0)) return;
    Profile q = std::abs(l.score) < std::abs(r.score) ? l : r;
    for (int i=0; i<data.cap && q.x.ok; ++i) {
      const double step = q.score/q.curvature;
      const double z = q.x.w-q.x.p;
      const double gain = data.free_a() ? std::abs((z*q.move_s-q.move_m)/q.x.b) : 0;
      const double err = std::abs(step)*std::max({1.,gain,std::abs(q.move_s)});
      if (q.curvature>0 && std::isfinite(err) && err <= std::min(1e-13,data.tol/16)) {
        if (!best.ok || q.x.ll > best.ll+margin(best.ll)) best = q.x;
        return;
      }
      if (q.score>0) l=q;
      else r=q;
      double p = q.x.p+step;
      if (!(q.curvature>0 && p>l.x.p && p<r.x.p)) p=(l.x.p+r.x.p)/2;
      if (!(p>l.x.p && p<r.x.p)) return;
      q = at(p,q);
    }
  }

  // For every stationary point sum u expm1(u)=n, hence u_max <= U.
  // Moving left in log c with a,b unchanged, the magnitude of the
  // second derivative is at most n(2+U). This bounds every stationary
  // value from a single conditional upper bound at the left endpoint.
  double max_u() const { return 1+std::log1p(data.n()); }
  struct Panel {
    Profile l,r;
    double upper;
    bool operator<(const Panel& other) const { return upper<other.upper; }
  };
  std::priority_queue<Panel> queue;

  void add(const Profile& l, const Profile& r) {
    const double width = r.x.p-l.x.p;
    const double upper = l.upper + data.n()*width*std::min(1.,.5*(2+max_u())*width);
    if (upper+margin(upper)<level()) return;
    if (!l.x.ok || !r.x.ok) { complete = false; return; }
    if (l.score>=0 && r.score<=0 && !(best.ok && l.x.p<=best.p && best.p<=r.x.p))
      refine(l,r);
    queue.push({l,r,upper});
  }

  void cover(double lo, double hi) {
    // Include c=1 exactly so the Weibull member is always compared.
    const double start = std::clamp(0.,lo,hi);
    const Profile mid = at(start);
    Profile left = mid, right = mid;
    while ((left.x.p>lo || right.x.p<hi) && charge()) {
      if (left.x.p>lo) {
        Profile next = at(std::max(lo,left.x.p-1));
        add(next,left);
        left = next;
      }
      if (right.x.p<hi) {
        Profile next = at(std::min(hi,right.x.p+1));
        add(right,next);
        right = next;
      }
    }
    while (!queue.empty() && charge()) {
      const Panel p = queue.top();
      queue.pop();
      if (p.upper+margin(p.upper)<level()) continue;
      const double a = p.l.x.p, b = p.r.x.p;
      // In the Gompertz chart the derivative remains informative even
      // when the log-exponent score vanishes to first order in 1/c.
      if (data.free_a() && a>=2) {
        const auto H = enclose(data,p.l,std::exp(-b),std::exp(-a),true);
        if (H.score.lo>0 || H.score.hi<0) continue;
      }
      if (b-a <= .05) {
        if (best.ok && best.p>=a-.05 && best.p<=b+.05) {
          const auto B = enclose(data,Profile(data,best),std::min(a,best.p),std::max(b,best.p));
          if (B.curvature.lo>0) continue;
        }
        const auto B = enclose(data,p.l,a,b);
        if (B.score.lo>0 || B.score.hi<0 || B.curvature.hi<0) continue;
      }
      if (b-a<1e-11) { complete = false; continue; }
      const Profile q = at((a+b)/2,p.l);
      add(p.l,q);
      add(q,p.r);
    }
  }

  PgwResult finish() const {
    if (best.ok && best.ll+margin(best.ll)>=level()) {
      const bool clear = !std::isfinite(face) || best.ll>face+margin(face);
      return data.publish(scale_at(data,best),best.b,std::exp(best.p),true,evaluations,complete && clear);
    }
    if (complete && std::isfinite(face) && face>second_face+margin(face) &&
        face>witness.ll+margin(face)) {
      PgwResult r = boundary;
      r.iterations = evaluations;
      return r;
    }
    auto r = stop(evaluations>=certificate_budget(data.cap) ? PgwStatus::Budget :
                  PgwStatus::Unresolved,evaluations);
    if (std::isfinite(face)) r.stop_detail = boundary.stop_detail;
    r.stop_detail.loglik_lower = level()-data.logsum;
    r.stop_detail.loglik_upper = INFINITY;
    r.stop_detail.budget_exhausted = r.status==PgwStatus::Budget;
    if (witness.ok) {
      const auto w = data.publish(scale_at(data,witness),witness.b,std::exp(witness.p),true,0,false);
      if (std::isfinite(w.logLik))
        r.stop_detail.candidates.push_back({{w.scale,w.shape,w.exponent},w.logLik,w.logLik});
    }
    return r;
  }

  PgwResult solve() {
    double lo = 0, hi = 0;
    if (data.free_b()) {
      const Root t = rate_root(data,true,true);
      if (!std::isfinite(t.ll)) return stop(PgwStatus::IterationFailure,data.cap);
      // Tangent to expm1(u)-u at the optimal threshold, plus the m
      // minimum logistic terms. See the PGW search note.
      lo = std::log(data.ties/t.slope)-1e-10;
      if (data.free_a()) {
        boundary = threshold(data,t);
        face = t.ll;
        if (data.ties >= data.x.size()-data.ties &&
            std::all_of(data.x.begin(),data.x.end(),[&](double v){return v==data.lo || v==data.hi;}))
          return boundary;
      } else {
        const Profile base = at(0);
        if (!base.x.ok) return stop(PgwStatus::IterationFailure,data.cap);
        const double gap = distributions::pgw_log_ratio(data.a,data.lo);
        while (charge() && t.ll-data.n()*std::log1p(t.k*gap*
               (data.ties*std::exp(-lo)-t.slope)/data.n()) >= level()-margin(level())) lo-=1;
        // Every interior maximum has u_max <= U. If a>x_max, use
        // P <= 2 b^n exp(-b D) to bound b on the witness superlevel.
        hi = std::log(max_u()/std::log(2.))+1e-10;
        if (data.a>data.hi) {
          double B = data.n()/data.width;
          while (charge() && std::log(2.)+data.n()*std::log(B)-B*data.width>=level()-margin(level()))
            B*=2;
          hi += B*distributions::pgw_log_ratio(data.a,data.hi);
        }
      }
    }
    if (data.free_a()) {
      const Profile g = at(INFINITY);
      if (!g.x.ok || !std::isfinite(g.upper)) return stop(PgwStatus::IterationFailure,g.x.it);
      const auto G = gompertz(data,g.x);
      if (!data.free_b() && (data.lo==data.hi ||
          data.b*data.width<std::log(2.)-1e-14 ||
          (data.b==1 && data.lo*2==data.hi))) return G;
      // The face is a separate competitor, not a finite witness.
      witness = {0,0,0};
      second_face = std::min(face,g.x.ll);
      if (g.x.ll>face) { face=g.x.ll; boundary=G; }
      if (!data.free_b()) lo = face/data.n()-std::log(data.b)-1e-10;
      // Verify the direction out of h=0 over the entire remaining tail.
      hi = 3;
      while (charge()) {
        const auto bounds = enclose(data,g,0,std::exp(-hi));
        if (bounds.score.lo>0 || bounds.score.hi<0) break;
        hi += 1;
        if (hi>36) { complete=false; break; }
      }
    }
    if (!(lo<hi && std::isfinite(lo+hi)) || lo < -740 || hi>709)
      return stop(PgwStatus::NumericalFailure,evaluations);
    cover(lo,hi);
    return finish();
  }
};

}  // namespace pgw_detail
}  // namespace cppunivariate
