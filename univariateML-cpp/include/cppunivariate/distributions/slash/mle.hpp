#pragma once
#include "../../core/libm.hpp"
#include "../../core/outcome.hpp"
#include "../../core/maximizer_set.hpp"
#include "../sstd/local_accuracy.hpp"
#include "../../core/work_budget.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/precision.hpp"
#include "dpqr.hpp"
#include "../../core/span.hpp"
#include <algorithm>
#include <limits>
#include <vector>
namespace cppunivariate {
enum class SlashStatus { Ok, Unbounded, CollapseLimit, InvalidInput, IterationFailure };
struct SlashResult {double mu,sigma,logLik;int iterations;SlashStatus status;StopDetail stop_detail{};bool budget_exhausted=false;bool accuracy_failure=false;bool margin_decided=false;bool singleton_proved=false;MaximizerSet maximizers{};};
namespace slash_detail {
// A scale-score pass uses only log distances. Keep their subtraction and
// summation order identical to the uncached expression, including zeros and
// overflow-safe opposite-sign distances.
struct ScaleScore {
  std::vector<double> log_distance;
  template <typename Sample>
  ScaleScore(const Sample& x,double m) {
    log_distance.reserve(x.size());
    for(double v:x)log_distance.push_back(distributions::slash_log_distance_cached(v,m,0));
  }
  double operator()(double log_s) const {
    double g=0;
    for(double d:log_distance) {
      const double logt=2*(d-log_s)-std::log(2.0);
      // The saturated branch is exactly one in binary64; do not evaluate
      // exp merely to discover that branch. Compare at 4, the old clamp,
      // rather than at log(42), to avoid changing a switch comparison.
      if(logt>=4){g+=1;continue;}
      const double t=libm::exp(logt);
      g+=t<1e-7?-1+t-t*t/6:(t>=42?1:1-2*t/std::expm1(t));
    }
    return g;
  }
};
// Re-evaluate after affine back-transformation: subnormal rounding of the
// returned scale can invalidate an internal root.
template <typename Sample>
inline double scale_score(const Sample& x,double m,double log_s) {
  return ScaleScore(x,m)(log_s);
}
struct Profile {
  const std::vector<double>& x; double held; int maxit=65; double tol=1e-10;
  SlashResult operator()(double m) const {
    double s=held;
    if(std::isnan(s)) {
      CPPUNIV_EXTENDED_REAL radius=0;for(double v:x)radius=std::max(radius,std::abs(static_cast<CPPUNIV_EXTENDED_REAL>(v)-m));
      // Each scale-score term decreases from +1 to -1. Verified signs
      // bracket the unique scale maximum; the gate uses the represented scale.
      const double lower=std::log(std::numeric_limits<double>::denorm_min()),upper=std::log(std::numeric_limits<double>::max());
      double lo=std::max(lower,-350.0),hi=std::min(upper,static_cast<double>(std::log(radius))+1);
      const ScaleScore score{x,m};
      double step=32;for(std::int64_t bracket_pass=0; bracket_pass<solver_budget(maxit) && (score(lo)<=0 && lo>lower); ++bracket_pass){lo=std::max(lower,lo-step);step*=2;}
      step=32;for(std::int64_t bracket_pass=0; bracket_pass<solver_budget(maxit) && (score(hi)>=0 && hi<upper); ++bracket_pass){hi=std::min(upper,hi+step);step*=2;}
      if(!(score(lo)>0 && score(hi)<0))return {m,s,-INFINITY,0,SlashStatus::IterationFailure};
      for(int k=0;k<maxit;++k){const double mid=lo/2+hi/2;if(mid==lo||mid==hi)break;if(score(mid)>0)lo=mid;else hi=mid;}
      if(hi-lo>std::min(tol,1e-10)*.125)return {m,s,-INFINITY,maxit,SlashStatus::IterationFailure};
      s=libm::exp(lo/2+hi/2);
      if(!(s>0 && std::isfinite(s) && std::abs(score(std::log(s)))<1e-3))return {m,s,-INFINITY,0,SlashStatus::IterationFailure};
    }
    const double log_s=std::log(s);
    double ll=0;for(double v:x)ll+=distributions::slash_log_density_cached(v,m,s,log_s);
    return {m,s,ll,0,SlashStatus::Ok};
  }
};

// Upper curvature bound and location score at m. The variance bound is
// complemented by the closed-form tail bound documented in the dossier.
inline bool held_slope_curvature(const Profile& p,double m,double lo,double hi,
                                 double& slope,double& curvature) {
  const double s=p.held;
  slope=0;curvature=0;
  if(!(s>0&&std::isfinite(s)))return false;
  for(double v:p.x) {
    const double z=(v-m)/s, t=(.5*z)*z;
    double score;
    if(t<1e-4)score=z*(.5-t/12+t*t*t/720);
    else if(t>=700)score=2/z;
    else score=2/z-z/std::expm1(t);
    slope+=score/s;
    const double left=std::abs((v-lo)/s),right=std::abs((v-hi)/s);
    const double upper=std::max(left,right);
    const double lower=(v>=lo&&v<=hi)?0:std::min(left,right);
    double bound=.25*upper*upper;
    if(lower>0) {
      const double q=(.5*lower)*lower;
      const double tail=2/(lower*lower)+(q>=700?0:1/std::expm1(q));
      bound=std::min(bound,tail);
    }
    curvature+=(bound/s)/s;
  }
  return std::isfinite(slope)&&std::isfinite(curvature);
}

struct HeldInterval {double lo,hi,flo,fhi;};

// Conditional on floating-point comparisons: exact-arithmetic Lipschitz and
// curvature bounds, with a practical likelihood margin, not interval math.
// A finite `strict` replaces the margin: the cover then succeeds only if
// every location lies at or below that height.
inline bool certify_held(const Profile& p,const std::vector<double>& grid,
                         const std::vector<double>& ll,double offset,
                         SlashResult& best,double& polish_lo,double& polish_hi,
                         std::int64_t budget=-1,double strict=special::kNaN) {
  if(!(p.held>0&&std::isfinite(p.held))||!std::isfinite(best.logLik)||!std::isfinite(offset))return false;
  const double lip=static_cast<double>(p.x.size())*1.4142135623730950488/p.held;
  if(!std::isfinite(lip))return false;
  std::vector<HeldInterval> stack;
  for(std::size_t i=1;i<grid.size();++i) {
    if(!std::isfinite(ll[i-1])||!std::isfinite(ll[i]))return false;
    stack.push_back({grid[i-1],grid[i],ll[i-1],ll[i]});
  }
  std::int64_t work=0;
  while(!stack.empty()) {
    if(++work>(budget<0?certificate_budget(p.maxit):budget)) {
      best.budget_exhausted=true;
      const double ll=best.logLik-offset;
      best.stop_detail.candidates.push_back({{best.mu,best.sigma},ll,ll,StopModel::None});
      best.stop_detail.loglik_lower=ll;best.stop_detail.loglik_upper=INFINITY;
      return false;
    }
    const HeldInterval q=stack.back();stack.pop_back();
    const auto cutoff=[&]() {
      return std::isnan(strict)?best.logLik+1e-9*(1+std::abs(best.logLik-offset)):strict;
    };
    const double width=q.hi-q.lo;
    const double upper=std::max(std::max(q.flo,q.fhi),
        (q.flo/2+q.fhi/2)+(lip*width)/2);
    if(upper<=cutoff())continue;
    if(std::max(q.flo,q.fhi)>strict)return false;
    const double mid=q.lo/2+q.hi/2;
    if(!(mid>q.lo&&mid<q.hi))return false;
    const SlashResult f=p(mid);
    if(!std::isfinite(f.logLik))return false;
    if(f.logLik>best.logLik){best=f;polish_lo=q.lo;polish_hi=q.hi;}
    double slope,curvature;
    if(held_slope_curvature(p,mid,q.lo,q.hi,slope,curvature)) {
      const double radius=std::max(mid-q.lo,q.hi-mid);
      const double bound=f.logLik+std::abs(slope)*radius+.5*curvature*radius*radius;
      if(bound<=cutoff())continue;
    }
    stack.push_back({q.lo,mid,q.flo,f.logLik});
    stack.push_back({mid,q.hi,f.logLik,q.fhi});
  }
  return true;
}

// Score bracket for a vector of nonnegative residuals. The log likelihood is
// n-Lipschitz in log scale, so the final bracket also bounds root error.
inline bool residual_root(const ScaleScore& score,double& lo,double& hi,int maxit=200) {
  maxit = static_cast<int>(solver_budget(maxit));
  lo=-740;hi=710;
  if(!(score(lo)>0 && score(hi)<0))return false;
  for(int j=0;j<maxit;++j) {
    const double mid=lo/2+hi/2;
    if(mid==lo||mid==hi)break;
    if(score(mid)>0)lo=mid;else hi=mid;
  }
  return true;
}

inline bool residual_root(const std::vector<double>& d,double& lo,double& hi,int maxit=200) {
  return residual_root(ScaleScore(d,0),lo,hi,maxit);
}

// A pointwise density bound, including the finite half-mass scale limit.
inline double residual_upper(const std::vector<double>& d,const ScaleScore& score,int maxit=200) {
  maxit = static_cast<int>(solver_budget(maxit));
  const std::size_t n=d.size(),k=std::count(d.begin(),d.end(),0.0);
  if(2*k>n)return INFINITY;
  if(2*k==n) {
    double v=-static_cast<double>(n)*.91893853320467274178-(n-k)*std::log(2.0);
    for(double z:d)if(z>0)v-=2*std::log(z);
    return v;
  }
  double lo,hi;
  if(!residual_root(score,lo,hi,maxit))return INFINITY;
  const double z=lo/2+hi/2,s=libm::exp(z);
  if(!(s>0&&std::isfinite(s)))return INFINITY;
  double v=0;for(double a:d)v+=distributions::slash_log_density_cached(a,0,s,z);
  return v+n*(hi-lo);
}

inline double residual_upper(const std::vector<double>& d,int maxit=200) {
  return residual_upper(d,ScaleScore(d,0),maxit);
}

inline bool certify_free(const Profile& p,const std::vector<double>& grid,const std::vector<double>& ll,
                         double offset,double boundary,SlashResult& best,double& polish_lo,
                         double& polish_hi,std::int64_t budget=-1,double strict=special::kNaN) {
  struct Interval {double lo,hi,flo,fhi;};
  std::vector<Interval> stack;
  for(std::size_t i=1;i<grid.size();++i)stack.push_back({grid[i-1],grid[i],ll[i-1],ll[i]});
  std::int64_t work=0;const double n=p.x.size();
  while(!stack.empty()) {
    if(++work>(budget<0?certificate_budget(p.maxit):budget)) {
      best.budget_exhausted=true;
      const double ll=best.logLik-offset;
      best.stop_detail.candidates.push_back({{best.mu,best.sigma},ll,ll,StopModel::None});
      best.stop_detail.loglik_lower=ll;best.stop_detail.loglik_upper=INFINITY;
      return false;
    }
    const auto q=stack.back();stack.pop_back();
    if(std::max(q.flo,q.fhi)>strict)return false;
    const double mid=q.lo/2+q.hi/2;
    std::vector<double> near,far;
    for(double x:p.x) {
      near.push_back(x<q.lo?q.lo-x:(x>q.hi?x-q.hi:0));
      far.push_back(std::max(std::abs(x-q.lo),std::abs(x-q.hi)));
    }
    const ScaleScore near_score{near,0};
    const double raw_margin=1e-9*(1+std::abs(best.logLik-offset));
    const double margin=std::isfinite(boundary)?std::min(raw_margin,1e-9*n):raw_margin;
    const double cutoff=!std::isnan(strict)?strict:
        best.logLik<=boundary+1e-8*n?boundary+1e-8*n:best.logLik+margin;
    double lower=best.sigma/2;
    for(int j=0;j<p.maxit&&lower>0&&near_score(std::log(lower))<=0;++j)lower/=2;
    const bool have_lower=lower>0&&near_score(std::log(lower))>0;
    if(have_lower) {
      const double lip=n*1.4142135623730951/lower,width=q.hi-q.lo;
      const double err=n*1500*std::ldexp(1.0,-p.maxit);
      double bound=INFINITY;
      if(std::isfinite(q.flo))bound=q.flo+lip*width+err;
      if(std::isfinite(q.fhi))bound=std::min(bound,q.fhi+lip*width+err);
      if(std::isfinite(q.flo)&&std::isfinite(q.fhi))
        bound=std::min(bound,std::max(std::max(q.flo,q.fhi),(q.flo/2+q.fhi/2)+lip*width/2)+err);
      if(bound<=cutoff)continue;
    }
    double upper=have_lower?INFINITY:residual_upper(near,near_score,p.maxit);
    if(upper<=cutoff)continue;
    if(!(mid>q.lo&&mid<q.hi))return false;
    const auto f=p(mid);
    if(f.status!=SlashStatus::Ok||!std::isfinite(f.logLik))return false;
    if(f.logLik>best.logLik+1e-12*(1+std::abs(best.logLik))){best=f;polish_lo=q.lo;polish_hi=q.hi;}
    // Establish uniform scale bounds by score signs for the closest and
    // furthest residual vectors. Failure only disables this sharper bound.
    const ScaleScore far_score{far,0};
    double sl=f.sigma/2,sh=f.sigma*2;
    for(int j=0;j<p.maxit&&sl>0&&near_score(std::log(sl))<=0;++j)sl/=2;
    for(int j=0;j<p.maxit&&std::isfinite(sh)&&far_score(std::log(sh))>=0;++j)sh*=2;
    if(sl>0&&std::isfinite(sh)&&near_score(std::log(sl))>0&&far_score(std::log(sh))<0) {
      double slope=0,curv=0,cross=0,info=0;
      for(std::size_t i=0;i<p.x.size();++i) {
        const double z=(p.x[i]-mid)/f.sigma,t=z*z/2;
        const double score=t<1e-4?z*(.5-t/12+t*t*t/720):(t>=700?2/z:2/z-z/std::expm1(t));
        slope+=score/f.sigma;
        const double zl=near[i]/sh,zu=far[i]/sl,tl=zl*zl/2,tu=zu*zu/2;
        double h=1+zu*zu/4;
        if(tl>0&&std::isfinite(tl)) {
          const double e=libm::exp(-tl),den=-std::expm1(-tl);
          const double peak=std::max(tl,1.0);
          h=std::min(h,2/(zl*zl)+e/den+2*peak*libm::exp(-peak)/(den*den));
        }
        curv+=h/(sl*sl);cross+=(1.4142135623730951+zu*h)/sl;
        const double a=tl>=350?0:2*tl*libm::exp(-2*tl),b=tu>=350?0:2*tu*libm::exp(-2*tu);
        info+=std::min(a,b);
      }
      if(info>0&&std::isfinite(info)) {
        const double radius=std::max(mid-q.lo,q.hi-mid);
        const double delta=1500*std::ldexp(1.0,-p.maxit)+1e-13;
        const double err=n*delta+cross*delta*radius;
        const double quad=f.logLik+err+std::abs(slope)*radius+.5*(curv+cross*cross/info)*radius*radius;
        upper=std::min(upper,quad);
      }
    }
    const double current_raw=1e-9*(1+std::abs(best.logLik-offset));
    const double current_margin=std::isfinite(boundary)?std::min(current_raw,1e-9*n):current_raw;
    const double current_cutoff=!std::isnan(strict)?strict:
        best.logLik<=boundary+1e-8*n?boundary+1e-8*n:best.logLik+current_margin;
    if(upper<=current_cutoff)continue;
    if(have_lower && residual_upper(near,near_score,p.maxit)<=current_cutoff)continue;
    stack.push_back({q.lo,mid,q.flo,f.logLik});stack.push_back({mid,q.hi,f.logLik,q.fhi});
  }
  return true;
}
}
} // namespace cppunivariate
#include "uniqueness.hpp"
namespace cppunivariate {
inline SlashResult slash_mle(span x,double tol=1e-10,int maxit=500,double sigma=special::kNaN,double mu=special::kNaN) {
  maxit = static_cast<int>(solver_budget(maxit));
  SlashResult bad={special::kNaN,special::kNaN,special::kNaN,0,SlashStatus::InvalidInput};
  if(x.empty()||!(tol>0&&std::isfinite(tol))||maxit<1||(!std::isnan(sigma)&&!(sigma>0&&std::isfinite(sigma))))return bad;

  if(!std::isnan(mu)) {
    if(!std::isfinite(mu))return bad;
    std::vector<double> y(x.begin(),x.end());for(double v:y)if(!std::isfinite(v))return bad;
    if(std::isnan(sigma)) {
      const std::size_t k=static_cast<std::size_t>(std::count(y.begin(),y.end(),mu));
      if(2*k>y.size()){bad.status=SlashStatus::Unbounded;return bad;}
      // At half mass the fixed-location scale likelihood lies strictly
      // below its collapse value for every positive scale.
      if(2*k==y.size()){bad.status=SlashStatus::CollapseLimit;return bad;}
    }
    double unit=std::isnan(sigma)?0:sigma;for(double v:y)unit=std::max(unit,std::abs(v-mu));
    if(!std::isfinite(unit)) {
      unit=std::max(std::abs(mu),std::isnan(sigma)?0:sigma);
      for(double v:y)unit=std::max(unit,std::abs(v));
    }
    if(!(unit>0))return bad;
    for(double& v:y)v=special::scaled_difference(v,mu,unit);
    slash_detail::Profile p{y,std::isnan(sigma)?sigma:sigma/unit,maxit,tol};
    // The conditional scale score is strictly monotone.
    auto r=p(0);r.singleton_proved=true;r.mu=mu;r.sigma=std::isnan(sigma)?unit*r.sigma:sigma;r.logLik-=y.size()*std::log(unit);
    if(r.status==SlashStatus::Ok && !(r.sigma>0 && std::isfinite(r.sigma) && std::isfinite(r.logLik)))r.status=SlashStatus::IterationFailure;
    if(r.status==SlashStatus::Ok && std::isnan(sigma) && !(std::abs(slash_detail::scale_score(x,mu,std::log(r.sigma)))<1e-3))r.status=SlashStatus::IterationFailure;
    if(r.status==SlashStatus::Ok&&std::isnan(sigma)&&!local_accuracy::represented(r.sigma,r.sigma,tol)){r.status=SlashStatus::IterationFailure;r.accuracy_failure=true;{if(r.sigma>0)record_accuracy(r,tol,{r.mu,r.sigma},{std::isnan(mu)?std::max(std::abs(r.mu),r.sigma):0,std::isnan(sigma)?r.sigma:0});else{r.stop_detail.accuracy_stop=AccuracyStop::None;r.stop_detail.attainable_tol=NAN;}}}
    return r;
  }
  std::vector<double> y(x.begin(),x.end());for(double v:y)if(!std::isfinite(v))return bad;
  std::sort(y.begin(),y.end());const double centre=y[y.size()/2];
  std::vector<double> distances;for(double v:y)distances.push_back(static_cast<double>(std::abs(static_cast<CPPUNIV_EXTENDED_REAL>(v)-centre)));
  std::sort(distances.begin(),distances.end());double scale=distances[distances.size()/2];
  if(!(scale>0)||!std::isfinite(scale))scale=y.back()/2-y.front()/2;
  if(!(scale>0)) {if(std::isnan(sigma)){bad.status=SlashStatus::Unbounded;return bad;}scale=sigma;}
  if(!std::isnan(sigma))scale=std::max(scale,sigma);
  for(double& v:y)v=static_cast<double>((static_cast<CPPUNIV_EXTENDED_REAL>(v)-centre)/scale);
  const double n=y.size();double boundary=special::kNegInf;
  if(std::isnan(sigma)) {
    for(std::size_t i=0;i<y.size();) {
      std::size_t j=i+1;while(j<y.size()&&y[j]==y[i])++j;
      if(2*(j-i)>y.size()){bad.status=SlashStatus::Unbounded;return bad;}
      if(2*(j-i)==y.size()) {
        double ll=-n*.91893853320467274178-(j-i)*std::log(2.0);
        for(double v:y)if(v!=y[i])ll-=2*std::log(std::abs(v-y[i]));
        boundary=std::max(boundary,ll);
      }
      i=j;
    }
  }
  slash_detail::Profile p{y,std::isnan(sigma)?sigma:sigma/scale,maxit,tol};
  std::vector<double> grid;
  for(int i=0;i<=128;++i)grid.push_back(static_cast<double>((1-i/CPPUNIV_EXTENDED_LITERAL(128.0,128.0L))*y.front()+(i/CPPUNIV_EXTENDED_LITERAL(128.0,128.0L))*y.back()));
  for(std::size_t i=0;i<y.size();++i) {
    grid.push_back(y[i]);
    if(i&&y[i]>y[i-1])for(int k=1;k<8;++k)grid.push_back(y[i-1]+(y[i]-y[i-1])*k/8);
  }
  if(std::isnan(sigma)&&std::isfinite(boundary)) {
    for(std::size_t i=0;i<y.size();) {
      std::size_t j=i+1;while(j<y.size()&&y[j]==y[i])++j;
      if(2*(j-i)==y.size()) for(int k=1;k<=12;++k) {
        const double step=libm::pow(10.0,-k);
        if(y[i]-step>y.front())grid.push_back(y[i]-step);
        if(y[i]+step<y.back())grid.push_back(y[i]+step);
      }
      i=j;
    }
  }
  std::sort(grid.begin(),grid.end());grid.erase(std::unique(grid.begin(),grid.end()),grid.end());
  SlashResult best=p(grid.front());bool refined=grid.size()==1,failed=false;std::vector<double> ll;
  for(double m:grid){auto f=p(m);ll.push_back(f.logLik);if(f.logLik>best.logLik)best=f;}
  for(std::size_t i=0;i<grid.size();++i)if((i==0||ll[i]>=ll[i-1])&&(i+1==grid.size()||ll[i]>=ll[i+1])) {
    double lo=grid[i==0?0:i-1],hi=grid[i+1==grid.size()?i:i+1];int it=0;
    // Golden-section refinement of every grid-local maximum.
    double a=hi-(hi-lo)*.6180339887498948482,b=lo+(hi-lo)*.6180339887498948482;
    auto fa=p(a),fb=p(b);
    for(;it<maxit&&hi-lo>tol;++it) {
      if(fa.logLik>fb.logLik){hi=b;b=a;fb=fa;a=hi-(hi-lo)*.6180339887498948482;fa=p(a);}
      else{lo=a;a=b;fa=fb;b=lo+(hi-lo)*.6180339887498948482;fb=p(b);}
    }
    auto f=fa.logLik>fb.logLik?fa:fb;f.iterations=it;
    if(it==maxit){f.status=SlashStatus::IterationFailure;failed=true;}else refined=true;
    if(f.logLik>best.logLik)best=f;
  }
  if(failed || !refined)best.status=SlashStatus::IterationFailure;
  if(std::isnan(sigma)&&best.status==SlashStatus::Ok) {
    double lo=0,hi=0;
    if(!slash_detail::certify_free(p,grid,ll,n*std::log(scale),boundary,best,lo,hi)) {
      if(best.budget_exhausted) {
        best.status=SlashStatus::IterationFailure;
        for(auto& c:best.stop_detail.candidates){c.coef[0]=centre+scale*c.coef[0];c.coef[1]*=scale;}
        return best;
      }
      bad.status=SlashStatus::IterationFailure;return bad;
    }
    if(hi>lo) {
      int it=0;
      double a=hi-(hi-lo)*.6180339887498948482,b=lo+(hi-lo)*.6180339887498948482;
      auto fa=p(a),fb=p(b);
      for(;it<maxit&&hi-lo>tol;++it) {
        if(fa.logLik>fb.logLik){hi=b;b=a;fb=fa;a=hi-(hi-lo)*.6180339887498948482;fa=p(a);}
        else{lo=a;a=b;fa=fb;b=lo+(hi-lo)*.6180339887498948482;fb=p(b);}
      }
      if(it==maxit){bad.status=SlashStatus::IterationFailure;return bad;}
      auto f=fa.logLik>fb.logLik?fa:fb;
      if(f.logLik>best.logLik){f.iterations=it;best=f;}
    }
  }
  if(!std::isnan(sigma)&&best.status==SlashStatus::Ok) {
    double lo=0,hi=0;
    if(!slash_detail::certify_held(p,grid,ll,n*std::log(scale),best,lo,hi)) {
      if(best.budget_exhausted) {
        best.status=SlashStatus::IterationFailure;
        for(auto& c:best.stop_detail.candidates){c.coef[0]=centre+scale*c.coef[0];c.coef[1]*=scale;}
        return best;
      }
      bad.status=SlashStatus::IterationFailure;return bad;
    }
    if(hi>lo) {
      int it=0;
      double a=hi-(hi-lo)*.6180339887498948482,b=lo+(hi-lo)*.6180339887498948482;
      auto fa=p(a),fb=p(b);
      for(;it<maxit&&hi-lo>tol;++it) {
        if(fa.logLik>fb.logLik){hi=b;b=a;fb=fa;a=hi-(hi-lo)*.6180339887498948482;fa=p(a);}
        else{lo=a;a=b;fa=fb;b=lo+(hi-lo)*.6180339887498948482;fb=p(b);}
      }
      if(it==maxit){bad.status=SlashStatus::IterationFailure;return bad;}
      auto f=fa.logLik>fb.logLik?fa:fb;
      if(f.logLik>best.logLik){f.iterations=it;best=f;}
    }
  }
  if(best.status!=SlashStatus::Ok || !std::isfinite(best.logLik)){bad.status=SlashStatus::IterationFailure;return bad;}
  // A half-mass collapse is preferred when no interior value exceeds it by 1e-8 n.
  // A uniform upper bound over a corner neighborhood is at least the
  // collapse value. The dossier's local strict bound leaves a separate
  // comparison away from the corner, which this margin does not settle.
  if(boundary>=best.logLik-1e-8*n){bad.status=SlashStatus::CollapseLimit;bad.margin_decided=true;return bad;}
  {
    const double accuracy_center=std::isnan(sigma)?0:best.mu,accuracy_scale=std::isnan(sigma)?1:best.sigma;
    std::vector<double> accuracy_y;for(double v:y)accuracy_y.push_back((v-accuracy_center)/accuracy_scale);
    std::array<double,4> q{{(best.mu-accuracy_center)/accuracy_scale,std::log(best.sigma/accuracy_scale),0,0}};
    const auto objective=[&](const std::array<local_accuracy::Jet,4>& a){
      local_accuracy::JetSum f(y.size()*(a[1]+.91893853320467274178+std::log(2.)));
      for(double v:accuracy_y){auto z=(v-a[0])/local_accuracy::exp(a[1]);
        if(std::abs(z.v)>1e70){f.add(2*local_accuracy::log(local_accuracy::abs(z))-std::log(2.));continue;}
        auto t=z*z/2;
        if(t.v<.01){auto t2=t*t;f.add(t/2-t2/24+t2*t2/2880-t2*t2*t2/181440);}
        else f.add(local_accuracy::log(t)-local_accuracy::log1p(-local_accuracy::exp(-t)));}
      return f.value();
    };
    if(!local_accuracy::subset(q,{{true,std::isnan(sigma),false,false}},tol,maxit,objective,[&](const std::array<double,4>& v,const std::array<double,4>& step){auto q=v;q[0]+=(centre/scale+accuracy_center)/accuracy_scale;return local_accuracy::location_error(q,step);},bad.stop_detail)){bad.mu=centre+scale*best.mu;bad.sigma=std::isnan(sigma)?scale*best.sigma:sigma;bad.logLik=best.logLik-n*std::log(scale);bad.status=SlashStatus::IterationFailure;bad.accuracy_failure=true;{if(bad.sigma>0)record_accuracy(bad,tol,{bad.mu,bad.sigma},{std::isnan(mu)?std::max(std::abs(bad.mu),bad.sigma):0,std::isnan(sigma)?bad.sigma:0});else{bad.stop_detail.accuracy_stop=AccuracyStop::None;bad.stop_detail.attainable_tol=NAN;}}return bad;}
    best.mu=accuracy_center+accuracy_scale*q[0];best.sigma=accuracy_scale*libm::exp(q[1]);best.logLik=-objective(local_accuracy::variables(q)).v-y.size()*std::log(accuracy_scale);
  }
  const auto multiplicity=slash_detail::count_maximizers(x,p,grid,ll,n*std::log(scale),best);
  best.singleton_proved=multiplicity==slash_detail::Multiplicity::Single;
  best.mu=centre+scale*best.mu;best.sigma=std::isnan(sigma)?scale*best.sigma:sigma;best.logLik-=n*std::log(scale);
  if(multiplicity==slash_detail::Multiplicity::Reflected && std::isfinite(best.mu)) {
    const double mirrored=slash_detail::reflection_sum(x)-best.mu;
    std::array<Point,2> points{};
    points[0].estimate={{{std::min(best.mu,mirrored),best.sigma}}};
    points[1].estimate={{{std::max(best.mu,mirrored),best.sigma}}};
    best.maximizers.dimension=2;best.maximizers.arbitrary_choice=true;
    if(best.maximizers.add_points({points.data(),points.size()})!=MaxsetStatus::Ok)best.maximizers={};
    else best.mu=points[0].estimate.values[0];
  }
  if(!std::isnan(sigma)&&(!std::isfinite(best.mu)||!std::isfinite(best.logLik))) {
    bad.status=SlashStatus::IterationFailure;return bad;
  }
  if(best.status==SlashStatus::Ok && std::isnan(sigma) && !(best.sigma>0 && std::isfinite(best.sigma) && std::isfinite(best.logLik) && std::abs(slash_detail::scale_score(x,best.mu,std::log(best.sigma)))<1e-3))best.status=SlashStatus::IterationFailure;
  if(best.status==SlashStatus::Ok&&(!local_accuracy::represented(best.mu,std::max(std::abs(best.mu),best.sigma),tol)||(std::isnan(sigma)&&!local_accuracy::represented(best.sigma,best.sigma,tol)))){best.status=SlashStatus::IterationFailure;best.accuracy_failure=true;{if(best.sigma>0)record_accuracy(best,tol,{best.mu,best.sigma},{std::isnan(mu)?std::max(std::abs(best.mu),best.sigma):0,std::isnan(sigma)?best.sigma:0});else{best.stop_detail.accuracy_stop=AccuracyStop::None;best.stop_detail.attainable_tol=NAN;}}}
  return best;
}

inline FitOutcome outcome(const SlashResult& r) {
  if (r.stop_detail.accuracy_stop == AccuracyStop::Tolerance) return FitOutcome::failure(OutcomeReason::Tolerance);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Conditioning) return FitOutcome::failure(OutcomeReason::Conditioning);
  if (r.accuracy_failure) return FitOutcome::failure(OutcomeReason::NoConvergence);
  if (r.budget_exhausted && r.status != SlashStatus::Unbounded && r.status != SlashStatus::CollapseLimit) return FitOutcome::budget();
  switch (r.status) {
    case SlashStatus::Ok: return r.maximizers.size ? FitOutcome::estimate(true,false) :
        r.singleton_proved ? FitOutcome::singleton(true) : FitOutcome::unknown_cardinality(true);
    case SlashStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    // Held location: proved unattained (the scale likelihood lies below the collapse for every
    // positive scale). Free location: decided by the 1e-8 n margin, never certified.
    case SlashStatus::CollapseLimit: return r.margin_decided ? FitOutcome::failure(OutcomeReason::Unresolved) : FitOutcome::nonexistence(OutcomeReason::Unattained);
    case SlashStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case SlashStatus::IterationFailure: return FitOutcome::failure(OutcomeReason::NoConvergence);
  }
  return {};
}


}
