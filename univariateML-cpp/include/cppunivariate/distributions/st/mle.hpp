#pragma once
#include "../../core/libm.hpp"
#include "../../core/maximizer_set.hpp"
#include "../../core/outcome.hpp"
#include "local_accuracy.hpp"
#include "../../core/work_budget.hpp"
#include "../sstd/scalar_search.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/face_compare.hpp"
#include "dpqr.hpp"
#include "../sn/mle.hpp"
#include "../lst/mle.hpp"
#include "../ht/mle.hpp"
#include "../ht/dpqr.hpp"
#include "../hnorm/mle.hpp"
#include "../hnorm/dpqr.hpp"
#include "../../core/bfgs.hpp"
#include "../../core/span.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>
namespace cppunivariate {
enum class StStatus {Ok, InvalidInput, Unbounded, ScaleBoundary, NumericalFailure, SkewNormalBoundary, RightHalfTBoundary, LeftHalfTBoundary, RightHalfNormalBoundary, LeftHalfNormalBoundary, UnsupportedSample};
struct StResult {double xi,omega,alpha,nu,logLik;int iterations;StStatus status;unsigned restricted=0;unsigned reason=0;StopDetail stop_detail{};bool budget_exhausted=false;bool certified=false;bool accuracy_failure=false;MaximizerSet maximizers{}; bool singleton_proved = false;};

inline bool family_point(const StResult&, const FitCandidate& c) {
  return c.model == StopModel::None && c.coef.size() == 4 && std::isfinite(c.coef[0]) &&
         std::isfinite(c.coef[1]) && std::isfinite(c.coef[2]) && std::isfinite(c.coef[3]) &&
         c.coef[1] > 0 && c.coef[3] > 0;
}
// Certificate comparisons retain finite or limiting witnesses.
inline bool accurate_point(const StResult&, const FitCandidate&) { return false; }

inline FitOutcome outcome(const StResult& r) {
  if (r.reason == 11) return FitOutcome::failure(OutcomeReason::Unresolved);
  if (r.reason == 9) return FitOutcome::nonexistence(OutcomeReason::Unattained);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Tolerance) return FitOutcome::failure(OutcomeReason::Tolerance);
  if (r.stop_detail.accuracy_stop == AccuracyStop::Conditioning) return FitOutcome::failure(OutcomeReason::Conditioning);
  if (r.accuracy_failure) return FitOutcome::failure(OutcomeReason::NoConvergence);
  if (r.stop_detail.comparison_tie) return r.certified ? equal_faces_outcome(r.stop_detail, true) : comparison_outcome_of(r);
  if (r.budget_exhausted) return FitOutcome::budget();
  switch (r.status) {
    case StStatus::Ok: return r.maximizers.size ? FitOutcome::estimate(r.certified, false) :
        (r.singleton_proved ? FitOutcome::singleton(r.certified) : FitOutcome::unknown_cardinality(r.certified));
    case StStatus::UnsupportedSample: return FitOutcome::failure(OutcomeReason::Unsupported);
    case StStatus::InvalidInput: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case StStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case StStatus::ScaleBoundary: return r.reason == 6 && r.certified ? FitOutcome::nonexistence(OutcomeReason::Unattained) : FitOutcome::failure(OutcomeReason::Unresolved);
    case StStatus::NumericalFailure: return FitOutcome::failure(r.reason >= 1 && r.reason <= 4 ? OutcomeReason::NoConvergence : OutcomeReason::Evaluation);
    case StStatus::SkewNormalBoundary: return FitOutcome::limit(r.certified);
    case StStatus::RightHalfTBoundary: return FitOutcome::limit(r.certified);
    case StStatus::LeftHalfTBoundary: return FitOutcome::limit(r.certified);
    case StStatus::RightHalfNormalBoundary: return FitOutcome::limit(r.certified);
    case StStatus::LeftHalfNormalBoundary: return FitOutcome::limit(r.certified);
  }
  return {};
}
namespace st_detail {
// Transport a stopped limiting-family search, preserving its witnesses rather
// than treating subdivision exhaustion as a generic optimizer failure.
inline StopDetail face_transport(StopDetail detail,double origin,double unit,
    double n,StopModel interior,double sign=1,double penalty=0) {
 const double shift=n*std::log(unit)+penalty;
 for(auto& candidate:detail.candidates) {
  if(candidate.model==StopModel::None)candidate.model=interior;
  const bool half_t=candidate.model==StopModel::Ht;
  const std::size_t scale=half_t?2:1;
  if(candidate.coef.size()<=scale)return {};
  candidate.coef[0]=origin+sign*unit*candidate.coef[0];candidate.coef[scale]*=unit;
  if(sign<0 && candidate.model==StopModel::Ht)candidate.model=StopModel::ReflectedHt;
  if(sign<0 && candidate.model==StopModel::Hnorm)candidate.model=StopModel::ReflectedHnorm;
  candidate.loglik_lower-=shift;candidate.loglik_upper-=shift;
 }
 detail.limit_coef.clear();detail.limit_loglik=NAN;
 detail.loglik_lower-=shift;detail.loglik_upper-=shift;detail.segment_loglik_upper-=shift;
 return detail;
}
// The Student tail uses I_x(df/2,1/2), x = df/(df+h^2). For ordinary
// degrees of freedom try the smaller beta probability first. The cutoff
// .75 approximates the Student upper quartile and only predicts which
// side to try. Keep beta_log's special-shape formulas and its handling
// of tiny tails. Near either side-selection tie use both sides as usual.
inline double proposal_logcdf(double logh,bool negative,double df) {
 if(df>2 && df!=4 && df<1e8 && std::isfinite(logh)) {
  const double t=2*logh-std::log(df);
  const bool lower=logh>std::log(.75);
  const double log_coord=-student_detail::softplus(std::abs(t));
  if(std::abs(t)>1e-12 && log_coord>std::log(std::numeric_limits<double>::min())) {
   const double coord=std::exp(log_coord);
   const double p=t>0 ? special::ibeta_side(df/2,.5,coord,lower)
                      : special::ibeta_side(.5,df/2,coord,!lower);
   if(p>=special::ibeta_smallest && p<.5-1e-12) {
    const double logbeta=lower?std::log(p):special::fs_log1mexp(std::log(p));
    const double lp=-std::log(2.)+logbeta;
    return negative?lp:special::log1mexp(lp);
   }
  }
 }
 return student_detail::probability_log(logh,negative,df,true,true);
}

struct Cost {
 span x;
 double fixed[4];
 bool free[4];
 int dim() const {return int(free[0])+int(free[1])+int(free[2])+int(free[3]);}
 void unpack(const double* p,double* v) const {
  int j=0;for(int i=0;i<4;++i)v[i]=free[i]?p[j++]:fixed[i];
  if(free[1])v[1]=std::exp(v[1]);
  if(free[3])v[3]=1+std::exp(v[3]);
 }
 double operator()(const double* p) const {
  double v[4];unpack(p,v);
  if(!valid(v[0],v[1],v[2],v[3]))return INFINITY;
  const double df=v[3],mode=logmode(df),logdf=std::log(df);
  const double base=std::log(2.)-std::log(v[1]);
  const double loga=v[2]==0?special::kNegInf:std::log(std::abs(v[2]));
  const double root=std::sqrt(df),half_log=.5*std::log(df+1);
  double ll=0;
  for(double y:x) {
   const double z=standardize(y,v[0],v[1]);
   double q;
   if(std::isfinite(z)) {
    const double logz=std::log(std::abs(z));
    const double logh=(v[2]==0||z==0)?special::kNegInf:
      loga+logz-std::log(std::hypot(root,z))+half_log;
    const double lc=proposal_logcdf(logh,(v[2]<0)!=(z<0),df+1);
    q=base+(mode-student_detail::density_penalty(logz,df,logdf))+lc;
   } else q=logdensity(y,v[0],v[1],v[2],df);
   if(!std::isfinite(q))return INFINITY;
   ll+=q;
  }
  return -ll;
 }
 void gradient(const double* p,double* g) const {
  double v[4];unpack(p,v);double score[3]={0,0,0};
  if(free[0]||free[1]||free[2]) {
   const double df=v[3]+1,mode=logmode(df),logdf=std::log(df);
   const double root=std::sqrt(v[3]),factor=std::sqrt(df);
   for(double xval:x) {
    const double z=(xval-v[0])/v[1],den=std::hypot(root,z);
    const double h=v[2]*(z/den)*factor;
    const double logh=std::log(std::abs(h));
    const double logcdf=proposal_logcdf(logh,h<0,df);
    const double ratio=std::exp((mode-student_detail::density_penalty(logh,df,logdf))-logcdf);
    const double gz=-df*z/(den*den)+ratio*v[2]*(v[3]/den/den)*(factor/den);
    score[0]-=gz/v[1];score[1]+=-1-z*gz;score[2]+=ratio*(z/den)*factor;
   }
  }
  int j=0;for(int i=0;i<3;++i)if(free[i])g[j++]=-score[i];
  if(free[3]) {
   std::vector<double> q(p,p+dim());double h=1e-4*(1+std::abs(p[j]));
   q[j]=p[j]+h;double a=(*this)(q.data());q[j]=p[j]-h;double b=(*this)(q.data());g[j]=(a-b)/(2*h);
  }
 }
};
inline std::vector<double> pack(const Cost& c,const double* v) {
 std::vector<double> p;for(int i=0;i<4;++i)if(c.free[i])p.push_back(i==1?std::log(v[i]):i==3?std::log(v[i]-1):v[i]);return p;
}
struct Candidate {double v[4]={0,1,0,2};double ll=-INFINITY;bool ok=false;int iterations=0;};
inline Candidate optimize(Cost c,const double* start,double tol,int maxit) {
  maxit = static_cast<int>(solver_budget(maxit));
 Candidate out;auto p=pack(c,start);
 if(p.empty()){double q[1]={0};out.ll=-c(q);for(int i=0;i<4;++i)out.v[i]=c.fixed[i];out.ok=std::isfinite(out.ll);return out;}
 BfgsControl ctl;ctl.grad_tol=std::min(tol,1e-5);ctl.maxit=maxit;ctl.reltol=1e-14;ctl.step_tol=1e-10;
 auto r=bfgs_minimize(c,p.data(),ctl);
 if(r.status==BfgsStatus::BadInit||r.theta.empty()||!std::isfinite(r.f))return out;
 // BFGS retains both the value and gradient at its returned iterate.
 double norm=0;for(double q:r.grad)norm=std::hypot(norm,q);
 if(!std::isfinite(norm)||norm>1e-3)return out;
 c.unpack(r.theta.data(),out.v);out.ll=-r.f;out.iterations=r.iterations;out.ok=std::isfinite(out.ll);return out;
}
}

#include "certificate.hpp"

inline StResult st_mle_impl(span data,double tol=1e-10,int maxit=200,double xi=special::kNaN,double omega=special::kNaN,double alpha=special::kNaN,double nu=special::kNaN) {
  maxit = static_cast<int>(solver_budget(maxit));
 const double nan=special::kNaN;StResult bad{nan,nan,nan,nan,nan,0,StStatus::InvalidInput};
 if(data.empty()||!(tol>0)||!std::isfinite(tol)||maxit<=0||(!std::isnan(xi)&&!std::isfinite(xi))||(!std::isnan(omega)&&(!std::isfinite(omega)||omega<=0))||(!std::isnan(alpha)&&!std::isfinite(alpha))||(!std::isnan(nu)&&(!std::isfinite(nu)||nu<=0)))return bad;
 std::vector<double> sorted(data.begin(),data.end());for(double v:sorted)if(!std::isfinite(v))return bad;std::sort(sorted.begin(),sorted.end());
 if(std::isfinite(xi)&&std::isfinite(omega)&&std::isfinite(alpha)&&std::isfinite(nu)) {
  StResult out{xi,omega,alpha,nu,0,0,StStatus::Ok};for(double v:data)out.logLik+=st_detail::logdensity(v,xi,omega,alpha,nu);
  out.certified=std::isfinite(out.logLik);out.singleton_proved=out.certified;if(!out.certified)out.status=StStatus::NumericalFailure;return out;
 }
 if(sorted.size()==2 && sorted.front()!=sorted.back() &&
    std::isnan(xi) && std::isnan(omega) && std::isnan(alpha) && std::isnan(nu)) {
  bad.status=StStatus::UnsupportedSample;return bad;
 }
 if(alpha==0&&std::isnan(xi)&&std::isnan(nu))return st_cert_detail::symmetric_fit(data,tol,maxit,xi,omega,nu);
 if(std::isfinite(xi)&&std::isfinite(omega)&&std::isnan(alpha)&&std::isfinite(nu))return st_cert_detail::skew_fit(data,xi,omega,nu,maxit);
 if(std::isnan(xi)&&std::isfinite(omega)&&std::isnan(alpha)&&sorted.front()==sorted.back())return st_cert_detail::constant_location_skew(data,omega,nu);
 if(std::isnan(xi)&&std::isfinite(omega)&&std::isfinite(alpha)&&std::isfinite(nu))return st_cert_detail::location_fit(data,omega,alpha,nu,maxit);
 if(std::isfinite(xi)&&std::isnan(omega)&&std::isfinite(nu)) {
  if(alpha==0)return st_cert_detail::symmetric_scale_fit(data,xi,nu,maxit);
  bool pos=false,neg=false;for(double x:data){pos=pos||x>xi;neg=neg||x<xi;}
  if(std::isnan(alpha)&&!(pos&&neg))return st_cert_detail::one_sign_scale_fit(data,xi,nu,maxit);
 }
 const std::size_t n=sorted.size();std::size_t maxrun=1,run=1;for(std::size_t i=1;i<n;++i){run=sorted[i]==sorted[i-1]?run+1:1;maxrun=std::max(maxrun,run);}
 if(std::isnan(omega)) {
  std::size_t k=std::isnan(xi)?maxrun:std::count(sorted.begin(),sorted.end(),xi);
  double floor=std::isnan(nu)?1:nu;
  const double exponent=libm::fma(floor,static_cast<double>(n-k),-static_cast<double>(k));
  if(exponent<0){bad.status=StStatus::Unbounded;return bad;}
  if(exponent==0){bad.status=StStatus::ScaleBoundary;return bad;}
 }
 double origin=sorted[n/2],unit=sorted.back()-sorted.front();
 if(!(unit>0)||!std::isfinite(unit)){if(std::isfinite(omega))unit=omega;else {bad.status=StStatus::NumericalFailure;bad.reason=8;return bad;}}
 std::vector<double> y;for(double x:data)y.push_back((x-origin)/unit);span sy{y.data(),y.size()};
 double fx=std::isnan(xi)?nan:(xi-origin)/unit,fw=std::isnan(omega)?nan:omega/unit;
 st_detail::Candidate best,profile_witness;double profile_best=-INFINITY;
 const bool allfree=std::isnan(xi)&&std::isnan(omega)&&std::isnan(alpha)&&std::isnan(nu);
 const double proposal_tol=allfree?std::max(tol,1e-6):tol;
 const std::vector<double> as=std::isnan(alpha)?std::vector<double>{-8,-3,-1,0,1,3,8}:std::vector<double>{alpha};
 const std::vector<double> ns=std::isnan(nu)?std::vector<double>{1,1.5,3,8,30,200}:std::vector<double>{nu};
 // A few remote observations stretch the range far beyond the spread of the
 // rest, and a fit to the rest is then a narrow peak that no search in units
 // of the range can see. Search again in the units of every separate spread:
 // distances from the median, from the closer half outwards.
 std::vector<double> widths{1};
 if(std::isnan(fw)) {
  std::vector<double> distance;for(double v:y)distance.push_back(std::abs(v));
  std::sort(distance.begin(),distance.end());
  constexpr double separate=100;constexpr std::size_t retained=8;
  double outer=1;
  for(std::size_t j=n-1;j+1>=(n+1)/2 && widths.size()<retained;--j) {
   if(distance[j]>0 && distance[j]*separate<outer)widths.push_back(outer=distance[j]);
   if(j==0)break;
  }
 }
 double best_width=1;
 for(double width:widths) {
  std::vector<double> u;for(double v:y)u.push_back(v/width);
  const span su{u.data(),u.size()};
  const double gx=fx/width,gw=fw/width;
  for(double a:as)for(double d:ns) {
   st_detail::Cost inner{su,{gx,gw,a,d},{std::isnan(gx),std::isnan(gw),false,false}};
   double start[4]={0,0.5,a,d};auto p=st_detail::optimize(inner,start,proposal_tol,maxit);if(!p.ok)continue;
   const double back=n*std::log(width);
   if(p.ll-back>profile_best){profile_witness=p;profile_witness.v[0]*=width;profile_witness.v[1]*=width;profile_witness.ll-=back;profile_best=p.ll-back;}
   bool boundary=std::isnan(nu)&&d==1;
   st_detail::Cost full{su,{gx,gw,alpha,boundary?1.:nu},{std::isnan(gx),std::isnan(gw),std::isnan(alpha),std::isnan(nu)&&!boundary}};
   auto q=st_detail::optimize(full,p.v,proposal_tol,maxit);
   if(q.ok && std::isnan(nu) && q.v[3]<=1+1e-6) {
    // A transformed interior iterate can round to the restriction. Check
    // its untransformed score rather than accepting a vanishing Jacobian.
    const double h=1e-4;double near=0;
    for(double v:u)near+=st_detail::logdensity(v,q.v[0],q.v[1],q.v[2],q.v[3]+h);
    const double score=(near-q.ll)/h;
    if(!std::isfinite(score)||(q.v[3]==1 ? score>1e-3 : std::abs(score)>1e-3))q.ok=false;
   }
   if(q.ok&&q.ll-back>best.ll){best=q;best.v[0]*=width;best.v[1]*=width;best.ll-=back;best_width=width;}
  }
 }
 if(!std::isfinite(profile_best)){bad.status=StStatus::NumericalFailure;bad.reason=1;return bad;}
 const double reference=std::max(best.ll,profile_best),tie=1e-8*n;
 const auto& witness=best.ll>=profile_best?best:profile_witness;
 const double reference_ll=reference-n*std::log(unit);
 const FitCandidate reference_candidate{{origin+unit*witness.v[0],unit*witness.v[1],witness.v[2],witness.v[3]},reference_ll,reference_ll,StopModel::None};
 StResult boundary{nan,nan,nan,nan,-INFINITY,0,StStatus::NumericalFailure};
 // The skew-normal density is bounded by twice the normal density.
 // At held scale the two extreme residuals alone contribute at least
 // range^2/(4*scale^2) to the negative log likelihood.
 const double normal_upper=std::isfinite(fw)?
   n*(std::log(2.)-.91893853320467274178-std::log(fw))-(.5/fw)*(.5/fw):INFINITY;
 const double face_pad=128*std::numeric_limits<double>::epsilon()*(1+std::abs(reference));
 if(std::isnan(nu) && !(normal_upper<reference-tie-face_pad)) {
  auto sn=sn_mle(sy,proposal_tol,maxit,fx,fw,alpha);
  if(sn.status!=SnStatus::Ok&&sn.status!=SnStatus::RightHalfNormalBoundary&&sn.status!=SnStatus::LeftHalfNormalBoundary){
   bad.status=StStatus::NumericalFailure;bad.reason=2;
   if(sn.budget_exhausted || sn.stop_detail.comparison_tie) {
    bad.stop_detail=st_detail::face_transport(sn.stop_detail,origin,unit,n,StopModel::Sn);
    bad.budget_exhausted=sn.budget_exhausted;
   }
   return bad;
  }
  if(face_numerical_tie(sn.logLik,reference,tie) || face_numerical_tie(reference,sn.logLik,tie)) {
   const double ll=sn.logLik-n*std::log(unit);
   FitCandidate face{{origin+unit*sn.xi,unit*sn.omega,sn.alpha},ll,ll,StopModel::Sn};
   if(sn.status!=SnStatus::Ok)face={{origin+unit*sn.xi,unit*sn.omega},ll,ll,sn.status==SnStatus::RightHalfNormalBoundary?StopModel::Hnorm:StopModel::ReflectedHnorm};
   bad.stop_detail=comparison_detail(reference_candidate,face);
   bad.status=StStatus::NumericalFailure;return bad;
  }
  if(sn.status==SnStatus::Ok&&(sn.logLik>reference+tie||(best.ok&&best.v[3]>1e5&&sn.logLik>=reference-tie)))
   boundary={origin+unit*sn.xi,unit*sn.omega,sn.alpha,INFINITY,sn.logLik,sn.iterations,StStatus::SkewNormalBoundary};
  if((sn.status==SnStatus::RightHalfNormalBoundary||sn.status==SnStatus::LeftHalfNormalBoundary)&&sn.logLik>=reference-tie)
   boundary={origin+unit*sn.xi,unit*sn.omega,sn.alpha,INFINITY,sn.logLik,sn.iterations,sn.status==SnStatus::RightHalfNormalBoundary?StStatus::RightHalfNormalBoundary:StStatus::LeftHalfNormalBoundary};
 }
 if(std::isnan(alpha))for(double sign:{1.,-1.}) {
  std::vector<double> side;for(double v:y)side.push_back(sign*v);
  const double mu=std::isnan(fx)?nan:sign*fx;
  bool feasible=true;if(std::isfinite(mu))for(double v:side)if(v<mu)feasible=false;
  if(!feasible)continue;
  span sx{side.data(),side.size()};
  double face=-INFINITY;HtResult winner{};bool failed=false,plain_failure=false;
  auto value=[&](double d){auto h=ht_mle(sx,mu,d,fw);if(h.status!=HtStatus::Ok&&h.status!=HtStatus::NormalLimit){
   failed=true;if(!h.budget_exhausted)plain_failure=true;
   else {double penalty=0;if(std::isfinite(mu))for(double v:side)if(v==mu)penalty+=std::log(2.);
    bad.stop_detail=st_detail::face_transport(h.stop_detail,origin,unit,n,StopModel::Ht,sign,penalty);bad.budget_exhausted=true;}
  }if((h.status==HtStatus::Ok||h.status==HtStatus::NormalLimit)&&h.logLik>face){face=h.logLik;winner=h;}return (h.status==HtStatus::Ok||h.status==HtStatus::NormalLimit)?h.logLik:-INFINITY;};
  if(!std::isnan(nu))value(nu);
  else if(std::isnan(mu))value(nan);
  else {
   std::vector<double> grid;for(int j=0;j<=48;++j)grid.push_back(j*.25);
   std::vector<double> vals;for(double t:grid)vals.push_back(value(std::exp(t)));
   for(std::size_t j=1;j+1<grid.size();++j)if(vals[j]>=vals[j-1]&&vals[j]>=vals[j+1]){
    double l=grid[j-1],r=grid[j+1],a=r-(r-l)*.6180339887498949,b=l+(r-l)*.6180339887498949;
    double fa=value(std::exp(a)),fb=value(std::exp(b));
    for(int k=0;k<maxit&&r-l>1e-9;++k){if(fa>fb){r=b;b=a;fb=fa;a=r-(r-l)*.6180339887498949;fa=value(std::exp(a));}else{l=a;a=b;fa=fb;b=l+(r-l)*.6180339887498949;fb=value(std::exp(b));}}
    if(r-l>1e-9){failed=true;plain_failure=true;}
   }
   auto h=hnorm_mle(sx,mu,fw);
   if(h.status==HnormStatus::Ok&&h.logLik>face){face=h.logLik;winner={INFINITY,h.sigma,h.logLik,h.iterations,HtStatus::NormalLimit,0,h.mu};}
  }
  if(failed){bad.status=StStatus::NumericalFailure;bad.reason=3;if(plain_failure){bad.stop_detail={};bad.budget_exhausted=false;}return bad;}
  if(std::isfinite(mu))for(double v:side)if(v==mu)face-=std::log(2.);
  if(face_numerical_tie(face,reference,tie)) {
   const double ll=face-n*std::log(unit);
   FitCandidate half{{origin+unit*sign*winner.mu,winner.nu,unit*winner.sigma},ll,ll,sign>0?StopModel::Ht:StopModel::ReflectedHt};
   if(winner.status==HtStatus::NormalLimit)half={{origin+unit*sign*winner.mu,unit*winner.sigma},ll,ll,sign>0?StopModel::Hnorm:StopModel::ReflectedHnorm};
   bad.stop_detail=comparison_detail(reference_candidate,half);
   bad.status=StStatus::NumericalFailure;return bad;
  }
  if(face>=reference-tie&&face>boundary.logLik){bool normal=winner.status==HtStatus::NormalLimit;boundary={origin+unit*sign*winner.mu,unit*winner.sigma,sign*INFINITY,winner.nu,face,winner.iterations,normal?(sign>0?StStatus::RightHalfNormalBoundary:StStatus::LeftHalfNormalBoundary):(sign>0?StStatus::RightHalfTBoundary:StStatus::LeftHalfTBoundary)};}
 }
 if(std::isfinite(boundary.logLik)){boundary.logLik-=n*std::log(unit);{
    // Restore the exact observed endpoint before evaluating the represented face.
    const bool right=boundary.status==StStatus::RightHalfTBoundary || boundary.status==StStatus::RightHalfNormalBoundary;
    const bool left=boundary.status==StStatus::LeftHalfTBoundary || boundary.status==StStatus::LeftHalfNormalBoundary;
    if(std::isnan(xi) && right)boundary.xi=sorted.front();
    if(std::isnan(xi) && left)boundary.xi=sorted.back();
    boundary.logLik=0;
    for(double v:data) {
      if(boundary.status==StStatus::SkewNormalBoundary)boundary.logLik+=distributions::dsn(v,boundary.xi,boundary.omega,boundary.alpha,true);
      else if(boundary.status==StStatus::RightHalfTBoundary || boundary.status==StStatus::LeftHalfTBoundary)
        boundary.logLik+=distributions::dht(left?-v:v,left?-boundary.xi:boundary.xi,boundary.nu,boundary.omega,true);
      else boundary.logLik+=distributions::dhnorm(left?-v:v,left?-boundary.xi:boundary.xi,boundary.omega,true);
    }

    if(boundary.status==StStatus::SkewNormalBoundary)boundary.stop_detail=limit_detail({boundary.xi,boundary.omega,boundary.alpha},boundary.logLik,StopModel::Sn);
    if(boundary.status==StStatus::RightHalfNormalBoundary || boundary.status==StStatus::LeftHalfNormalBoundary)boundary.stop_detail=limit_detail({boundary.xi,boundary.omega},boundary.logLik,boundary.status==StStatus::RightHalfNormalBoundary?StopModel::Hnorm:StopModel::ReflectedHnorm);
    if(boundary.status==StStatus::RightHalfTBoundary || boundary.status==StStatus::LeftHalfTBoundary)boundary.stop_detail=limit_detail({boundary.xi,boundary.nu,boundary.omega},boundary.logLik,boundary.status==StStatus::RightHalfTBoundary?StopModel::Ht:StopModel::ReflectedHt);
    return boundary;
   }}
 if(!best.ok||profile_best>best.ll+tie){bad.status=StStatus::NumericalFailure;bad.reason=4;return bad;}
 if(std::abs(best.v[2])>1e5||best.v[3]>1e6){bad.status=StStatus::NumericalFailure;bad.reason=5;return bad;}
 {
  const bool edge=std::isnan(nu)&&best.v[3]<1.001;
  const bool wide=allfree&&best_width==1;
  const double accuracy_center=wide?0:best.v[0],accuracy_scale=wide?1:best.v[1];
  std::vector<double> accuracy_y;for(double v:y)accuracy_y.push_back((v-accuracy_center)/accuracy_scale);
  std::array<double,4> p{{(best.v[0]-accuracy_center)/accuracy_scale,std::log(best.v[1]/accuracy_scale),best.v[2],edge?best.v[3]:std::isnan(nu)&&best.v[3]>1?std::log(best.v[3]-1):0}};
  const auto objective=[&](const std::array<local_accuracy::Jet,4>& q){return st_accuracy::objective(accuracy_y,q,maxit,false,nu,edge);};
  const auto error=[&](const std::array<double,4>& q,const std::array<double,4>& s){
   return std::max(std::abs(s[0])/std::max(std::abs((origin/unit+accuracy_center)/accuracy_scale+q[0]),std::exp(q[1])),std::max(std::abs(s[1]),std::max(std::abs(s[2])/std::max(1.,std::abs(q[2])),std::abs(s[3])*(edge?1/q[3]:allfree?1:std::exp(q[3])/(1+std::exp(q[3]))))));};
  bool boundary=false;
  if(edge){auto at=p;at[3]=1;boundary=objective(local_accuracy::variables(at)).g[3]>=0;if(boundary)p[3]=1;}
  bool free_shape=std::isnan(nu)&&(!edge||!boundary);
  if(!local_accuracy::subset(p,{{std::isnan(xi),std::isnan(omega),std::isnan(alpha),free_shape}},tol,maxit,objective,error,bad.stop_detail)){bad.xi=std::isfinite(xi)?xi:origin+unit*best.v[0];bad.omega=std::isfinite(omega)?omega:unit*best.v[1];bad.alpha=best.v[2];bad.nu=best.v[3];bad.logLik=best.ll-n*std::log(unit);bad.status=StStatus::NumericalFailure;bad.accuracy_failure=true;{if(bad.omega>0 && bad.nu>0)record_accuracy(bad,tol,{bad.xi,bad.omega,bad.alpha,bad.nu},{std::isnan(xi)?std::max(std::abs(bad.xi),bad.omega):0,std::isnan(omega)?bad.omega:0,std::isnan(alpha)?std::max(1.,std::abs(bad.alpha)):0,std::isnan(nu)?bad.nu:0});else{bad.stop_detail.accuracy_stop=AccuracyStop::None;bad.stop_detail.attainable_tol=NAN;}}return bad;}
  if(edge&&!free_shape&&objective(local_accuracy::variables(p)).g[3]<0){
   if(!local_accuracy::subset(p,{{std::isnan(xi),std::isnan(omega),std::isnan(alpha),true}},tol,maxit,objective,error,bad.stop_detail)){bad.xi=std::isfinite(xi)?xi:origin+unit*best.v[0];bad.omega=std::isfinite(omega)?omega:unit*best.v[1];bad.alpha=best.v[2];bad.nu=best.v[3];bad.logLik=best.ll-n*std::log(unit);bad.status=StStatus::NumericalFailure;bad.accuracy_failure=true;{if(bad.omega>0 && bad.nu>0)record_accuracy(bad,tol,{bad.xi,bad.omega,bad.alpha,bad.nu},{std::isnan(xi)?std::max(std::abs(bad.xi),bad.omega):0,std::isnan(omega)?bad.omega:0,std::isnan(alpha)?std::max(1.,std::abs(bad.alpha)):0,std::isnan(nu)?bad.nu:0});else{bad.stop_detail.accuracy_stop=AccuracyStop::None;bad.stop_detail.attainable_tol=NAN;}}return bad;}
  }
  auto evaluation=local_accuracy::variables(p);
  if(!allfree)for(int j=0;j<4;++j)evaluation[j]=p[j]; // Value only; derivative axes were checked in the packed subset.
  const auto checked=objective(evaluation);
  best.v[0]=accuracy_center+accuracy_scale*p[0];best.v[1]=accuracy_scale*std::exp(p[1]);best.v[2]=p[2];best.v[3]=std::isfinite(nu)?nu:edge?p[3]:1+std::exp(p[3]);best.ll=-checked.v-y.size()*std::log(accuracy_scale);
 }
 StResult out{std::isfinite(xi)?xi:origin+unit*best.v[0],std::isfinite(omega)?omega:unit*best.v[1],best.v[2],best.v[3],best.ll-n*std::log(unit),best.iterations,StStatus::Ok,(std::isnan(nu)&&best.v[3]==1)?64u:0u};
 if(!std::isfinite(out.logLik)||(std::isnan(xi)&&!local_accuracy::represented(out.xi,std::max(std::abs(out.xi),out.omega),tol))||(std::isnan(omega)&&!local_accuracy::represented(out.omega,out.omega,tol))){out.status=StStatus::NumericalFailure;out.accuracy_failure=true;{if(out.omega>0 && out.nu>0)record_accuracy(out,tol,{out.xi,out.omega,out.alpha,out.nu},{std::isnan(xi)?std::max(std::abs(out.xi),out.omega):0,std::isnan(omega)?out.omega:0,std::isnan(alpha)?std::max(1.,std::abs(out.alpha)):0,std::isnan(nu)?out.nu:0});else{out.stop_detail.accuracy_stop=AccuracyStop::None;out.stop_detail.attainable_tol=NAN;}}}
 return out;
}

// At a held endpoint, a tied observation retains skew factor one while all
// nonzero one-sided residuals increase strictly toward factor two. The
// resulting density version is not the closed-endpoint half-law.
inline StResult st_mle(span data,double tol=1e-10,int maxit=200,double xi=special::kNaN,double omega=special::kNaN,double alpha=special::kNaN,double nu=special::kNaN) {
 auto out=st_mle_impl(data,tol,maxit,xi,omega,alpha,nu);
 if(alpha==0 && std::isfinite(nu) && out.status==StStatus::NumericalFailure) {
  // The held-shape search stopped. The Student-t fitter solves the same problem.
  const auto symmetric=st_cert_detail::symmetric_fit(data,tol,maxit,xi,omega,nu);
  if(symmetric.status==StStatus::Ok)return symmetric;
 }
 if(data.empty() || !(tol>0) || !std::isfinite(tol) || maxit<=0 ||
    !std::isfinite(xi) || !std::isnan(alpha) ||
    (!std::isnan(omega) && (!(omega>0) || !std::isfinite(omega))) ||
    (!std::isnan(nu) && (!(nu>0) || !std::isfinite(nu))))return out;
 std::size_t k=0,m=0;bool pos=false,neg=false;double logdistance=INFINITY;
 for(double x:data) {
  if(!std::isfinite(x))return out;
  if(x==xi){++k;continue;}
  ++m;pos=pos||x>xi;neg=neg||x<xi;
  const double distance=std::abs(x-xi);
  const double hi=std::max(std::abs(x),std::abs(xi)),lo=std::min(std::abs(x),std::abs(xi));
  const double ld=std::isfinite(distance)?std::log(distance):std::log(hi)+std::log1p(lo/hi);
  logdistance=std::min(logdistance,ld);
 }
 if(k==0 || m==0 || (pos&&neg))return out;
 const double floor=std::isnan(nu)?1:nu;
 if(std::isnan(omega) && libm::fma(floor,static_cast<double>(m),-static_cast<double>(k))<0)return out;
 if(out.status==StStatus::ScaleBoundary && out.reason==6)return out;
 // Uniform finite bounds: t_nu(z)<=phi(0), and for nu>=1,
 // t_nu(z)<=2*phi(0)/(1+z*z). For fixed nu use the power-tail
 // bound and split sigma at d_min/sqrt(nu). See the dossier proof.
 const double logphi=-.5*std::log(2*cppunivariate::pi),logtwo=std::log(2.);
 double upper=data.size()*(logtwo+logphi-std::log(omega));
 if(std::isnan(omega))upper=data.size()*((std::isnan(nu)?2*logtwo:logtwo)+logphi+(std::isnan(nu)?0:.5*std::log(nu))-logdistance);
 if(!std::isfinite(upper))return out;
 const double scale=std::isfinite(omega)?omega:out.omega;
 const double df=std::isfinite(nu)?nu:out.nu;
 double path=NAN;
 if(scale>0 && std::isfinite(scale) && df>0 && std::isfinite(df)) {
  path=m*logtwo;
  for(double x:data)path+=st_detail::logdensity(x,xi,scale,0,df);
 } else if(scale>0 && std::isfinite(scale) && df==INFINITY) {
  path=-static_cast<double>(k)*logtwo;
  for(double x:data)path+=distributions::dhnorm(pos?x:-x,pos?xi:-xi,scale,true);
 }
 const double margin=128*std::numeric_limits<double>::epsilon()*(1+std::abs(upper)+(std::isfinite(path)?std::abs(path):0));
 out.reason=9;out.certified=true;out.accuracy_failure=false;
 out.stop_detail={};out.stop_detail.loglik_lower=-INFINITY;out.stop_detail.loglik_upper=upper+margin;
 if(std::isfinite(path)) {
  out.logLik=path;out.stop_detail.limit_coef={xi,df,scale};
  out.stop_detail.limit_loglik=path;out.stop_detail.loglik_lower=path-margin;
  if(std::isfinite(omega) && std::isfinite(nu))out.stop_detail.loglik_upper=path+margin;
 }
 if(out.status==StStatus::Ok)out.status=pos?StStatus::RightHalfTBoundary:StStatus::LeftHalfTBoundary;
 return out;
}
}
