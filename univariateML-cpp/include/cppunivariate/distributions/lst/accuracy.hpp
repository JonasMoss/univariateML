#pragma once
#include "../st/local_accuracy.hpp"
#include "certificate.hpp"
#include <algorithm>
#include <utility>
#include <vector>
namespace cppunivariate { namespace t_local_accuracy {
// Location is measured in units of the returned physical scale. Shape uses
// its public relative error, including the offset in the log coordinate.
template<class Result,class Sample>
inline bool refine(Result& r,const Sample& x,double held_mu,double held_scale,
                   double held_shape,double tol,int maxit,bool standardized,double& shape,
                   double ordinary_scale=NAN){
 tol=std::min(tol,1e-10);
 const bool hn=!std::isnan(held_shape);
 const bool reciprocal=!hn && std::isnan(held_mu) && std::isnan(held_scale) && shape>=64;
 const bool seam_sd=reciprocal && standardized;
 const double origin=r.mu;
 const double unit=seam_sd?(std::isfinite(ordinary_scale)?ordinary_scale:r.sigma*std::sqrt(1-2/shape)):r.sigma;
 if(!(unit>0&&std::isfinite(unit)&&std::isfinite(origin)))return false;
 double low=x[0],high=x[0];for(double v:x){low=std::min(low,v);high=std::max(high,v);}
 double spread=high-low;if(!std::isfinite(spread))spread=high/2-low/2;
 const bool empirical_floor=!standardized&&!std::isnan(held_scale)&&spread>0;
 std::vector<double> y;for(double v:x)y.push_back((v-origin)/unit);
 const double floor=standardized?2:std::isnan(held_mu)?1:0;
 const bool edge=!hn&&floor==1&&shape<1.001;
 std::array<double,4> p{{0,0,hn?0:edge?shape:reciprocal?1/shape:std::log(shape-floor),0}};
 const auto objective=[&](const std::array<local_accuracy::Jet,4>& q){
  if(reciprocal && !(q[2].v>0 && q[2].v<1/floor))return local_accuracy::Jet(NAN);
  const auto d=hn?local_accuracy::Jet(shape):edge?q[2]:reciprocal?1/q[2]:floor+local_accuracy::exp(q[2]);
  if(edge&&d.v<floor)return local_accuracy::Jet(NAN);
  const auto scale=local_accuracy::exp(q[1]);
  const auto physical=standardized&&!seam_sd?scale*local_accuracy::sqrt((d-2)/d):scale;
  local_accuracy::JetSum f(x.size()*(local_accuracy::log(physical)-st_accuracy::mode(d)));
  for(double v:y){
    const auto z=(v-q[0])/physical;
    if(std::abs(z.v)>1e70){
      f.add((d+1)/2*local_accuracy::softplus(2*local_accuracy::log(local_accuracy::abs(z))-local_accuracy::log(d)));
      continue;
    }
    const auto w=z*z;
    if(reciprocal && w.v*q[2].v<=.125){
      const auto u=w*q[2];
      // log1pmx(u)/tau = tau*w^2 times the regular series.
      local_accuracy::Jet series=-1./24;
      for(int k=23;k>=2;--k)series=(k%2?1.:-1.)/k+u*series;
      f.add((w+local_accuracy::log1p(u)+q[2]*w*w*series)*.5);
    }else{
      f.add(st_accuracy::kernel(d,w));
    }
  }
  return f.value();
 };
 const auto error=[&](const std::array<double,4>& q,const std::array<double,4>& step){
  auto s=step;
  if(seam_sd)s[1]+=s[2]/(1-2*q[2]);
  if(!hn)s[2]*=edge||reciprocal?1/q[2]:std::exp(q[2])/(floor+std::exp(q[2]));
  const double sd_factor=seam_sd?std::sqrt(1-2*q[2]):1;
  const double location_scale=empirical_floor?spread/unit:std::exp(q[1])/sd_factor;
  return std::max(std::abs(s[0])/std::max(std::abs(origin/unit+q[0]),location_scale),std::max(std::abs(s[1]),std::abs(s[2])));
 };
 bool boundary=false;
 if(edge){auto at=p;at[2]=floor;boundary=objective(local_accuracy::variables(at)).g[2]>=0;if(boundary)p[2]=floor;}
 bool free_shape=!hn&&(!edge||!boundary);
 if(!local_accuracy::subset(p,{{std::isnan(held_mu),std::isnan(held_scale),free_shape,false}},tol,maxit,objective,error,r.stop_detail))return false;
 // Nuisance refinement may uncover a small inward shape score previously
 // hidden by a likelihood tie. Continue in natural shape coordinates.
 if(edge&&!free_shape&&objective(local_accuracy::variables(p)).g[2]<0){
  free_shape=true;
  if(!local_accuracy::subset(p,{{std::isnan(held_mu),std::isnan(held_scale),true,false}},tol,maxit,objective,error,r.stop_detail))return false;
 }
 r.mu=std::isnan(held_mu)?origin+unit*p[0]:held_mu;
 const double fitted_shape=hn?shape:edge?p[2]:reciprocal?1/p[2]:floor+std::exp(p[2]);
 const double sd_factor=seam_sd?std::sqrt(1-2/fitted_shape):1;
 r.sigma=std::isnan(held_scale)?unit*std::exp(p[1])/sd_factor:held_scale;
 shape=fitted_shape;
 auto represented=p;represented[0]=(r.mu-origin)/unit;represented[1]=std::log(r.sigma*sd_factor/unit);
 if(!hn&&!edge)represented[2]=reciprocal?1/fitted_shape:std::log(fitted_shape-floor);
 r.logLik=-objective(local_accuracy::variables(represented)).v-x.size()*std::log(unit);
 return (std::isfinite(r.logLik)&&(!std::isnan(held_mu)||local_accuracy::represented(r.mu,std::max(std::abs(r.mu),empirical_floor?spread:r.sigma),tol))&&(!std::isnan(held_scale)||local_accuracy::represented(r.sigma,r.sigma,tol)));
}

// The all-free certificate can fail after the profile search has found a
// finite improving point. Polish that nomination and check that the
// represented fit still beats the normal and retains the witnessed gain.
template<class Result>
inline bool joint_fallback(Result& r,span x,double tol,int maxit,bool standardized,double& shape){
 const double floor=standardized?2:1;
 const auto& candidates=r.stop_detail.candidates;
 for(const auto& candidate:candidates){
  if(candidate.model!=StopModel::Lst || candidate.coef.size()!=3)continue;
  const bool best=std::all_of(candidates.begin(),candidates.end(),[&](const FitCandidate& other){
   return candidate.loglik_lower>=other.loglik_lower;
  });
  if(!best)continue;
  const double v=candidate.coef[2];
  if(!(std::isfinite(v) && (standardized?v>floor:v>=floor)))continue;
  t_cert_detail::Data data;
  if(!t_cert_detail::data(x,data))return false;
  t_cert_detail::Engine engine(std::move(data),floor,0,maxit);
  const auto value=[&](double m,double s,double df){
   return engine.value(df,(m-engine.d.center)/engine.d.unit,std::log(s/engine.d.unit));
  };
  const auto nomination=value(candidate.coef[0],candidate.coef[1],v);
  if(!nomination.valid()||nomination.lo<=0)continue;
  auto fit=r;
  fit.mu=candidate.coef[0];
  fit.sigma=standardized?candidate.coef[1]/std::sqrt(1-2/v):candidate.coef[1];
  double df=v;
  if(!refine(fit,x,NAN,NAN,NAN,tol,maxit,standardized,df,candidate.coef[1]))continue;
  const double scale=standardized?fit.sigma*std::sqrt(1-2/df):fit.sigma;
  const auto gain=value(fit.mu,scale,df);
  if(!gain.valid()||gain.lo<=0||gain.hi<nomination.lo)continue;
  fit.stop_detail={};
  fit.certified=false;
  fit.singleton_proved=false;
  fit.accuracy_failure=false;
  r=fit;
  shape=df;
  return true;
 }
 return false;
}
} }
