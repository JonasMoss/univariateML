// Counting the global maximizers of a slash fit with free location.
// Included by mle.hpp after its covers. See "Uniqueness of a returned fit" in README.md.
#pragma once

namespace cppunivariate {
namespace slash_detail {

// Signed derivatives of the log standardized density h at z, up to scale:
// h_mm = h''(z), h_mt = h'(z) + z h''(z) and -h_tt = -z h'(z) - z^2 h''(z),
// where t is log scale. With r = z^2/2 the mixing weight has mean E and
// variance V under a truncated exponential law on [0, 1].
struct Curvature { double location, cross, scale; };
inline Curvature curvature(double z) {
  const double r=.5*z*z;
  double E,V;
  if(r<.05) {
    const double q=r*r;
    E=.5-r/12+r*q/720-r*q*q/30240;
    V=1./12-q/240+q*q/6048;
  } else {
    const double e=r<700?1/std::expm1(r):0;
    E=1/r-e;
    V=1/(r*r)-e*(1+e);
  }
  const double zz=z*z;
  return {-E+zz*V,z*(-2*E+zz*V),zz*(2*E-zz*V)};
}

// Strict joint concavity in location and log scale over the rectangle
// [lo,hi] x [slo,shi]; at a held scale slo = shi and only location counts.
// Each derivative is enclosed from its midpoint and a uniform slope bound,
// or for a distant observation by its tail.
inline bool concave_box(const std::vector<double>& x,double lo,double hi,double slo,double shi,bool held) {
  // The global slope bounds are 1/2, 1 and sqrt(10) in real arithmetic.
  // Keep the wider factors and a separate numerical allowance for rounding.
  constexpr double slope_location=.75,slope_cross=2.9,slope_scale=9.2,rounding=1e-11;
  double location=0,cross=0,cross_radius=0,scale=0;
  for(double v:x) {
    double a=INFINITY,b=-INFINITY;
    for(double m:{lo,hi})for(double s:{slo,shi}) {
      const double z=(v-m)/s;a=std::min(a,z);b=std::max(b,z);
    }
    if(!(std::isfinite(a)&&std::isfinite(b)))return false;
    const double nearest=a>0?a:b<0?-b:0;
    if(nearest>=6) {
      // Here e^{-r} times these polynomials decreases with |z|.
      const double e=1.01*std::exp(-.5*nearest*nearest);
      location+=2/(nearest*nearest)+e+rounding;
      cross_radius+=(2*nearest+nearest*nearest*nearest)*e+rounding;
      continue;
    }
    const double mid=.5*(a+b),radius=.5*(b-a)*(1+1e-12);
    if(!(radius<1))return false;
    const auto c=curvature(mid);
    location+=c.location+slope_location*radius+rounding;
    cross+=c.cross;cross_radius+=slope_cross*radius+rounding;
    scale+=c.scale-slope_scale*radius-rounding;
  }
  if(!(location<0))return false;
  if(held)return true;
  const double mixed=std::abs(cross)+cross_radius;
  return scale>0 && -location*scale>mixed*mixed*(1+1e-12);
}

// A location interval about the fitted point on which the (profile)
// likelihood is strictly concave. It holds at most one maximizer.
struct Peak { double lo,hi; bool valid; };
inline Peak concave_peak(const Profile& p,const SlashResult& best) {
  const bool held=!std::isnan(p.held);
  const double s=best.sigma,n=static_cast<double>(p.x.size());
  constexpr int halvings=20;
  double width=held?2:.5;
  for(int j=0;j<halvings;++j,width/=2) {
    const double r=width*s,lo=best.mu-r,hi=best.mu+r;
    if(!(lo<best.mu&&best.mu<hi))break;
    if(held) {
      if(concave_box(p.x,lo,hi,s,s,true))return {lo,hi,true};
      continue;
    }
    // Score signs at the nearest and furthest residuals bound every
    // conditional scale over the interval.
    std::vector<double> near,far;
    for(double x:p.x) {
      near.push_back(x<lo?lo-x:(x>hi?x-hi:0));
      far.push_back(std::max(std::abs(x-lo),std::abs(x-hi)));
    }
    const ScaleScore near_score{near,0},far_score{far,0};
    const double log_s=std::log(s),noise=1e-12*n;
    for(const double factor:{.25,1.,2.,4.}) {
      const double range=factor*width;
      if(near_score(log_s-range)>noise && far_score(log_s+range)< -noise) {
        if(concave_box(p.x,lo,hi,s*std::exp(-range)*(1-1e-14),s*std::exp(range)*(1+1e-14),false))
          return {lo,hi,true};
        break;
      }
    }
  }
  return {0,0,false};
}

// Whether every location outside the given disjoint increasing intervals
// lies strictly below the fitted height, beyond evaluation error.
inline bool dominates_outside(const Profile& p,const std::vector<double>& grid,
    const std::vector<double>& ll,double offset,const SlashResult& best,const std::vector<Peak>& peaks) {
  const double n=static_cast<double>(p.x.size());
  const double cutoff=best.logLik-1e-11*(n+std::abs(best.logLik)+std::abs(offset));
  std::vector<double> points,heights;
  const auto check=[&]() {
    if(points.size()<2)return true;
    auto incumbent=best;double lo=0,hi=0;
    return std::isnan(p.held)?certify_free(p,points,heights,offset,-INFINITY,incumbent,lo,hi,-1,cutoff):
        certify_held(p,points,heights,offset,incumbent,lo,hi,-1,cutoff);
  };
  const auto push=[&](double m,double height){points.push_back(m);heights.push_back(height);};
  std::size_t next=0;
  for(std::size_t i=0;i<grid.size();++i) {
    while(next<peaks.size()&&grid[i]>=peaks[next].lo) {
      // Close the outer piece at the peak's edge and reopen it beyond.
      if(!points.empty()&&peaks[next].lo>points.back())push(peaks[next].lo,p(peaks[next].lo).logLik);
      if(!check())return false;
      points.clear();heights.clear();
      if(peaks[next].hi<grid.back())push(peaks[next].hi,p(peaks[next].hi).logLik);
      ++next;
    }
    if(next&&grid[i]<=peaks[next-1].hi)continue;
    push(grid[i],ll[i]);
  }
  return check();
}

// The exact reflection sum min(x)+max(x) of a symmetric sample, or NaN.
inline double reflection_sum(span x) {
  std::vector<double> v(x.begin(),x.end());std::sort(v.begin(),v.end());
  double sum=NAN,error=0;
  for(std::size_t i=0,j=v.size()-1;i<=j&&j<v.size();++i,--j) {
    const double s=v[i]+v[j],b=s-v[i],e=(v[i]-(s-b))+(v[j]-b);
    if(!std::isfinite(s))return NAN;
    if(i==0){sum=s;error=e;}
    else if(s!=sum||e!=error)return NAN;
  }
  return error==0?sum:NAN;
}

enum class Multiplicity { Unknown, Single, Reflected };
// Decide the number of global maximizers in standardized coordinates.
inline Multiplicity count_maximizers(span x,const Profile& p,const std::vector<double>& grid,
    const std::vector<double>& ll,double offset,const SlashResult& best) {
  if(grid.size()==1)return Multiplicity::Single; // a constant sample at held scale
  const auto peak=concave_peak(p,best);
  if(!peak.valid)return Multiplicity::Unknown;
  if(dominates_outside(p,grid,ll,offset,best,{peak}))return Multiplicity::Single;
  if(std::isnan(reflection_sum(x)))return Multiplicity::Unknown;
  // An exactly symmetric sample repeats its maximum at the mirror image.
  const double sum=grid.front()+grid.back();
  Peak mirror{sum-peak.hi,sum-peak.lo,true};
  const double widen=1e-12*(std::abs(sum)+grid.back()-grid.front());
  Peak a=peak.lo<mirror.lo?peak:mirror,b=peak.lo<mirror.lo?mirror:peak;
  // Shrink the mirrored interval past the rounding of its endpoints.
  auto& reflected=peak.lo<mirror.lo?b:a;reflected.lo+=widen;reflected.hi-=widen;
  if(!(a.hi<b.lo))return Multiplicity::Unknown;
  return dominates_outside(p,grid,ll,offset,best,{a,b})?Multiplicity::Reflected:Multiplicity::Unknown;
}

} // namespace slash_detail
} // namespace cppunivariate
