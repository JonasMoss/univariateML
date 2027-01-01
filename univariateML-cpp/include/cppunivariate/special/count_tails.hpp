// Masses and tails of the count laws whose mass is a 2x2-table gamma ratio:
// hypergeometric, beta-binomial and beta negative binomial.
//
// Masses. With cells A,B,C,D, margins R1=A+B, R2=C+D, C1=A+C, C2=B+D and
// total T, every such log mass is -G + (half logs and Stirling remainders),
//   G = sum of cell*log(cell/e),  e = row*column/T.
// All four cells deviate from e by the same d=(AD-BC)/T, up to sign, so G is
// a sum of four nonnegative terms. Forming AD-BC in two words keeps G within
// a few ulps of itself at any size: no large log gammas are subtracted.
//
// Tails. Sum outward from the argument: by the exact mass ratio for the first
// cells and, where the law is wide, by quadrature of the smooth mass with
// Euler-Maclaurin end corrections. A sum is cut only below a bound proved for
// the law. Exhausted work returns NaN.
// Derivations: dev/research/evaluations/2026-12-22-count-table-tails.md.
#pragma once
#include "../core/libm.hpp"
#include "compensated_log.hpp"
#include "special.hpp"
#include "tails.hpp"
#include <algorithm>
#include <array>
#include <cmath>
#include <limits>

namespace cppunivariate { namespace special { namespace count_tails {

typedef compensated_log::Number Number;
constexpr double kHalfLogTwoPi=0.91893853320467274178;

inline Number product(Number a,double b) {return compensated_log::multiply(a,{b,0});}
inline Number difference(Number a,Number b) {return compensated_log::add(a,compensated_log::negative(b));}

// log z!-(z+1/2)log z+z-log(2 pi)/2 for z=1..15; density_stirling_remainder after.
inline double small_stirling_remainder(int z) {
  static constexpr double table[15]={
    0.08106146679532725821967,0.04134069595540929409382,0.02767792568499833914879,
    0.02079067210376509311152,0.01664469118982119216319,0.01387612882307074799875,
    0.01189670994589177009506,0.01041126526197209649748,0.009255462182712732917729,
    0.008330563433362871256469,0.007573675487951840794972,0.006942840107209529865664,
    0.00640899418800420706844,0.005951370112758847735624,0.005554733551962801371039};
  return table[z-1];
}

// Collects sum of sign*(log z! - (z log z - z)), or the same for Gamma(z).
// Half logs are multiplied out, so the total takes one logarithm.
struct Corrections {
  double mantissa=1,rest=0,roots=0;
  int exponent=0;
  void half_log(double z,int sign,int shift) {
    int e=0;const double m=std::frexp(z,&e);
    if(sign>0) mantissa*=m; else mantissa/=m;
    exponent+=sign*(e+shift);
  }
  void add(double z,int sign,bool factorial,int shift=0) {
    const bool small=z<16 && shift==0;
    if(!small || (z>=1 && z==std::floor(z))) {
      half_log(z,factorial ? sign : -sign,shift);
      roots+=sign;
      if(small) rest+=sign*small_stirling_remainder(static_cast<int>(z));
      else if(shift==0) rest+=sign*density_stirling_remainder(z);
      return;
    }
    if(z==0) return;
    rest+=sign*(lgamma(factorial ? z+1 : z)-z*std::log(z)+z);
  }
  void factorial(double z,int sign) {add(z,sign,true);}
  // Gamma(p+q+s), also when that sum overflows.
  void gamma(double p,int sign,double q=0,double s=0) {
    const double z=p+q+s;
    if(std::isfinite(z)) add(z,sign,false); else add(p/4+q/4+s/4,sign,false,2);
  }
  double value() const {
    return rest+roots*kHalfLogTwoPi+0.5*(std::log(mantissa)+exponent*0.69314718055994530942);
  }
};

// Sum of w^j/(2j+3) up to j=Terms<=15.
template <int Terms>
inline double atanh_series(double w) {
  static constexpr double c[16]={1.0/3,1.0/5,1.0/7,1.0/9,1.0/11,1.0/13,1.0/15,1.0/17,
    1.0/19,1.0/21,1.0/23,1.0/25,1.0/27,1.0/29,1.0/31,1.0/33};
  double sum=c[Terms];
  for(int j=Terms-1;j>=0;--j) sum=c[j]+w*sum;
  return sum;
}
// c*log(c/e)-(c-e) for c=e+d and e=row*share, each part relatively accurate.
inline double cell_deviance(double c,double row,double share,double d) {
  if(c==0) return -d;
  // The difference has one rounding; the product serves where it would cancel.
  const double e=d<=0.5*c ? c-d : row*share,v=d/(c+e),w=v*v;
  // log(c/e)=2*atanh(v). The omitted terms are below 1e-17 of the first.
  if(w<0.09) return d*v+2*c*v*w*(w<0.0025 ? atanh_series<6>(w) : atanh_series<15>(w));
  return c*(std::isnormal(e) && std::isnormal(c/e) ? std::log(c/e)
      : std::log(c)-std::log(row)-std::log(share))-d;
}
// log z!/(z+t)! + t*log(z), and just -log t! for z=0. It is a sum of terms of
// one sign for large z, relatively accurate also when it is tiny.
inline double factorial_bend(double z,double t) {
  if(t==0) return 0;
  const double to=std::max(0.,z+t);
  const auto remainder=[](double c) {
    return c<16 && c==std::floor(c) ? small_stirling_remainder(static_cast<int>(c)) : density_stirling_remainder(c);
  };
  if(z==0) return t-(t+0.5)*std::log(t)-kHalfLogTwoPi-remainder(t);
  if(to==0) return t+0.5*std::log(z)+kHalfLogTwoPi+remainder(z);
  return -cell_deviance(to,z,1,t)-0.5*std::log1p(t/z)+(remainder(z)-remainder(to));
}
// G for cells (a,b;c,d) with margins and the two-word determinant ad-bc.
inline double table_deviance(double a,double b,double c,double d,double r1,double r2,
                             double c1,double c2,double total,Number determinant) {
  const double shift=(determinant.high+determinant.low)/total;
  const double p1=c1/total,p2=c2/total;
  return cell_deviance(a,r1,p1,shift)+cell_deviance(b,r1,p2,-shift)
      +cell_deviance(c,r2,p1,-shift)+cell_deviance(d,r2,p2,shift);
}

// log choose(n,k)=entropy+corrections. The entropy adds two positive terms, so
// nothing of size n cancels.
inline double choose_entropy(double n,double k) {
  k=std::min(k,n-k);
  return k==0 ? 0 : k*std::log(n/k)-(n-k)*std::log1p(-k/n);
}
inline double log_choose(double n,double k) {
  Corrections c;
  c.factorial(n,1);c.factorial(k,-1);c.factorial(n-k,-1);
  return choose_entropy(n,k)+c.value();
}

// log Gamma(z)Gamma(z+u+v)/(Gamma(z+u)Gamma(z+v)) >= 0 for z>0, u,v>=0.
// Relatively accurate also when it is tiny. Below z=16 it moves up by exact
// factors; above, each part is an elementary function of uv.
inline double mixed_log_gamma(double z,double u,double v) {
  if(!(z>0) || !(u>=0 && u<kPosInf) || !(v>=0 && v<kPosInf)) return kNaN;
  if(u<v) std::swap(u,v);
  if(v==0) return 0;
  // Near overflow the remainders vanish and the main part is homogeneous.
  double unit=1,shifted=0;
  if(z/4+u/4+v/4>=std::numeric_limits<double>::max()/4) {z/=16;u/=16;v/=16;unit=16;}
  while(z<16) {shifted+=std::log1p((v/z)*(u/((z+v)+u)));z+=1;}
  const double zu=z+u,zv=z+v,total=zv+u;
  const double cross=std::log1p((v/z)*(u/total));
  const double main=u*std::log1p(v/zu)+v*std::log1p(u/zv)-z*cross;
  const double first=(v/zv)*(u/zu)*(1+z/total)/z;
  const double lz=std::log1p(v/z),lu=std::log1p(v/zu);
  // Mixed difference of y^-n, with the common factor v kept outside.
  const auto power=[&](double n) {
    return -libm::pow(z,-n)*std::expm1(-n*lz)+libm::pow(zu,-n)*std::expm1(-n*lu);
  };
  double rest=first/12;
  if(z<1e5) rest+=-power(3)/360+power(5)/1260-power(7)/1680+power(9)/1188-power(11)*691/360360;
  return unit*main+shifted+0.5*cross+rest;
}

inline double rounded(Number a) {return a.high+a.low;}

// 1/scale bounds the logarithmic slope, curvature and nearness to the ends:
// over one scale the mass changes by a bounded factor.
inline double smooth_scale(double slope,double curvature,double distance) {
  return 1/(std::abs(slope)+std::sqrt(std::abs(curvature))+1/distance);
}

// Every law below runs from its base cell in one direction. At offset s>=0:
//   log_mass(s)   real s,
//   step(s)       mass(s+1)/mass(s),
//   last          largest offset, possibly infinite,
//   moves()       whether offsets near `last` would lose digits,
//   move(s)       rebase at cell s,
//   scale(s)      see smooth_scale; step(s)-1 has the determinant in its
//                 numerator, so its cancellation near the mode is harmless,
//   remainder(s)  bound on the masses beyond s relative to mass(s), or Inf,
//   closes(s)     whether a series should give the log of that same sum,
//   log_closed(s) its value, or NaN if it fails after all.

// Hypergeometric counts x, x+1, ...: the ratio decreases, so the masses
// beyond any cell are below a geometric series.
struct Hyper {
  double marked,other,draws,rest,base,b0,c0,d0,total,last;
  Corrections fixed;
  Hyper(double x,double N,double m,double k)
      : marked(m),other(N-m),draws(k),rest(N-k),base(x),b0(m-x),c0(k-x),d0((N-m)-(k-x)),total(N),
        last(std::min(m-x,k-x)) {
    fixed.factorial(marked,1);fixed.factorial(other,1);fixed.factorial(draws,1);
    fixed.factorial(rest,1);fixed.factorial(total,-1);
  }
  double log_mass(double s) const {
    const double a=base+s,b=std::max(0.,b0-s),c=std::max(0.,c0-s),d=d0+s;
    const Number det=determinant(s);
    Corrections all=fixed;
    all.factorial(a,-1);all.factorial(b,-1);all.factorial(c,-1);all.factorial(d,-1);
    return all.value()-table_deviance(a,b,c,d,marked,other,draws,rest,total,det);
  }
  Number determinant(double s) const {
    return difference(product(compensated_log::sum(base,s),total),product({marked,0},draws));
  }
  double step(double s) const {return ((b0-s)/(base+s+1))*((c0-s)/(d0+s+1));}
  double scale(double s) const {
    const double a=base+s+1,b=b0-s+1,c=c0-s+1,d=d0+s+1;
    return smooth_scale((rounded(determinant(s))+(d+a-1))/a/d,1/a+1/b+1/c+1/d,
                        std::min(std::min(a,b),std::min(c,d)));
  }
  double remainder(double s) const {const double h=step(s);return h<1 ? h/(1-h) : kPosInf;}
  bool closes(double) const {return false;}
  bool moves() const {return false;}
  void move(double) {}
  double log_closed(double) const {return kNaN;}
};

// log P(X=x) for whole numbers m,k<=N, minus infinity off the support.
inline double hyper_log_mass(double x,double N,double m,double k) {
  if(x!=std::floor(x) || x<std::max(0.,k-(N-m)) || x>std::min(k,m)) return kNegInf;
  if(k==0 || m==0 || k==N || m==N) return 0;  // one point
  return std::min(0.,Hyper(x,N,m,k).log_mass(0));
}

// Beta-binomial counts x, x+1, ... out of n. The ratio is
// (a+x)/(x+1) * y/(y+b-1), y=n-x. For a,b>=1 both factors decrease in x. For
// a<1<=b the first is below one and the second still decreases. For b<1 the
// mass can rise again at the end, and there is no early stop.
struct BetaBinomial {
  double n,a,b,base,y0,last;
  Corrections fixed;
  BetaBinomial(double x,double size,double alpha,double beta)
      : n(size),a(alpha),b(beta),base(x),y0(size-x),last(size-x) {
    fixed.factorial(n,1);
    fixed.gamma(a,1,b);fixed.gamma(a,-1,b,n);
    fixed.gamma(a,-1);fixed.gamma(b,-1);
  }
  int shift() const {return std::max(a,b)>0x1p500 ? std::max(std::ilogb(a),std::ilogb(b))-499 : 0;}
  double log_mass(double s) const {
    const int e=shift();const double u=std::scalbn(1.,-e);
    const double x=base+s,y=std::max(0.,y0-s);
    Corrections all=fixed;
    all.factorial(x,-1);all.factorial(y,-1);
    all.gamma(a,1,x);all.gamma(b,1,y);
    const double A=a*u,B=b*u,X=x*u,Y=y*u,S=n*u;
    const Number det=determinant(s,u);
    return all.value()-std::scalbn(table_deviance(X,Y,A,B,S,A+B,X+A,Y+B,A+B+S,det),e);
  }
  Number determinant(double s,double u) const {
    const Number at=compensated_log::sum(base*u,s*u);
    return difference(compensated_log::add(product(at,b*u),product(at,a*u)),product({n*u,0},a*u));
  }
  double step(double s) const {
    const double x=base+s,y=y0-s;
    return ((a+x)/(x+1))*(y/((y-1)+b));
  }
  double scale(double s) const {
    const double x=base+s,y=y0-s;
    const double u=std::scalbn(1.,-shift()),numerator=rounded(determinant(s,u))+((y-x-1+b)*u)*u;
    return smooth_scale(numerator/((x+1)*u)/((y-1)*u+b*u),((1-a)/(a+x))/(x+1)-((b-1)/(y+1))/(y+b),std::min(x,y)+1);
  }
  double remainder(double s) const {
    if(b<1) return kPosInf;
    const double y=y0-s,h=a>=1 ? step(s) : y/((y-1)+b);
    return h<1 ? h/(1-h) : kPosInf;
  }
  bool closes(double) const {return false;}
  bool moves() const {return false;}
  void move(double) {}
  double log_closed(double) const {return kNaN;}
};

// Beta negative binomial counts from x upwards (Down=false) or from x down
// to zero. Its table is (r,x;a,b). The base count is a two-word sum, so that
// x+1 differs from x above 2^53 as well.
template <bool Down>
struct BetaNegativeBinomial {
  double r,a,b;
  Number base;
  double last,unit,head;
  int shift;
  Corrections fixed;
  BetaNegativeBinomial(Number x,double size,double alpha,double beta)
      : r(size),a(alpha),b(beta),base(x),last(Down ? x.high : kPosInf) {
    const double largest=std::max(std::max(r,x.high),std::max(a,b));
    shift=largest>0x1p500 ? std::ilogb(largest)-499 : 0;
    unit=std::scalbn(1.,-shift);head=a*unit+r*unit+b*unit;
    fixed.gamma(r,-1);fixed.gamma(a,-1);fixed.gamma(b,-1);
    fixed.gamma(a,1,r);fixed.gamma(a,1,b);
  }
  // Counting down from a huge base loses the small counts, so start afresh.
  bool moves() const {return Down && base.high>0x1p40;}
  void move(double s) {base={at(s),0};last=base.high;}
  double at(double s) const {return Down ? std::max(0.,base.high-s) : base.high+(base.low+s);}
  double log_mass(double s) const {
    const double x=at(s),X=x*unit,R=r*unit,A=a*unit,B=b*unit;
    if(!std::isfinite(x)) return kNegInf;
    Corrections all=fixed;
    all.factorial(x,-1);all.gamma(r,1,x);all.gamma(b,1,x);
    if(shift>0) all.add(head+X,-1,false,shift); else all.gamma(head+x,-1);
    const Number det=determinant(s);
    return all.value()-std::scalbn(table_deviance(R,X,A,B,R+X,A+B,R+A,X+B,head+X,det),shift);
  }
  Number determinant(double s) const {
    const Number place=compensated_log::add(product(base,unit),{(Down ? -s : s)*unit,0});
    return difference(product({r*unit,0},b*unit),product(place,a*unit));
  }
  // mass(x+1)/mass(x)
  double up(double x) const {return ((r+x)/(x+1))*((b*unit+x*unit)/(head+x*unit));}
  double step(double s) const {return Down ? 1/up(base.high-s-1) : up(at(s));}
  double scale(double s) const {
    const double x=at(s),t=head+x*unit;
    // (1-r)/((r+x)(x+1))+(a+r)/((a+r+b+x)(b+x)) with the parts of size r
    // cancelled exactly: a may be far below one ulp of r.
    const double curvature=1/(r+x)/(x+1)+(a*unit/t)/(b+x)
        -((r/(x+1))*((b*unit-unit)/t))/(b+x)-((r/(r+x))*((a*unit+b*unit)/t))/(x+1);
    return smooth_scale((rounded(determinant(s))-t*unit)/(x*unit+unit)/t,curvature,x+1);
  }
  // Upwards, V(j)=mass(j)(j+a+r+b-1) telescopes with
  //   V(j)-V(j+1)=mass(j)(a-(r-1)(b-1)/(j+1)),
  // which bounds every tail. Downwards the ratio up(x) is decreasing where
  // it exceeds one, so the masses below the mode are under a geometric series.
  double remainder(double s) const {
    const double x=at(s);
    if(Down) {
      if(x<1) return 0;
      // h/(1-h) with h=1/up(x-1). Past 2^53 cells the ratio rounds to one, so
      // up(x-1)-1 comes from the determinant, as in scale().
      const double t=head+(x-1)*unit,rise=(rounded(determinant(s+1))-t*unit)/(x*unit)/t;
      return rise>0 ? 1/rise : kPosInf;
    }
    const double slack=a-std::max(0.,((r-1)/(x+2))*(b-1));
    return slack>0 ? ((r+x)/(x+1))*((b+x)/slack) : kPosInf;
  }
  // Thomae's transformation of the upper sum, 3F2(1-s,a+t,a;a+1,a+t+k;1)
  // times gamma ratios, with (s,t) either order of the two count shapes and
  // k=x+1. Used where its alternating terms hardly cancel.
  bool closes(double s) const {
    const double top=a*unit+std::max(r,b)*unit;
    return !Down && std::min(r,b)*(top/(top+at(s)*unit+unit))<=2;
  }
  double log_closed(double s) const {
    const double x=at(s),k=x*unit+unit,small=std::min(r,b),large=std::max(r,b);
    const double top=a*unit+large*unit,bottom=top+k;  // carry the unit
    double term=1,total=1,magnitude=1;
    for(int j=0;j<2000;++j) {
      const double next=term*((a+j)/(a+1+j))*((1-small+j)/(j+1.0))*((top+j*unit)/(bottom+j*unit));
      // Once j>=small-1 the terms keep one sign, and V(j)=|term|(j+B-1) with
      // B=bottom telescopes: V(j)-V(j+1) >= |term|(x+small+small*(top-1)/(j+1)).
      const double slack=x*unit+small*unit+std::min(0.,small*((top-unit)/(j+2)));
      if(next==0 || (j>=small-1 && std::abs(next)*((j*unit+bottom)/slack)<std::abs(total)*1e-17)) {
        if(!(magnitude<64*total)) return kNaN;
        return std::log((r*unit+x*unit)*((b*unit+x*unit)/(head+x*unit)))+shift*0.69314718055994530942
            -std::log(a)+mixed_log_gamma(x+1,small,a+large)+std::log(total);
      }
      total+=next;magnitude+=std::abs(next);term=next;
    }
    return kNaN;
  }
};

// Sixteen-point Gauss-Legendre rule on [from,to].
template <typename Function>
inline double gauss16(Function f,double from,double to) {
  static constexpr double node[8]={0.095012509837637440185,0.28160355077925891323,
    0.45801677765722738634,0.61787624440264374845,0.7554044083550030339,
    0.86563120238783174388,0.94457502307323257608,0.9894009349916499326};
  static constexpr double weight[8]={0.18945061045506849629,0.18260341504492358887,
    0.16915651939500253819,0.14959598881657673208,0.12462897125553387205,
    0.09515851168249278481,0.062253523938647892863,0.027152459411754094852};
  const double centre=0.5*from+0.5*to,radius=0.5*(to-from);
  double total=0;
  for(int i=7;i>=0;--i) total+=weight[i]*(f(centre-radius*node[i])+f(centre+radius*node[i]));
  return radius*total;
}
// Halve until the whole rule and its two halves agree. The halves are kept;
// their error is about the square of the accepted difference.
template <typename Function>
inline double refined_panel(Function f,double from,double to,double whole,double reference,
                            double tolerance,int depth) {
  const double middle=0.5*from+0.5*to;
  const double left=gauss16(f,from,middle),right=gauss16(f,middle,to),sum=left+right;
  if(!std::isfinite(sum)) return kNaN;
  if(std::abs(sum-whole)<=tolerance*(reference+sum)) return sum;
  if(depth==0 || !(middle>from && middle<to)) return kNaN;
  const double first=refined_panel(f,from,middle,left,reference+right,tolerance,depth-1);
  return first+refined_panel(f,middle,to,right,reference+first,tolerance,depth-1);
}

constexpr double kCut=1e-17;
constexpr double kSmoothStart=1000;   // scale from which quadrature is cheaper
constexpr double kSmoothJoin=100;     // scale from which it is accurate
constexpr double kDirectTerms=4096;

// A stretch of the sum in units of mass(at). It ends before cell `next`, or
// is complete when all later masses are negligible or absent.
struct Stretch {double log_sum,next;bool complete;};

// Sum over j>=at minus integral from at-1/2 of a smooth mass, in units of
// mass(at): the first three Euler-Maclaurin corrections in central differences.
// The next one is 6e-5*slope^7, below 1e-18 at slopes up to 1/kSmoothJoin.
template <typename Law>
inline double end_correction(const Law &law,double at) {
  const double p1=law.step(at),p2=p1*law.step(at+1),m1=1/law.step(at-1),m2=m1/law.step(at-2),
    m3=m2/law.step(at-3);
  const double d1=1-m1,d3=(p1-1)-2*d1+(m1-m2);
  const double d5=(p2-p1)-4*(p1-1)+6*d1-4*(m1-m2)+(m2-m3);
  return d1/24-d3*(17.0/5760)+d5*(367.0/967680);
}

// Quadrature from a cell with scale(at)>=kSmoothJoin. Panels double, but take
// at most half of the way to the end, where the mass may vary faster. `before`
// is the sum already collected. Cells from `series` on may use the law's series.
template <typename Law>
inline Stretch smooth_sum(const Law &law,double at,double before,double series) {
  // Masses are in units of 1/scale, which keeps sums over 1e308 cells finite.
  const double origin=law.log_mass(at),scale=law.scale(at),log_scale=std::log(scale);
  const auto mass=[&](double s) {return std::exp(law.log_mass(at+s)-origin)/scale;};
  before/=scale;
  // Far out the mass itself carries a few ulps of its logarithm.
  const double tolerance=1e-10+64*std::numeric_limits<double>::epsilon()*std::abs(origin);
  double total=end_correction(law,at)/scale,from=-0.5,width=4*scale;
  for(int panel=0;panel<4000;++panel) {
    width=std::ceil(std::min(width,0.5*(law.last-at-from)));
    const double to=from+width;
    const double part=refined_panel(mass,from,to,gauss16(mass,from,to),std::max(total,0.)+before,tolerance,48);
    if(std::isnan(part)) break;
    total+=part;
    const double cell=at+(to-0.5),here=mass(to-0.5);
    if(here==0 || here*law.remainder(cell)<=kCut*(total+before)) return {log_scale+std::log(total),cell,true};
    if((law.moves() && cell>0.9*law.last) || (cell>=series && law.closes(cell)) || law.last-cell<=kDirectTerms || law.scale(cell+1)<kSmoothJoin)
      return {log_scale+std::log(total-mass(to+0.5)*end_correction(law,cell+1)),cell+1,false};
    from=to;width*=2;
  }
  return {kNaN,at,false};
}

// Exact ratios. Hands over where quadrature is cheaper and accurate.
template <typename Law>
inline Stretch direct_sum(const Law &law,double at,double before) {
  double total=0,term=1,compensation=0,level=0;
  for(double i=0;i<1e7;++i) {
    const double adjusted=term-compensation,sum=total+adjusted,cell=at+i;
    compensation=(sum-total)-adjusted;total=sum;
    if(cell>=law.last) return {level+std::log(total),cell,true};
    if(std::fmod(i,8)==7) {
      if(term*law.remainder(cell)<=kCut*(total+before)) return {level+std::log(total),cell,true};
      if(i+1>=kDirectTerms && law.last-cell>2*kDirectTerms && law.scale(cell+1)>=kSmoothJoin)
        return {level+std::log(total),cell+1,false};
    }
    term*=law.step(cell);
    if(term>0x1p800) {
      term*=0x1p-800;total*=0x1p-800;compensation*=0x1p-800;before*=0x1p-800;
      level+=800*0.69314718055994530942;
    }
  }
  return {kNaN,at,false};
}

// log of the sum of mass(j) over j>=0.
template <typename Law>
inline double log_tail(Law law) {
  double level=law.log_mass(0),sum=kNegInf,at=0,series=0;
  if(!(level>kNegInf)) return level;
  bool smooth=law.last>2*kDirectTerms && law.scale(0)>=kSmoothStart;
  for(int stretch=0;stretch<2000;++stretch) {
    if(at>=series && law.closes(at)) {
      const double rest=law.log_closed(at);
      if(std::isfinite(rest)) return log_sum_exp(sum,log_sum_exp(level,level+rest));
      series=4*(at+1000);  // too slow here; try again further out
    }
    const double before=std::exp(sum-level);
    const Stretch part=smooth ? smooth_sum(law,at,before,series) : direct_sum(law,at,before);
    sum=log_sum_exp(sum,level+part.log_sum);
    if(part.complete || std::isnan(sum)) return sum;
    at=part.next;
    if(law.moves()) {law.move(at);at=0;}
    level=law.log_mass(at);
    smooth=law.last-at>2*kDirectTerms && law.scale(at)>=(smooth ? kSmoothStart : kSmoothJoin);
  }
  return kNaN;
}

// Both log tails from the sum over the side expected to be lighter. When that
// sum turns out to be nearly one, the other side is summed as well.
template <typename Below,typename Above>
inline LogTails lighter_tails(bool below_first,Below below,Above above) {
  const double nearly_all=-1e-3;
  double value=below_first ? below() : above();
  bool lower=below_first;
  if(!(value<=nearly_all)) {
    const double other=below_first ? above() : below();
    if(!std::isnan(other) && !(other>value)) {value=other;lower=!below_first;}
  }
  // Rounding can leave a sum over nearly the whole support just above one. Its
  // complement then has no correct digits, unless the other side was summed.
  if(value>-1e-4 && value<1e-10) {
    value=std::min(value,0.);
    return lower ? LogTails{value,kNaN,true} : LogTails{kNaN,value,true};
  }
  return tails_from_log(value,lower);
}

// First x in [minimum,maximum] whose tail reaches p, by safeguarded Newton
// steps on the log of the smaller tail, in x or, if `geometric`, in log(x+1).
// The bracket reached(lo)=0, reached(hi)=1 decides the answer, so a poor step
// costs evaluations only. value(x,t) is the supplied tail and scale at x, given
// its tails t; it must be the public probability, for exact round trips.
template <typename Tails,typename LogMass,typename Value>
inline double newton_quantile(double minimum,double maximum,double guess,double p,bool lower,bool log,
                              bool fuzz,bool geometric,Tails tails,LogMass log_mass,Value value) {
  const LogTails target=discrete_log_tails(p,lower,log);
  if(!target.valid) return kNaN;
  if(target.lower==kNegInf) return minimum;
  if(target.upper==kNegInf) return maximum;
  const bool small_lower=target.lower<target.upper;
  const double goal=small_lower ? target.lower : target.upper;
  const double largest=std::numeric_limits<double>::max();
  double lo=minimum-1,hi=maximum;
  if(!(lo<minimum)) lo=std::nextafter(minimum,kNegInf);
  double x=std::max(minimum,std::min(std::min(maximum,largest),std::floor(guess))),nudge=1;
  for(int i=0;i<4*std::numeric_limits<double>::max_exponent;++i) {
    if(hi-lo<=1 || std::nextafter(lo,hi)==hi) return hi;
    // A step beyond the bracket puts the answer at that end. Test its
    // neighbour, then move in by doubling: rounding can hide the crossing.
    if(!(x>lo) || !(x<hi)) {
      const bool low=!(x>lo);
      const double end=low ? lo : hi,unit=std::max(1.,std::nextafter(std::abs(end),kPosInf)-std::abs(end));
      x=low ? lo+nudge*unit : hi-nudge*unit;
      nudge*=2;
      if(!(x>lo && x<hi)) x=low ? lo+unit : hi-unit;
      if(!(x>lo && x<hi)) x=low ? std::nextafter(lo,kPosInf) : std::nextafter(hi,kNegInf);
    }
    const LogTails t=tails(x);
    const int hit=discrete_reached(value(x,t),p,lower,log,fuzz);
    if(hit<0) return kNaN;
    if(hit) hi=x; else lo=x;
    if(!hit && x==largest) return kPosInf;
    double next=kNaN;
    if(i%4!=3) {
      // d log tail/dx = +-mass/tail.
      const double now=small_lower ? t.lower : t.upper;
      const double rate=std::exp(log_mass(x)-now)*(small_lower ? 1 : -1);
      if(geometric) next=(x+1)*std::exp((goal-now)/(rate*(x+1)))-1;
      else next=x+(goal-now)/rate;
      next=std::ceil(next);
    }
    if(next==kPosInf && !std::isfinite(hi)) next=largest;
    if(!std::isfinite(next)) {
      if(!std::isfinite(hi)) next=std::max(2*x+1,1.);
      else if(geometric && hi>4*(lo+2)) next=std::floor(std::sqrt(lo+2)*std::sqrt(hi));
      else next=std::floor(lo+(hi-lo)/2);
    }
    x=std::min(next,largest);
  }
  return kNaN;
}
template <typename Tails,typename LogMass>
inline double newton_quantile(double minimum,double maximum,double guess,double p,bool lower,bool log,
                              bool fuzz,bool geometric,Tails tails,LogMass log_mass) {
  return newton_quantile(minimum,maximum,guess,p,lower,log,fuzz,geometric,tails,log_mass,
    [&](double,const LogTails &t) {return tail_probability(t,lower,log);});
}
} } }
