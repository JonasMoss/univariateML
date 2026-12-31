// Verified stationary point for shape_cover.example(). See interior.md.
#include <cppunivariate/distributions/fkml/scalar_certificate.hpp>
#include <iostream>
#include <iomanip>
#include <stdexcept>

namespace sc = cppunivariate::fkml::scalar_certificate;
using sc::Box;
using Real = long double;
using Vec = std::array<Box,4>;
using Matrix = std::array<Vec,4>;

void require(bool ok) {
  if (!ok) throw std::runtime_error("interior check inconclusive");
}
Box log_box(Box x) {
  return {sc::logarithm(x.lo).lo,sc::logarithm(x.hi).hi};
}
Box power_box(Box x, Box a) {
  require(x.lo>0 && x.hi<1 && a.lo>0 && a.hi<1);
  return {sc::power(x.lo,a.hi).value.lo,sc::power(x.hi,a.lo).value.hi};
}
Real mag(Box x) {
  require(x.valid());
  return std::max(-x.lo,x.hi);
}
Box around(Real x, Real radius) {return Box(x)+Box(-radius,radius);}
constexpr Real A0=1.9870822441609386L, L0=.010702456887429483L;

// First bound the inverse at the proposed symmetric point.
Box root(Box t) {
  const Real q=(2*t.lo-1)*(A0-L0);
  Real l=0,r=1;
  for (int j=0;j<66;++j) {
    const Real u=(l+r)/2;
    if (A0*(std::pow(u,1/A0)-std::pow(1-u,1/A0))<q) l=u;
    else r=u;
  }
  const Box a=Box(1)/A0;
  const Box residual=A0*(power_box(l,a)-power_box(1-Box(l),a))-
                     (2*t-1)*(Box(A0)-L0);
  // D >= 2, then sharpen using the enclosing interval.
  const Box u=around(l,sc::up(mag(residual)/2));
  const Box d=power_box(u,a)/u+power_box(1-u,a)/(1-u);
  return Box(l)-residual/d;
}

struct Terms {
  Box u,v,U,V,X,Y,D,f,g,j,k,h;
  Vec P;
  Terms(Box t, Box p, Box a, Box b):
      u(p), v(1-p), U(log_box(u)), V(log_box(v)),
      X(power_box(u,a)), Y(power_box(v,b)), D(X/u+Y/v),
      f((X/u)/D), g((Y/v)/D), j((a-1)/u), k((1-b)/v), h(f*j+g*k),
      P{t-1,t,X*(1-a*U)-t,1-Y*(1-b*V)-t} {}
};

const Vec direction{-1,-1,1,1};
Vec score(Box t,Box p) {
  const Box a=Box(1)/A0;
  const Terms z(t,p,a,a);
  Vec out=direction;
  for (int i=0;i<4;++i)
    out[i]=direction[i]/(2*(Box(A0)-L0))+z.h*z.P[i]/z.D;
  out[2]=out[2]+z.f*a*a*z.U;
  out[3]=out[3]+z.g*a*a*z.V;
  return out;
}

Matrix hessian(Box t,Box p,Real slack, Real shape) {
  const Box A=around(A0,shape), L=around(L0,slack), a=Box(1)/A,b=a;
  const Terms center(t,p,a,b);
  const Box change=Box(-slack,slack)+Box(-shape,shape)*center.P[2]+
                   Box(-shape,shape)*center.P[3];
  Box u=p+Box(-.5L,.5L)*mag(change);
  for (int step=0;step<3;++step) {
    // A first enclosure may cross zero at the smallest observation.
    // Bound D below by the dominant power term even there.
    require(u.hi<1 && u.hi>0);
    const Box v=1-u;
    const Box d=power_box(u.hi,a)/u.hi+(v.hi>=1 ? Box(1) : power_box(v.hi,b)/v.hi);
    u=p+Box(-1,1)*mag(change)/d;
  }
  const Terms z(t,u,a,b);
  const auto& [prob,v,U,V,X,Y,D,f,g,j,k,h,P]=z;
  const Box h2=f*(1-a)/(prob*prob)+g*(1-b)/(v*v)+f*g*(j-k)*(j-k);
  const Vec Z{0,0,f*a*a*(0-Box(1)/prob-U*(j-2*h)),
                  g*b*b*(Box(1)/v-V*(k-2*h))};
  const Vec J{0,0,0-a*a*U,b*b*V};
  const Box inv=Box(1)/(2*(A-L));
  Matrix H{direction,direction,direction,direction};
  for (int i=0;i<4;++i) for (int m=0;m<=i;++m) {
    const Box w=P[i]/D, r=P[m]/D;
    H[i][m]=(h*h-h2)*w*r+Z[i]*r+Z[m]*w-f*g*J[i]*J[m]
             -direction[i]*direction[m]*inv*inv;
  }
  H[2][2]=H[2][2]+a*a*a*(h/D*X*U*U-2*f*U);
  H[3][3]=H[3][3]-b*b*b*(h/D*Y*V*V+2*g*V);
  return H;
}


int main() try {
  require(std::numeric_limits<Real>::is_iec559 && std::numeric_limits<Real>::digits>=64 &&
          std::fegetround()==FE_TONEAREST);
#ifdef __FAST_MATH__
  require(false);
#endif
  constexpr int n=16383;
  constexpr Real slack=.00002L;
  constexpr Real shape=.0001L;
  require(slack>0 && slack<L0 && shape>0 && A0-shape>1);
  std::array<long long,n> x;
  for (auto& y:x) require(bool(std::cin>>y) && std::abs(Real(y))<0x1p38L);
  for (int i=0;i<n;++i) require(x[i]==-x[n-1-i] && (!i || x[i]>x[i-1]));
  Vec s{0,0,0,0};
  Matrix H{s,s,s,s};
  for (int i=0;i<=n/2;++i) {
    const Box t=Box(x[i]-x[0])/(x.back()-x[0]);
    const Box p=root(t);
    const auto grad=score(t,p);
    const auto Hess=hessian(t,p,slack,shape);
    for (int flip=0;flip<1+(i<n/2);++flip) for (int j=0;j<4;++j) {
      s[j]=s[j]+grad[j^flip];
      for (int k=0;k<=j;++k) {
        const int r=j^flip, c=k^flip;
        H[j][k]=H[j][k]+Hess[std::max(r,c)][std::min(r,c)];
      }
    }
  }
  Box norm2=0;
  const Real curvature=1.L/128;
  for (int j=0;j<4;++j) {
    const Box g=s[j]/n;
    norm2=norm2+g*g;
    for (int k=0;k<=j;++k) {
      H[j][k]=(0-H[j][k])/n;
      std::cout<<H[j][k].lo<<":"<<H[j][k].hi<<" ";
    }
    H[j][j]=H[j][j]-curvature;
    std::cout<<" score "<<std::setprecision(18)<<g.lo<<" "<<g.hi<<std::setprecision(6)<<std::endl;
  }
  for (int j=0;j<4;++j) {
    require(H[j][j].valid() && H[j][j].lo>0);
    for (int k=j+1;k<4;++k) for (int i=j+1;i<=k;++i)
      H[k][i]=H[k][i]-H[k][j]*H[i][j]/H[j][j];
  }
  require(norm2.valid() && norm2.hi<4e-30L && std::min(shape,slack)>1e-10L);
  // The unique stationary point is fixed by reflection.
  const Box a=Box(1)/around(A0,1e-12L);
  const Box sigma=(Box(x.back()-x.front())/0x1p36L)/
      (2*(around(A0,1e-12L)-around(L0,1e-12L)));
  require(mag(a-.5032504331104L)<1e-12L && mag(sigma-1.0040144999766L)<2e-12L);
  std::cout<<"Strict local maximum certified, coordinate error < 1e-12\n";
} catch (const std::exception& e) {
  std::cerr<<e.what()<<'\n';
  return 1;
}
