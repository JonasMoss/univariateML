#include "routes.hpp"
#include <chrono>
#include <iomanip>
#include <iostream>

template<class F>
double inverse(double p,double d,double m,bool lower,bool log_p,const F& probability) {
  namespace s=cppunivariate::special;
  const auto tails=s::quantile_log_tails(p,lower,log_p);
  lower=tails.lower<=tails.upper;
  const double goal=lower ? tails.lower : tails.upper;
  double width=d, x=m, left=-INFINITY, right=INFINITY;
  for (int i=0;i<2200;++i) {
    const double value=probability(x,lower);
    if (std::isnan(value)) return s::kNaN;
    const bool below=lower ? value<goal : value>goal;
    if (below) left=x; else right=x;
    if (std::isfinite(left) && std::isfinite(right)) {
      const double mid=left*.5+right*.5;
      if (mid==left || mid==right || right*.5-left*.5<=2e-12*std::abs(mid))
        return mid;
      x=mid;
    } else {
      const double next=x+(below ? width : -width);
      if (!std::isfinite(next)) return s::kNaN;
      x=next==x ? std::nextafter(x,below ? INFINITY : -INFINITY) : next;
      width*=2;
    }
  }
  return s::kNaN;
}

int main() {
  namespace s=cppunivariate::special;
  namespace u=cppunivariate::distributions;
  std::cout<<std::setprecision(17);
  char mode;
  while (std::cin>>mode) {
    if (mode=='k') {
      int order;
      double z;
      std::cin>>order>>z;
      std::cout<<s::bessel_k01_scaled(order,z)<<' '
               <<s::bessel_k01_log_scaled(order,z)<<'\n';
      continue;
    }
    double a,b,d,m,x;
    bool lower, log_p;
    std::cin>>a>>b>>d>>m>>x>>lower;
    if (mode=='q') std::cin>>log_p;
    if (mode=='d') {
      std::cout<<u::dnig(x,a,b,d,m,true)<<'\n';
      continue;
    }
    const auto run=[&](const auto& evaluate) {
      const int repeats=mode=='q' ? 1 : 8;
      double sum=0;
      const auto start=std::chrono::steady_clock::now();
      for (int i=0;i<repeats;++i) {
        const volatile double input=x;
        sum+=evaluate(input)/repeats;
      }
      const auto end=std::chrono::steady_clock::now();
      std::cout<<sum<<' '<<std::chrono::duration<double,std::micro>(end-start).count()/repeats<<' ';
    };
    if (mode=='q') {
      run([&](double v){return u::qnig(v,a,b,d,m,lower,log_p);});
      run([&](double v){return inverse(v,d,m,lower,log_p,[&](double q,bool side){
        const u::nig_detail::Shape shape(a,b,d);
        return u::nig_detail::density_selected_tail(shape,u::nig_detail::point(shape,q,d,m),side);
      });});
      run([&](double v){return inverse(v,d,m,lower,log_p,
          [&](double q,bool side){return nig_routes::mixture(a,b,d,m,q,side);});});
      run([&](double v){return inverse(v,d,m,lower,log_p,
          [&](double q,bool side){return nig_routes::temme(a,b,d,m,q,side);});});
      std::cout<<'\n';
      continue;
    }
    run([&](double v){return u::pnig(v,a,b,d,m,lower,true);});
    run([&](double v){
      const u::nig_detail::Shape shape(a,b,d);
      return u::nig_detail::density_selected_tail(shape,u::nig_detail::point(shape,v,d,m),lower);
    });
    run([&](double v){return nig_routes::mixture(a,b,d,m,v,lower);});
    run([&](double v){return nig_routes::temme(a,b,d,m,v,lower);});
    run([&](double v){return nig_routes::temme_asymptotic(nig_routes::temme_chart(a,b,d,m,v,lower));});
    std::cout<<'\n';
  }
}
