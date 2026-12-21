#include "fit64.hpp"
#include <cstdio>
#include <cinttypes>
#include <vector>

template<std::size_t N>
void emit(const certified64::Result<N>& r) {
  std::printf("%d %d",int(r.status),int(r.in_domain));
  if (r.coefficients)
    for (double v : *r.coefficients) std::printf(" %016" PRIx64,certified64::exact::bits(v));
  std::puts("");
}

void dump(const certified64::exact::UInt& a) {
  for (std::size_t j=a.word.size(); j>0; --j) std::printf("%016" PRIx64,a.word[j-1]);
}

int main() {
  typedef certified64::Family Family;
  typedef certified64::Free Free;
  int id;
  std::size_t n;
  while (std::scanf("%d %zu",&id,&n)==2) {
    double held=0;
    std::int64_t fixed=0;
    if (id==11 || id==13) {
      if (std::scanf("%" SCNd64,&fixed)!=1) return 1;
    } else if (std::scanf("%la",&held)!=1) return 1;
    if (id==14) {
      certified64::exact::Sum sum, squares;
      for (std::size_t i=0; i<n; ++i) {
        double a;
        if (std::scanf("%la",&a)!=1) return 1;
        sum.add(a);
        squares.product(a,a);
      }
      const auto mag = sum.magnitude();
      if (sum.below_zero()) std::putchar('-');
      dump(mag);
      std::putchar(' ');
      dump(squares.positive);
      std::putchar(' ');
      dump(multiply(mag,mag));
      std::puts("");
    } else if (id<9) {
      std::vector<double> v(n);
      for (auto& a : v) if (std::scanf("%la",&a)!=1) return 1;
      const cppunivariate::span x{v.data(),n};
      if (id<6) {
        const auto f = id<3 ? Family::Normal : Family::HalfNormal;
        if (id%3==0) emit(certified64::fit(x,f));
        else emit(certified64::fit_held(x,f,id%3==1 ? Free::Center : Free::Spread,held));
      } else if (id==6) emit(certified64::fit_exponential(x));
      else if (id==7) emit(certified64::fit_rayleigh(x));
      else emit(certified64::fit_held(x,Family::Laplace,Free::Spread,held));
    } else {
      std::vector<std::int64_t> v(n);
      for (auto& a : v) if (std::scanf("%" SCNd64,&a)!=1) return 1;
      const certified64::Counts x{v.data(),n};
      if (id==9) emit(certified64::fit_counts(x,certified64::CountFamily::Poisson));
      else if (id==10) emit(certified64::fit_counts(x,certified64::CountFamily::Geometric));
      else if (id==11) emit(certified64::fit_binomial(x,fixed));
      else if (id==12) emit(certified64::fit_negative_binomial(x,held));
      else emit(certified64::fit_discrete_laplace(x,fixed));
    }
  }
}
