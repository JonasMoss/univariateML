// Feed family index, count and hexadecimal observations on stdin.
#include "fit64.hpp"
#include <cstdio>

int main() {
  typedef certified64::Family Family;
  const Family families[] = {Family::Weibull,Family::Frechet,Family::Gumbel,
                             Family::Logistic,Family::LogLogistic};
  unsigned family, n;
  while (std::scanf("%u %u",&family,&n)==2) {
    if (family>=5 || n>1u<<24) return 1;
    std::vector<double> x(n);
    for (double& v : x)
      if (std::scanf("%la",&v)!=1) return 1;
    const auto r = certified64::fit({x.data(),x.size()},families[family]);
    if (r.status==certified64::Status::Certified && r.coefficients) {
      const auto [a,b] = *r.coefficients;
      std::printf("%a %a\n",a,b);
    } else if (r.status==certified64::Status::Unresolved && !r.coefficients) {
      std::puts("unresolved");
    } else return 1;
  }
}
