#include "held64.hpp"
#include <cstdio>

int main() {
  int family, free_index;
  double fixed, mu;
  std::size_t n;
  while (std::scanf("%d %d %lf %lf %zu",&family,&free_index,&fixed,&mu,&n)==5) {
    std::vector<double> x(n);
    for (double& v : x) if (std::scanf("%lf",&v)!=1) return 1;
    const auto r = held64::fit({x.data(),n},static_cast<held64::Family>(family),
                               static_cast<held64::Free>(free_index),fixed,mu);
    std::printf("%d %a\n",int(r.status),r.value);
  }
}
