#include "cppunivariate/distributions/binom/mle.hpp"
#include <iostream>
int main() {
  std::string name; int k;
  while (std::cin >> name >> k) {
    std::vector<int> v(k), c(k); std::uint64_t n = 0, S = 0;
    for (int i = 0; i < k; ++i) { std::cin >> v[i] >> c[i]; n += c[i]; S += std::uint64_t(v[i]) * c[i]; }
    const auto t = cppunivariate::binom_detail::taylor_certificate({v.data(), v.size()}, {c.data(), c.size()}, n, S, v.back(), cppunivariate::certificate_budget(100));
    std::cout << name << " complete=" << t.complete << " size=" << t.size << " models=" << t.models << " pieces=" << t.pieces << " points=" << t.points << " units=" << t.used << '\n';
  }
}
