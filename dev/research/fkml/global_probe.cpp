#include <cppunivariate/distributions/fkml/global_uniform.hpp>
#include <iostream>

int main() {
  std::size_t n;
  while (std::cin>>n) {
    std::vector<double> y(n);
    for (auto& x : y) if (!(std::cin>>x)) return 1;
    std::cout << cppunivariate::fkml::global_uniform::wins({y.data(),n}) << '\n';
  }
  return std::cin.eof() ? 0 : 1;
}
