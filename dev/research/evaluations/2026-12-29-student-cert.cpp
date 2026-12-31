// Read the #134 samples in order. Only time the public all-free fit.
#include "cppunivariate/distributions/lst/mle.hpp"
#include <ctime>
#include <iomanip>
#include <iostream>
#include <vector>

int main() {
  namespace um = cppunivariate;
  std::cout << std::setprecision(17);
  int n;
  while (std::cin >> n) {
    std::vector<double> x(n);
    for (auto& v : x) if (!(std::cin >> v)) return 1;
    const auto start = std::clock();
    const auto fit = um::lst_mle({x.data(), x.size()});
    const double cpu = double(std::clock() - start) / CLOCKS_PER_SEC;
    const auto result = um::outcome(fit);
    if (fit.status == um::LstStatus::NormalBoundary && result.certified)
      std::cout << "normal";
    else if (fit.status == um::LstStatus::Ok)
      std::cout << (result.certified ? "finite" : "unchecked");
    else
      return 2;
    if (fit.status == um::LstStatus::Ok && result.certified && !fit.singleton_proved)
      return 3;
    std::cout << ' ' << fit.mu << ' ' << fit.sigma << ' ' << fit.df << ' '
              << fit.logLik << ' ' << cpu << std::endl;
  }
}
