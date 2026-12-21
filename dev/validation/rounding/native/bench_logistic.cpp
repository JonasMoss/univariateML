#include "logistic64.hpp"
#include <chrono>
#include <cstdio>
#include <random>
#include <string_view>

int main(int argc, char** argv) {
  const bool log_model = argc>1 && std::string_view(argv[1])=="llogis";
  const auto fit = log_model ? logistic64::fit_llogis : logistic64::fit;
  if (argc == 1+int(log_model)) {
    std::size_t n;
    while (std::scanf("%zu",&n)==1) {
      std::vector<double> x(n);
      for (double& v : x) if (std::scanf("%lf",&v)!=1) return 1;
      const auto r = fit({x.data(),n});
      std::printf("%d %a %a %a %a %a %a\n",int(r.status),r.first.hi,r.second.hi,
                  r.first.lo,r.first_radius,r.second.lo,r.second_radius);
    }
    return 0;
  }
  std::mt19937_64 rng(95);
  std::normal_distribution<double> normal;
  volatile double sink = 0;
  for (int n : {10,1000,10000}) {
    std::vector<double> x(n);
    for (double& v : x) v = log_model ? std::exp(normal(rng)) : normal(rng);
    const cppunivariate::span sample{x.data(),x.size()};
    const int repeats = 100000/n;
    std::vector<double> times[2];
    for (int j=0; j<18; ++j) {
      const int mode = (j+j/2)%2;
      const auto start = std::chrono::steady_clock::now();
      for (int k=0; k<repeats; ++k) {
        const auto r = log_model ? logistic64::fit_impl<true>(sample,mode) : logistic64::fit_impl<false>(sample,mode);
        if (mode && r.status!=profile32::Status::Certified) return 2;
        sink += r.first.hi+r.second.hi;
      }
      const auto elapsed = std::chrono::steady_clock::now()-start;
      times[mode].push_back(std::chrono::duration<double,std::micro>(elapsed).count()/repeats);
    }
    for (auto& t : times) std::sort(t.begin(),t.end());
    std::printf("%d proposal %.3f certified %.3f us\n",n,times[0][4],times[1][4]);
  }
}
