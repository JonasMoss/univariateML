// Compare actual candidate fits on paired uniform samples.
#include <cppunivariate/distributions/fkml/restricted.hpp>
#include <iostream>
#include <iomanip>
#include <random>

int main(int argc, char** argv) {
  if (argc!=3) return 1;
  const int n=std::stoi(argv[1]), reps=std::stoi(argv[2]);
  if (n<3 || reps<1) return 1;
  std::mt19937_64 rng(114+n);
  std::vector<double> x(n);
  std::cout << std::setprecision(17);
  for (int i=0; i<reps; ++i) {
    double sl=0,sr=0;
    for (auto& y : x) {
      const double u=std::ldexp(static_cast<double>(rng() >> 12)+.5,-52);
      y=2*u-1;
      sl+=1+std::log(u);
      sr+=1+std::log1p(-u);
    }
    const auto range=std::minmax_element(x.begin(),x.end());
    for (bool held : {false,true}) {
      cppunivariate::fkml::Holds h;
      if (held) h.mu=0;
      const auto f=cppunivariate::fkml::fit_restricted({x.data(),x.size()},h,1e-6,10000);
      const double width=held ? 2*std::max(-*range.first,*range.second) : *range.second-*range.first;
      std::cout << n << ',' << i << ',' << held << ',' << (sl<=0 && sr<=0)
                << ',' << cppunivariate::fkml::status_name(f.status)
                << ',' << f.a << ',' << f.b << ',' << f.loglik+n*std::log(width)
                << ',' << f.evaluations << std::endl;
    }
  }
}
