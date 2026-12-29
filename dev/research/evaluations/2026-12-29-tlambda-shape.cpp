// Compare the same shape-only fits against two include trees, from the repository root.
#include "cppunivariate/distributions/tlambda/mle.hpp"
#include "json_loader.hpp"
#include <chrono>
#include <ctime>
#include <iomanip>
#include <iostream>

void run(const std::string& name, const std::vector<double>& x, double mu = 0, double sigma = 1,
         int limit = 1000, double tol = 1e-10) {
  const auto cpu = std::clock();
  const auto start = std::chrono::steady_clock::now();
  const auto f = cppunivariate::tlambda_mle({x.data(),x.size()}, tol, limit, NAN, mu, sigma);
  const auto wall = std::chrono::duration<double>(std::chrono::steady_clock::now()-start).count();
  const double elapsed = double(std::clock()-cpu)/CLOCKS_PER_SEC;
  const auto& d = f.stop_detail;
  std::cout << std::setprecision(17) << name << '\t' << f.mu << '\t' << f.sigma << '\t'
            << f.lambda << '\t' << f.logLik << '\t' << int(f.status) << '\t' << f.certified
            << '\t' << f.restricted << '\t' << f.singleton_proved << '\t' << f.certificate_lower
            << '\t' << f.certificate_upper << '\t' << f.iterations << '\t' << d.budget_exhausted
            << '\t' << d.comparison_tie << '\t' << d.loglik_lower << '\t' << d.loglik_upper
            << '\t' << d.segment_loglik_upper << '\t' << d.candidates.size();
  for (const auto& c : d.candidates) {
    std::cout << '|' << int(c.model) << ',' << c.loglik_lower << ',' << c.loglik_upper;
    for (double v : c.coef) std::cout << ',' << v;
  }
  std::cout << '\t' << elapsed << '\t' << wall << std::endl;
}

int main() {
  std::cout << "case\tmu\tsigma\tlambda\tlogLik\tstatus\tcertified\trestricted\tsingleton\tlower"
               "\tupper\twork\tbudget\ttie\tstop_lo\tstop_hi\tsegment\tcandidates\tcpu_s\twall_s\n";
  const auto g = mltest::load_golden("univariateML-cpp/include/cppunivariate/distributions/tlambda/golden.json");
  run("golden", g.data, g.estimates.at("mu"), g.estimates.at("sigma"));
  run("contact", {-1,0,.5,1});
  run("outside", {-1,0,.5,std::nextafter(1.,2.)});
  run("near_uniform", {-1.00001,0,.5,1.00001});
  run("interior", {-2,-1,.5,2});
  run("symmetric", {-2,-1,0,1,2});
  run("tail", {-14,0,.1,1,19});
  run("negative", {-100,0,.1,1,200});
  run("offset", {100,101,103,104}, 102, .75);
  run("short", {-2,-1,.5,2}, 0, 1, 1);
  run("limited", {-2,-1,.5,2}, 0, 1, 64);
  run("budget", {110000}, 0, 1, 24);
  run("coarse", {-2,-1,.5,2}, 0, 1, 1000, 1e-4);
}
