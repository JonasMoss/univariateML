// Time the public skew-t fitter. Compare all columns except the final two.
#include "cppunivariate/distributions/st/mle.hpp"
#include "json_loader.hpp"
#include <array>
#include <chrono>
#include <ctime>
#include <iomanip>
#include <iostream>
#include <string>
#include <vector>

void run(const std::string& name, const std::vector<double>& x, std::array<double,4> held,
         int maxit = 200, double tol = 1e-10) {
  const auto cpu = std::clock();
  const auto start = std::chrono::steady_clock::now();
  const auto f = cppunivariate::st_mle({x.data(),x.size()}, tol, maxit,
                                      held[0], held[1], held[2], held[3]);
  const auto wall = std::chrono::duration<double>(std::chrono::steady_clock::now()-start).count();
  const double elapsed = double(std::clock()-cpu)/CLOCKS_PER_SEC;
  const auto& d = f.stop_detail;
  std::cout << std::setprecision(17) << name << '\t' << f.xi << '\t' << f.omega << '\t'
            << f.alpha << '\t' << f.nu << '\t' << f.logLik << '\t' << int(f.status) << '\t'
            << f.reason << '\t' << f.certified << '\t' << f.restricted << '\t' << f.singleton_proved
            << '\t' << int(f.maximizers.size) << '\t' << f.iterations << '\t' << f.budget_exhausted
            << '\t' << f.accuracy_failure << '\t' << d.budget_exhausted << '\t' << d.comparison_tie
            << '\t' << int(d.accuracy_stop) << ',' << d.attainable_tol << ',' << d.conditioning_bound
            << '\t' << d.loglik_lower << ',' << d.loglik_upper << ',' << d.segment_loglik_upper
            << '\t' << int(d.limit_model) << ',' << d.limit_loglik;
  for (double v : d.limit_coef) std::cout << ',' << v;
  std::cout << '\t' << d.candidates.size();
  for (const auto& p : d.candidates) {
    std::cout << '|' << int(p.model) << ',' << p.loglik_lower << ',' << p.loglik_upper;
    for (double v : p.coef) std::cout << ',' << v;
  }
  const auto o = cppunivariate::outcome(f);
  std::cout << '\t' << int(o.kind) << ',' << int(o.reason) << ',' << o.certified
            << ',' << o.unique << ',' << o.uniqueness_known
            << '\t' << elapsed << '\t' << wall << std::endl;
}

int main() {
  std::cout << "sample\txi\tomega\talpha\tnu\tlogLik\tstatus\treason\tcertified\trestricted\tsingleton"
               "\tpieces\titerations\tbudget\taccuracy_failure\tstop_budget\ttie\taccuracy\tbounds\tlimit"
               "\tcandidates\toutcome\tcpu_s\twall_s\n";
  const auto g = mltest::load_golden("univariateML-cpp/include/cppunivariate/distributions/st/golden.json");
  const std::array<std::string,4> names{"xi","omega","alpha","nu"};
  for (int mask = 0; mask < 16; ++mask) {
    std::array<double,4> v{};
    for (int j = 0; j < 4; ++j) v[j] = mask & (1<<j) ? g.estimates.at(names[j]) : NAN;
    run("golden" + std::to_string(mask), g.data, v);
  }
  const std::array<double,4> free{NAN,NAN,NAN,NAN};
  run("ties", {0,0,0,1,2}, free);
  run("short", {-3,-1,0,.4,2,4}, free, 1);
  run("critical", {-1,0,0,1}, {0,NAN,NAN,1});
  run("overflow", {-1e308,0,1e308}, {NAN,NAN,1,4});
  run("scale_stop", {0,1,2,4}, {0,NAN,0,4}, 1, 1e-6);
  run("tolerance", {-3,-.2,.1,.8,2,5,12}, {0,NAN,NAN,NAN}, 200, 1e-20);
  const double center=1e300, omega=8*(std::nextafter(center,INFINITY)-center);
  std::vector<double> remote;
  for (double z : {-3.,-1.,-.25,.125,.75,2.,4.}) remote.push_back(center+omega*z);
  run("budget", remote, {NAN,omega,-3,.5}, 1, 1e-6);
  run("normal", {-2,-1,0,1,2}, {NAN,NAN,0,NAN});
  run("cauchy", {-1000,-10,-1,0,1,10,1000}, {NAN,NAN,0,NAN});
  run("wide", {-1e8,-1.2,-.4,.1,.3,.9,1.7,1000}, {NAN,NAN,0,NAN});
  run("wide121", {9392571.27868359,-557518653.7759775,-.008409514540374379,
                  -4.840389417537837e-06,.003019329670436972,1.2488850058007859}, {NAN,NAN,0,NAN});
  run("ambiguous", {1,2}, {0,1e-4,NAN,1e20}, 200, 1e-6);
  run("endpoint", {0,.1,.2,.4,3}, {0,1,NAN,NAN});
  run("separated", {-1e6,-2,-1,0,.3,1,1.4,8}, free);
  run("heavy", {-80,-7,-.5,0,.4,2,17,180}, {0,1,NAN,NAN});
  for (double sign : {1.,-1.}) {
    const std::vector<double> side{0,sign*.1,sign*.2,sign*.4,sign*3};
    run(sign>0?"right":"left", side, {NAN,NAN,NAN,5}, 200, 1e-6);
    run(sign>0?"right_free":"left_free", side, free);
    const std::vector<double> skew{sign*-3,sign*-.2,sign*.1,sign*.8,sign*2,sign*5,sign*12};
    run(sign>0?"positive":"negative", skew, {0,NAN,NAN,NAN});
  }
}
