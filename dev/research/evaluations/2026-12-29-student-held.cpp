// Replay the public fits. Keep timing outside allocation and serialization.
#include "cppunivariate/distributions/std/mle.hpp"
#include "json_loader.hpp"
#include <array>
#include <chrono>
#include <cmath>
#include <ctime>
#include <iomanip>
#include <iostream>
#include <string>
#include <vector>

namespace um = cppunivariate;

template<class Fit>
void report(const Fit& fit, double shape, unsigned restriction) {
  const auto o = um::outcome(fit);
  const auto& d = fit.stop_detail;
  std::cout << fit.mu << '\t' << fit.sigma << '\t' << shape << '\t' << fit.logLik
            << '\t' << int(fit.status) << '\t' << fit.iterations << '\t' << fit.certified
            << '\t' << restriction << '\t' << fit.accuracy_failure << '\t' << fit.singleton_proved
            << '\t' << int(o.kind) << ',' << int(o.reason) << ',' << o.certified << ',' << o.unique
            << ',' << o.uniqueness_known << '\t' << d.budget_exhausted << '\t' << d.comparison_tie
            << '\t' << int(d.accuracy_stop) << ',' << d.attainable_tol << ',' << d.conditioning_bound
            << '\t' << d.loglik_lower << ',' << d.loglik_upper << ',' << d.segment_loglik_upper
            << '\t' << int(d.limit_model) << ',' << d.limit_loglik;
  for (double v : d.limit_coef) std::cout << ',' << v;
  std::cout << '\t' << d.candidates.size();
  for (const auto& c : d.candidates) {
    std::cout << '|' << int(c.model) << ',' << c.loglik_lower << ',' << c.loglik_upper;
    for (double v : c.coef) std::cout << ',' << v;
  }
  std::cout << '\t';
}

void run(bool sd, const std::string& name, const std::vector<double>& data,
         std::array<double,3> held, int budget=200, double tol=1e-10) {
  const um::span x{data.data(),data.size()};
  std::cout << (sd ? "std" : "lst") << '\t' << name << '\t';
  const auto start = std::chrono::steady_clock::now();
  const auto cpu = std::clock();
  double elapsed, wall;
  auto stop = [&] {
    elapsed = double(std::clock()-cpu)/CLOCKS_PER_SEC;
    wall = std::chrono::duration<double>(std::chrono::steady_clock::now()-start).count();
  };
  if (sd) {
    const auto f = um::student_t_mle(x,tol,budget,held[0],held[1],held[2]);
    stop();
    report(f,f.nu,0);
    std::cout << int(f.maximizers.size);
    for (int j=0; j<f.maximizers.size; ++j) {
      const auto& points = std::get<um::Points>(f.maximizers.pieces[j].value);
      for (int k=0; k<points.size; ++k) {
        const auto& p = points.values[k];
        std::cout << '|';
        for (int i=0; i<3; ++i) {
          std::cout << p.estimate.values[i] << ',';
          if (p.enclosure) std::cout << p.enclosure->lower.values[i] << ',' << p.enclosure->upper.values[i] << ',';
        }
      }
    }
  } else {
    const auto f = um::lst_mle(x,tol,budget,held[0],held[1],held[2]);
    stop();
    report(f,f.df,f.restricted);
    std::cout << 0;
  }
  std::cout << '\t' << elapsed << '\t' << wall << std::endl;
}

int main() {
  std::cout << std::setprecision(17)
            << "family\tsample\tlocation\tscale\tdf\tlogLik\tstatus\titerations\tcertified\trestricted"
               "\taccuracy_failure\tsingleton\toutcome\tbudget\ttie\taccuracy\tbounds\tlimit"
               "\tcandidates\tmaximizers\tcpu_s\twall_s\n";
  for (bool sd : {true,false}) {
    const std::string id=sd ? "std" : "lst";
    const auto g=mltest::load_golden("univariateML-cpp/include/cppunivariate/distributions/"+id+"/golden.json");
    const double m=g.estimates.at(sd?"mean":"mu"), s=g.estimates.at(sd?"sd":"sigma"),
                 v=g.estimates.at(sd?"nu":"df");
    for (int mask=0; mask<8; ++mask)
      run(sd,"golden"+std::to_string(mask),g.data,{mask&1?m:NAN,mask&2?s:NAN,mask&4?v:NAN});
    run(sd,"short",g.data,{NAN,s,NAN},1,1e-8);
    run(sd,"shape_budget",g.data,{m,s,NAN},1,1e-8);
    std::vector<double> symmetric{-5,5};
    for (int i=0; i<10; ++i) { symmetric.push_back(-1); symmetric.push_back(1); }
    run(sd,"symmetric",symmetric,{NAN,sd?2.:1.,NAN},500,1e-7);
    run(sd,"normal",{-1,-1,1,1},{NAN,1,NAN});
    run(sd,"separated",{-100,100},{NAN,1,NAN});
    run(sd,"ties",{-3,3},{NAN,1,3});
    run(sd,"wide",{-1e8,-1.2,-.4,.1,.3,.9,1.7,1000},{NAN,1,NAN});
    run(sd,"floor",{-100,-2,-.01,0,.01,2,100},{NAN,1,NAN});
    run(sd,"collapse",{0,0,1},{0,1,NAN});
    run(sd,"skew",{-3,-2,0,.2,.5,.8,1,1.1,2,11},{NAN,1,NAN});
    run(sd,"reflected",{3,2,0,-.2,-.5,-.8,-1,-1.1,-2,-11},{NAN,1,NAN});
    run(sd,"precision",{-100,100},{NAN,1,NAN},200,1e-20);
  }
}
