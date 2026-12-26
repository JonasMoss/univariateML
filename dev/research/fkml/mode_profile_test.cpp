#include "mode_profile.hpp"

int main() {
  using namespace mode_profile;
  Ray ray;
  ray.reset(0, 3);
  ray.charge(2, -1, 10);
  ray.charge(-2, 1, 10);
  double v = ray.best(1);
  check(v >= log(2.) && v < log(2.) + 1e-9);
  Sample uniform({-1, 0, 0, .5, 1});
  double bound = uniform.bound<32>(1, 1);
  check(bound >= -5 * log(2.) && bound < -5 * log(2.) + 1e-8);
  check(uniform.witness(1, 1, 0, 3) == -numeric_limits<double>::infinity());

  // Generate feasible points independently of the probability table.
  for (double a : {-1., -.37, 0., .5, 1.})
    for (double b : {-1., 0., .21, 1.}) {
      vector<double> x;
      long double ll = 0;
      for (long double p : {.03L, .2L, .6L, .97L}) {
        auto term = [](long double u, double s) {
          return s == 0 ? log(u) : expm1(s * log(u)) / s;
        };
        x.push_back(term(p, a) - term(1-p, b));
        ll -= log(pow(p, a-1.L) + pow(1-p, b-1.L));
      }
      Sample sample(x);
      double mid = (x.front() + x.back()) / 2;
      I left(max(-1., a-.01), min(1., a+.01));
      I right(max(-1., b-.01), min(1., b+.01));
      check(sample.bound<64>(left, right, I(mid-.01, mid+.01)) >= ll - 1e-9);
      // Inherited boxes can be narrow or straddle several rate slabs.
      // No cutoff below this feasible value may exclude the box.
      double r = x.back() - x.front();
      double feasible = double(ll + 4 * log((long double)r)) - 1e-8;
      for (double width : {.001, .8}) {
        I rates((1-width)*r, (1+width)*r), shifts(mid-width, mid+width);
        double cap = Sample::sweep<64>(sample.x, left, right, shifts, rates, -1000.);
        check(isfinite(cap) && cap >= feasible);
        double trial = Sample::sweep<64>(sample.x, left, right, shifts, rates,
                                         nextafter(feasible, -INFINITY), feasible);
        check(trial >= feasible);
        double cutoff = cap + .1;
        check(Sample::sweep<64>(sample.x, left, right, shifts, rates,
                                nextafter(cutoff, -INFINITY), cutoff) < cutoff);
      }
      double lower = sample.witness(a, b, mid, x.back()-x.front());
      check(lower <= ll + 1e-9 && lower >= ll - 1e-6);
    }
  cout << "Profile envelope tests passed\n";
}
