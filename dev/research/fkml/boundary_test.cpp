// Independent long-double challenges to the envelope, including both ends
// of every shape slab and exact contacts. Run via verify.sh.
#ifdef FKML_CORE
#include <cppunivariate/distributions/fkml/profile_boundary.hpp>
#include <iostream>
using namespace std;
using namespace cppunivariate::fkml::profile;
#else
#include "boundary.hpp"
#endif

long double term(long double p, long double shape) {
  return shape == 0 ? log(p) : expm1(shape * log(p)) / shape;
}

int main() {
  for (int i = 0; i <= 256; ++i) {
    double p = TailEnvelope::grid(i);
    check(1 - p == TailEnvelope::grid(256 - i));
    check(i == 0 || p > TailEnvelope::grid(i - 1));
  }
  check(TailEnvelope::grid(0) == 0);
  int tests = 0;
  for (double a : {-1., 1.}) {
    for (int i = -16; i < 16; ++i) {
      I shape(i / 16., (i + 1) / 16.);
      Envelope env(a, shape);
      TailEnvelope tails(a, shape);
      for (long double b : {shape.l, shape.mid(), shape.h}) {
        for (int k = 0; k <= 2048; ++k) {
          if ((k == 0 && a != 1) || (k == 2048 && b != 1))
            continue;
          long double p = k / 2048.L;
          long double z = term(p, a) - term(1 - p, b);
          long double cost = log(pow(p, a - 1) + pow(1 - p, b - 1));
          check(env.cost(hull(double(z), double(z))) <= cost + 1e-13L);
          check(tails.cost(hull(double(z), double(z))) <= cost + 1e-13L);
          ++tests;
        }
      }
    }
  }
#ifdef FKML_CORE
  if (!cppunivariate::fkml::profile::valid) return 1;
#endif
  cout << tests << " boundary density challenges passed\n";
}
