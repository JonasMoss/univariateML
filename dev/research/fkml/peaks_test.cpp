// Challenge the box bounds with independently generated quantile points.
#include "peaks.hpp"
#include <random>

long double term(long double p, long double a) {
  return a == 0 ? logl(p) : expm1l(a * logl(p)) / a;
}

int main() {
  precise = false;
  mt19937 rng(114);
  auto pick = [&](I a) { return array<double, 3>{a.l, a.mid(), a.h}[rng() % 3]; };
  for (int i = 0; i < 500; ++i) {
    int n = 1 << (1 + rng() % 16);
    auto interval = [&]() {
      int j = int(rng() % (2 * n)) - n;
      if (i % 5 == 0)
        j = rng() % 2 ? -n : n - 1;
      if (i % 5 == 1)
        j = rng() % 2 ? -1 : 0;
      return I(double(j) / n, double(j + 1) / n);
    };
    I A = interval(), B = interval();
    Mesh mesh(A, B);
    Envelope env(A, B);
    BoundarySearch search;
    Peaks tree(search);
    I Mbox = .5 + sym(.125 / n), Sbox = .125 + sym(.0625 / n);
    for (int j = 0; j < 16; ++j) {
      double a = pick(A), b = pick(B), m = pick(Mbox), s = pick(Sbox);
      long double ll = 0;
      search.x.clear();
      for (int k = 0; k < 8; ++k) {
        long double p = 1 / (1 + expl((int(rng() % 2001) - 1000) * .016L));
        long double z = term(p, a) - term(1 - p, b);
        long double cost = logl(powl(p, a - 1) + powl(1 - p, b - 1));
        check(env.cost(hull(z, z)) <= cost + 1e-12L);
        double x = m + s * z;
        search.x.push_back(hull(x, x));
        ll -= logl(s) + cost;
      }
      check(tree.upper_bound_loglik(mesh, Mbox, Sbox) >= ll - 1e-10L);
    }
  }

  vector<I> data{-.4, -.1, .1, .3};
  for (double a : {-.9, 0., .1, .8})
    for (double b : {-.8, -.1, 0., .9}) {
      V box{sym(.01), 1 + sym(.01), a + sym(.01), b + sym(.01)};
      M wide = neighborhood_hessian(data, box);
      for (int k = 0; k < 32; ++k) {
        V point = box;
        for (auto &v : point)
          v = pick(v);
        auto ref = derivatives(data, point);
        for (int i = 0; i < 4; ++i)
          for (int j = 0; j < 4; ++j)
            check(wide[i][j].l <= ref.H[i][j].h && wide[i][j].h >= ref.H[i][j].l);
      }
    }
  cout << "Interior likelihood and Hessian bounds passed\n";
}
