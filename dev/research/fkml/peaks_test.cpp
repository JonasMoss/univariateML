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

  // Normalized minimum at zero. Include exact contact and arbitrarily
  // small positive gaps on either side of the shape-cell midpoint.
  for (int j = 0; j < 2000; ++j) {
    double h = ldexp(1., -8 - int(rng() % 16));
    I aBox(1 - h, 1), bBox(.5, .5 + h);
    Mesh mesh(aBox, bBox);
    double a = pick(aBox), b = pick(bBox);
    long double p = ldexpl(1.L, -8 - int(rng() % 48));
    if (j % 4 == 0) {
      a = 1;
      p = 0;
    }
    long double s = .375L, m = p == 0 ? s : -s * (term(p, a) - term(1 - p, b));
    BoundarySearch search;
    Peaks tree(search);
    tree.contact = true;
    search.x = {0};
    long double ll = -logl(s) - logl(p == 0 ? 2.L : powl(p, a - 1) + powl(1 - p, b - 1));
    for (long double u : {.01L, .3L, .6L, .95L}) {
      double y = m + s * (term(u, a) - term(1 - u, b));
      search.x.push_back(hull(y, y));
      ll -= logl(s) + logl(powl(u, a - 1) + powl(1 - u, b - 1));
    }
    check(tree.upper_bound_loglik(mesh, I(double(m)) + sym(h / 8), I(double(s)) + sym(h / 8)) >=
          ll - 1e-10L);
  }

  // Deliberately leave no local region. The search must keep a known
  // logistic competitor above the threshold even at an interrupted split.
  vector<double> sample{0, .45, .46, .47, .48, .49, .5, .51, .52, .53, .54, .55, 1};
  long double witness = 0;
  for (double y : sample) {
    long double z = abs((y - .5L) / .075L);
    witness -= logl(.075L) + z + 2 * log1pl(expl(-z));
  }
  double previous = numeric_limits<double>::infinity();
  for (int budget : {1, 50000, 100000}) {
    BoundarySearch search;
    search.prepare(sample, double(witness) - .25, budget);
    Peaks tree(search);
    tree.region = {0, 0, 0, 0}; // No feasible reciprocal scale.
    try {
      tree.cover();
    } catch (const runtime_error &) {
      check(search.remaining == -1);
    }
    check(tree.pending >= witness && tree.pending <= previous);
    check(isfinite(tree.pending) == (budget > 1));
    previous = tree.pending;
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
