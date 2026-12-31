// Challenge the box bounds with independently generated quantile points.
#ifdef FKML_CORE
#include <cppunivariate/distributions/fkml/profile_search.hpp>
#include <cppunivariate/distributions/fkml/derivatives.hpp>
#include <iostream>
using namespace std;
using namespace cppunivariate::fkml::profile;

// Compare the ported profile Hessian with independent interval
// differentiation of the implicit quantile in the local solver.
struct Reference { M H; };
Reference derivatives(const vector<I>& data, V theta, bool face = false) {
  namespace local = cppunivariate::fkml::proof;
  vector<local::I> sample;
  for (I v : data) sample.emplace_back(v.l, v.h);
  local::V point;
  for (int i = 0; i < 4; ++i) point[i] = local::I(theta[i].l, theta[i].h);
  const auto result = local::derivatives(sample, point, int(face));
  check(result.valid());
  Reference ref;
  for (int i = 0; i < 4; ++i)
    for (int j = 0; j < 4; ++j)
      ref.H[i][j] = I(result.H[i][j].l, result.H[i][j].h);
  return ref;
}

bool anchors(const vector<I>& x, double a, double b, double t, double r,
             vector<double>& p, bool face = false, array<double, 2>* center = nullptr) {
  array<double, 2> trial{};
  return profile_dual::anchors(x, a, b, t, r, p, face, center ? *center : trial);
}
#else
#include "peaks.hpp"
using profile_dual::anchors;
#endif
#include <random>

long double term(long double p, long double a) {
  return a == 0 ? logl(p) : expm1l(a * logl(p)) / a;
}

// Construct feasible nuisance pairs close to the conditional maximum,
// then independently evaluate their likelihoods at shape-cell corners.
void challenge_profile() {
  mt19937 rng(114);
  int bounded = 0, localized = 0, mixed = 0;
  for (int j = 0; j < 160; ++j) {
    int k = 1 << (9 + rng() % 9);
    auto cell = [&](int i) { return I(double(i) / k, double(i + 1) / k); };
    I A = cell(j % 4 ? int(rng() % (k / 2)) : -k / 32);
    I B = cell(j % 3 ? int(rng() % (k / 2)) : 0);
    if (j % 2 == 0)
      swap(A, B);
    vector<I> x{0, .12, .28, .31, .37, .41, .48, .57, .66, .69, .88, 1};
    vector<double> p(x.size(), .5);
    if (!anchors(x, A.mid(), B.mid(), -1.5, 3., p))
      continue;
    auto quantile = [&](double u) {
      return term(u, A.mid()) - term(1.L - u, B.mid());
    };
    long double t = quantile(p.front()), r = quantile(p.back()) - t;
    double m = -t / r, s = 1 / r;
    vector<BoundarySearch::Box> boxes{{m + sym(.001), s + sym(.001)}};
    for (long double a : {A.l, A.h})
      for (long double b : {B.l, B.h}) {
        long double ll = x.size() * logl(r);
        for (I y : x) {
          long double lo = 0, hi = 1, z = t + r * y.mid();
          for (int i = 0; i < 62; ++i) {
            long double u = (lo + hi) / 2;
            (term(u, a) - term(1 - u, b) < z ? lo : hi) = u;
          }
          check(lo > 0 && hi < 1);
          ll -= logl(powl(lo, a - 1) + powl(1 - lo, b - 1));
        }
        auto proof = profile_dual::bound(x, A, B, boxes, double(ll) - 1e-10);
        if (!isfinite(proof.upper))
          continue;
        ++bounded;
        check(proof.upper >= ll);
        if (proof.rate.l > 0) {
          ++localized;
          if (min(A.l, B.l) < 0)
            ++mixed;
          check(proof.rate.l <= r && r <= proof.rate.h);
          check(proof.shift.l <= t + r / 2 && t + r / 2 <= proof.shift.h);
        }
      }
  }
  check(bounded >= 400 && localized >= 300 && mixed >= 20);
  cout << bounded << " dual bounds and " << localized << " nuisance enclosures passed ("
       << mixed << " with a negative shape)\n";

  // Extremely wide covers should decline the power bound.
  vector<I> sample{0, .3, .5, .7, 1};
  auto failed = profile_dual::bound(sample, I(-.25, -.2), I(.1, .2), {{.5, .001}}, 0);
  check(!isfinite(failed.upper) && failed.rate.l == 0);
}

// Compare the endpoint dual with feasible fits at both ends and the
// center of each shape interval, including positive gaps and contact.
void challenge_face() {
  vector<I> x{0, .05, .1, .2, .25, .3, .4, .55, .65, .85, 1};
  int checked = 0;
  for (int depth : {8, 12, 16, 20}) {
    double w = ldexp(1., -depth);
    for (I A : {I(1 - w, 1), I(1 - 2 * w, 1 - w)}) {
      I B(.5, .5 + w);
      vector<double> p(x.size(), .5);
      check(anchors(x, A.mid(), B.mid(), -1, 2, p, true));
      long double r = term(p.back(), A.mid()) - term(1.L - p.back(), B.mid()) + 1.L / A.mid();
      for (long double a : {A.l, A.mid(), A.h})
        for (long double b : {B.l, B.mid(), B.h})
          for (long double gap : {0.L, .000001L, .001L}) {
            if (gap == 0 && a < 1)
              continue;
            long double t = gap - 1 / a, ll = x.size() * logl(r);
            for (I y : x) {
              if (gap == 0 && y.l == 0) {
                ll -= logl(2);
                continue;
              }
              long double lo = 0, hi = 1, z = t + r * y.mid();
              for (int j = 0; j < 62; ++j) {
                long double u = (lo + hi) / 2;
                (term(u, a) - term(1 - u, b) < z ? lo : hi) = u;
              }
              check(lo > 0 && hi < 1);
              ll -= logl(powl(lo, a - 1) + powl(1 - lo, b - 1));
            }
            auto result = profile_dual::bound(x, A, B, {{.5, .5}}, double(ll) - 1e-10, true);
            check(isfinite(result.upper) && result.upper >= ll);
            check(result.rate.l > 0 && result.rate.l <= r && r <= result.rate.h);
            check(result.shift.l <= t + r / 2 && t + r / 2 <= result.shift.h);
            check(result.contact_gap.l <= gap && gap <= result.contact_gap.h);
            ++checked;
          }
    }
  }
  cout << checked << " endpoint dual bounds and gap enclosures passed\n";
}

// Check the slope brackets directly, independently of the curvature test.
void challenge_bracket() {
  int checked = 0;
  for (I A : {I(0, .0625), I(.25, .5), I(.875, 1)})
    for (I B : {I(0, .0625), I(.5, .75), I(.9375, 1)})
      for (double p : {.001, .2, .5, .8, .999}) {
        Plane plane(p, A, B);
        for (double k : {-.8, 0., .8}) {
          I mismatch = plane.g - k + sym(plane.spread);
          double cap = profile_dual::bracket(p, A, B, k, mismatch);
          check(isfinite(cap));
          for (long double a : {A.l, A.h})
            for (long double b : {B.l, B.h}) {
              auto value = [&](long double u) {
                return -logl(powl(u, a - 1) + powl(1 - u, b - 1)) -
                       k * (term(u, a) - term(1 - u, b));
              };
              for (long double u : {1e-9L, .01L, .1L, .4L, .7L, .99L, 1 - 1e-9L}) {
                check(value(u) - value(p) <= cap);
                ++checked;
              }
            }
        }
      }
  cout << checked << " slope bracket comparisons passed\n";
}

// Exercise the joint quadratic on disconnected covers with left, right,
// and two-sided heavy tails. Test both physical boxes away from the anchor.
void challenge_power() {
  int checked = 0, both = 0, deep = 0, edge = 0;
  vector<I> x{0, .25, .34, .39, .45, .5, .54, .57, .63, .67, .76, 1};
  for (int depth : {7, 10, 14}) {
    double width = ldexp(1., -depth);
    for (double left : {-1., -.875, -.625, -.375, -.25, -.125, .0625})
      for (double right : {-1., -.875, -.625, -.375, -.25, -.125, .0625}) {
        if (min(left, right) >= 0)
          continue;
        I A(left, left + width), B(right, right + width);
        array<double, 2> center;
        vector<double> p(x.size(), .5);
        if (!anchors(x, A.mid(), B.mid(), -2, 4, p, false, &center))
          continue;
        double s = 1 / center[1], m = -center[0] * s;
        vector<BoundarySearch::Box> boxes;
        for (double d : {-.01, .01})
          boxes.push_back({m + d + sym(.002), s * (1 + d + sym(.003))});
        for (auto box : boxes)
          for (long double a : {A.l, A.mid(), A.h})
            for (long double b : {B.l, B.mid(), B.h})
              for (long double scale : {box.s.l, box.s.h}) {
                long double r = 1 / scale, t = -box.m.mid() * r;
                long double ll = x.size() * logl(r);
                for (I y : x) {
                  long double lo = 0, hi = 1, z = t + r * y.mid();
                  for (int i = 0; i < 62; ++i) {
                    long double u = (lo + hi) / 2;
                    (term(u, a) - term(1 - u, b) < z ? lo : hi) = u;
                  }
                  check(lo > 0 && hi < 1);
                  ll -= logl(powl(lo, a - 1) + powl(1 - lo, b - 1));
                }
                // Alternate between the sample midpoint and an off-center pivot.
                double pivot = box.m.mid() < m ? .5 : .875;
                auto proof = profile_dual::bound(x, A, B, boxes, double(ll) - 1e-10,
                                                 false, false, false, pivot);
                if (!proof.power)
                  continue;
                check(proof.upper >= ll && proof.rate.l <= r && r <= proof.rate.h);
                check(proof.pivot == pivot);
                check(proof.shift.l <= t + pivot * r && t + pivot * r <= proof.shift.h);
                ++checked;
                both += a < 0 && b < 0;
                deep += min(a, b) < -.5;
                edge += min(a, b) == -1;
              }
      }
  }
  cout << checked << " power bounds and enclosures passed (" << both
       << " two-sided, " << deep << " below -0.5, " << edge << " at -1)\n";
  check(checked >= 720 && both >= 432 && deep >= 100 && edge > 0);
}

// Check the signed quantile remainder and the one-sided power tangent
// separately from the summed likelihood. Include trials across the mode.
void challenge_direction() {
  int reduced = 0, tested = 0;
  for (double a : {-1., -.25, 0., .5, .9375})
    for (double b : {-1., -.125, 0., .25, .9375})
      for (double p : {.01, .125, .375, .5, .75, .99}) {
        I A(a, a+.0625), B(b, b+.0625);
        Plane plane(p, A, B);
        double k = plane.power(A, B);
        double j = max({0., -a, -b});
        reduced += k + 1e-10 < j / (1+j);
        for (double l : {A.l, A.mid(), A.h})
          for (double r : {B.l, B.mid(), B.h}) {
            auto q = [&](long double u) { return term(u, l) - term(1-u, r); };
            auto h = [&](long double u) {
              return -logl(powl(u, l-1) + powl(1-u, r-1));
            };
            I anchor = plane.q + plane.qa * (l-A.mid()) + plane.qb * (r-B.mid()) +
                       plane.remainder;
            check(anchor.l <= q(p) && q(p) <= anchor.h);
            long double x = powl(p, l-1), y = powl(1.L-p, r-1);
            long double g = ((1-l)*x/p - (1-r)*y/(1.L-p)) / powl(x+y, 2);
            for (long double u : {.001L, .1L, .45L, .9L, .999L}) {
              long double d = g * (q(u)-q(p)), t = max(0.L, k*d);
              if (t >= .875L) continue;
              long double cap = h(p)+d+.5L*k*d*d*(1+2*t/(3*(1-t)));
              check(h(u) <= cap + 1e-12L);
              ++tested;
            }
          }
      }
  check(reduced > 0);
  cout << tested << " directional tangent checks passed (" << reduced
       << " anchors used a smaller power)\n";
}

int main() {
  precise = false;
  challenge_direction();
  challenge_profile();
  challenge_power();
  challenge_face();
  challenge_bracket();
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
    mesh.envelope.emplace(A, B);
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
        check(mesh.envelope->cost(hull(z, z)) <= cost + 1e-12L);
        double x = m + s * z;
        search.x.push_back(hull(x, x));
        ll -= logl(s) + cost;
      }
      check(tree.upper_bound_loglik(mesh, Mbox, Sbox) >= ll - 1e-10L);
    }
  }

  // A fixed left shape has zero width. Only the right shape sets the
  // mesh spacing. Include right contact and both narrow and wide boxes.
  for (int depth = 2; depth <= 9; ++depth) {
    int n = 1 << depth;
    for (int j : {0, n / 2 - 1, n - 1}) {
      I b(-1 + 2. * j / n, -1 + 2. * (j + 1) / n);
      Mesh mesh(-1, b);
      mesh.envelope.emplace(-1, b);
      for (double shape : {b.l, b.mid(), b.h}) {
        for (double h : {.0001, .05}) {
          BoundarySearch search;
          Peaks tree(search);
          long double ll = 0;
          for (long double p : {.00001L, .01L, .2L, .5L, .8L, .99L, .99999L, 1.L}) {
            if (p == 1 && shape != 1)
              continue;
            long double z = term(p, -1) - term(1 - p, shape);
            long double D = 1 / (p * p) + (shape == 1 ? 1 : powl(1 - p, shape - 1));
            double y = .5L + .125L * z;
            search.x.push_back(hull(y, y));
            ll -= logl(.125L * D);
          }
          check(tree.upper_bound_loglik(mesh, .5 + sym(h), .125 + sym(h)) >= ll - 1e-10L);
        }
      }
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
#ifdef FKML_CORE
    bool stopped;
    {
      Attempt scope(precise);
      tree.cover();
      stopped = !valid;
    }
    check(stopped && search.remaining == 0);
#else
    try {
      tree.cover();
    } catch (const runtime_error &) {
      check(search.remaining == -1);
    }
#endif
    check(tree.pending >= witness && tree.pending <= previous);
    check(isfinite(tree.pending) == (budget > 1));
    previous = tree.pending;
  }

  // Independently transform the pointwise implicit-derivative Hessian.
  // Contact keeps only the rate and opposite shape directions.
  auto challenge_basis = [&](const vector<I> &data, V box, bool face) {
    M original = neighborhood_hessian(data, box, {}, face);
    Shear basis(original, face);
    M wide = neighborhood_hessian(data, box, basis, face);
    M directions{{V{1, 0, basis.shift[2], basis.shift[3]}, basis.rate,
                  V{0, 0, 1, 0}, V{0, 0, 0, 1}}};
    for (int k = 0; k < 32; ++k) {
      V point = box;
      for (auto &v : point)
        v = pick(v);
      auto ref = derivatives(data, point, face);
      for (int i = 0; i < 4; ++i)
        for (int j = 0; j < 4; ++j) {
          if (face && (i % 2 == 0 || j % 2 == 0))
            continue;
          I value;
          for (int l = 0; l < 4; ++l)
            for (int m = 0; m < 4; ++m)
              value = value + directions[l][i] * ref.H[l][m] * directions[m][j];
          check(wide[i][j].l <= value.l && value.h <= wide[i][j].h);
        }
    }
  };
  challenge_basis({.03, .2, .4, .7, 1}, {-1, 2.05 + sym(.0001), 1, .946 + sym(.0001)}, true);
  vector<I> data{-.4, -.1, .1, .3};
  for (double a : {-.9, 0., .1, .8})
    for (double b : {-.8, -.1, 0., .9}) {
      V box{sym(.01), 1 + sym(.01), a + sym(.01), b + sym(.01)};
      challenge_basis(data, box, false);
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
#ifdef FKML_CORE
  if (!valid) return 1;
#endif
  cout << "Interior likelihood and Hessian bounds passed\n";
}
