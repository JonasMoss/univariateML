// Challenge the polygon, integrated Taylor bound and competitive hull
// independently of the outer shape search.
#ifdef FKML_CORE
#include <cppunivariate/distributions/fkml/profile_polygon.hpp>
#include <iostream>
using namespace std;
using namespace cppunivariate::fkml::profile;
#else
#include "affine_profile.hpp"
#endif

using namespace affine_profile;
using Box = BoundarySearch::Box;

long double primitive_ld(long double p, long double a) {
  return a == 0 ? logl(p) : expm1l(a * logl(p)) / a;
}

long double polygon_value(const Polygon &poly, long double z) {
  const auto &v = poly.knots;
  if (z <= v.front().z)
    return v.front().h;
  for (size_t i = 1; i < v.size(); ++i)
    if (z <= v[i].z) {
      long double u = (z - v[i - 1].z) / (static_cast<long double>(v[i].z) - v[i - 1].z);
      return u * v[i].h + (1 - u) * v[i - 1].h;
    }
  return v.back().h;
}

int main() {
  int points = 0, curves = 0, hulls = 0;
  for (double a : {-1., -.375, -.0625, 0., .875})
    for (double b : {-1., -.25, 0., .125, .875}) {
      I A(a, a + .125), B(b, b + .125);
      Polygon poly(A, B, .5);
      profile_dual::Curvature chart(A, B);
      for (double l : {A.l, A.mid(), A.h})
        for (double r : {B.l, B.mid(), B.h}) {
          auto q = [&](long double u) { return primitive_ld(u, l) - primitive_ld(1 - u, r); };
          auto h = [&](long double u) { return -logl(powl(u, l - 1) + powl(1 - u, r - 1)); };
          for (int i = -160; i <= 160; ++i) {
            long double p = 1 / (1 + expl(-i * .1L));
            check(h(p) <= polygon_value(poly, q(p)) + 1e-11L);
            // Independent curvature check from the quantile derivatives.
            long double u = 1 - p, x = powl(p, l - 1), y = powl(u, r - 1);
            long double D = x + y, D1 = (l - 1) * x / p - (r - 1) * y / u;
            long double D2 = (l - 1) * (l - 2) * x / (p * p) + (r - 1) * (r - 2) * y / (u * u);
            check(2 * D1 * D1 - D * D2 <= .25L * D * D * D * D);
            ++points;
          }
          for (double p : {.005, .1, .5, .8, .995}) {
            long double x = powl(p, l - 1), y = powl(1.L - p, r - 1);
            long double g = ((1 - l) * x / p - (1 - r) * y / (1.L - p)) / ((x + y) * (x + y));
            for (long double u : {.001L, .03L, .25L, .6L, .97L, .999L}) {
              long double d = q(u) - q(p);
              double c = chart.bound(p, hull(min(0., double(d)), max(0., double(d))));
              check(h(u) <= h(p) + g * d - .5L * c * d * d + 1e-10L);
              ++curves;
            }
          }
        }
      for (int n : {7, 48}) {
        double l = A.mid(), r = B.mid();
        long double ll = 0;
        vector<long double> raw;
        for (int i = 0; i < n; ++i) {
          long double p = (.1L + i) / (n - .8L);
          raw.push_back(primitive_ld(p, l) - primitive_ld(1 - p, r));
          ll -= logl(powl(p, l - 1) + powl(1 - p, r - 1));
        }
        long double rate = raw.back() - raw.front(), m = -raw.front() / rate;
        if (rate <= 2)
          continue;
        vector<I> data;
        for (auto y : raw) {
          double v = (y - raw.front()) / rate;
          data.push_back(hull(v, v));
        }
        double threshold = ll + n * logl(rate) - 1e-8L;
        double limit = rate_limit(data, threshold);
        check(limit >= rate);
        Box box{I(double(m)) + sym(.03), I(double(1 / rate)) + sym(.001)};
        check(!poly.exclude(data, threshold, limit, box));
        check(box.m.l <= m && m <= box.m.h && box.s.l <= 1 / rate && 1 / rate <= box.s.h);
        // A point-size inherited hull typically contains no bend.
        // The adjacent rays must still cover this competitive witness.
        Box point{hull(double(m), double(m)), hull(double(1 / rate), double(1 / rate))};
        check(!poly.exclude(data, threshold, limit, point));
        check(point.m.l <= m && m <= point.m.h && point.s.l <= 1 / rate && 1 / rate <= point.s.h);
        hulls += 2;
      }
    }

  // Near the zero-shape axis the tangent at the far endpoint can
  // drop below the exterior constant. Check the envelope on both sides.
  for (bool reflect : {false, true}) {
    I a(-502. / 512, -501. / 512), b(1. / 512, 2. / 512);
    if (reflect)
      swap(a, b);
    Polygon poly(a, b, .25, true);
    for (long double l : {a.l, a.h})
      for (long double r : {b.l, b.h})
        for (int i = -120; i <= 120; ++i) {
          long double p = 1 / (1 + expl(-i * .1L));
          long double z = primitive_ld(p, l) - primitive_ld(1 - p, r);
          check(-logl(powl(p, l - 1) + powl(1 - p, r - 1)) <= polygon_value(poly, z) + 1e-11L);
          ++points;
        }
  }
  // Neither off-center witness may be lost, even with both modes
  // represented by a single interval. The high cutoff rejects both.
  Polygon twin(-1, -1, .5);
  vector<I> data{0, I(.01) / 2.02, 1 - I(.01) / 2.02, 1};
  Box box{I(-1, 2), I(1. / 64, .5)};
  check(!twin.exclude(data, -4.5, 64, box));
  check(box.m.l <= .5 - 15 / 30.805 && box.m.h >= .5 + 15 / 30.805);
  check(box.s.l <= 1 / 30.805 && box.s.h >= 1 / 30.805);
  check(twin.exclude(data, 100, 64, box));
  // Coincident bends and rate exactly two at uniform contact.
  Box uniform{.5, .5};
  check(!Polygon(1, 1, .5).exclude({0, .5, .5, 1}, 0, 2, uniform));
#ifdef FKML_CORE
  if (!cppunivariate::fkml::profile::valid) return 1;
#endif
  cout << points << " polygon, " << curves << " curvature and " << hulls << " hull checks passed\n";
}
