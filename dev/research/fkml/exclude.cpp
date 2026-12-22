// Global stationary-point exclusion for the symmetric dyadic example.
// Run via verify.sh. See exclusion.md for the arithmetic and proof.
#include <algorithm>
#include <array>
#include <cfenv>
#include <cmath>
#include <iostream>
#include <limits>
#include <stdexcept>
#include <vector>
using namespace std;
void check(bool ok) {
  if (!ok)
    throw runtime_error("inconclusive");
}
double up(double x) { return x + (abs(x) * 3e-16 + 1e-280); }
double dn(double x) { return -up(-x); }
struct I {
  double l, h;
  I(double x = 0) : l(x), h(x) { check(isfinite(x)); }
  I(double a, double b) : l(a), h(b) { check(a <= b && isfinite(a) && isfinite(b)); }
  double mid() const { return (l + h) * .5; }
  double rad() const { return up(.5 * up(h - l)); }
  double mag() const { return max(abs(l), abs(h)); }
};
I hull(double x, double y) { return {dn(x), up(y)}; }
I operator+(I x, I y) { return hull(x.l + y.l, x.h + y.h); }
I operator-(I x, I y) { return hull(x.l - y.h, x.h - y.l); }
I operator*(I x, I y) {
  double a = x.l * y.l, b = x.h * y.l, c = x.l * y.h, d = x.h * y.h;
  return hull(min(min(a, b), min(c, d)), max(max(a, b), max(c, d)));
}
I inv(I x) {
  check(x.l > 0);
  return hull(1 / x.h, 1 / x.l);
}
I operator/(I x, I y) { return x * inv(y); }
I sq(I x) { return x * x; }
I sym(double a) { return {-a, a}; }
// Both builds use the same series. The alternate replay rounds each
// Horner step outwards and changes both the grouping and split policy.
#ifdef FKML_REPLAY
const I logtwo{.6931471805599452, .6931471805599454};
#endif
I logp(double x) {
  check(x > 1e-60 && x <= 1);
  int e;
  double m = frexp(x, &e);
  // m in [.5,1), |z|<=1/3
#ifdef FKML_REPLAY
  I z = (I(m) - 1) / (I(m) + 1), s = z * z, v = I(1) / 31;
  for (int i = 29; i > 0; i -= 2)
    v = I(1) / i + s * v;
  return 2 * z * v + e * logtwo + sym(1e-16);
#else
  double z = (m - 1) / (m + 1), s = z * z, v = 1. / 31;
  for (int i = 29; i > 0; i -= 2)
    v = 1. / i + s * v;
  double w = 2 * z * v + e * .69314718055994530942;
  return {w - 1e-12, w + 1e-12};
#endif
}
I ln(I x) { return {logp(x.l).l, logp(x.h).h}; }
I ex(double x) {
  check(abs(x) < 60);
  int k = int(round(x * 1.4426950408889634));
  check(abs(k) <= 87);
#ifdef FKML_REPLAY
  I r = x - k * logtwo;
  check(r.mag() < .36);
  I v = 1;
  for (int i = 14; i > 0; --i)
    v = 1 + v * r / i;
  return ldexp(1., k) * (v + sym(1e-17));
#else
  double r = x - k * .69314718055994530942;
  check(abs(r) < .36);
  double v = 1;
  for (int i = 14; i > 0; --i)
    v = 1 + v * r / i;
  double w = ldexp(v, k);
  return {w * (1 - 1e-12), w * (1 + 1e-12)};
#endif
}
I expi(I x) { return {ex(x.l).l, ex(x.h).h}; }
using V = array<I, 4>;
using M = array<V, 4>;
struct Sum {
  V g{};
  M H{};
};
struct Group {
  I t, mean;
  int count;
  double seed;
};
vector<Group> groups;
vector<I> ticks;
void build(int size) {
  groups.clear();
  for (int i = 0; i < 8192;) {
    int j = min(8192, i + 1 + i / size);
    if (j == 8192 && i < 8191)
      --j;
    I mean;
    for (int k = i; k < j; ++k)
      mean = mean + ticks[k];
    groups.push_back({{ticks[i].l, ticks[j - 1].h}, mean / (j - i), j - i, (i + 1.) / 16384});
    i = j;
  }
}
// derivatives of log D and the standardized quantile
struct Terms {
  I U, W, X, Y, f, g, p, q, P, Q, d, e, F, G, H, J;
  Terms(I u, I a, I b) {
    I v = 1 - u;
    U = ln(u);
    W = ln(v);
    X = expi(a * U);
    Y = expi(b * W);
    I ratio = expi((1 - a) * U - (1 - b) * W);
    f = inv(1 + ratio);
    g = ratio / (1 + ratio);
    p = 1 - a;
    q = 1 - b;
    P = X * (1 - a * U);
    Q = Y * (1 - b * W);
    d = f / X;
    e = g / Y; // 1/(uD), 1/(vD)
    F = 0 - f * p * d + g * q * e;
    G = f * a * p * sq(d) + g * b * q * sq(e) + 2 * f * g * sq(p * d + q * e);
    H = f * a * a * d * (0 - 1 + U * p) + 2 * f * a * a * U * F;
    J = g * b * b * e * (1 - W * q) + 2 * g * b * b * W * F;
  }
};
struct Params {
  I l, r, A, B, C, a, b;
  Params(V x) : l(x[0]), r(x[1]), A(x[2]), B(x[3]), C(A + B - l - r), a(inv(A)), b(inv(B)) {}
};
double guess(const Params &c, double t, double u) {
  const double A = c.A.l, B = c.B.l, z = c.l.l + c.C.mid() * t;
  for (int k = 0; k < 9; ++k) {
    const double v = 1 - u, X = pow(u, 1 / A), Y = pow(v, 1 / B);
    const double h = (A * X + B * (1 - Y) - z) / (X / u + Y / v);
    if (abs(h) < 1e-13 * u)
      break;
    u = max(.02 * u, min(.8, u - h));
  }
  return u;
}
I inverse(const Params &c, I t, double seed) {
  double u = guess(c, t.mid(), seed);
  I E = c.A * expi(c.a * ln(u)) + c.B * (1 - expi(c.b * ln(1 - I(u)))) - c.l - c.C * t;
  I init = I(u) - E * I(0, .5);
  I d = expi((c.a - 1) * ln(init.h)) + 1;
  I p = I(u) - E * I(0, inv(d).h);
  if (p.l <= 0)
    return p;
  return I(u) - E / (expi((c.a - 1) * ln(p)) + expi((c.b - 1) * ln(1 - p)));
}

// Given an enclosure at one point, cover a parameter and observation box.
I widen(I p, I mean, I t, const Params &b, const V &shift) {
  I U = ln(p), W = ln(1 - p);
  I P = expi(b.a * U) * (1 - b.a * U), Q = expi(b.b * W) * (1 - b.b * W);
  // b.C encloses the center width. Change t first, then parameters.
  I change = b.C * (mean - t) + shift[0] * (t - 1) + shift[1] * t + shift[2] * (P - t) +
             shift[3] * (1 - Q - t);
  double h = change.mag();
  I y = p + sym(h) * .5;
  for (int i = 0; i < 3; ++i) {
    I D = expi((b.a - 1) * ln(y.h)) + 1;
    y = p + sym(h) / D;
  }
  // z = A u^a+B(1-v^b) <= u^a(A+B u^(1-a)).
  I z = b.l + b.C * t;
  I low = z / (b.A + b.B * expi((1 - b.a) * ln(y.h)));
  y.l = max(y.l, expi(b.A * ln(low.l)).l);
  return y;
}
const V dir{-1, -1, 1, 1};
void add(Sum &sum, V box, int flip) {
  V center, shift;
  for (int i = 0; i < 4; ++i) {
    center[i] = box[i ^ flip].mid();
    shift[i] = box[i ^ flip] - center[i];
  }
  if (flip) {
    swap(box[0], box[1]);
    swap(box[2], box[3]);
  }
  const Params c(center), b(box);
  for (const auto &group : groups) {
    if (flip && group.seed == .5)
      break;
    I t = group.t, mean = group.mean;
    I p = inverse(c, mean, group.seed);
    check(p.l > 0);
    Terms point(p, c.a, c.b);
    V Pc{mean - 1, mean, point.P - mean, 1 - point.Q - mean};
    V grad{};
    for (int i = 0; i < 4; ++i)
      grad[i] = point.F * Pc[i];
    grad[2] = grad[2] + point.f * c.a * c.a * point.U;
    grad[3] = grad[3] + point.g * c.b * c.b * point.W;
    I u = widen(p, mean, t, b, shift);
    Terms z(u, b.a, b.b);
    V P{t - 1, t, z.P - t, 1 - z.Q - t}, Z{0, 0, z.H, z.J};
    V J{0, 0, 0 - b.a * b.a * z.U, b.b * b.b * z.W};
    for (int i = 0; i < 4; ++i) {
      if (group.count > 1) {
        // The constant part cancels over the group by centering at
        // its exact mean. Bound the remaining slope by half its range.
        I slope = c.C * (z.G * P[i] - Z[i]) - dir[i] * z.F;
        grad[i] = grad[i] + sym(slope.rad()) * (t - mean);
      }
      auto &g = sum.g[i ^ flip];
      g = g + grad[i] * group.count;
      for (int j = 0; j <= i; ++j) {
        I H = (Z[i] - z.G * P[i]) * P[j] + Z[j] * P[i] - z.f * z.g * J[i] * J[j];
        if (i == 2 && j == 2)
          H = H + b.a * b.a * b.a * (z.F * z.X * z.U * z.U - 2 * z.f * z.U);
        if (i == 3 && j == 3)
          H = H - b.b * b.b * b.b * (z.F * z.Y * z.W * z.W + 2 * z.g * z.W);
        auto &w = sum.H[max(i ^ flip, j ^ flip)][min(i ^ flip, j ^ flip)];
        w = w + H * group.count;
      }
    }
  }
}
Sum evaluate(V box) {
  Sum s;
  add(s, box, 0);
  add(s, box, 1);
  V c;
  for (int i = 0; i < 4; ++i)
    c[i] = box[i].mid();
  I r = inv(Params(c).C), q = sq(inv(Params(box).C));
  for (int i = 0; i < 4; ++i) {
    s.g[i] = s.g[i] / 16383 + r * dir[i];
    for (int j = 0; j <= i; ++j)
      s.H[j][i] = s.H[i][j] = s.H[i][j] / 16383 - q * dir[i] * dir[j];
  }
  return s;
}
long long calls, inside, rejected, reflected;
// Every score zero solves an interval linear system by the mean value
// theorem. Keep the original rows as well as four linear combinations.

bool contract(V &b, const Sum &s) {
  V center;
  for (int i = 0; i < 4; ++i)
    center[i] = b[i].mid();
  I mat[8][5];
  for (int i = 0; i < 4; ++i) {
    for (int j = 0; j < 4; ++j)
      mat[i][j] = s.H[i][j];
    mat[i][4] = s.g[i];
    for (int j = 0; j < 5; ++j)
      mat[i + 4][j] = mat[i][j];
  }
  for (int i = 4; i < 8; ++i) {
    double d = mat[i][i - 4].mid();
    if (abs(d) < .0001)
      continue;
    for (int j = 4; j < 8; ++j)
      if (i != j) {
        double f = mat[j][i - 4].mid() / d;
        for (int k = 0; k < 5; ++k)
          mat[j][k] = mat[j][k] - f * mat[i][k];
      }
  }
  for (int it = 0; it < 4; ++it)
    for (auto &row : mat) {
      for (int i = 0; i < 4; ++i) {
        I r = row[4];
        for (int j = 0; j < 4; ++j)
          if (i != j)
            r = r + row[j] * (b[j] - center[j]);
        I range = r + row[i] * (b[i] - center[i]);
        check(isfinite(range.l) && isfinite(range.h));
        if (range.l > 0 || range.h < 0)
          return false;
        if (row[i].l > 0 || row[i].h < 0) {
          I x = row[i].l > 0 ? center[i] - r / row[i] : center[i] + r / (0 - row[i]);
          double lo = max(b[i].l, x.l), hi = min(b[i].h, x.h);
          if (lo > hi)
            return false;
          b[i] = {lo, hi};
        }
      }
    }
  return true;
}
#ifdef FKML_REPLAY
constexpr double split_weight = 4.5, resolution = 7;
#else
constexpr double split_weight = 4, resolution = 6;
#endif
void solve(V b, int depth) {
  check(depth < 66);
  ++calls;
  if (b[2].l > b[3].h) {
    ++reflected;
    return;
  }
  if ((b[0] - .01070245688743).mag() < .000019 && (b[1] - .01070245688743).mag() < .000019 &&
      (b[2] - 1.98708224416).mag() < .000099 && (b[3] - 1.98708224416).mag() < .000099) {
    ++inside;
    return;
  }
  const double size = max({b[0].rad() * 5, b[1].rad() * 5, b[2].rad(), b[3].rad()});
  if (size < .04) {
    int target = int(clamp(resolution / sqrt(size), 32., 8192.));
    build(target);
    auto s = evaluate(b);
    if (!contract(b, s)) {
      ++rejected;
      return;
    }
    if (max({b[0].rad() * 5, b[1].rad() * 5, b[2].rad(), b[3].rad()}) < .6 * size) {
      solve(b, depth + 1);
      return;
    }
  }
  int axis = 0;
  double best = 0;
  for (int i = 0; i < 4; ++i) {
    double w = b[i].rad() * (i < 2 ? split_weight + .012 / b[i].mid() : 1);
    if (w > best) {
      axis = i;
      best = w;
    }
  }
  V right = b;
  b[axis].h = right[axis].l = b[axis].mid();
  solve(right, depth + 1);
  solve(b, depth + 1);
}
int main() try {
  check(numeric_limits<double>::is_iec559 && numeric_limits<double>::digits == 53 &&
        fegetround() == FE_TONEAREST);
#ifdef __FAST_MATH__
  check(false);
#endif
  // As in interior.cpp, the global prerequisites refer to the exact
  // sample produced by shape_cover.example(), supplied by verify.sh.
  vector<long long> x(16383);
  for (auto &a : x)
    check(bool(cin >> a) && abs(double(a)) < 0x1p38);
  for (size_t i = 0; i < x.size(); ++i) {
    check(x[i] == -x[x.size() - 1 - i] && (!i || x[i] > x[i - 1]));
    ticks.push_back((I(x[i]) - x.front()) / (x.back() - x.front()));
  }
  const I gap = hull(.00001, .036), reciprocal = hull(1.889, 2.123);
  solve({gap, gap, reciprocal, reciprocal}, 0);
  check(inside > 0 && rejected > 0);
  cout << "Stationary exclusion passed: " << calls << " nodes, " << rejected << " excluded, "
       << reflected << " reflected, " << inside << " inside local box\n";
} catch (const exception &error) {
  cerr << error.what() << '\n';
  return 1;
}
