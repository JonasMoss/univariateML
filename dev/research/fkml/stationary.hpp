// Shared implementation for the two standalone proof executables.
// Single translation unit, one sample per process. See exclusion.md and edge.md.
#pragma once
#include <algorithm>
#include <array>
#include <cfenv>
#include <cmath>
#include <iostream>
#include <limits>
#include <stdexcept>
#include <string>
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
constexpr bool precise = true;
#else
bool precise = false;
#endif
const I logtwo{.6931471805599452, .6931471805599454};
I logp(double x) {
  check(x > 1e-60 && x <= 1);
  int e;
  double m = frexp(x, &e);
  // m in [.5,1), |z|<=1/3
  if (precise) {
    I z = (I(m) - 1) / (I(m) + 1), s = z * z, v = I(1) / 31;
    for (int i = 29; i > 0; i -= 2)
      v = I(1) / i + s * v;
    return 2 * z * v + e * logtwo + sym(1e-16);
  }
  double z = (m - 1) / (m + 1), s = z * z, v = 1. / 31;
  for (int i = 29; i > 0; i -= 2)
    v = 1. / i + s * v;
  double w = 2 * z * v + e * .69314718055994530942;
  return {w - 1e-12, w + 1e-12};
}
I ln(I x) { return {logp(x.l).l, logp(x.h).h}; }
I ex(double x) {
  check(abs(x) < 60);
  int k = int(round(x * 1.4426950408889634));
  check(abs(k) <= 87);
  if (precise) {
    I r = x - k * logtwo;
    check(r.mag() < .36);
    I v = 1;
    for (int i = 14; i > 0; --i)
      v = 1 + v * r / i;
    return ldexp(1., k) * (v + sym(1e-17));
  }
  double r = x - k * .69314718055994530942;
  check(abs(r) < .36);
  double v = 1;
  for (int i = 14; i > 0; --i)
    v = 1 + v * r / i;
  double w = ldexp(v, k);
  return {w * (1 - 1e-12), w * (1 + 1e-12)};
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
// For asymmetric samples use the actual order statistics from both ends.
vector<Group> groups[2];
vector<I> ticks[2];
bool asymmetric = false; // omit minimum for the left-contact analysis
bool reflection = false;
int n = 16383;
long long budget = numeric_limits<long long>::max();
V local_box;
// Both halves are oriented from their own extreme. The median belongs
// to the left only. In edge mode the minimum is bounded analytically.
void build(int size) {
  // A worker handles one immutable sample. Sibling nodes often reuse a resolution.
  static int previous = -1;
  if (size == previous)
    return;
  previous = size;
  for (int side = 0; side < 2; ++side) {
    groups[side].clear();
    int end = (n + 1 - side) / 2;
    for (int i = (asymmetric && !side); i < end;) {
      int j = min(end, i + 1 + i / size);
      if (!side && n % 2 && j == end && i < end - 1)
        --j;
      I mean;
      for (int k = i; k < j; ++k)
        mean = mean + ticks[side][k];
      groups[side].push_back(
          {{ticks[side][i].l, ticks[side][j - 1].h}, mean / (j - i), j - i, (i + 1.) / (n + 1)});
      i = j;
    }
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
  // Reduce center scores in chunks to limit accumulated interval widening
  // on large samples. Keep the small-sample replay order unchanged.
  V chunk{};
  int count = 0;
  for (const auto &group : groups[flip]) {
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
      auto &g = (n >= 65536 ? chunk : sum.g)[i ^ flip];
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
    if (n >= 65536 && (++count == 512 || &group == &groups[flip].back())) {
      for (int i = 0; i < 4; ++i)
        sum.g[i] = sum.g[i] + chunk[i];
      chunk = {};
      count = 0;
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
    s.g[i] = s.g[i] / n + r * dir[i];
    for (int j = 0; j <= i; ++j)
      s.H[j][i] = s.H[i][j] = s.H[i][j] / n - q * dir[i] * dir[j];
  }
  return s;
}
long long calls, inside, rejected, reflected;
// Every score zero solves an interval linear system by the mean value
// theorem. Keep the original rows as well as four linear combinations.

bool contract(V &b, const Sum &s, bool edge = false) {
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
  if (asymmetric) {
    // The minimum contributes no r score beyond the common width term.
    // On contact the B contribution also vanishes. In the interior
    // bound it by .001 and retain two one-sided score conditions.
    mat[3][4] = mat[3][4] + sym(edge ? 0 : up(.001 / n));
    auto range = [&](int i) {
      I value = mat[i][4];
      for (int j = 0; j < 4; ++j)
        value = value + mat[i][j] * (b[j] - center[j]);
      return value;
    };
    if (!edge) {
      I gap = range(0), shape = range(2);
      if (shape.h < 0)
        return false;
      if (gap.h < 0) {
        double high = (4 * (b[2] - 1) / (n * (0 - gap))).h;
        if (high < b[0].l)
          return false;
        b[0].h = min(b[0].h, high);
      }
      mat[2][4] = mat[2][4] - I(0, shape.h);
    }
    for (int j = 0; j < 5; ++j) {
      mat[0][j] = 0;
      if (edge)
        mat[2][j] = 0;
      for (int i = 0; i < 4; ++i)
        mat[4 + i][j] = mat[i][j];
    }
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
void solve(V b, int depth, bool edge = false) {
  check(depth < 66);
  check(++calls <= budget);
  if (edge || !asymmetric) {
    bool contained = true;
    for (int i = 0; i < 4; ++i)
      contained &= b[i].l >= local_box[i].l && b[i].h <= local_box[i].h;
    if (contained) {
      ++inside;
      return;
    }
  }
  if (reflection && b[2].l > b[3].h) {
    ++reflected;
    return;
  }
  const double size = max({b[0].rad() * 5, b[1].rad() * 5, b[2].rad(), b[3].rad()});
  if (size < .04) {
    int target = int(clamp(resolution / sqrt(size), 32., 8192.));
    build(target);
    auto s = evaluate(b);
    if (!contract(b, s, edge)) {
      ++rejected;
      return;
    }
    if (max({b[0].rad() * 5, b[1].rad() * 5, b[2].rad(), b[3].rad()}) < .6 * size) {
      solve(b, depth + 1, edge);
      return;
    }
  }
  int axis = 0;
  double best = 0;
  for (int i = 0; i < 4; ++i) {
    if (edge && (i == 0 || i == 2))
      continue;
    double weight = asymmetric && i == 0 ? 20 : (i < 2 ? split_weight + .012 / b[i].mid() : 1);
    double w = b[i].rad() * weight;
    if (w > best) {
      axis = i;
      best = w;
    }
  }
  V right = b;
  b[axis].h = right[axis].l = b[axis].mid();
  solve(right, depth + 1, edge);
  solve(b, depth + 1, edge);
}
