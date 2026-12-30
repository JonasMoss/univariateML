#pragma once
#include "interval.hpp"
#include <vector>

namespace cppunivariate::fkml::proof {

// (u^a-1)/a and its first two shape derivatives, including a=0.
struct Primitive {
  I q, first, second;
  Primitive(I L, I a) {
    I t = a * L;
    I moments[3]{};
    if (t.mag() <= 2) {
      I term = 1;
      for (int j = 0; j <= 28; ++j) {
        for (int k = 0; k < 3; ++k)
          moments[k] = moments[k] + term / (j + k + 1);
        term = term * t / (j + 1);
      }
      for (auto &v : moments)
        v = v + sym(1e-20);
    } else {
      I e = expi(t);
      auto divide = [&](I z) { return t.l > 0 ? z / t : (0 - z) / (0 - t); };
      moments[0] = divide(e - 1);
      for (int k = 1; k <= 2; ++k)
        moments[k] = divide(e - k * moments[k - 1]);
    }
    q = L * moments[0];
    first = sq(L) * moments[1];
    second = L * sq(L) * moments[2];
  }
};

inline double primitive(double u, double a) { return a == 0 ? std::log(u) : std::expm1(a * std::log(u)) / a; }

// Numerical inversion supplies just a trial point. The residual and
// derivative bounds enclose the root for every parameter in the box.
inline I probability(I z, I a, I b) {
  double lo = 0, hi = 1;
  for (int k = 0; k < 75; ++k) {
    double p = (lo + hi) * .5;
    if (primitive(p, a.mid()) - primitive(1 - p, b.mid()) < z.mid())
      lo = p;
    else
      hi = p;
  }
  I p = (lo + hi) * .5;
  I residual = Primitive(log_interval(p), a).q - Primitive(log_interval(1 - p), b).q - z;
  I u = p - residual * I(0, .5);
  if (!(u.l > 0 && u.h < 1)) return NAN;
  for (int k = 0; k < 2; ++k) {
    I path(std::min(p.l, u.l), std::max(p.h, u.h));
    I D = expi((a - 1) * log_interval(path)) + expi((b - 1) * log_interval(1 - path));
    I refined = p - residual / D;
    if (!refined.valid()) return NAN;
    u = I(std::max(u.l, refined.l), std::min(u.h, refined.h));
    if (!u.valid()) return NAN;
  }
  return u;
}

struct Result {
  V g{};
  M H{};
  I ll;

  bool valid() const {
    if (!ll.valid()) return false;
    for (I x : g) if (!x.valid()) return false;
    for (const auto& row : H) for (I x : row) if (!x.valid()) return false;
    return true;
  }
};

// Trial quantile equation Q(p,a,b)=t+r*z, where z=(x-m0)/s0.
inline Result derivatives(const std::vector<I> &data, V theta, bool contact = false) {
  auto [t, r, a, b] = theta;
  Result s{};
  if (!(r.l > 0 && a.mag() <= 1 && b.mag() <= 1 && t.valid())) {
    s.ll = NAN;
    return s;
  }
  for (I z : data) {
    I target = t + r * z;
    bool flip = target.mid() > primitive(.5, a.mid()) - primitive(.5, b.mid());
    I left = flip ? b : a, right = flip ? a : b;
    I u = probability(flip ? 0 - target : target, left, right), v = 1 - u;
    if (!(u.l > 0 && v.l > 0)) {
      s.ll = NAN;
      return s;
    }
    I L = log_interval(u), R = log_interval(v);
    Primitive A(L, left), B(R, right);
    I X = expi((left - 1) * L), Y = expi((right - 1) * R), D = X + Y;
    I Dp = (left - 1) * X / u - (right - 1) * Y / v;
    I Dpp = (left - 1) * (left - 2) * X / sq(u) + (right - 1) * (right - 2) * Y / sq(v);
    V dQ{flip ? 1 : -1, flip ? z : 0 - z, A.first, 0 - B.first};
    V ddQ{0, 0, A.second, 0 - B.second};
    V dD{0, 0, L * X, R * Y}, ddD{0, 0, sq(L) * X, sq(R) * Y};
    V cross{0, 0, (1 + (left - 1) * L) * X / u, 0 - (1 + (right - 1) * R) * Y / v};
    if (flip) {
      std::swap(dQ[2], dQ[3]);
      std::swap(ddQ[2], ddQ[3]);
      std::swap(dD[2], dD[3]);
      std::swap(ddD[2], ddD[3]);
      std::swap(cross[2], cross[3]);
    }
    V dp, g;
    for (int i = 0; i < 4; ++i) {
      dp[i] = (0 - dQ[i]) / D;
      g[i] = (dD[i] + Dp * dp[i]) / D;
      s.g[i] = s.g[i] - g[i];
    }
    for (int i = 0; i < 4; ++i)
      for (int j = 0; j <= i; ++j) {
        I ddp =
            (0 - Dp * dp[i] * dp[j] - dD[i] * dp[j] - dD[j] * dp[i] - (i == j ? ddQ[i] : I(0))) / D;
        I dd = Dpp * dp[i] * dp[j] + cross[i] * dp[j] + cross[j] * dp[i] + Dp * ddp;
        if (i == j)
          dd = dd + ddD[i];
        s.H[i][j] = s.H[j][i] = s.H[i][j] + g[i] * g[j] - dd / D;
      }
    s.ll = s.ll - log_interval(D);
  }
  int size = data.size();
  s.g[1] = s.g[1] + size / r;
  s.H[1][1] = s.H[1][1] - size / sq(r);
  s.ll = s.ll + size * log_interval(r);
  if (contact) {
    // Minimum contributes std::log r - std::log 2 on the contact face.
    s.ll = s.ll + log_interval(r) - logtwo;
    s.g[1] = s.g[1] + inv(r);
    s.H[1][1] = s.H[1][1] - inv(sq(r));
    // Pad the two-dimensional problem with independent negative squares.
    for (int i : {0, 2}) {
      s.g[i] = 0;
      for (int j = 0; j < 4; ++j)
        s.H[i][j] = s.H[j][i] = i == j ? -1 : 0;
    }
  }
  return s;
}

}  // namespace cppunivariate::fkml::proof
