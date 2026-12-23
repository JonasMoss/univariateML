// Standalone proof of a strict interior FKML maximum. See local_fit.md.
#include "boundary.hpp"
#include <fstream>

namespace {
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

double primitive(double u, double a) { return a == 0 ? log(u) : expm1(a * log(u)) / a; }

// Numerical inversion supplies just a trial point. The residual and
// derivative bounds enclose the root for every parameter in the box.
I probability(I z, I a, I b) {
  double lo = 0, hi = 1;
  for (int k = 0; k < 75; ++k) {
    double p = (lo + hi) * .5;
    if (primitive(p, a.mid()) - primitive(1 - p, b.mid()) < z.mid())
      lo = p;
    else
      hi = p;
  }
  I p = (lo + hi) * .5;
  I residual = Primitive(ln(p), a).q - Primitive(ln(1 - p), b).q - z;
  I u = p - residual * I(0, .5);
  check(u.l > 0 && u.h < 1);
  for (int k = 0; k < 2; ++k) {
    I path(min(p.l, u.l), max(p.h, u.h));
    I D = expi((a - 1) * ln(path)) + expi((b - 1) * ln(1 - path));
    I refined = p - residual / D;
    u = I(max(u.l, refined.l), min(u.h, refined.h));
  }
  return u;
}

struct Result : Sum {
  I ll;
};

// Trial quantile equation Q(p,a,b)=t+r*z, where z=(x-m0)/s0.
Result derivatives(const vector<I> &data, V theta) {
  auto [t, r, a, b] = theta;
  check(r.l > 0 && a.mag() < 1 && b.mag() < 1);
  Result s{};
  for (I z : data) {
    I target = t + r * z;
    bool flip = target.mid() > primitive(.5, a.mid()) - primitive(.5, b.mid());
    I left = flip ? b : a, right = flip ? a : b;
    I u = probability(flip ? 0 - target : target, left, right), v = 1 - u;
    I L = ln(u), R = ln(v);
    Primitive A(L, left), B(R, right);
    I X = expi((left - 1) * L), Y = expi((right - 1) * R), D = X + Y;
    I Dp = (left - 1) * X / u - (right - 1) * Y / v;
    I Dpp = (left - 1) * (left - 2) * X / sq(u) + (right - 1) * (right - 2) * Y / sq(v);
    V dQ{flip ? 1 : -1, flip ? z : 0 - z, A.first, 0 - B.first};
    V ddQ{0, 0, A.second, 0 - B.second};
    V dD{0, 0, L * X, R * Y}, ddD{0, 0, sq(L) * X, sq(R) * Y};
    V cross{0, 0, (1 + (left - 1) * L) * X / u, 0 - (1 + (right - 1) * R) * Y / v};
    if (flip)
      for (V *row : {&dQ, &ddQ, &dD, &ddD, &cross})
        swap((*row)[2], (*row)[3]);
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
  return s;
}

M precondition(M h) {
  double w[4][8]{};
  for (int i = 0; i < 4; ++i) {
    for (int j = 0; j < 4; ++j)
      w[i][j] = h[i][j].mid();
    w[i][4 + i] = 1;
  }
  for (int i = 0; i < 4; ++i) {
    double d = w[i][i];
    check(d < 0);
    for (double &v : w[i])
      v /= d;
    for (int j = 0; j < 4; ++j)
      if (i != j) {
        double f = w[j][i];
        for (int k = 0; k < 8; ++k)
          w[j][k] -= f * w[i][k];
      }
  }
  M c;
  for (int i = 0; i < 4; ++i)
    for (int j = 0; j < 4; ++j)
      c[i][j] = w[i][4 + j];
  return c;
}

V multiply(M c, V x) {
  V y{};
  for (int i = 0; i < 4; ++i)
    for (int j = 0; j < 4; ++j)
      y[i] = y[i] + c[i][j] * x[j];
  return y;
}

V certify(const vector<I> &data, V p) {
  for (int it = 0; it < 7; ++it) {
    auto s = derivatives(data, p);
    auto step = multiply(precondition(s.H), s.g);
    double change = 0;
    for (int i = 0; i < 4; ++i) {
      change = max(change, abs(step[i].mid()));
      p[i] = p[i].l - step[i].mid();
    }
    if (change < 1e-13)
      break;
  }
  auto center = derivatives(data, p);
  M c = precondition(center.H);
  auto step = multiply(c, center.g);
  V box;
  for (int i = 0; i < 4; ++i)
    box[i] = p[i] + sym(1e-8);
  auto H = derivatives(data, box).H;
  // Strict concavity by interval Schur complements.
  M h = H;
  for (int i = 0; i < 4; ++i) {
    check(h[i][i].h < 0);
    for (int j = i + 1; j < 4; ++j)
      for (int k = i + 1; k < 4; ++k)
        h[j][k] = h[j][k] + h[j][i] * h[i][k] / (0 - h[i][i]);
  }
  M residual{};
  for (int i = 0; i < 4; ++i)
    for (int j = 0; j < 4; ++j) {
      residual[i][j] = i == j;
      for (int k = 0; k < 4; ++k)
        residual[i][j] = residual[i][j] - c[i][k] * H[k][j];
    }
  // The interval image encloses theta - C score(theta). A strict
  // self-map with row norm below one has a unique score zero.
  for (int it = 0; it < 4; ++it) {
    V next;
    for (int i = 0; i < 4; ++i) {
      I y = p[i] - step[i], norm;
      for (int j = 0; j < 4; ++j) {
        y = y + residual[i][j] * (box[j] - p[j]);
        norm = norm + residual[i][j].mag();
      }
      if (!it)
        check(norm.h < 1 && y.l > box[i].l && y.h < box[i].h);
      next[i] = I(max(y.l, box[i].l), min(y.h, box[i].h));
    }
    box = next;
  }
  return box;
}
} // namespace

// Native binary64 handoff from the standalone R interface.
int main(int argc, char **argv) try {
  check(argc == 3 && numeric_limits<double>::is_iec559 && numeric_limits<double>::digits == 53 &&
        fegetround() == FE_TONEAREST);
#ifdef __FAST_MATH__
  check(false);
#endif
  precise = true;
  ifstream in(argv[1], ios::binary);
  auto read_value = [&]() {
    double x;
    check(bool(in.read(reinterpret_cast<char *>(&x), sizeof x)) && isfinite(x));
    return x;
  };
  double count = read_value(), tol = read_value(), m = read_value(), s = read_value(),
         a = read_value(), b = read_value();
  double limit = read_value();
  check(limit >= 0 && limit <= numeric_limits<int>::max() && limit == floor(limit));
  check(count >= 3 && count <= 10000 && count == floor(count) && tol > 0 && tol < 1 && s > 0);
  vector<I> data;
  vector<double> raw;
  for (int i = 0; i < count; ++i) {
    raw.push_back(read_value());
    data.push_back((I(raw.back()) - m) / s);
  }
  auto box = certify(data, {0, 1, a, b});
  I scale = I(s) / box[1];
  V bounds = {m - box[0] * scale, scale, box[2], box[3]};
  V value;
  for (int i = 0; i < 4; ++i) {
    value[i] = bounds[i].mid();
    double floor_value = i < 2 ? scale.l : 1;
    check((bounds[i] - value[i]).mag() <=
          (I(tol) * max({floor_value, bounds[i].l, -bounds[i].h})).l);
  }
  I r = I(s) / value[1], t = (m - value[0]) / value[1];
  auto result = derivatives(data, {t, r, value[2], value[3]});
  I ll = result.ll - count * log_positive(s);
  ofstream out(argv[2], ios::binary);
  for (I v : bounds)
    for (double d : {v.l, v.h})
      out.write(reinterpret_cast<char *>(&d), sizeof d);
  for (I v : value)
    out.write(reinterpret_cast<char *>(&v.l), sizeof v.l);
  for (double d : {ll.l, ll.h})
    out.write(reinterpret_cast<char *>(&d), sizeof d);
  BoundarySearch search;
  double interior = 0;
  try {
    interior = search.run(raw, ll, int(limit));
  } catch (const runtime_error &) {
  }
  double used = limit - max(0, search.remaining);
  for (double d : {interior, used})
    out.write(reinterpret_cast<char *>(&d), sizeof d);
  check(bool(out));
  return 0;
} catch (const exception &) {
  return 1;
}
