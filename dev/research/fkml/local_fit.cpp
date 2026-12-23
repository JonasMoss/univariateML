// Strict local and global FKML proofs. See local_fit.md and peaks.md.
#include "peaks.hpp"
#include <fstream>

namespace {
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
  double unique = 0, depth = 0, maximum = ll.h;
  if (interior && search.remaining > 0) {
    Peaks tree(search);
    try {
      tree.run(bounds, raw);
      // On the concave neighborhood a tangent bounds the remaining gain.
      V representative{t, r, value[2], value[3]};
      I bound = ll;
      for (int i = 0; i < 4; ++i)
        bound = bound + result.g[i] * (box[i] - representative[i]);
      maximum = max(ll.h, bound.h);
      unique = 1;
    } catch (const runtime_error &) {
      // No promotion on any unresolved box or arithmetic failure.
    }
    depth = tree.depth;
  }
  double extra = limit - used - max(0, search.remaining);
  for (double d : {interior, used, unique, extra, depth, maximum})
    out.write(reinterpret_cast<char *>(&d), sizeof d);
  check(bool(out));
  return 0;
} catch (const exception &) {
  return 1;
}
