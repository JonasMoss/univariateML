// Internal worker. The Python driver proves the input rectangle first.
#include "stationary.hpp"
#include <iomanip>

// Proposals have no proof obligations. Use only the active coordinates.
V propose() {
  V p = asymmetric ? V{0, .01, 1, 2} : V{.01, .01, 2, 2};
  build(min(n, 8192));
  for (int it = 0; it < 12; ++it) {
    auto s = evaluate(p);
    V d{};
    double a[4][5]{};
    for (int i = 0; i < 4; ++i) {
      if (asymmetric && i % 2 == 0) {
        a[i][i] = 1;
        continue;
      }
      for (int j = 0; j < 4; ++j)
        a[i][j] = s.H[i][j].mid();
      a[i][4] = -s.g[i].mid();
    }
    for (int i = 0; i < 4; ++i) {
      check(abs(a[i][i]) > 1e-12);
      for (int j = 0; j < 4; ++j)
        if (i != j) {
          double f = a[j][i] / a[i][i];
          for (int k = i; k <= 4; ++k)
            a[j][k] -= f * a[i][k];
        }
    }
    double step = 1, norm = 0;
    for (int i = 0; i < 4; ++i) {
      d[i] = a[i][4] / a[i][i];
      if (d[i].l < 0)
        step = min(step, -.5 * (p[i].l - (i >= 2)) / d[i].l);
      norm = max(norm, d[i].mag());
    }
    for (int i = 0; i < 4; ++i)
      p[i] = p[i].l + step * d[i].l;
    if (norm < 1e-9)
      break;
  }
  return p;
}

// Strict negative definiteness by interval Schur complements.
void curvature(M h) {
  for (int i = 0; i < 4; ++i) {
    if (asymmetric && i % 2 == 0)
      continue;
    check(h[i][i].h < 0);
    for (int j = i + 1; j < 4; ++j)
      for (int k = i + 1; k < 4; ++k)
        h[j][k] = h[j][k] + h[j][i] * h[i][k] / (0 - h[i][i]);
  }
}

const char *stage = "input";
int main() try {
  check(numeric_limits<double>::is_iec559 && numeric_limits<double>::digits == 53 &&
        fegetround() == FE_TONEAREST);
#ifdef __FAST_MATH__
  check(false);
#endif
  check(bool(cin >> n >> asymmetric >> budget) && n >= 1000 && n <= 10000000 && budget > 0);
  V box;
  for (auto &b : box) {
    double l, h;
    check(bool(cin >> l >> h));
    b = I(l, h);
  }
  for (int i = 0; i < 2; ++i) {
    bool contact = asymmetric && i == 0;
    check(box[i].l >= 0 && box[i].h <= (contact ? .00073 : .05));
    check(box[i + 2].l >= (contact ? 1 : 1.85) && box[i + 2].h <= (contact ? 1.1 : 2.2));
    if (!contact)
      box[i] = I(max(box[i].l, dn(.16 / n)), box[i].h);
  }
  vector<double> x(n);
  for (int i = 0; i < n; ++i)
    check(bool(cin >> x[i]) && isfinite(x[i]) && (!i || x[i] > x[i - 1]));
  I width = I(x.back()) - x.front();
  for (int i = 0; i < n; ++i) {
    ticks[0].push_back((I(x[i]) - x.front()) / width);
    ticks[1].push_back((I(x.back()) - x[n - 1 - i]) / width);
  }
  stage = "proposal";
  local_box = propose();
  for (int i = 0; i < 4; ++i) {
    if (asymmetric && i % 2 == 0)
      continue;
    local_box[i] = local_box[i] + sym(i < 2 ? .00002 : .0001);
    check(local_box[i].l > (i >= 2));
  }
  stage = "curvature";
  build(n);
  precise = true;
  check(Params(local_box).C.l > 0);
  V root = local_box;
  for (int i = 0; i < 5; ++i) {
    auto s = evaluate(root);
    if (!i)
      curvature(s.H);
    check(contract(root, s, asymmetric));
  }
  stage = "exclusion";
  precise = false;
  if (asymmetric) {
    solve({0, box[1], 1, box[3]}, 0, true);
    check(inside > 0);
  }
  solve(box, 0);
  check(inside > 0);
  Params z(root);
  I scale = width / z.C;
  V result{x.front() + (z.A - z.l) * scale, scale, asymmetric ? I(1) : z.a, z.b};
  cout << "unique " << calls << setprecision(17);
  for (auto t : result)
    cout << " " << t.l << " " << t.h;
  cout << "\n";
} catch (const exception &) {
  cout << (calls > budget ? "budget" : stage) << " " << min(calls, budget) << "\n";
}
