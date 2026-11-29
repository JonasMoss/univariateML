// Selection of near-degenerate two-valued samples (validation only): a^nlow, (a+h)^(n-nlow)
// with d = nlow h / n in (0.5, 0.57). For sizes m..m+400 computes in __float128 the smallest
// |f| relative to its terms and, when there are two local maxima, the relative height gap.
// Output: name distinct v1 c1 v2 c2 minrel gaprel (gaprel = 1 if unimodal).
#include <quadmath.h>
#include <cstdio>
typedef __float128 Q;
int main() {
  for (int a = 0; a <= 1; ++a)
  for (int h = 20; h <= 600; ++h)
  for (int nlow = 1; nlow <= 3; ++nlow)
  for (long long n = nlow + 1; n <= 4LL * nlow * h; ++n) {
    const double d = double(nlow) * h / n;
    if (d <= 0.5 || d >= 0.57) continue;
    const long long b = a + h, S = nlow * a + (n - nlow) * b;
    const Q mu = (Q)S / n;
    auto f = [&](Q w, Q& sc) {
      auto l2 = [](Q D) { if (fabsq(D) < 1e-3Q) { Q s = 0, p = D*D; for (int j = 2; j < 40; ++j) { s += p/j; p *= D; } return s; }
                          return -log1pq(-D) - D; };
      Q J = (nlow * l2((a - mu)/(w - mu)) + (n - nlow) * l2((b - mu)/(w - mu))) / n;
      auto gap = [](Q A) { return 1 - A*log1pq(1/A); };
      Q x = gap(w - mu - 1), y = gap(w - 1); sc = J + x + y; return J - (x - y);
    };
    Q minrel = 1e30Q, hcur = 0, hloc[4]; int nloc = 0; int prev = 0;
    for (long long N = b; N <= b + 400; ++N) {
      Q sc; Q v = f((Q)(N + 1), sc); Q r = fabsq(v)/sc; if (r < minrel) minrel = r;
      int s = v > 0 ? 1 : -1;
      if ((N == b && s < 0) || (prev > 0 && s < 0)) { if (nloc < 4) hloc[nloc++] = hcur; }
      prev = s; hcur += v;   // hcur = [l(N+1) - l(b)]/n
    }
    Q gaprel = 1;
    if (nloc == 2) gaprel = fabsq(hloc[1] - hloc[0]) / (fabsq(hloc[0]) + fabsq(hloc[1]) + 1e-30Q);
    if (minrel < 1e-7Q || gaprel < 1e-4Q)
      printf("a%d_h%d_l%d_n%lld 2 %d %d %lld %lld %.3e %.3e\n", a, h, nlow, n, a, nlow, b, n - nlow,
             (double)minrel, (double)gaprel);
  }
}
