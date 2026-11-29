// Independent exhaustive reference for the joint binomial size fit (validation only).
// For each case, computes the sign of the per-observation increment
// f(w) = [l(w) - l(w-1)]/n in __float128 from the exact elementary formula
// l(N) = sum_i log C(N, x_i) + S log(S/(nN)) + (nN - S) log(1 - S/(nN)),
// written as the Jensen-gap difference of the report (section 1), for every
// integer N from m up to the signed-tail cutoff T = m + ceil(2 P2/g) + 2, beyond
// which the increment is negative (theory report, section 1). Heights of the
// local maxima are compared by summing increments. Reports the argmax and the
// smallest |f| relative to its terms, so that unresolved signs are visible.
// Input lines: name distinct v1 c1 ... ; output: name argmax min_margin T.
#include <quadmath.h>
#include <cstdio>
#include <cstdint>
#include <iostream>
#include <string>
#include <vector>
typedef __float128 Q;
int main() {
  std::string name; int k;
  while (std::cin >> name >> k) {
    std::vector<long long> v(k), c(k);
    long long n = 0, S = 0, m = 0;
    for (int i = 0; i < k; ++i) { std::cin >> v[i] >> c[i]; n += c[i]; S += v[i]*c[i]; if (v[i] > m) m = v[i]; }
    Q mu = (Q)S / n, Qs = 0;
    for (int i = 0; i < k; ++i) Qs += (Q)c[i]*v[i]*v[i];
    Q g = mu - (Qs/n - mu*mu);
    // P2 = sum_j Pr(X>j) j^2 = E[(X-1)X(2X-1)/6]
    Q P2 = 0; for (int i = 0; i < k; ++i) { Q x = v[i]; P2 += c[i]*(x-1)*x*(2*x-1)/6; } P2 /= n;
    double Tq = (double)(m + 2*P2/g) + 2;
    if (Tq > 4e8) { printf("%s skip T=%.3g\n", name.c_str(), Tq); continue; }
    long long T = (long long)Tq;
    auto f = [&](Q w, Q& scale) {
      Q J = 0, Ja = 0;
      for (int i = 0; i < k; ++i) {
        Q D = (v[i] - mu) / (w - mu);
        Q t = (fabsq(D) < 1e-3Q) ? ([&]{ Q s = 0, p = D*D; for (int j = 2; j < 40; ++j) { s += p / j; p *= D; } return s; })()
                                 : -log1pq(-D) - D;
        J += c[i]*t; Ja += c[i]*fabsq(t);
      }
      J /= n;
      auto gap = [](Q A) { return 1 - A*log1pq(1/A); };
      Q a = gap(w - mu - 1), b = gap(w - 1);
      scale = fabsq(J) + fabsq(a) + fabsq(b);
      return J - (a - b);
    };
    long long best = m; Q h = 0, bh = 0, minrel = 1e30Q;
    int prev = 0;
    for (long long N = m; N <= T; ++N) {
      Q sc; Q d = f((Q)(N + 1), sc);      // d = Delta(N)/n
      Q rel = fabsq(d) / sc; if (rel < minrel) minrel = rel;
      int s = d > 0 ? 1 : (d < 0 ? -1 : 0);
      (void)prev; prev = s;
      h += d;                              // h = [l(N+1) - l(m)]/n
      if (h > bh) { bh = h; best = N + 1; }
    }
    printf("%s %lld %.3e %lld\n", name.c_str(), best, (double)minrel, T);
  }
}
