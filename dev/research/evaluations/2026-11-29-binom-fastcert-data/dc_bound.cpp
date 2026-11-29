// Lower bound for certificates in the monotone difference-of-convex oracle model
// (report section 4, validation only). For a sample and its certified maximizer M,
// counts the sizes N > m that every such certificate must evaluate:
//   D(M) - D(N) < [G(N-1) - G(N)] + [L(N) - L(N+1)],
// with D = G - L the Poisson-normalized profile (scan report), in __float128.
// Input lines: name distinct v1 c1 ... M ; output: name M forced last_forced.
#include <quadmath.h>
#include <cstdio>
#include <iostream>
#include <string>
#include <vector>
typedef __float128 Q;
int main() {
  std::string name; int k;
  while (std::cin >> name >> k) {
    std::vector<long long> v(k), c(k); long long n = 0, S = 0, m = 0, M;
    for (int i = 0; i < k; ++i) { std::cin >> v[i] >> c[i]; n += c[i]; S += v[i]*c[i]; if (v[i] > m) m = v[i]; }
    std::cin >> M;
    const Q mu = (Q)S / n;
    auto G = [&](Q N) { Q t = mu / N; return n * N * (t + (1 - t) * log1pq(-t)); };
    auto L = [&](Q N) { Q s = 0; for (int i = 0; i < k; ++i)
        s += c[i] * (v[i] * logq(N) - (lgammaq(N + 1) - lgammaq(N - v[i] + 1))); return s; };
    const Q Dstar = G((Q)M) - L((Q)M);
    long long forced = 0, last = 0, quiet = 0;
    Q Gp = G((Q)m), Gc = G((Q)(m + 1)), Lc = L((Q)(m + 1));
    for (long long N = m + 1; quiet < 4 * (N - m) + 1000 && N < 50 * (M + 10); ++N) {
      const Q Gn = G((Q)(N + 1)), Ln = L((Q)(N + 1));
      if (Dstar - (Gc - Lc) < (Gp - Gc) + (Lc - Ln)) { ++forced; last = N; quiet = 0; } else ++quiet;
      Gp = Gc; Gc = Gn; Lc = Ln;
    }
    printf("%s %lld %lld %lld\n", name.c_str(), M, forced, last);
  }
}
