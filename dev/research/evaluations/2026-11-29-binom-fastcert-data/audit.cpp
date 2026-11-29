// Bound audit (validation only): prints every floating-point quantity of the
// Taylor certificate with its claimed error bound, for comparison with
// 60-digit values in audit.py. Input lines: name distinct v1 c1 ...
#include "cppunivariate/distributions/binom/mle.hpp"
#include <cstdio>
#include <iostream>
#include <vector>
using cppunivariate::ExtendedReal;
namespace bd = cppunivariate::binom_detail;
static void pr(const char* tag, long double a) { std::printf(" %s %.21Lg", tag, a); }
int main() {
  std::string name; int k;
  while (std::cin >> name >> k) {
    std::vector<int> values(k), counts(k);
    std::uint64_t n = 0, sum = 0;
    for (int i = 0; i < k; ++i) { std::cin >> values[i] >> counts[i]; n += counts[i]; sum += std::uint64_t(values[i]) * counts[i]; }
    const bd::IncrementData d{{values.data(), values.size()}, {counts.data(), counts.size()}, ExtendedReal(n), ExtendedReal(sum)};
    const std::uint64_t m = values.back();
    const bool mean_top = sum + n > n * m;
    const ExtendedReal top = mean_top ? (d.sum + d.n) / d.n * (1 + 4 * bd::scan_eps) : ExtendedReal(m);
    const std::uint64_t far_start = 3 * (m + 1) + 1;
    std::printf("S %s\n", name.c_str());
    for (std::uint64_t a = m + 1; a < far_start;) {
      std::uint64_t b = 2 * a - m;
      if (mean_top) { const ExtendedReal reach = std::floor(2 * ExtendedReal(a) - top - 0x1p-20);
        b = reach >= ExtendedReal(a + 1) ? static_cast<std::uint64_t>(reach) : a + 1; }
      b = std::min(b, far_start);
      for (ExtendedReal w : {ExtendedReal(a), ExtendedReal(a) + ExtendedReal(0.5)}) {
        const auto p = bd::point_increment(d, w);
        std::printf("P"); pr("w", w); pr("v", p.value); pr("e", p.error); std::printf("\n");
      }
      if (b - a > bd::point_run) {
        const auto M = bd::near_model(d, ExtendedReal(a), ExtendedReal(b), mean_top, top);
        std::printf("N %llu %llu %d", (unsigned long long)a, (unsigned long long)b, M.degree);
        pr("r0", M.r0); pr("r1", M.r1);
        for (int j = 0; j <= M.degree; ++j) { pr("c", M.c[j]); pr("e", M.e[j]); }
        std::printf("\n");
      }
      a = b;
    }
    const auto F = bd::far_model(d, n, sum, m);
    std::printf("F %d", F.degree); pr("s", F.scale); pr("t0", F.t0); pr("t1", F.t1);
    for (int j = 0; j <= F.degree; ++j) { pr("c", F.c[j]); pr("e", F.e[j]); }
    std::printf("\n");
    for (std::uint64_t w = far_start; w < 4000000000000ULL; w = w * 3 + 7) {
      const ExtendedReal x = F.scale / ExtendedReal(w);
      const auto box = bd::far_enclosure(F, x * (1 - 4 * bd::scan_eps), x * (1 + 4 * bd::scan_eps));
      std::printf("Q %llu", (unsigned long long)w); pr("v", box.value.value); pr("e", box.value.error); std::printf("\n");
    }
  }
}
