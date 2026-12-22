// Transport hexadecimal binary64 inputs and raw output words to Python.
#include "fit64.hpp"
#include <cinttypes>
#include <cstdio>
#include <vector>

template<std::size_t N>
void report(const certified64::Result<N>& r) {
  std::printf("%d", int(r.status));
  if (r.coefficients) {
    std::printf(" %d", int(r.in_domain));
    for (double v : *r.coefficients) std::printf(" %016" PRIx64, certified64::exact::bits(v));
  }
  std::puts("");
}

int main() {
  int mode;
  std::size_t n;
  double center, nu;
  while (std::scanf("%d %zu %la %la", &mode, &n, &center, &nu) == 4) {
    std::vector<double> data(n);
    for (auto& v : data) if (std::scanf("%la", &v) != 1) return 1;
    const cppunivariate::span x{data.data(), n};
    if (mode == 4) report(certified64::fatigue(x, center));
    else if (mode == 3) report(certified64::half_student(x, nu));
    else report(certified64::student_scale(x, center, nu,
      mode == 2 ? certified64::StudentLaw::Half :
      mode == 1 ? certified64::StudentLaw::Standardized : certified64::StudentLaw::Ordinary));
  }
}
