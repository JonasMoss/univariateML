// Ordinary joint fits for #96 and #97. From the repository root with Boost on the include path:
// g++ -std=c++17 -O2 -fno-fast-math -ffp-contract=off -IunivariateML-cpp/include dev/validation/rounding/count_baseline.cpp -o /tmp/count_baseline
// Input per line: family n x1 ... xn. Output: status word1 word2 median_ns p95_ns.
// Only "ok" identifies a unique estimate. Preserve the raw words for diagnostics.
#include "count_ordinary.hpp"

namespace {
using namespace count_ordinary;

bool measure(const std::string& line) {
  std::istringstream in(line);
  std::string family;
  int n;
  if (!(in >> family >> n) || (family != "pig" && family != "nbinom") || n <= 0)
    return false;
  std::vector<int> counts;
  for (int i = 0, k; i < n; ++i) {
    if (!(in >> k) || k < 0) return false;
    counts.push_back(k);
  }
  in >> std::ws;
  if (!in.eof()) return false;

  const ispan x{counts.data(), counts.size()};
  // Reload the call target every time to prevent loop-invariant hoisting.
  Fit (*volatile run)(ispan) = family == "pig" ? pig : nbinom;
  const Fit warm = run(x);
  using namespace std::chrono;
  std::array<std::int64_t, 21> ns;
  for (auto& sample : ns) {
    const auto start = steady_clock::now();
    const Fit fit = run(x);
    const auto stop = steady_clock::now();
    sample = duration_cast<nanoseconds>(stop - start).count();
    if (fit.status != warm.status || bits(fit.first) != bits(warm.first) ||
        bits(fit.second) != bits(warm.second)) return false;
  }
  std::sort(ns.begin(), ns.end());
  // Nearest ranks 11 and 20 out of 21.
  std::cout << warm.status << std::hex << std::setfill('0')
            << ' ' << std::setw(16) << bits(warm.first)
            << ' ' << std::setw(16) << bits(warm.second)
            << std::dec << ' ' << ns[10] << ' ' << ns[19] << '\n';
  return true;
}
}  // namespace

int main() {
  if (std::fegetround() != FE_TONEAREST) return 1;
  std::string line;
  while (std::getline(std::cin, line)) {
    if (!measure(line)) {
      std::cerr << "Malformed count sample or inconsistent native fit\n";
      return 1;
    }
  }
  return !std::cin.eof() || !std::cout;
}
