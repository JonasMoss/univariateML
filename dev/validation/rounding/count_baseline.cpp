// Ordinary joint fits for #96 and #97. From the repository root with Boost on the include path:
// g++ -std=c++17 -O2 -fno-fast-math -ffp-contract=off -IunivariateML-cpp/include dev/validation/rounding/count_baseline.cpp -o /tmp/count_baseline
// Input per line: family n x1 ... xn. Output: status word1 word2 median_ns p95_ns.
// Only "ok" identifies a unique estimate. Preserve the raw words for diagnostics.
#include "cppunivariate/distributions/nbinom/mle.hpp"
#include "cppunivariate/distributions/pig/mle.hpp"

#include <algorithm>
#include <array>
#include <cfenv>
#include <chrono>
#include <cstdint>
#include <cstring>
#include <iomanip>
#include <iostream>
#include <limits>
#include <sstream>
#include <string>
#include <string_view>
#include <vector>

namespace {
using namespace cppunivariate;

struct Fit {
  std::string_view status;
  double first, second;
};

Fit pig(ispan x) {
  const auto r = pig_mle(x, 1e-10, 200);
  const char* status = "search";
  switch (r.status) {
    case PigStatus::Ok: status = r.unique ? "ok" : "zero"; break;
    case PigStatus::PoissonLimit: status = "poisson"; break;
    case PigStatus::ZeroLimit: status = "zero_limit"; break;
    case PigStatus::InvalidInput: status = "invalid"; break;
    case PigStatus::AccuracyFailure: status = "precision"; break;
    case PigStatus::SearchFailure:
      if (r.stop_detail.budget_exhausted) status = "budget";
      else if (r.stop_detail.comparison_tie) status = "tie";
      break;
  }
  return {status, r.mean, r.shape};
}

Fit nbinom(ispan x) {
  const auto r = nbinom_mle(x, 1e-10, 100);
  const char* status = "precision";
  switch (r.status) {
    case NbinomStatus::Ok: status = r.unique ? "ok" : "zero"; break;
    case NbinomStatus::Underdispersed: status = "poisson"; break;
    case NbinomStatus::ZeroLimit: status = "zero_limit"; break;
    case NbinomStatus::InvalidInput: status = "invalid"; break;
    case NbinomStatus::PrecisionFailure:
      if (r.certificate_failure == NbinomCertificateFailure::Budget) status = "budget";
      break;
  }
  return {status, r.size, r.prob};
}

std::uint64_t bits(double x) {
  static_assert(sizeof(x) == sizeof(std::uint64_t) && std::numeric_limits<double>::is_iec559);
  std::uint64_t w;
  std::memcpy(&w, &x, sizeof(w));
  return w;
}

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
