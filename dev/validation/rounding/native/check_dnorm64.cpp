// One request per line with decimal signed 64-bit cell indices.
#include "dnorm64.hpp"
#include <cstring>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
bool run(const std::string& line) {
  std::istringstream in(line);
  std::vector<std::int64_t> xs;
  while (!(in >> std::ws).eof()) {
    std::int64_t x;
    if (!(in >> x)) return false;
    xs.push_back(x);
  }
  const auto result = certified64::dnorm::fit({xs.data(), xs.size()});
  const bool fitted = result.status == certified64::Status::Certified;
  if (fitted != result.coefficients.has_value() || fitted != result.in_domain) return false;
  switch (result.status) {
    case certified64::Status::Invalid: std::cout << "invalid_input"; break;
    case certified64::Status::Unattained: std::cout << "unattained"; break;
    case certified64::Status::Unresolved: std::cout << "inconclusive"; break;
    case certified64::Status::Certified:
      std::cout << "certified";
      for (double v : *result.coefficients) {
        std::uint64_t word;
        static_assert(sizeof v == sizeof word);
        std::memcpy(&word, &v, sizeof word);
        std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0') << word;
      }
      break;
    default: return false;
  }
  std::cout << '\n';
  return true;
}
}  // namespace

int main() {
  std::string line;
  while (std::getline(std::cin, line)) if (!run(line)) return 1;
}
