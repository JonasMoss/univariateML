// Decimal int64 observations per line. Empty lines request an empty fit.
#include "dweibull64.hpp"
#include <cstring>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
using certified64::Status;

bool run(const std::string& line) {
  std::istringstream in(line);
  std::vector<std::int64_t> xs;
  while (!(in >> std::ws).eof()) {
    std::int64_t x;
    if (!(in >> x)) return false;
    xs.push_back(x);
  }
  const auto r = certified64::dweibull::fit({xs.data(),xs.size()});
  if ((r.status == Status::Certified) != r.coefficients.has_value()) return false;
  if (r.status != Status::Certified && r.in_domain) return false;
  switch (r.status) {
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::Unattained: std::cout << "unattained"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
    case Status::Certified:
      std::cout << "certified" << std::hex << std::setfill('0');
      for (double value : *r.coefficients) {
        std::uint64_t word;
        std::memcpy(&word, &value, sizeof word);
        std::cout << ' ' << std::setw(16) << word;
      }
      std::cout << std::dec << ' ' << r.in_domain;
      break;
    default: return false;
  }
  std::cout << '\n';
  return true;
}
}  // namespace

int main() {
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
