// Decimal signed int64 counts per line, with a blank line for an empty sample.
#include "dgamma64.hpp"
#include <cstring>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

int main() {
  typedef certified64::Status Status;
  std::string line;
  while (std::getline(std::cin, line)) {
    std::istringstream in(line);
    std::vector<std::int64_t> xs;
    while (!(in >> std::ws).eof()) {
      std::int64_t x;
      if (!(in >> x)) return 1;
      xs.push_back(x);
    }
    const auto fit = certified64::dgamma::fit(xs);
    if ((fit.status == Status::Certified) != fit.coefficients.has_value()) return 1;
    if (!fit.coefficients && fit.in_domain) return 1;
    switch (fit.status) {
      case Status::Invalid: std::cout << "invalid_input"; break;
      case Status::Unattained: std::cout << "unattained"; break;
      case Status::Unresolved: std::cout << "inconclusive"; break;
      case Status::Certified:
        std::cout << "certified";
        for (double x : *fit.coefficients) {
          std::uint64_t word;
          static_assert(sizeof(x) == sizeof(word));
          std::memcpy(&word, &x, sizeof(word));
          std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0') << word;
        }
        std::cout << std::dec << ' ' << fit.in_domain;
        break;
      default: return 1;
    }
    std::cout << '\n';
  }
}
