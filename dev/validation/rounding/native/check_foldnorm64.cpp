// Held coefficient name, held word, observation words.
#include "foldnorm64.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

int main() {
  using namespace certified64;
  std::string line;
  while (std::getline(std::cin, line)) {
    std::istringstream in(line);
    std::string name;
    std::uint64_t w;
    if (!(in >> name >> std::hex >> w) || (name != "mu" && name != "sigma")) return 1;
    const double fixed = foldnorm::detail::value(w);
    std::vector<double> xs;
    while (!(in >> std::ws).eof()) {
      if (!(in >> w)) return 1;
      xs.push_back(foldnorm::detail::value(w));
    }
    const auto held = name == "mu" ? foldnorm::Held::Mu : foldnorm::Held::Sigma;
    const auto r = foldnorm::fit(xs, held, fixed);
    if (r.coefficients.has_value() != (r.status == Status::Certified)) return 1;
    switch (r.status) {
      case Status::Certified:
        std::memcpy(&w, &r.coefficients->front(), sizeof w);
        std::cout << "certified " << r.in_domain << ' ' << std::hex
                  << std::setw(16) << std::setfill('0') << w << '\n';
        break;
      case Status::Invalid: std::cout << "invalid\n"; break;
      case Status::Unbounded: std::cout << "unbounded\n"; break;
      case Status::OutOfRange: std::cout << "overflow\n"; break;
      case Status::Unresolved: std::cout << "deferred\n"; break;
      default: return 1;
    }
  }
}
