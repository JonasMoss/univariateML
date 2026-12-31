// Decimal int64 observations per line. Empty lines request an empty fit.
#include "lgser64.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
using certified64::Status;

void emit(const certified64::lgser::Probe& p) {
  std::cout << ' ' << p.bits << ' ' << p.log.lo << ' ' << p.log.hi;
}

bool run(const std::string& line) {
  std::istringstream in(line);
  std::vector<std::int64_t> xs;
  while (!(in >> std::ws).eof()) {
    std::int64_t x;
    if (!(in >> x)) return false;
    xs.push_back(x);
  }
  auto fit = certified64::lgser::fit({xs.data(),xs.size()});
  const auto& r = fit.theta;
  if ((r.status == Status::Certified) != r.coefficients.has_value()) return false;
  if (r.status != Status::Certified && r.in_domain) return false;
  switch (r.status) {
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::Unattained: std::cout << "unattained"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
    case Status::Certified:
      std::cout << "certified " << std::hex << std::setw(16) << std::setfill('0')
                << certified64::exact::bits((*r.coefficients)[0])
                << std::dec << ' ' << r.in_domain;
      emit(fit.lower);
      emit(fit.upper);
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
