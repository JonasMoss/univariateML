// Dispersion hex word followed by decimal int64 observations per line.
#include "cmp64.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
std::uint64_t bits(double x) {
  std::uint64_t w;
  std::memcpy(&w,&x,sizeof w);
  return w;
}

using certified64::Status;

bool run(const std::string& line) {
  std::istringstream in(line);
  std::uint64_t nu;
  if (!(in >> std::hex >> nu >> std::dec)) return false;
  std::vector<std::int64_t> xs;
  while (!(in >> std::ws).eof()) {
    std::int64_t x;
    if (!(in >> x)) return false;
    xs.push_back(x);
  }
  const auto r = certified64::cmp::fit({xs.data(),xs.size()},certified64::cmp::detail::value(nu));
  if ((r.status == Status::Certified) != r.coefficients.has_value()) return false;
  if (r.status != Status::Certified && r.in_domain) return false;
  switch (r.status) {
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::OutOfRange: std::cout << "out_of_range"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
    case Status::Certified:
      std::cout << "certified " << std::hex << std::setw(16) << std::setfill('0')
                << bits((*r.coefficients)[0])
                << std::dec << ' ' << r.in_domain;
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
