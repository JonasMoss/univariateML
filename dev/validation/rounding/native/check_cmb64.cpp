// Each line contains decimal size, dispersion word in hex, then decimal counts.
#include "cmb64.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
using certified64::Status;

bool run(const std::string& line) {
  std::istringstream in(line);
  std::int64_t n;
  std::uint64_t nu;
  if (!(in >> n >> std::hex >> nu >> std::dec)) return false;
  std::vector<std::int64_t> xs;
  while (!(in >> std::ws).eof()) {
    std::int64_t x;
    if (!(in >> x)) return false;
    xs.push_back(x);
  }
  const auto r = certified64::cmb::fit({xs.data(),xs.size()},n,certified64::cmb::detail::value(nu));
  if ((r.status == Status::Certified) != r.coefficients.has_value()) return false;
  if ((r.status == Status::Certified) != r.in_domain) return false;
  switch (r.status) {
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::Multiple: std::cout << "multiple"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
    case Status::Certified: {
      std::uint64_t w;
      std::memcpy(&w,&r.coefficients->front(),sizeof w);
      std::cout << "certified " << std::hex << std::setw(16) << std::setfill('0')
                << w << std::dec;
      break;
    }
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
