#include "inverse64.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>
#include <vector>

namespace {
using certified64::Status;
using namespace certified64::inverse;

template<std::size_t N>
bool emit(const certified64::Result<N>& result) {
  if ((result.status == Status::Certified) != result.coefficients.has_value()) return false;
  switch (result.status) {
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::Unbounded: std::cout << "unbounded"; break;
    case Status::OutOfRange: std::cout << "out_of_range"; break;
    case Status::Certified: std::cout << "certified"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
    default: return false;
  }
  std::cout << ' ' << result.in_domain;
  if (result.coefficients)
    for (double x : *result.coefficients)
      std::cout << ' ' << std::hex << std::setfill('0') << std::setw(16)
                << certified64::exact::bits(x);
  std::cout << '\n';
  return true;
}

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string key;
  std::uint64_t w;
  if (!(in >> key >> std::hex >> w)) return false;
  const double held = detail::value(w);
  std::vector<double> x;
  while (!(in >> std::ws).eof()) {
    if (!(in >> w)) return false;
    x.push_back(detail::value(w));
  }
  const cppunivariate::span xs{x.data(),x.size()};
  if (key == "invexp") return emit(invexp(xs));
  if (key == "joint") return emit(invgauss(xs));
  if (key == "mean") return emit(invgauss(xs,Hold::Mean,held));
  if (key == "shape") return emit(invgauss(xs,Hold::Shape,held));
  return false;
}
}  // namespace

int main() {
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
