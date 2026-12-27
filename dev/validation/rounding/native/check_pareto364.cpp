// One line per fit. Mode, minimum, held value (zero for joint), observations.
// Binary64 inputs and certified coefficients are hexadecimal words.
#include "pareto364.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
namespace p = certified64::pareto3;
using certified64::Status;

template<std::size_t N>
bool emit(const certified64::Result<N>& r) {
  if ((r.status == Status::Certified) != r.coefficients.has_value()) return false;
  if (r.status != Status::Certified && r.in_domain) return false;
  switch (r.status) {
    case Status::Certified: std::cout << "certified"; break;
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::Unbounded: std::cout << "unbounded"; break;
    case Status::OutOfRange: std::cout << "out_of_range"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
    default: return false;
  }
  if (r.coefficients) {
    for (double x : *r.coefficients) {
      std::uint64_t word;
      std::memcpy(&word,&x,sizeof x);
      std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0') << word;
    }
  }
  std::cout << std::dec << ' ' << r.in_domain << '\n';
  return true;
}

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string mode;
  std::uint64_t m, h;
  if (!(in >> mode >> std::hex >> m >> h)) return false;
  std::vector<double> xs;
  while (!(in >> std::ws).eof()) {
    std::uint64_t w;
    if (!(in >> w)) return false;
    xs.push_back(p::detail::value(w));
  }
  const cppunivariate::span data{xs.data(),xs.size()};
  const double mu = p::detail::value(m);
  if (mode == "joint") return emit(p::fit(data,mu));
  if (mode != "shape" && mode != "scale") return false;
  const auto held = mode == "shape" ? p::Hold::Shape : p::Hold::Scale;
  return emit(p::fit(data,mu,held,p::detail::value(h)));
}
}  // namespace

int main() {
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
