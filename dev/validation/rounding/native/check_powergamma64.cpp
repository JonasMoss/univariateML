// Input: family, joint or shape1, power and held shape1 hex words, sample words.
// Output: status, shape1, shape2 and scale words, domain flag, shape bracket, grid bits.
#include "powergamma64.hpp"
#include <cassert>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
namespace g = certified64::powergamma;
using certified64::Status;
using certified64::exact::Word;
using certified64::kumar::detail::value;

void self_test() {
  std::vector<double> xs(4097,2.);
  xs.back() = 3.;
  const cppunivariate::span x{xs.data(),xs.size()};
  assert(g::fit(x,g::Family::Transformed,1.).result.status == Status::Unresolved);
  xs.front() = 0.;
  assert(g::fit(x,g::Family::Transformed,1.).result.status == Status::Invalid);
}

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string name, mode;
  Word power, fixed;
  if (!(in >> name >> mode >> std::hex >> power >> fixed)) return false;
  g::Hold hold;
  if (mode == "joint") hold = g::Hold::Power;
  else if (mode == "shape1") hold = g::Hold::BothShapes;
  else return false;
  g::Family family;
  if (name == "trgamma") family = g::Family::Transformed;
  else if (name == "invtrgamma") family = g::Family::Inverse;
  else return false;
  std::vector<double> xs;
  while (!(in >> std::ws).eof()) {
    Word x;
    if (!(in >> x)) return false;
    xs.push_back(value(x));
  }
  const auto result = g::fit({xs.data(),xs.size()}, family, value(power), hold, value(fixed));
  const auto& r = result.result;
  if ((r.status == Status::Certified) != r.coefficients.has_value()) return false;
  switch (r.status) {
    case Status::Certified: std::cout << "certified"; break;
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::Unbounded: std::cout << "unbounded"; break;
    case Status::OutOfRange: std::cout << "out_of_range"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
    default: return false;
  }
  if (r.coefficients) {
    for (double x : *r.coefficients)
      std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0')
                << certified64::exact::bits(x);
  } else std::cout << " - - -";
  std::cout << std::dec << ' ' << r.in_domain << ' ' << result.shape.lo << ' '
            << result.shape.hi << ' ' << result.bits << '\n';
  return true;
}
}  // namespace

int main() {
  self_test();
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
