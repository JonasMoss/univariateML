// Input: joint or held key, held hex word, sample words.
// Output: status, shape and second words, domain flag, lower corner, upper corner.
#include "beta64.hpp"
#include <cassert>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
namespace g = certified64::beta;
using certified64::Status;
using certified64::exact::Word;
using certified64::kumar::detail::value;

void self_test() {
  std::vector<double> xs(4097,.2);
  xs.back() = .3;
  const cppunivariate::span x{xs.data(),xs.size()};
  assert(g::fit(x).pair.status == Status::Unresolved);
  xs.front() = 0.;
  assert(g::fit(x).pair.status == Status::Invalid);
}

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string key;
  Word fixed;
  if (!(in >> key >> std::hex >> fixed)) return false;
  g::Hold hold;
  if (key == "joint") hold = g::Hold::Neither;
  else if (key == "shape1") hold = g::Hold::First;
  else if (key == "shape2") hold = g::Hold::Second;
  else return false;
  std::vector<double> xs;
  while (!(in >> std::ws).eof()) {
    Word x;
    if (!(in >> x)) return false;
    xs.push_back(value(x));
  }
  const auto result = g::fit({xs.data(),xs.size()}, hold, value(fixed));
  const auto& r = result.pair;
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
  } else std::cout << " - -";
  std::cout << std::dec << ' ' << r.in_domain << ' ' << result.l << ' '
            << result.v << ' ' << result.h << ' ' << result.w << '\n';
  return true;
}
}  // namespace

int main() {
  self_test();
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
