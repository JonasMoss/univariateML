// Input: Held key a or b, held hex word, sample words.
// Output: status, a and b words, domain flag, free rounding cuts, maximum grid bits.
#include "gompertzheld64.hpp"
#include <cassert>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
namespace g = certified64::gompertzheld;
using certified64::Status;
using certified64::exact::Word;
using certified64::kumar::detail::value;

void self_test() {
  std::vector<double> xs(4097,.2);
  xs.back() = .3;
  const cppunivariate::span x{xs.data(),xs.size()};
  assert(g::fit(x,g::Hold::A,1.).pair.status == Status::Unresolved);
  xs.front() = -1.;
  assert(g::fit(x,g::Hold::A,1.).pair.status == Status::Invalid);
}

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string key;
  Word fixed;
  if (!(in >> key >> std::hex >> fixed)) return false;
  g::Hold hold;
  if (key == "a") hold = g::Hold::A;
  else if (key == "b") hold = g::Hold::B;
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
    case Status::Multiple: std::cout << "multiple"; break;
    case Status::Unattained: std::cout << "unattained"; break;
    default: return false;
  }
  if (r.coefficients) {
    for (double x : *r.coefficients)
      std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0')
                << certified64::exact::bits(x);
  } else std::cout << " - -";
  std::cout << std::dec << ' ' << r.in_domain << ' ' << result.lo << ' '
            << result.hi << ' ' << result.bits << '\n';
  return true;
}
}  // namespace

int main() {
  self_test();
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
