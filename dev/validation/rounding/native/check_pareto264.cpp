// Per line: held name (scale or shape), threshold hex word, held hex word, observation words.
// Output: status, free coefficient word or "-", domain flag.
#include "pareto264.hpp"
#include <cassert>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
namespace l = certified64::pareto2;
typedef certified64::Status Status;
typedef certified64::exact::Word Word;
using certified64::kumar::detail::value;

void self_test() {
  // For one observation scale = x*shape. Hit exactly the tie
  // between zero and the least positive subnormal, then bracket it.
  const double x = 0x1p-52;
  const Word k = certified64::exact::bits(0x1p-1023);
  for (Word w : {k-1,k,k+1}) {
    const auto r = l::fit({&x,1}, 0., l::Hold::Shape, value(w));
    assert(r.status == Status::Certified && r.in_domain == (w > k));
    assert(certified64::exact::bits((*r.coefficients)[0]) == Word(w > k));
  }
}

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string mode;
  Word m, held;
  if (!(in >> mode >> std::hex >> m >> held)) return false;
  l::Hold h;
  if (mode == "scale") h = l::Hold::Scale;
  else if (mode == "shape") h = l::Hold::Shape;
  else return false;
  std::vector<double> xs;
  while (!(in >> std::ws).eof()) {
    Word x;
    if (!(in >> x)) return false;
    xs.push_back(value(x));
  }
  const auto r = l::fit({xs.data(),xs.size()}, value(m), h, value(held));
  if ((r.status == Status::Certified) != r.coefficients.has_value()) return false;
  switch (r.status) {
    case Status::Certified: std::cout << "certified"; break;
    case Status::Unattained: std::cout << "unattained"; break;
    case Status::Unbounded: std::cout << "unbounded"; break;
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::OutOfRange: std::cout << "out_of_range"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
    default: return false;
  }
  if (r.coefficients)
    std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0')
              << certified64::exact::bits((*r.coefficients)[0]);
  else std::cout << " -";
  std::cout << std::dec << ' ' << r.in_domain << '\n';
  return true;
}
}  // namespace

int main() {
  self_test();
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
