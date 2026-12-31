// Input: free parameter(s), held hex words, sample words.
// Output: status, lower and upper scale words, left and right rates, grid bits.
#include "doublepareto64.hpp"
#include <cassert>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
namespace dp = certified64::doublepareto;
using certified64::Status;
using certified64::exact::Word;
using certified64::kumar::detail::value;

void self_test() {
  std::vector<double> xs(4097,2.);
  xs.back() = .5;
  const cppunivariate::span x{xs.data(),xs.size()};
  assert(dp::fit_rates(x,1.).status == Status::Unresolved);
  assert(dp::fit_scale(x,1.,1.).status == Status::Unresolved);
  xs.front() = 0.;
  assert(dp::fit_rates(x,1.).status == Status::Invalid);
  assert(dp::fit_scale(x,1.,1.).status == Status::Invalid);
}

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string name;
  Word first, second = 0;
  if (!(in >> name >> std::hex >> first)) return false;
  if (name == "scale") {
    if (!(in >> second)) return false;
  } else if (name != "rates") return false;
  std::vector<double> xs;
  while (!(in >> std::ws).eof()) {
    Word x;
    if (!(in >> x)) return false;
    xs.push_back(value(x));
  }
  const cppunivariate::span x{xs.data(),xs.size()};
  const auto r = name == "rates" ? dp::fit_rates(x,value(first))
                                 : dp::fit_scale(x,value(first),value(second));
  switch (r.status) {
    case Status::Certified: std::cout << "certified"; break;
    case Status::Multiple: std::cout << "multiple"; break;
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::Unbounded: std::cout << "unbounded"; break;
    case Status::Unattained:
      std::cout << (r.face == dp::Face::Pareto ? "pareto_limit" : "power_limit");
      break;
    case Status::OutOfRange: std::cout << "out_of_range"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
  }
  if (r.status == Status::Certified || r.status == Status::Multiple) {
    for (double x : {r.scale_lo,r.scale_hi,r.left_rate,r.right_rate})
      std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0')
                << certified64::exact::bits(x);
  } else std::cout << " - - - -";
  std::cout << std::dec << ' ' << r.bits << '\n';
  return true;
}
}  // namespace

int main() {
  self_test();
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
