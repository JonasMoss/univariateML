// Input: family, joint or held public key, then hex words for the held
// value, lower, upper, scale, power and observations. Unused fields are zero.
// Output: status, shape and second words, domain flag, lower corner, upper corner.
#include "betatransfer64.hpp"
#include <cassert>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
namespace g = certified64::betatransfer;
using certified64::beta::Hold;
using certified64::Status;
using certified64::exact::Word;
using certified64::kumar::detail::value;

void self_test() {
  std::vector<double> xs(4097,.2);
  xs.back() = .3;
  const cppunivariate::span x{xs.data(),xs.size()};
  assert(g::fit(x,{g::Family::BetaPrime}).pair.status == Status::Unresolved);
  xs.front() = 0.;
  assert(g::fit(x,{g::Family::BetaPrime}).pair.status == Status::Invalid);
}

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string name, key;
  Word fixed, lower, upper, scale, power;
  if (!(in >> name >> key >> std::hex >> fixed >> lower >> upper >> scale >> power))
    return false;
  g::Family family;
  if (name == "betapr") family = g::Family::BetaPrime;
  else if (name == "nsbeta") family = g::Family::Nonstandard;
  else if (name == "genbeta") family = g::Family::Generalized;
  else if (name == "gb2") family = g::Family::GB2;
  else if (name == "fpareto") family = g::Family::FPareto;
  else return false;
  const bool reverse = name == "gb2" || name == "fpareto";
  Hold hold;
  if (key == "joint") hold = Hold::Neither;
  else if (key == (reverse ? "shape3" : "shape1")) hold = Hold::First;
  else if (key == (reverse ? "shape1" : "shape2")) hold = Hold::Second;
  else return false;
  std::vector<double> xs;
  while (!(in >> std::ws).eof()) {
    Word x;
    if (!(in >> x)) return false;
    xs.push_back(value(x));
  }
  const g::Transform transform{family,value(lower),value(upper),value(scale),value(power)};
  const auto result = g::fit({xs.data(),xs.size()}, transform, hold, value(fixed));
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
