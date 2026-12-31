// Input: family, held coordinate or joint, fixed word and sample words.
// Output: status, location and scale words, log precision and integer bounds.
#include "logtransform64.hpp"
#include <cassert>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
namespace p = certified64::logtransform;
typedef certified64::Status Status;
typedef certified64::exact::Word Word;

void self_test() {
  std::vector<double> xs(4097, .25);
  xs.back() = .5;
  const cppunivariate::span sample{xs.data(), xs.size()};
  for (auto family : {p::Family::LogNormal, p::Family::LogitNormal}) {
    assert(p::fit(sample, family, p::Hold::Neither, 0.).pair.status == Status::Unresolved);
    assert(p::fit(sample, family, p::Hold::Scale, 1.).pair.status == Status::Unresolved);
  }
  xs.front() = -0.;
  assert(p::fit(sample, p::Family::LogitNormal, p::Hold::Neither, 0.).pair.status == Status::Invalid);
}

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string name, key;
  Word held;
  if (!(in >> name >> key >> std::hex >> held)) return false;
  if (name != "lnorm" && name != "logitnorm") return false;
  const bool lognormal = name == "lnorm";
  p::Hold hold;
  if (key == "joint") hold = p::Hold::Neither;
  else if (key == (lognormal ? "meanlog" : "mu")) hold = p::Hold::Location;
  else if (key == (lognormal ? "sdlog" : "sigma")) hold = p::Hold::Scale;
  else return false;
  std::vector<double> xs;
  while (!(in >> std::ws).eof()) {
    Word x;
    if (!(in >> x)) return false;
    xs.push_back(certified64::kumar::detail::value(x));
  }
  const auto result = p::fit({xs.data(),xs.size()}, lognormal ? p::Family::LogNormal : p::Family::LogitNormal,
                             hold, certified64::kumar::detail::value(held));
  const auto& r = result.pair;
  if ((r.status == Status::Certified) != r.coefficients.has_value() ||
      r.in_domain != r.coefficients.has_value()) return false;
  switch (r.status) {
    case Status::Certified: std::cout << "certified"; break;
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::Unbounded: std::cout << "unbounded"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
    default: return false;
  }
  if (r.coefficients) {
    for (double x : *r.coefficients)
      std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0')
                << certified64::exact::bits(x);
  } else std::cout << " - -";
  std::cout << std::dec << ' ' << result.precision;
  for (const auto& b : result.logs) std::cout << ' ' << b.lo << ' ' << b.hi;
  std::cout << '\n';
  return true;
}
}  // namespace

int main() {
  self_test();
  std::string line;
  while (std::getline(std::cin, line)) if (!run(line)) return 1;
}
