// Input per line: model (c/d), hold (n/l/u), fixed value or 0, observations.
// Decimal unsigned binary64 words for c, signed decimal integers for d.
#include "uniform64.hpp"
#include <iostream>
#include <sstream>
#include <string>
#include <vector>

namespace {
namespace u = certified64::uniform;
template<class T>
bool run(std::istringstream& line, u::Hold hold,
         u::Result<T> (*fit)(cppunivariate::basic_span<T>, u::Hold, T)) {
  T fixed;
  if (!(line >> fixed)) return false;
  std::vector<T> xs;
  while (!(line >> std::ws).eof()) {
    T x;
    if (!(line >> x)) return false;
    xs.push_back(x);
  }
  const auto r = fit({xs.data(), xs.size()}, hold, fixed);
  if ((r.status == u::Status::Certified) != r.endpoints.has_value()) return false;
  switch (r.status) {
    case u::Status::Certified:
      std::cout << "certified " << (*r.endpoints)[0] << ' ' << (*r.endpoints)[1]; break;
    case u::Status::Invalid: std::cout << "invalid"; break;
    case u::Status::Incompatible: std::cout << "incompatible"; break;
    case u::Status::Unbounded: std::cout << "unbounded"; break;
  }
  std::cout << '\n';
  return true;
}
}  // namespace

int main() {
  std::string s;
  while (std::getline(std::cin,s)) {
    std::istringstream line(s);
    char model, mask;
    if (!(line >> model >> mask)) return 1;
    u::Hold hold;
    switch (mask) {
      case 'n': hold = u::Hold::Neither; break;
      case 'l': hold = u::Hold::Lower; break;
      case 'u': hold = u::Hold::Upper; break;
      default: return 1;
    }
    if (model == 'c') {
      if (!run(line, hold, u::continuous)) return 1;
    } else if (model == 'd') {
      if (!run(line, hold, u::discrete)) return 1;
    } else return 1;
  }
}
