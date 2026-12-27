// Request: mode, two fixed fields (integer trials or held hex words), counts.
#include "betacount64.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
using namespace certified64;
namespace bc = betacount;

const char* status(Status s) {
  switch (s) {
    case Status::Invalid: return "invalid";
    case Status::Multiple: return "multiple";
    case Status::Unresolved: return "deferred";
    case Status::Certified: return "certified";
    case Status::Unattained: return "unattained";
    case Status::OutOfRange: return "overflow";
    default: return "unexpected";
  }
}

template<std::size_t N>
bool report(const Result<N>& r) {
  if ((r.status == Status::Certified) != r.coefficients.has_value()) return false;
  std::cout << status(r.status);
  if (r.coefficients) for (const double& x : *r.coefficients) {
    std::uint64_t w;
    std::memcpy(&w,&x,sizeof w);
    std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0') << w;
  }
  std::cout << std::dec << ' ' << r.in_domain << '\n';
  return true;
}

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string mode;
  std::uint64_t a=0, b;
  bc::Count trials=0;
  if (!(in >> mode)) return false;
  if (mode=="joint" || mode=="alpha" || mode=="beta") {
    if (!(in >> trials)) return false;
  } else if (!(in >> std::hex >> a)) return false;
  if (!(in >> std::hex >> b >> std::dec)) return false;
  bc::Data xs;
  while (!(in >> std::ws).eof()) {
    bc::Count x;
    if (!(in >> x)) return false;
    xs.push_back(x);
  }
  const double first = bc::detail::value(a), second = bc::detail::value(b);
  if (mode=="joint") return report(bc::joint(xs,trials));
  if (mode=="alpha" || mode=="beta")
    return report(bc::binomial(xs,trials,mode=="alpha" ? bc::Shape::Alpha : bc::Shape::Beta,second));
  if (mode=="size") {
    const auto r = bc::sizes(xs,first,second);
    std::cout << status(r.status);
    for (auto n : r.winners) std::cout << ' ' << n;
    std::cout << '\n';
    return true;
  }
  if (mode!="nsize" && mode!="nalpha" && mode!="nbeta") return false;
  const auto f = mode=="nsize" ? bc::Free::Size : mode=="nalpha" ? bc::Free::Alpha : bc::Free::Beta;
  return report(bc::negative(xs,f,first,second));
}
}
int main() {
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
