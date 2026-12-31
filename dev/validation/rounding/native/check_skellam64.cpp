#include "skellam64.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

using namespace certified64;
template<std::size_t N>
bool report(const Result<N>& r) {
  if (r.coefficients.has_value()!=(r.status==Status::Certified) || r.in_domain!=bool(r.coefficients))
    return false;
  switch (r.status) {
    case Status::Invalid: std::cout<<"invalid"; break;
    case Status::Unresolved: std::cout<<"deferred"; break;
    case Status::OutOfRange: std::cout<<"overflow"; break;
    case Status::Certified:
      std::cout<<"certified";
      for (double d:*r.coefficients) {
        std::uint64_t w;
        std::memcpy(&w,&d,sizeof w);
        std::cout<<' '<<std::hex<<std::setfill('0')<<std::setw(16)<<w;
      }
      break;
    default: return false;
  }
  std::cout<<'\n';
  return true;
}

int main() {
  std::string line;
  while (std::getline(std::cin,line)) {
    std::istringstream in(line);
    std::string mode;
    std::uint64_t w;
    if (!(in>>mode>>std::hex>>w>>std::dec)) return 1;
    skellam::Data xs;
    while (!(in>>std::ws).eof()) {
      std::int64_t x;
      if (!(in>>x)) return 1;
      xs.push_back(x);
    }
    if (mode=="joint") {
      if (!report(skellam::joint(xs))) return 1;
    } else {
      if (mode!="first" && mode!="second") return 1;
      const auto held=mode=="first" ? skellam::Held::First : skellam::Held::Second;
      if (!report(skellam::fit(xs,held,skellam::detail::value(w)))) return 1;
    }
  }
}
