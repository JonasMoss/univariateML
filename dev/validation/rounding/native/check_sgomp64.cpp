// Rows contain the held coefficient name (or joint), held word and sample.
#include "sgomp64.hpp"
#include "arb_replay.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

using namespace certified64;

template<std::size_t N>
bool report(const Result<N>& r) {
  if (r.coefficients.has_value()!=(r.status==Status::Certified)) return false;
  switch (r.status) {
    case Status::Certified:
      std::cout<<"certified "<<r.in_domain;
      for (double d:*r.coefficients) {
        std::uint64_t w;
        std::memcpy(&w,&d,sizeof w);
        std::cout<<' '<<std::hex<<std::setw(16)<<std::setfill('0')<<w;
      }
      std::cout<<'\n';
      break;
    case Status::Invalid: std::cout<<"invalid\n"; break;
    case Status::Unbounded: std::cout<<"unbounded\n"; break;
    case Status::OutOfRange: std::cout<<"overflow\n"; break;
    case Status::Unresolved: std::cout<<"deferred\n"; break;
    default: return false;
  }
  return true;
}

int main() {
  std::string line;
  while (std::getline(std::cin,line)) {
    std::istringstream in(line);
    std::string name;
    std::uint64_t w;
    if (!(in>>name>>std::hex>>w)) return 1;
    const double fixed=sgomp::detail::value(w);
    sgomp::Data xs;
    while (!(in>>std::ws).eof()) {
      if (!(in>>w)) return 1;
      xs.push_back(sgomp::detail::value(w));
    }
    if (name=="exp") {
      balls::Precision exact(192);
      for (double x : xs) {
        const auto cert = replay::exponential(-balls::Ball::binary(fixed)*balls::Ball::binary(x));
        if (cert.empty()) return 1;
        std::cout<<cert<<" ";
      }
      std::cout<<"\n";
      continue;
    }
    if (name=="joint") {
      if (!report(sgomp::joint(xs))) return 1;
    } else {
      if (name!="b" && name!="eta") return 1;
      const auto held=name=="b" ? sgomp::Held::Rate : sgomp::Held::Shape;
      if (!report(sgomp::fit(xs,held,fixed))) return 1;
    }
  }
}
