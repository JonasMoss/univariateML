// One row per fit. Free coordinate, two held words in a,b,c order, sample words.
#include "triang64.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
using certified64::Status;
using namespace certified64::triang;

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string name;
  detail::Word a,b,w;
  if (!(in>>name>>std::hex>>a>>b)) return false;
  Data xs;
  while (!(in>>std::ws).eof()) {
    if (!(in>>w)) return false;
    xs.push_back(detail::value(w));
  }
  Modes result{Status::Invalid};
  if (name=="c") result=mode(xs,detail::value(a),detail::value(b));
  else {
    if (name!="a" && name!="b") return false;
    auto fit=endpoint(xs,name=="a" ? Free::Lower : Free::Upper,detail::value(a),detail::value(b));
    result.status=fit.status;
    if (fit.coefficients) result.winners.push_back(fit.coefficients->front());
    bool supported=bool(fit.coefficients);
    if (supported) {
      const double endpoint=fit.coefficients->front();
      for (double x:xs)
        if (x==endpoint && endpoint!=detail::value(b)) supported=false;
    }
    if (fit.in_domain!=supported) return false;
  }
  switch (result.status) {
    case Status::Certified: std::cout<<"certified"; break;
    case Status::Multiple: std::cout<<"multiple"; break;
    case Status::Unbounded: std::cout<<"unbounded"; break;
    case Status::Invalid: std::cout<<"invalid"; break;
    case Status::OutOfRange: std::cout<<"overflow"; break;
    case Status::Unresolved: std::cout<<"deferred"; break;
    default: return false;
  }
  for (double x : result.winners)
    std::cout<<' '<<std::hex<<std::setw(16)<<std::setfill('0')<<detail::bits(x);
  std::cout<<'\n';
  return true;
}
}
int main() {
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
