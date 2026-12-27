#include "gengamma64.hpp"
#include <iostream>
#include <sstream>
#include <string>

int main() {
  using namespace certified64;
  std::string line;
  while (std::getline(std::cin,line)) {
    std::istringstream in(line);
    std::string mode,q,h,v;
    if (!(in>>mode>>q>>h)) return 1;
    std::optional<double> mu, sigma;
    if (mode=="mu") mu=std::stod(h);
    else if (mode=="sigma") sigma=std::stod(h);
    else if (mode!="joint") return 1;
    gengamma::Data xs;
    while (in>>v) xs.push_back(std::stod(v));
    const auto r=gengamma::fit(xs,std::stod(q),mu,sigma);
    switch (r.status) {
      case Status::Certified: std::cout<<"certified"; break;
      case Status::Unbounded: std::cout<<"unbounded"; break;
      case Status::Invalid: std::cout<<"invalid"; break;
      case Status::OutOfRange: std::cout<<"overflow"; break;
      case Status::Unresolved: std::cout<<"deferred"; break;
      default: return 1;
    }
    std::cout<<' '<<r.in_domain<<std::hexfloat;
    if (r.mu) std::cout<<' '<<*r.mu;
    if (r.sigma) std::cout<<' '<<*r.sigma;
    std::cout<<'\n';
  }
}
