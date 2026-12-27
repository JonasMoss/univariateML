#include "skewged64.hpp"
#include <iostream>
#include <sstream>
#include <string>

int main() {
  using namespace certified64;
  std::string line;
  while (std::getline(std::cin,line)) {
    std::istringstream in(line);
    char op;
    std::string p,k,h,v;
    if (!(in>>op>>p>>k>>h)) return 1;
    skewged::Data xs;
    while (in>>v) xs.push_back(std::stod(v));
    std::optional<double> m,s;
    if (op=='s') m=std::stod(h);
    else if (op=='m') s=std::stod(h);
    else if (op!='j') return 1;
    const auto r=p=="N" ? skewged::snorm(xs,std::stod(k),m,s) :
                           skewged::sged(xs,std::stod(p),std::stod(k),m,s);
    const char* names[]={"certified","deferred","invalid","unbounded","multiple","unattained","overflow"};
    std::cout<<names[static_cast<int>(r.status)]<<' '<<r.in_domain<<' '<<r.interval<<std::hexfloat;
    if (r.mean) std::cout<<' '<<*r.mean;
    for (double x:r.locations) std::cout<<' '<<x;
    if (r.sd) std::cout<<' '<<*r.sd;
    std::cout<<'\n';
  }
}
