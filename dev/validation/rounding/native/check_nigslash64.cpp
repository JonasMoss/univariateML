#include "nig64.hpp"
#include "slash64.hpp"
#include <iostream>
#include <sstream>
#include <string>
using namespace certified64;
template<std::size_t N>
void report(const Result<N>& r) {
  const char* names[]={"certified","deferred","invalid","unbounded","multiple","unattained","overflow"};
  std::cout<<names[static_cast<int>(r.status)]<<' '<<r.in_domain;
  if (r.coefficients) for (double d:*r.coefficients) std::cout<<' '<<std::hexfloat<<d;
  std::cout<<'\n';
}
int main() {
  std::string line;
  while (std::getline(std::cin,line)) {
    std::istringstream in(line);
    char op;
    std::string p,q,t,v;
    if (!(in>>op>>p>>q>>t)) return 1;
    const double a=std::stod(p), b=std::stod(q), c=std::stod(t);
    std::vector<double> xs;
    while (in>>v) xs.push_back(std::stod(v));
    if (op=='a') report(nig::shape(xs,a,b,c));
    else if (op=='b') report(nig::tilt(xs,a,b,c));
    else if (op=='n') report(nig::joint(xs,b,c));
    else if (op=='s') report(slash::scale(xs,a));
    else if (op=='m') report(slash::location(xs,a));
    else if (op=='j') report(slash::joint(xs));
    else return 1;
  }
}
