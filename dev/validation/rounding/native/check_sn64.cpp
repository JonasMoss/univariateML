#include "sn64.hpp"
#include <iostream>
#include <sstream>
#include <string>

using namespace certified64;
using namespace certified64::sn;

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
    std::string p,q,v;
    if (!(in>>op>>p>>q)) return 1;
    const double a=std::stod(p), b=std::stod(q);
    Data x;
    while (in>>v) x.push_back(std::stod(v));
    if (op=='x') report(scalar(Free::Xi,x,a,b));
    else if (op=='w') report(scalar(Free::Omega,x,a,b));
    else if (op=='a') report(scalar(Free::Alpha,x,a,b));
    else if (op=='X') report(held_xi(x,a));
    else if (op=='A') report(held_alpha(x,a));
    else return 1;
  }
}
