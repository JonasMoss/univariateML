#include "extremevalue64.hpp"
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
    std::string op, p, q, v;
    if (!(in>>op>>p>>q)) return 1;
    const double a=std::stod(p), b=std::stod(q);
    extreme::Data x;
    while (in>>v) x.push_back(std::stod(v));
    if (op=="p") report(extreme::gpd_scale(x,a,b));
    else if (op=="j") report(extreme::gpd_joint(x,b));
    else if (op=="l") report(extreme::gev_location(x,a,b));
    else if (op=="s") report(extreme::reverse_scale(x,a));
    else if (op=="r") report(extreme::reverse_joint(x));
    else if (op=="t") report(extreme::gev_two_point(x));
    else return 1;
  }
}
