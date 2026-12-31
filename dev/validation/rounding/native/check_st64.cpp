#include "st64.hpp"
#include <iostream>
#include <sstream>
#include <string>
using namespace certified64;
template<std::size_t N>
void report(const Result<N>& r) {
  const char* names[]={"certified","deferred","invalid","unbounded","multiple","unattained","overflow"};
  std::cout<<names[static_cast<int>(r.status)]<<' '<<r.in_domain;
  if (r.coefficients) for (double v:*r.coefficients) std::cout<<' '<<std::hexfloat<<v;
  std::cout<<'\n';
}
int main() {
  std::string line;
  while (std::getline(std::cin,line)) {
    std::istringstream in(line);
    char mode;
    std::string a,b,c,y;
    if (!(in>>mode>>a>>b>>c)) return 1;
    const double m=std::stod(a), w=std::stod(b), n=std::stod(c);
    st::Data x;
    while (in>>y) x.push_back(std::stod(y));
    if (mode=='a') report(st::alpha(x,m,w,n));
    else if (mode=='s') report(st::symmetric_scale(x,m,n));
    else if (mode=='j') report(st::paired_joint(x,m,n));
    else return 1;
  }
}
