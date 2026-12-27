#include "weibullextra64.hpp"
#include <iostream>
#include <sstream>
#include <string>
using namespace certified64;
using namespace certified64::weibullextra;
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
    char f,op;
    std::string p,q,v;
    if (!(in>>f>>op>>p>>q) || (f!='e' && f!='p')) return 1;
    const Law law=f=='e' ? Law::Exponentiated : Law::PowerGeneralized;
    const double a=std::stod(p), b=std::stod(q);
    Data x;
    while (in>>v) x.push_back(std::stod(v));
    if (op=='j') report(joint(law,x,b));
    else if (op=='a') report(scalar(law,Free::Scale,x,a,b));
    else if (op=='b') report(scalar(law,Free::Shape,x,a,b));
    else if (op=='c') report(scalar(law,Free::Exponent,x,a,b));
    else return 1;
  }
}
