#include "bhatt64.hpp"
#include <iostream>
#include <sstream>
#include <string>

using namespace certified64;
using namespace certified64::bhatt;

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
    if (op=='m') report(fit(x,Free::Mu,a,b));
    else if (op=='s') report(fit(x,Free::Sigma,a,b));
    else if (op=='a') report(fit(x,Free::Width,a,b));
    else if (op=='j') report(held_width(x,b));
    else if (op=='w') report(held_sigma(x,b));
    else return 1;
  }
}
