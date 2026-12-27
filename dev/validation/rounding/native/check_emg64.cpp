#include "emg64.hpp"
#include <iostream>
#include <sstream>
#include <string>

int main() {
  using namespace certified64::emg;
  std::string line;
  while (std::getline(std::cin,line)) {
    std::istringstream in(line);
    char op;
    std::string a,b,v;
    if (!(in>>op>>a>>b) || (op!='m' && op!='s' && op!='l')) return 1;
    Data xs;
    while (in>>v) xs.push_back(std::stod(v));
    const auto free=op=='m' ? Free::Mu : op=='s' ? Free::Sigma : Free::Lambda;
    const auto r=fit(free,xs,std::stod(a),std::stod(b));
    const char* names[]={"certified","deferred","invalid","unbounded","multiple","unattained","overflow"};
    std::cout<<names[static_cast<int>(r.status)]<<' '<<r.in_domain;
    if (r.coefficients) std::cout<<' '<<std::hexfloat<<r.coefficients->front();
    std::cout<<'\n';
  }
}
