#include "sstd64.hpp"
#include <iostream>
#include <sstream>
#include <string>
using namespace certified64::sstd;
int main() {
  std::string line;
  while (std::getline(std::cin,line)) {
    std::istringstream in(line);
    char op;
    std::string a,b,c,t;
    if (!(in>>op>>a>>b>>c) || (op!='m' && op!='s' && op!='j')) return 1;
    Data xs;
    while (in>>t) xs.push_back(std::stod(t));
    auto r=fit(xs,op=='m'?Free::Mean:op=='s'?Free::SD:Free::Both,
               std::stod(a),std::stod(b),std::stod(c));
    const char* names[]={"certified","deferred","invalid","unbounded","multiple","unattained","overflow"};
    std::cout<<names[static_cast<int>(r.status)]<<' '<<r.in_domain;
    for (double d:r.words) std::cout<<' '<<std::hexfloat<<d;
    std::cout<<'\n';
  }
}
