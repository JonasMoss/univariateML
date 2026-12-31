#include "tlambda64.hpp"
#include <iostream>
#include <sstream>
#include <string>

int main() {
  using namespace certified64::tlambda;
  std::string line;
  while (std::getline(std::cin,line)) {
    std::istringstream in(line);
    std::optional<double> p[3];
    std::string word;
    for (auto& x:p) {
      if (!(in>>word)) return 1;
      if (word!="*") x=std::stod(word);
    }
    Data xs;
    while (in>>word) xs.push_back(std::stod(word));
    const auto fit=certified64::tlambda::fit(xs,p[0],p[1],p[2]);
    const char* names[]={"certified","deferred","invalid","unbounded","multiple","unattained","overflow"};
    std::cout<<names[static_cast<int>(fit.status)]<<' '<<fit.in_domain;
    for (double v:fit.words) std::cout<<' '<<std::hexfloat<<v;
    std::cout<<'\n';
  }
}
