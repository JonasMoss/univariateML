// joint, mean, or sd free, then shape, held coefficient (dummy for joint), sample.
#include "ged64.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
using namespace certified64;
double value(std::uint64_t word) {
  double x;
  std::memcpy(&x,&word,sizeof x);
  return x;
}
void emit(double x) {
  std::uint64_t word;
  std::memcpy(&word,&x,sizeof x);
  std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0') << word;
}
bool run(const std::string& line) {
  std::istringstream in(line);
  std::string mode;
  std::uint64_t p,h,w;
  if (!(in>>mode>>std::hex>>p>>h)) return false;
  if (mode!="joint" && mode!="mean" && mode!="sd") return false;
  std::vector<double> xs;
  while (!(in>>std::ws).eof()) {
    if (!(in>>w)) return false;
    xs.push_back(value(w));
  }
  const auto f=ged::fit(xs,value(p),mode=="sd" ? std::optional(value(h)) : std::nullopt,
                         mode=="mean" ? std::optional(value(h)) : std::nullopt);
  switch (f.status) {
    case Status::Certified: std::cout<<"certified"; break;
    case Status::Multiple: std::cout<<(f.interval?"interval":"multiple"); break;
    case Status::Invalid: std::cout<<"invalid"; break;
    case Status::Unbounded: std::cout<<"unbounded"; break;
    case Status::OutOfRange: std::cout<<"overflow"; break;
    case Status::Unresolved: std::cout<<"deferred"; break;
    default: return false;
  }
  std::cout << ' ' << f.in_domain;
  if (f.mean) emit(*f.mean);
  for (double x : f.locations) emit(x);
  if (f.sd) emit(*f.sd);
  std::cout << '\n';
  return true;
}
}
int main() {
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
