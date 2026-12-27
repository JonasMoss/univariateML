// H or N, then m N k (or r), then data. '*' means free.
#include "urn64.hpp"
#include <charconv>
#include <iostream>
#include <sstream>
#include <string>

namespace {
using namespace certified64::urn;
bool run(const std::string& line) {
  std::istringstream in(line);
  char family;
  if (!(in >> family) || (family!='H' && family!='N')) return false;
  const auto law = family=='H' ? Law::Hyper : Law::Negative;
  std::optional<Count> p[3];
  for (auto& c : p) {
    std::string s;
    if (!(in >> s)) return false;
    if (s == "*") continue;
    Count v;
    auto result = std::from_chars(s.data(),s.data()+s.size(),v);
    if (result.ec!=std::errc{} || result.ptr!=s.data()+s.size()) return false;
    c = v;
  }
  Data xs;
  while (!(in >> std::ws).eof()) {
    Count x;
    if (!(in >> x)) return false;
    xs.push_back(x);
  }
  auto f = p[1] ? fixed(xs,law,*p[1],p[0],p[2])
                : p[0] ? population(xs,law,*p[0],p[2]) : Fit{certified64::Status::Invalid};
  using certified64::Status;
  switch (f.status) {
    case Status::OutOfRange: std::cout << "overflow"; break;
    case Status::Invalid: std::cout << "invalid"; break;
    case Status::Unresolved: std::cout << "deferred"; break;
    case Status::Unattained: std::cout << "unattained"; break;
    case Status::Certified: std::cout << "unique"; break;
    case Status::Multiple: std::cout << (f.ray ? "ray" : "multiple"); break;
    default: return false;
  }
  for (auto t : f.winners) std::cout << ' ' << t.m << ',' << t.N << ',' << t.last;
  std::cout << '\n';
  return true;
}
}
int main() {
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
