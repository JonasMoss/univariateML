// Line protocol and reproduction in kumar64.md.
#include "kumar64.hpp"
#include <cassert>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
namespace k = certified64::kumar;
typedef k::detail::Word Word;

void self_test() {
  using k::detail::Int;
  using k::detail::nearest;
  const Int grid = Int(1) << 1075;
  assert(nearest(1,grid) == 0 && nearest(3,grid) == 2);
  for (Word u : {Word(1)<<52, k::detail::one, k::detail::infinity}) {
    const auto prev = certified64::exact::unpack(u-1);
    const Int mid = (2*Int(prev.mantissa)+1) << prev.shift;
    assert(nearest(mid-1,grid) == u-1);
    assert(nearest(mid,grid) == u);
    assert(nearest(mid+1,grid) == u);
  }
}

bool run(const std::string& line) {
  std::istringstream in(line);
  char mode;
  Word held;
  if (!(in >> mode >> std::hex >> held)) return false;
  k::Hold h;
  switch (mode) {
    case 'j': h = k::Hold::Neither; break;
    case 'a': h = k::Hold::A; break;
    case 'b': h = k::Hold::B; break;
    default: return false;
  }
  std::vector<double> xs;
  while (!(in >> std::ws).eof()) {
    Word x;
    if (!(in >> x)) return false;
    xs.push_back(k::detail::value(x));
  }
  k::Work work;
  const auto r = k::fit({xs.data(), xs.size()}, h, k::detail::value(held), &work);
  typedef certified64::Status Status;
  if ((r.status == Status::Certified) != r.coefficients.has_value()) return false;
  switch (r.status) {
    case Status::Certified: std::cout << "certified"; break;
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::Unbounded: std::cout << "unbounded"; break;
    case Status::OutOfRange: std::cout << "out_of_range"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
    default: return false;
  }
  if (r.coefficients) {
    for (double z : *r.coefficients)
      std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0')
                << certified64::exact::bits(z);
  } else std::cout << " - -";
  std::cout << std::dec << ' ' << r.in_domain << ' ' << work.bits << ' ' << work.probes << '\n';
  return true;
}
}  // namespace

int main() {
  self_test();
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
  return !std::cin.eof() || !std::cout;
}
