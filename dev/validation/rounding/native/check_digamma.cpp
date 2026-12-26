#include "digamma.hpp"
#include <iostream>

int main() {
  using namespace certified64::digamma;
  Int p, q;
  unsigned k, bits;
  while (std::cin >> p >> q >> k >> bits) {
    if (q <= 0) return 1;
    const auto w = enclose(Rat(p,q), k, bits);
    if (!w) std::cout << "-\n";
    else std::cout << w->log_shifted.lo << ' ' << w->log_shifted.hi << ' '
                   << w->psi.lo << ' ' << w->psi.hi << '\n';
  }
  return std::cin.eof() ? 0 : 1;
}
