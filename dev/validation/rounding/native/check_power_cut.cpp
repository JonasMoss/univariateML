// Untrusted proposals at rational cuts. Preserve the cut and the exponent
// as rationals up to the first Arb operation, even for non-dyadic Q/s.
#include "arb_replay.hpp"
#include <flint/fmpq.h>
#include <iostream>
#include <string>

using namespace certified64;

bool read_rational(balls::Ball& x) {
  std::string raw;
  if (!(std::cin>>raw)) return false;
  fmpq_t q;
  fmpq_init(q);
  const bool ok=fmpq_set_str(q,raw.c_str(),10)==0 && fmpz_sgn(fmpq_denref(q))>0;
  if (ok) arb_set_fmpq(x.raw(),q,384);
  fmpq_clear(q);
  return ok;
}

int main() {
  std::string op;
  while (std::cin>>op) {
    balls::Ball x,y;
    if (!read_rational(x)) return 1;
    std::string witness;
    if (op=="power" && read_rational(y)) witness=replay::power(x,y);
    else if (op=="exp") witness=replay::exponential(x);
    else if (op=="log") {
      balls::Ball lo,hi;
      witness=replay::logarithm(x,lo,hi);
    }
    else return 1;
    if (witness.empty()) return 1;
    std::cout<<witness<<'\n';
  }
  return 0;
}
