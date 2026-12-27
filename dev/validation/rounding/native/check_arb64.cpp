#include "arb64.hpp"
#include <cassert>

using namespace certified64::balls;
int main() {
  const auto old = prec;
  {
    Precision guard(256);
    const auto h = pow2(-1075);
    assert(rounded(h) == 0. && !std::signbit(*rounded(h)));
    assert(rounded(-h) == 0. && std::signbit(*rounded(-h)));
    assert(rounded(3*h) == 0x1p-1073);
    assert(rounded(1+pow2(-53)) == 1.);
    assert(rounded(1+3*pow2(-53)) == 1.+0x1p-51);
    assert(!rounded(pow2(1024)-pow2(970)));
    assert(!rounded(1+pow2(-53)+error(pow2(-90))));
    assert(!rounded(error(h)));
    assert(!rounded(Ball(1)/0));
    assert(prec == 256);
    Ball x(3), y(2);
    std::optional<std::pair<Ball,Ball>> box;
    auto quadratic = [](Ball u,Ball b) -> std::optional<Derivatives> {
      return Derivatives{3-u,2-b,1,0,1};
    };
    step(quadratic,x,y,box);
    assert(box && rounded(box->first)==3. && rounded(box->second)==2.);
    step([](Ball,Ball) -> std::optional<Derivatives> {
      return Derivatives{0,0,1,1,1};
    },x,y,box);
    assert(!box);
  }
  assert(prec == old);
}
