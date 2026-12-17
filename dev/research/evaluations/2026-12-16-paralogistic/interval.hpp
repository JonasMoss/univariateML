#pragma once
#include <algorithm>
#include <array>
#include <cstdint>
#include <iostream>
#include <stdexcept>

using Int = std::int64_t;
using Wide = __int128_t;
constexpr Int unit = Int(1) << 34;
constexpr Int limit = Int(1) << 60;
Int checked(Wide n) {
    if (n < -limit || n > limit) throw std::overflow_error("interval too large");
    return static_cast<Int>(n);
}
struct I {
    Int lo, hi;
    I(int n) : lo(checked(Wide(n)*unit)), hi(lo) {}
    I(Int l, Int h) : lo(checked(l)), hi(checked(h)) {}
};
I operator+(I a, I b) { return {a.lo+b.lo,a.hi+b.hi}; }
I operator-(I a, I b) { return {a.lo-b.hi,a.hi-b.lo}; }
I operator-(I a) { return {-a.hi,-a.lo}; }
I operator*(I a, I b) {
    auto bounds = std::minmax({Wide(a.lo)*b.lo, Wide(a.lo)*b.hi,
                                Wide(a.hi)*b.lo, Wide(a.hi)*b.hi});
    return {checked((bounds.first-unit+1)/unit),checked((bounds.second+unit-1)/unit)};
}
I operator/(I a, I b) {
    if (b.lo <= 0) throw std::domain_error("divisor");
    Wide d = Wide(unit)*unit;
    return a*I(checked(d/b.hi),checked((d+b.lo-1)/b.lo));
}
