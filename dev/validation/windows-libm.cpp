// Inputs and results of the core's Windows maths wrappers, for windows-libm.py.
#include "cppunivariate/core/libm.hpp"
#include <cstdio>
#include <random>
#ifdef _WIN32
#include <fcntl.h>
#include <io.h>
#endif
int main() {
#ifdef _WIN32
  _setmode(_fileno(stdout), _O_BINARY);
#endif
  namespace m = cppunivariate::libm;
  std::mt19937_64 g(8);
  const auto u = [&] { return static_cast<double>(g() >> 11) * 0x1p-53; };
  // kind, two arguments, std:: value, wrapper value, wrapper value in long double
  const auto put = [](double k, double a, double b, double s, double w, double l) {
    const double row[6] = {k, a, b, s, w, l};
    std::fwrite(row, 8, 6, stdout);
  };
  for (int i = 0; i < 60000; ++i) {
    volatile double d = std::ldexp(1 + u(), -1 - static_cast<int>(u() * 52)), x = u() < .5 ? 1 - d : 1 + d;
    volatile double y = i % 3 == 0 ? std::floor(std::pow(10., static_cast<int>(u() * 19))) :
        i % 3 == 1 ? std::ldexp(1, static_cast<int>(u() * 60)) : (u() - .5) * 1300 / std::log1p(x - 1);
    if (std::fabs(y * std::log1p(x - 1)) > 650) y = std::floor(1 / (x - 1));
    put(0, x, y, std::pow(x, y), m::pow(x, y),
        static_cast<double>(m::pow(static_cast<long double>(x), static_cast<long double>(y))));
    volatile double e = i % 2 ? -700 - 50 * u() : 1400 * u() - 700;
    put(1, e, 0, std::exp(e), m::exp(e), static_cast<double>(m::exp(static_cast<long double>(e))));
    volatile double a = i % 3 == 0 ? std::ldexp(1 + u(), -static_cast<int>(u() * 1074)) :
        i % 3 == 1 ? u() * 4 : std::ldexp(1 + u(), static_cast<int>(u() * 900));
    put(2, a, 0, std::lgamma(a), m::lgamma(a), static_cast<double>(m::lgamma(static_cast<long double>(a))));
  }
}
