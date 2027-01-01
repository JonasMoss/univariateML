#include "doctest_main.hpp"
#include "cppunivariate/core/libm.hpp"
#include "cppunivariate/core/precision.hpp"
#include <filesystem>
#include <fstream>
#include <limits>
#include <random>
#include <string>

namespace m = cppunivariate::libm;

// References are 50-digit mpmath values at the exact binary64 inputs.
// dev/validation/windows-libm.py makes the wider comparison.
TEST_CASE("libm: a power of a base next to one keeps its digits") {
  struct Row { double x, y, value; };
  const Row rows[] = {
    {0x1.fffffffffffffp-1, 1.5e18, 4.7363087840530433763e-73},
    {0x1.ffffffffffffep-1, 1.5e18, 2.2432620897897603519e-145},
    {0x1.fffffffffe000p-1, 1e14, 3.1706402605364877263e-40},
    {0x1.ffffe00000000p-1, 1e8, 3.8232344933684410507e-42},
    {0x1.ffffef3908a5ap-1, 1e6, 0.60653065967699634668},
    {0x1.fffffffbb47d0p-1, 1e9, 0.60653063454453169727},
    {0x1.fffffffffee68p-1, 1e12, 0.60650369984732090048},
  };
  for (const auto& row : rows) {
    CAPTURE(row.x);
    CHECK(std::abs(m::pow(row.x, row.y) / row.value - 1) < 1e-15);
#ifndef BOOST_MATH_NO_LONG_DOUBLE_MATH_FUNCTIONS
    const auto wide = m::pow(static_cast<cppunivariate::ExtendedReal>(row.x), static_cast<cppunivariate::ExtendedReal>(row.y));
    CHECK(std::abs(static_cast<double>(wide) / row.value - 1) < 1e-15);
#endif
  }
  const double inf = std::numeric_limits<double>::infinity();
  CHECK(m::pow(1., inf) == 1);
  CHECK(m::pow(1., std::numeric_limits<double>::quiet_NaN()) == 1);
  CHECK(m::pow(0.95, inf) == 0);
  CHECK(m::pow(0.95, -inf) == inf);
  CHECK(m::pow(1.05, 0) == 1);
}

TEST_CASE("libm: exp reaches the smallest subnormal") {
  const double tiny = std::numeric_limits<double>::denorm_min();
  for (double x : {-744.1, -744.4400719213812, -745., -745.13}) CHECK(m::exp(x) == tiny);
  CHECK(m::exp(-745.14) == 0);
  CHECK(m::exp(-std::numeric_limits<double>::infinity()) == 0);
}

TEST_CASE("libm: lgamma near zero and near its roots") {
  CHECK(m::lgamma(5e-324) == doctest::Approx(744.44007192138126231).epsilon(1e-15).scale(0));
  CHECK(m::lgamma(1e-320) == doctest::Approx(736.82724089097390615).epsilon(1e-15).scale(0));
  CHECK(std::abs(m::lgamma(0.99996923723539777) - 0.000017757527975525878886) < 1e-18);
  CHECK(std::abs(m::lgamma(2.0000001) - 4.2278436665324979232e-8) < 1e-21);
}

// MinGW's fma is wrong in the first row type for one product in ten, and every
// exact residual in the core depends on it. References: exact rationals.
TEST_CASE("libm: fma is correctly rounded") {
  const double row[][4] = {
    {0x1.91b752265b1f5p+0, 0x1.cd613d8f16adfp+0, -0x1.69ffdaff35185p+1, 0x1.cf2ca8f53b358p-55},
    {0x1.1027cc386bbc4p+0, 0x1.1e2fe414c343cp+0, -0x1.303f5fef0b4cap+0, 0x1.418cd9f3e8f80p-55},
    {0x1.c2ce67ed4d57bp+0, 0x1.78e517311d8a3p+0, -0x1.4bd94a0f44ddfp+1, 0x1.3bf73879d6aa2p-53},
    {0x1.612e7a6cecc1bp+0, 0x1.35bf9c9e9c616p+0, -0x1.ab557385f6130p+0, 0x1.c6aa0fcd5b148p-54},
    {0x1.7ce4218072e8cp+0, 0x1.e4b060741c7a8p+0, -0x1.6892ddd817eedp+1, -0x1.37248023a8080p-54},
    {0x1.63ca8d5f4b3b2p+0, 0x1.9b8106ec9d286p+0, -0x1.1df4c1d469a16p+1, -0x1.5ca96ceffb350p-54},
    {0x1.c4647c324c985p+0, 0x1.b2221008a05a6p+0, -0x1.7f97461da566fp+1, 0x1.99ea3c6f88a7cp-53},
    {0x1.442e37204e52dp+0, 0x1.cd447b8b6d8fep+0, -0x1.240ef8ff4af92p+1, 0x1.ad8d88375aa60p-56},
    {0x1.5555555555555p-2, 0x1.8000000000000p+1, -0x1.0000000000000p+0, -0x1.0000000000000p-54},
    {0x0.0000000000001p-1022, 0x1.0000000000000p-1, 0x0.0000000000001p-1022, 0x0.0000000000002p-1022},
    {0x1.8000000000000p-540, 0x1.4000000000000p-540, 0x0.0000000000003p-1022, 0x0.0000000000003p-1022},
    {0x1.fffffffffffffp+1023, 0x1.0000000000000p+1, -0x1.fffffffffffffp+1023, 0x1.fffffffffffffp+1023},
    {0x1.0000000000001p+0, 0x1.0000000000001p+0, 0x1.0000000000000p-110, 0x1.0000000000002p+0},
    {-0x1.355c3c7a73afap+666, 0x1.e823ff2040fb1p-697, 0x1.12e0be826d695p-30, -0x1.410eb17585efbp-34},
  };
  for (const auto& r : row) {
    INFO(r[0] << " " << r[1] << " " << r[2]);
    CHECK(m::fma(r[0], r[1], r[2]) == r[3]);
#ifdef __SIZEOF_INT128__
    CHECK(m::software::fma(r[0], r[1], r[2]) == r[3]);
#endif
  }
  const double inf = std::numeric_limits<double>::infinity();
  CHECK(m::fma(inf, 1., 1.) == inf);
  CHECK(std::isnan(m::fma(inf, 0., 1.)));
  CHECK(m::fma(1e300, 1e300, -inf) == -inf);
  CHECK(m::fma(0., 5., -2.) == -2);
  CHECK(m::fma(2., 3., 0.) == 6);
}

#ifndef __MINGW32__
// Against the platform's fma, over cancellation, subnormals and overflow.
template <class T, class Draw>
int fma_mismatches(int count, Draw draw) {
  int bad = 0;
  for (int i = 0; i < count; ++i) {
    const T x = draw(i), y = draw(i);
    T z = i % 3 == 0 ? -(x * y) : i % 3 == 1 ? -(x * y) * (1 + (i % 7 - 3) * std::numeric_limits<T>::epsilon()) : draw(i);
    const T expected = std::fma(x, y, z);
    if (std::is_same<T, long double>::value && std::abs(expected) < std::numeric_limits<T>::min()) continue;
    const T value = m::software::fma(x, y, z);
    if (!(value == expected || (std::isnan(value) && std::isnan(expected)))) ++bad;
  }
  return bad;
}
TEST_CASE("libm: the software fma agrees with the platform") {
  std::mt19937_64 rng(7);
  const auto draw = [&](auto zero, int range) {
    using T = decltype(zero);
    const T v = std::ldexp(static_cast<T>(rng() >> (64 - std::numeric_limits<T>::digits)),
        static_cast<int>(rng() % (2 * range)) - range - std::numeric_limits<T>::digits);
    return rng() & 1 ? v : -v;
  };
#ifdef __SIZEOF_INT128__
  CHECK(fma_mismatches<double>(300000, [&](int i) { return draw(0., i % 2 ? 40 : 560); }) == 0);
#endif
#if LDBL_MANT_DIG == 64
  CHECK(fma_mismatches<long double>(100000, [&](int i) { return draw(0.L, i % 2 ? 40 : 8200); }) == 0);
#endif
}
#endif

// A raw std::pow, std::lgamma or std::fma is wrong on Windows and right on the machines
// where most development happens, so nothing else would notice one.
TEST_CASE("libm: the core does not bypass the wrappers") {
  namespace fs = std::filesystem;
  int files = 0;
  for (const auto& entry : fs::recursive_directory_iterator(fs::path(CPPUNIV_DISTRIBUTIONS_DIR).parent_path())) {
    if (entry.path().extension() != ".hpp" || entry.path().filename() == "libm.hpp") continue;
    ++files;
    std::ifstream in(entry.path());
    std::string line;
    for (int number = 1; std::getline(in, line); ++number) {
      INFO(entry.path().string() << ":" << number << " use libm::pow, libm::lgamma and libm::fma from core/libm.hpp");
      bool raw = false;
      for (const char* name : {"std::pow(", "std::lgamma(", "std::fma("}) raw = raw || line.find(name) != std::string::npos;
      if (raw) CHECK_FALSE(raw);
    }
  }
  CHECK(files > 300);
}
