#include "doctest_main.hpp"
#include "cppunivariate/core/libm.hpp"
#include "cppunivariate/core/precision.hpp"
#include <filesystem>
#include <fstream>
#include <limits>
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

// A raw std::pow or std::lgamma is wrong on Windows and right on the machines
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
      INFO(entry.path().string() << ":" << number << " use libm::pow and libm::lgamma from core/libm.hpp");
      const bool raw = line.find("std::pow(") != std::string::npos || line.find("std::lgamma(") != std::string::npos;
      if (raw) CHECK_FALSE(raw);
    }
  }
  CHECK(files > 300);
}
