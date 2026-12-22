// Tails and quantiles where a backend value used to be silently wrong. The
// references come from dev/validation/silent-failures/special.py.
#define DOCTEST_CONFIG_IMPLEMENT_WITH_MAIN
#include "doctest.h"
#include "cppunivariate/distributions/beta/dpqr.hpp"
#include "cppunivariate/distributions/betapr/dpqr.hpp"
#include "cppunivariate/distributions/fpareto/dpqr.hpp"
#include "cppunivariate/distributions/gb2/dpqr.hpp"
#include "cppunivariate/distributions/genbeta/dpqr.hpp"
#include "cppunivariate/distributions/ht/dpqr.hpp"
#include "cppunivariate/distributions/lst/dpqr.hpp"
#include "cppunivariate/distributions/naka/dpqr.hpp"
#include "cppunivariate/distributions/nsbeta/dpqr.hpp"
#include "cppunivariate/distributions/sstd/dpqr.hpp"
#include "cppunivariate/distributions/std/dpqr.hpp"
#include <cmath>

namespace dist = cppunivariate::distributions;
namespace special = cppunivariate::special;

namespace {
enum class Law { lst, sstd, naka, betapr, beta };
struct Row { Law law; char function; double x, first, second; bool lower; double expected; };
const Row rows[] = {
#include "special_tails_reference.inc"
};
double evaluate(const Row &r, bool log) {
  const bool p = r.function == 'p';
  switch (r.law) {
    case Law::lst: return p ? dist::plst(r.x, 0, 1, r.first, r.lower, log) : dist::qlst(r.x, 0, 1, r.first, r.lower, log);
    case Law::sstd: return dist::psstd(r.x, 0, 1, r.first, r.second, r.lower, log);
    case Law::naka: return dist::pnaka(r.x, r.first, r.second, r.lower, log);
    case Law::betapr: return p ? dist::pbetapr(r.x, r.first, r.second, 1, r.lower, log) : dist::qbetapr(r.x, r.first, r.second, 1, r.lower, log);
    case Law::beta: return p ? dist::pbeta(r.x, r.first, r.second, r.lower, log) : dist::qbeta(r.x, r.first, r.second, r.lower, log);
  }
  return special::kNaN;
}
void close(double value, double expected, double tolerance) {
  CHECK(std::abs(value-expected) <= tolerance*std::abs(expected));
}
}

TEST_CASE("special tails: log and natural tails match independent quadrature") {
  for (const Row &r : rows) {
    CAPTURE(static_cast<int>(r.law)); CAPTURE(r.x); CAPTURE(r.first); CAPTURE(r.second); CAPTURE(r.lower);
    if (r.function == 'q') {
      close(evaluate(r, r.x < 0), r.expected, 1e-12);
      continue;
    }
    CHECK(std::abs(evaluate(r, true)-r.expected) <= 1e-11*std::max(1.0, std::abs(r.expected)));
    if (r.expected > -700) close(evaluate(r, false), std::exp(r.expected), 1e-10);
    if (r.expected < -750) CHECK(evaluate(r, false) == 0);
  }
}

TEST_CASE("special tails: families that share the beta and Student kernels agree") {
  for (const Row &r : rows) {
    CAPTURE(static_cast<int>(r.law)); CAPTURE(r.x); CAPTURE(r.first); CAPTURE(r.second);
    if (r.law == Law::beta && r.function == 'q') {
      close(dist::qnsbeta(r.x, r.first, r.second, 0, 1, r.lower, r.x < 0), r.expected, 1e-12);
      const double reflected = dist::qnsbeta(r.x, r.second, r.first, -1, 0, !r.lower, r.x < 0);
      close(-reflected, r.expected, 1e-12);
      close(dist::qgenbeta(r.x, r.first, r.second, 1, 1, r.lower, r.x < 0), r.expected, 1e-12);
    }
    if (r.law == Law::betapr && r.function == 'q') {
      close(dist::qgb2(r.x, r.second, 1, r.first, 1, r.lower, r.x < 0), r.expected, 1e-12);
      close(dist::qfpareto(r.x, r.second, 1, r.first, 1, 0, r.lower, r.x < 0), r.expected, 1e-12);
    }
    if (r.law == Law::betapr && r.function == 'p') {
      const double allowed = 1e-11*std::max(1.0, std::abs(r.expected));
      CHECK(std::abs(dist::pgb2(r.x, r.second, 1, r.first, 1, r.lower, true)-r.expected) <= allowed);
      CHECK(std::abs(dist::pfpareto(r.x, r.second, 1, r.first, 1, 0, r.lower, true)-r.expected) <= allowed);
    }
    if (r.law != Law::lst || r.function != 'p') continue;
    const double df = r.first;
    // A standard deviation of sqrt(df/(df-2)) makes the scale one.
    if (std::abs(r.x) < 1e150) {
      const double log_p = dist::pstd(r.x, 0, 1/std::sqrt(1-2/df), df, r.lower, true);
      CHECK(std::abs(log_p-r.expected) <= 1e-11*std::max(1.0, std::abs(r.expected)));
    }
    if (r.x < 0) {
      const double log_p = dist::pht(-r.x, 0, df, 1, false, true);
      const double expected = r.expected+0.69314718055994531;
      CHECK(std::abs(log_p-expected) <= 1e-11*std::max(1.0, std::abs(expected)));
    }
  }
}

TEST_CASE("special tails: Student tails are continuous where the evaluation changes") {
  // df=1e8 separates the beta route from the direct integral.
  for (double x : {-1e4, -300.0, -30.0, -3.0, -.68, -.66, -.1, -1e-6, .5, 5.0}) for (bool log : {false, true}) {
    CAPTURE(x); CAPTURE(log);
    const double below = dist::plst(x, 0, 1, std::nextafter(1e8, 0), true, log);
    const double above = dist::plst(x, 0, 1, 1e8, true, log);
    if (above != 0) close(below, above, 1e-11);
  }
  for (double df : {1e8, 1e13, 1e18, 1e300}) for (double p : {1e-300, 1e-20, .01, .2499, .2501, .4999}) {
    CAPTURE(df); CAPTURE(p);
    const double q = dist::qlst(p, 0, 1, df, true, false);
    close(dist::plst(q, 0, 1, df, true, false), p, 1e-12);
    CHECK(dist::qlst(p, 0, 1, df, false, false) == -q);
  }
}
