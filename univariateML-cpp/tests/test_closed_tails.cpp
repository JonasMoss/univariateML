// Densities and tails with elementary formulas, where an intermediate used to
// overflow, underflow or cancel. The references come from
// dev/validation/silent-failures/closed.py.
#define DOCTEST_CONFIG_IMPLEMENT_WITH_MAIN
#include "doctest.h"
#include "cppunivariate/distributions/bhatt/dpqr.hpp"
#include "cppunivariate/distributions/expweibull/dpqr.hpp"
#include "cppunivariate/distributions/gev/dpqr.hpp"
#include "cppunivariate/distributions/gpd/dpqr.hpp"
#include "cppunivariate/distributions/huber/dpqr.hpp"
#include "cppunivariate/distributions/kumar/dpqr.hpp"
#include "cppunivariate/distributions/logitnorm/dpqr.hpp"
#include "cppunivariate/distributions/pareto2/dpqr.hpp"
#include "cppunivariate/distributions/pareto4/dpqr.hpp"
#include "cppunivariate/distributions/sged/dpqr.hpp"
#include "cppunivariate/distributions/st/dpqr.hpp"
#include "cppunivariate/distributions/tlambda/dpqr.hpp"
#include "cppunivariate/distributions/triang/dpqr.hpp"
#include <algorithm>
#include <cmath>
#include <limits>
#include <string>

namespace dist = cppunivariate::distributions;

namespace {
constexpr double kInf = std::numeric_limits<double>::infinity();
struct Point { const char *law; double x, a[4], density, lower, upper; };
struct Quantile { const char *law; double p, a[4]; bool lower, log; double expected; };
const Point points[] = {
#define CLOSED_TAIL_POINTS
#include "closed_tails_reference.inc"
#undef CLOSED_TAIL_POINTS
};
const Quantile quantiles[] = {
#include "closed_tails_reference.inc"
};
// function is 'd', 'p' or 'q'.
double evaluate(const std::string &law, char function, double x, const double *a, bool lower, bool log) {
  if (law == "gev") return function == 'd' ? dist::dgev(x,a[0],a[1],a[2],log)
    : function == 'p' ? dist::pgev(x,a[0],a[1],a[2],lower,log) : dist::qgev(x,a[0],a[1],a[2],lower,log);
  if (law == "gpd") return function == 'd' ? dist::dgpd(x,a[0],a[1],a[2],log)
    : function == 'p' ? dist::pgpd(x,a[0],a[1],a[2],lower,log) : dist::qgpd(x,a[0],a[1],a[2],lower,log);
  if (law == "pareto4") return function == 'd' ? dist::dpareto4(x,a[0],a[1],a[2],a[3],log)
    : function == 'p' ? dist::ppareto4(x,a[0],a[1],a[2],a[3],lower,log) : dist::qpareto4(x,a[0],a[1],a[2],a[3],lower,log);
  if (law == "pareto2") return function == 'd' ? dist::dpareto2(x,a[0],a[1],a[2],log)
    : function == 'p' ? dist::ppareto2(x,a[0],a[1],a[2],lower,log) : dist::qpareto2(x,a[0],a[1],a[2],lower,log);
  if (law == "triang") return function == 'd' ? dist::dtriang(x,a[0],a[1],a[2],log)
    : function == 'p' ? dist::ptriang(x,a[0],a[1],a[2],lower,log) : dist::qtriang(x,a[0],a[1],a[2],lower,log);
  if (law == "huber") return function == 'd' ? dist::dhuber(x,a[0],a[1],a[2],log)
    : function == 'p' ? dist::phuber(x,a[0],a[1],a[2],lower,log) : dist::qhuber(x,a[0],a[1],a[2],lower,log);
  if (law == "expweibull") return function == 'd' ? dist::dexpweibull(x,a[0],a[1],a[2],log)
    : function == 'p' ? dist::pexpweibull(x,a[0],a[1],a[2],lower,log) : dist::qexpweibull(x,a[0],a[1],a[2],lower,log);
  if (law == "kumar") return function == 'd' ? dist::dkumar(x,a[0],a[1],log)
    : function == 'p' ? dist::pkumar(x,a[0],a[1],lower,log) : dist::qkumar(x,a[0],a[1],lower,log);
  if (law == "tlambda") return function == 'd' ? dist::dtlambda(x,a[0],a[1],a[2],log)
    : function == 'p' ? dist::ptlambda(x,a[0],a[1],a[2],lower,log) : dist::qtlambda(x,a[0],a[1],a[2],lower,log);
  if (law == "logitnorm") return function == 'd' ? dist::dlogitnorm(x,a[0],a[1],log)
    : function == 'p' ? dist::plogitnorm(x,a[0],a[1],lower,log) : dist::qlogitnorm(x,a[0],a[1],lower,log);
  if (law == "bhatt") return function == 'd' ? dist::dbhatt(x,a[0],a[1],a[2],log)
    : function == 'p' ? dist::pbhatt(x,a[0],a[1],a[2],lower,log) : dist::qbhatt(x,a[0],a[1],a[2],lower,log);
  if (law == "st") return function == 'd' ? dist::dst(x,a[0],a[1],a[2],a[3],log)
    : function == 'p' ? dist::pst(x,a[0],a[1],a[2],a[3],lower,log) : dist::qst(x,a[0],a[1],a[2],a[3],lower,log);
  if (law == "sged") return function == 'd' ? dist::dsged(x,a[0],a[1],a[2],a[3],log)
    : function == 'p' ? dist::psged(x,a[0],a[1],a[2],a[3],lower,log) : dist::qsged(x,a[0],a[1],a[2],a[3],lower,log);
  return std::numeric_limits<double>::quiet_NaN();
}
// Log values within 1e-10*max(1,|v|). Natural ones within a relative 1e-10
// while they are normal.
void check(double log_value, double natural, double expected) {
  if (std::isinf(expected)) {
    CHECK(log_value == expected);
    CHECK(natural == std::exp(expected));
    return;
  }
  CHECK(std::abs(log_value-expected) <= 1e-10*std::max(1.0, std::abs(expected)));
  if (std::abs(expected) < 700) CHECK(std::abs(natural/std::exp(expected)-1) <= 1e-10);
  if (expected < -750) CHECK(natural == 0);
}
}

TEST_CASE("closed tails: densities and both tails match their definitions") {
  for (const Point &r : points) {
    CAPTURE(r.law); CAPTURE(r.x); CAPTURE(r.a[0]); CAPTURE(r.a[1]); CAPTURE(r.a[2]); CAPTURE(r.a[3]);
    check(evaluate(r.law, 'd', r.x, r.a, true, true), evaluate(r.law, 'd', r.x, r.a, true, false), r.density);
    check(evaluate(r.law, 'p', r.x, r.a, true, true), evaluate(r.law, 'p', r.x, r.a, true, false), r.lower);
    check(evaluate(r.law, 'p', r.x, r.a, false, true), evaluate(r.law, 'p', r.x, r.a, false, false), r.upper);
  }
}

TEST_CASE("closed tails: quantiles match a search on the definition") {
  for (const Quantile &r : quantiles) {
    CAPTURE(r.law); CAPTURE(r.p); CAPTURE(r.a[0]); CAPTURE(r.a[1]); CAPTURE(r.a[2]); CAPTURE(r.a[3]);
    CHECK(std::abs(evaluate(r.law, 'q', r.p, r.a, r.lower, r.log)-r.expected) <= 1e-9*std::abs(r.expected));
  }
  // The exact quantile, 2.23e308, is above the largest double.
  CHECK(dist::qhuber(.6,0,1,1e-309,true,false) == kInf);
}
