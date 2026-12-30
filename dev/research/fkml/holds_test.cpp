#include <cppunivariate/distributions/fkml/holds.hpp>
#include <cassert>
#include <initializer_list>

namespace fk = cppunivariate::fkml;
typedef fk::HoldCase Case;

static fk::HoldDecision decide(std::initializer_list<double> x, fk::Holds h = {}) {
  return fk::classify_holds({x.begin(), x.size()}, h);
}

int main() {
  const double tiny = std::numeric_limits<double>::denorm_min();
  const double big = std::numeric_limits<double>::max();
  const double inf = std::numeric_limits<double>::infinity();
  const auto free = std::nullopt;

  for (int mask = 1; mask <= 15; ++mask) {
    fk::Holds h{0, 1, -.5, -.5};
    if (mask & 1) h.mu.reset();
    if (mask & 2) h.sigma.reset();
    if (mask & 4) h.a.reset();
    if (mask & 8) h.b.reset();
    assert(decide({1, -2, 3}, h).kind == Case::attained);
    assert(decide({0, -0.}, h).kind == (h.sigma ? Case::attained : Case::unbounded));
    assert(decide({1, 0, 0, 0}, h).kind == (h.sigma ? Case::attained : Case::unbounded));
  }

  assert(decide({}).kind == Case::invalid);
  assert(decide({0, inf}, {0, 1, free, free}).kind == Case::invalid);
  assert(decide({0}, {0, 1, 0, 0}).kind == Case::invalid);
  assert(decide({0}, {inf, free, 1, 0}).kind == Case::invalid);
  assert(decide({0}, {0, 0, free, 1}).kind == Case::invalid);
  assert(decide({0}, {0, free, NAN, 0}).kind == Case::invalid);
  assert(decide({0}, {0, free, 0, -1.01}).kind == Case::invalid);

  // Free location. Equality is feasible only with two closed contacts.
  assert(decide({-2, 1}, {free, 1, .5, 1}).kind == Case::infeasible);
  assert(decide({std::nextafter(-2., 0.), 1}, {free, 1, .5, 1}).kind == Case::attained);
  assert(decide({-big, big}, {free, big, 1, 1}).kind == Case::attained);
  assert(decide({-big, big}, {free, std::nextafter(big, 0.), 1, 1}).kind == Case::infeasible);
  assert(decide({-tiny, tiny}, {free, tiny, 1, 1}).kind == Case::attained);
  assert(decide({-1, 1}, {free, tiny, tiny, tiny}).kind == Case::infeasible);
  assert(decide({-1, .5}, {free, tiny, tiny, tiny}).kind == Case::attained);
  assert(decide({-big, big}, {free, tiny, free, 1}).kind == Case::attained);

  // Held location. The small summand decides the sign even if rounding
  // the difference at either end would discard it.
  assert(decide({-tiny}, {big, big, 1, free}).kind == Case::infeasible);
  assert(decide({0}, {big, big, 1, free}).kind == Case::attained);
  assert(decide({tiny}, {-big, big, free, 1}).kind == Case::infeasible);
  assert(decide({0}, {1, tiny, tiny, free}).kind == Case::infeasible);
  assert(decide({tiny}, {1, tiny, tiny, free}).kind == Case::attained);

  // Critical exponent 1/A + 1/B - 3 and its immediate neighbours.
  const auto critical = decide({0, 1, 0, -1, 0}, {free, free, -.5, -1});
  assert(critical.kind == Case::needs_comparison && critical.level == 0);
  assert(decide({0, 1, 0, -1, 0}, {free, free, std::nextafter(-.5, -1.), -1}).kind ==
         Case::unbounded);
  assert(decide({0, 1, 0, -1, 0}, {free, free, std::nextafter(-.5, 0.), -1}).kind ==
         Case::attained);
  assert(decide({0, 1, 0, -1, 0}, {free, free, -tiny, -tiny}).kind == Case::attained);
  assert(decide({1, 1, 1, 0}, {1, free, 0, free}).kind == Case::attained);
  assert(decide({1, 1, 1, 0}, {0, free, free, free}).kind == Case::attained);
  assert(decide({1, 1, 1, 0}, {1, free, free, 1}).kind == Case::unbounded);
  // A balanced pair requires testing the second level even if the first
  // cannot be a collapse point.
  const auto second = decide({3, 1, 1, 3}, {free, free, -1, 1});
  assert(second.kind == Case::needs_comparison && second.level == 3);
  assert(decide({3, 1, 1, 3}, {3, free, -1, 1}).kind == Case::needs_comparison);
  assert(decide({3, 1, 1, 3}, {1, free, -1, 1}).kind == Case::attained);
  assert(decide({3, 1, 1, 3}).kind == Case::attained);
  assert(decide({0, 0, 1, 3}).kind == Case::needs_comparison);
}
