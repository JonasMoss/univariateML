#include <cppunivariate/distributions/fkml/sample.hpp>

#include <initializer_list>
#include <limits>

namespace fkml = cppunivariate::fkml;

static fkml::SampleDecision decide(std::initializer_list<double> x) {
  return fkml::classify_sample({x.begin(), x.size()});
}

int main() {
  typedef fkml::SampleCase Case;
  const double tiny = std::numeric_limits<double>::denorm_min();
  const double big = std::numeric_limits<double>::max();
  if (decide({}).kind != Case::invalid ||
      decide({1, NAN}).kind != Case::invalid ||
      decide({INFINITY, 2}).kind != Case::invalid) return 1;
  if (decide({1}).kind != Case::unbounded ||
      decide({1, 1}).kind != Case::unbounded ||
      decide({-0., 0., tiny}).kind != Case::unbounded) return 2;
  if (decide({1, 0, 2, 0, 3}).kind != Case::attained_subhalf ||
      decide({-tiny, 0, tiny}).kind != Case::attained_subhalf) return 3;
  const auto pair = decide({7, 2, 7, 2, 2, 7});
  if (pair.kind != Case::balanced_uniform || pair.minimum != 2 ||
      pair.maximum != 7 || pair.multiplicity != 3 || pair.divisor != 2 ||
      decide({-big, big}).kind != Case::balanced_uniform ||
      decide({0, tiny}).kind != Case::balanced_uniform) return 4;
  const auto middle = decide({1, 0, -1, 0});
  if (middle.kind != Case::attained_half || middle.divisor != 8 ||
      middle.mode != 0 || middle.multiplicity != 2) return 5;
  if (decide({4, 0, 0, 5}).kind != Case::attained_half ||
      decide({0, -5, -4, 0}).kind != Case::attained_half) return 6;
  const auto extreme = decide({0, 0, 1, 3});
  if (extreme.kind != Case::needs_comparison || extreme.divisor != 2 ||
      extreme.mode != 0 ||
      decide({-1, 0, 0, 4}).kind != Case::needs_comparison ||
      decide({-big, 0, 0, big}).kind != Case::needs_comparison ||
      decide({0, 0, tiny, 2*tiny}).kind != Case::needs_comparison) return 7;
  return 0;
}
