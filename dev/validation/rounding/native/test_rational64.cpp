// Regression cases shared with StudentScaleChecks.lean and test_fatigue.py.
#include "rational64.hpp"
#include <cassert>

namespace c = certified64;
typedef c::Status Status;
typedef c::StudentLaw Law;

template<std::size_t N>
void rejected(c::Result<N> r, Status s) {
  assert(r.status==s && !r.coefficients && !r.in_domain);
}

template<std::size_t N>
void accepted(c::Result<N> r, std::array<double,N> values, bool valid=true) {
  assert(r.status==Status::Certified && r.coefficients && r.in_domain==valid);
  for (std::size_t i=0; i<N; ++i)
    assert(c::exact::bits((*r.coefficients)[i])==c::exact::bits(values[i]));
}

int main() {
  constexpr double tiny = std::numeric_limits<double>::denorm_min();
  constexpr double top = std::numeric_limits<double>::max();
  const double x[]{1,16};
  accepted(c::student_scale({x,1},-0x1p-53,1),{1.});
  accepted(c::student_scale({x,1},-0x1.8p-52,1),{0x1.0000000000002p0});
  accepted(c::student_scale({x,2},0,1),{4.});
  accepted(c::fatigue({x,2}),{1.5,4.});
  const double half[]{2,3,3};
  accepted(c::student_scale({half+1,2},2,1,Law::Half),{1.});
  accepted(c::half_student({half,3},1),{2.,0x1.279a74590331cp-1});
  accepted(c::student_scale({half+1,2},2,.5,Law::Half),{1.});
  const double ht[]{1,3};
  accepted(c::half_student({ht,2},2),{1.,1.});
  const double t[]{-1,1};
  accepted(c::student_scale({t,2},0,4),{1.});
  accepted(c::student_scale({t,2},0,4,Law::Standardized),{0x1.6a09e667f3bcdp0});
  rejected(c::student_scale({t,2},0,2,Law::Standardized),Status::Invalid);
  rejected(c::student_scale({t,2},0,2,Law::Half),Status::Invalid);
  rejected(c::student_scale({t,2},0,INFINITY),Status::Invalid);
  rejected(c::half_student({t,2},0),Status::Invalid);
  rejected(c::fatigue({t,2}),Status::Invalid);
  rejected(c::fatigue({half+1,2}),Status::Unbounded);
  rejected(c::fatigue({half,3},2),Status::Invalid);
  const double y[]{-0.,0.,tiny,tiny,tiny};
  rejected(c::half_student({y+1,2},1),Status::Unattained);
  rejected(c::half_student({y,3},1),Status::Unbounded);
  rejected(c::student_scale({y,2},0,4,Law::Standardized),Status::Unbounded);
  accepted(c::half_student({y,5},1),{0.,0.},false);
  accepted(c::half_student({y+1,3},1),{0.,tiny});
  accepted(c::fatigue({y+1,2},-top),{0.,top},false);
  const double high[]{top,top/2};
  rejected(c::student_scale({high,1},-0x1p970,1),Status::OutOfRange);
  rejected(c::fatigue({high,2},-top),Status::OutOfRange);
  for (const auto unit : {0x1.0000000000001p0,0x1.0000000000003p0}) {
    const double halfway[]{0.,8*unit};
    accepted(c::fatigue({halfway,2},-unit),{0x1.279a74590331cp0,3*unit});
  }

  std::vector<double> large(c::rational::max_n+1,1.);
  large.back() = 2.;
  const cppunivariate::span oversized{large.data(),large.size()};
  rejected(c::fatigue(oversized),Status::Unresolved);
  rejected(c::student_scale(oversized,0,1),Status::Unresolved);
  rejected(c::half_student(oversized,1),Status::Unbounded);
  large.back() = NAN;
  rejected(c::fatigue(oversized),Status::Invalid);

  // Even a late exhausted comparison must suppress the entire answer.
  int calls = 0;
  const auto failed = c::rational::search([&](const c::rational::Number& z) {
    return ++calls==60 ? z+c::rational::Number::failed() : z;
  });
  rejected(failed,Status::Unresolved);
}
