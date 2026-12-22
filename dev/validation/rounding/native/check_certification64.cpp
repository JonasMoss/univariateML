#include "fit64.hpp"
#include <cassert>
#include <cstdio>

#ifdef NDEBUG
#error "Run these checks with assertions enabled"
#endif

int main() {
  typedef certified64::Family Family;
  typedef certified64::Free Free;
  typedef certified64::Status Status;
  typedef certified64::Sign Sign;
  const double data[] = {1.,2.,3.,5.,7.};
  const cppunivariate::span x{data,5};
  for (Family f : {Family::Weibull,Family::Frechet,Family::Gumbel,
                   Family::Logistic,Family::LogLogistic}) {
    const auto pair = certified64::fit(x,f);
    assert(pair.status == Status::Certified && pair.coefficients);
    assert(certified64::fit({data,1},f).status == Status::Unbounded);
    const bool real = f==Family::Gumbel || f==Family::Logistic;
    for (Free free : {Free::Center,real ? Free::Spread : Free::Shape}) {
      const auto one = certified64::fit_held(x,f,free,1.25);
      assert(one.status == Status::Certified && one.coefficients);
    }
  }
  assert(certified64::fit(x,Family::Frechet,.25).coefficients);
  assert(certified64::fit(x,Family::Logistic,.25).status == Status::Invalid);
  assert(!certified64::fit({data,1},Family::Gumbel).coefficients);
  assert(!certified64::fit_held(x,Family::Logistic,Free::Shape,1.).coefficients);
  assert(!certified64::detail::finish<1>(profile32::Status::Proposal,{1.}).coefficients);
  const double wide[] = {0x1p-700,1.};
  assert(certified64::fit({wide,2},Family::Weibull).coefficients);
  for (double bad : {INFINITY,NAN}) {
    const double invalid[] = {wide[0],bad};
    assert(certified64::fit({invalid,2},Family::Weibull).status==Status::Invalid);
  }
  const auto retry = certified64::fit({wide,2},Family::Frechet,-1.);
  assert(retry.status == Status::Unresolved && !retry.coefficients);
  // Even a certified normalized pair cannot be silently rounded again.
  const double tiny[] = {0x1p-1074,0x1p-1073};
  for (Family f : {Family::Weibull,Family::Frechet,Family::Gumbel,
                   Family::Logistic,Family::LogLogistic}) {
    const auto small = certified64::fit({tiny,2},f);
    assert(small.status == Status::Unresolved && !small.coefficients);
  }
  const double clipped[] = {-0x1p900,1.,0x1p900};
  assert(!certified64::fit({clipped,3},Family::Logistic).coefficients);
  assert(std::fesetround(FE_DOWNWARD) == 0);
  assert(!certified64::inside({1.,0.},0.));
  assert(!certified64::fit(x,Family::Logistic).coefficients);
  assert(!certified64::fit_held(x,Family::Gumbel,Free::Center,1.).coefficients);
  assert(std::fesetround(FE_TONEAREST) == 0);
#if defined(__SSE__)
  const unsigned csr = _mm_getcsr();
  _mm_setcsr(csr | 0x8000u);
  assert(!certified64::fit(x,Family::Weibull).coefficients);
  _mm_setcsr(csr);
#endif
  assert(certified64::cell(1.).contains(Sign::Equal,Sign::Equal));
  assert(!certified64::cell(1.).contains(Sign::Unknown,Sign::Below));
  assert(!certified64::cell(-0.).contains(Sign::Above,Sign::Equal));
  assert(!certified64::inside({NAN,0.},0.));
  assert(!certified64::inside({1.,INFINITY},0.));
  assert(!certified64::inside({1.,0.},-1.));
  assert(!certified64::inside({1.,0.},NAN));

  double hi,lo,radius;
  while (std::scanf("%la %la %la",&hi,&lo,&radius)==3)
    std::printf("%d\n",int(certified64::inside({hi,lo},radius)));
}
