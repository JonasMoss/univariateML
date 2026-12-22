// Correctly rounded d/p/q for exp, weibull and logis. The proofs are in
// dev/research/evaluations/2026-12-22-rounded-dpqr.md; the random campaign is
// check.py beside it.
#define DOCTEST_CONFIG_IMPLEMENT_WITH_MAIN
#include "doctest.h"
#include "cppunivariate/correct_rounding/dpqr.hpp"
#include "cppunivariate/distributions/exp/dpqr.hpp"
#include "cppunivariate/distributions/logis/dpqr.hpp"
#include "cppunivariate/distributions/weibull/dpqr.hpp"
#include <cfenv>
#include <cmath>
#include <cstring>
#include <limits>
#include <random>

namespace cr = cppunivariate::correct_rounding;
namespace dist = cppunivariate::distributions;
using cr::Ball;
using cr::Word;

namespace {
constexpr double kInf = std::numeric_limits<double>::infinity();
struct Row { int code; Word x, a, b, expected; };
const Row rows[] = {
#include "correct_rounding_reference.inc"
};
double number(Word w) { double v; std::memcpy(&v,&w,sizeof v); return v; }
Word word(double v) { Word w; std::memcpy(&w,&v,sizeof w); return w; }

cr::Result rounded(int code, double x, double a, double b) {
  const bool lower=code&16, log=code&32;
  switch (code&15) {
    case 0: return cr::dexp(x,a,log);
    case 4: return cr::pexp(x,a,lower,log);
    case 8: return cr::qexp(x,a,lower,log);
    case 1: return cr::dweibull(x,a,b,log);
    case 5: return cr::pweibull(x,a,b,lower,log);
    case 9: return cr::qweibull(x,a,b,lower,log);
    case 2: return cr::dlogis(x,a,b,log);
    case 6: return cr::plogis(x,a,b,lower,log);
    default: return cr::qlogis(x,a,b,lower,log);
  }
}
double current(int code, double x, double a, double b) {
  const bool lower=code&16, log=code&32;
  switch (code&15) {
    case 0: return dist::dexp(x,a,log);
    case 4: return dist::pexp(x,a,lower,log);
    case 8: return dist::qexp(x,a,lower,log);
    case 1: return dist::dweibull(x,a,b,log);
    case 5: return dist::pweibull(x,a,b,lower,log);
    case 9: return dist::qweibull(x,a,b,lower,log);
    case 2: return dist::dlogis(x,a,b,log);
    case 6: return dist::plogis(x,a,b,lower,log);
    default: return dist::qlogis(x,a,b,lower,log);
  }
}

int wrong_rows() {
  int wrong=0;
  for (const auto &r : rows) {
    const auto got=rounded(r.code,number(r.x),number(r.a),number(r.b));
    if (got.status!=cr::Status::Rounded || word(got.value)!=r.expected) {
      ++wrong;
      if (wrong<=5) MESSAGE("code ",r.code," x ",number(r.x)," a ",number(r.a)," b ",number(r.b),
                            " got ",got.value," expected ",number(r.expected));
    }
  }
  return wrong;
}

template <std::size_t M, std::size_t N> Ball<M> widened(const Ball<N> &a) {
  Ball<M> out;
  for (std::size_t i=0; i<N; ++i) out.magnitude[i]=a.magnitude[i];
  out.exponent=a.exponent; out.negative=a.negative;
  return cr::normalized(out);
}
// The centre of a, moved by `part`/8 of its radius, as an exact wide ball.
template <std::size_t N> Ball<8> point(const Ball<N> &a, int part) {
  auto shift=cr::from_integer<8>(a.radius,a.exponent-3);
  shift=cr::multiply(shift,cr::from_integer<8>(static_cast<Word>(part<0 ? -part : part),0,part<0));
  return cr::add(widened<8>(a),shift);
}
// v (a much narrower ball) lies inside a: |v-c| <= r + the radius of v, up to 2^-300.
template <std::size_t N> bool contains(const Ball<N> &a, const Ball<8> &v) {
  if (!a.ok || !v.ok) return !a.ok;
  auto d=cr::subtract(v,widened<8>(a));
  if (d.exact_zero()) return true;
  d.negative=false;
  const auto excess=cr::subtract(d,cr::from_integer<8>(a.radius,a.exponent));
  return excess.negative || !excess.signed_nonzero();
}

struct Balls {
  std::mt19937_64 rng{118};
  Ball<2> draw(int low, int high) {
    Ball<2> a;
    a.magnitude={rng(),rng()|(Word(1)<<63)};
    if (rng()%4==0) a.magnitude={0,(rng()<<11)|(Word(1)<<63)};
    a.exponent=low+static_cast<int>(rng()%static_cast<Word>(high-low+1))-128;
    a.radius=rng()%3 ? rng()>>(8+rng()%56) : 0;
    a.negative=rng()&1;
    if (rng()%8==0) { a.radius|=1; a.magnitude[1]>>=rng()%64; }  // not normalized
    return a;
  }
  int part() { return static_cast<int>(rng()%17)-8; }
};
}  // namespace

TEST_CASE("log 2 table is the floor of 2^4096 log 2") {
  // 2 atanh(1/3) in 4224-bit balls.
  auto power=cr::divide_small(cr::from_integer<66>(2),3), sum=power;
  for (std::uint32_t k=3; k<2700; k+=2) {
    power=cr::divide_small(power,9);
    sum=cr::add(sum,cr::divide_small(power,k));
  }
  sum=cr::widen(sum,-4220);  // the remaining terms are below 9^-1349
  Ball<66> table;
  for (std::size_t i=0; i<64; ++i) table.magnitude[i]=cr::log2_words[i];
  table.exponent=-4096;
  const auto rest=cr::subtract(sum,cr::normalized(table));
  CHECK(rest.signed_nonzero());
  CHECK_FALSE(rest.negative);
  const auto room=cr::subtract(cr::from_integer<66>(1,-4096),rest);
  CHECK((room.signed_nonzero() && !room.negative));
}

TEST_CASE("ball operations enclose the exact results") {
  Balls s;
  int misses=0, unknown=0;
  for (int i=0; i<200000; ++i) {
    const auto a=s.draw(-3,3), b=s.draw(s.rng()%2 ? -3 : -200,3);
    const auto x=point(a,s.part()), y=point(b,s.part());
    const auto k=static_cast<std::uint32_t>(s.rng()%1000+1);
    misses+=!contains(cr::add(a,b),cr::add(x,y));
    misses+=!contains(cr::multiply(a,b),cr::multiply(x,y));
    misses+=!contains(cr::divide_small(a,k),cr::divide_small(x,k));
    const auto q=cr::divide(a,b);
    unknown+=!q.ok;
    if (q.ok) misses+=!contains(q,cr::divide(x,y));
    const int e=static_cast<int>(s.rng()%200)-250;
    misses+=!contains(cr::widen(a,e),cr::add(x,cr::from_integer<8>(1,e,s.rng()&1)));
  }
  CHECK(misses==0);
  CHECK(unknown<20000);
}

TEST_CASE("elementary functions enclose their values at a higher precision") {
  Balls s;
  int misses=0, unknown=0;
  for (int i=0; i<30000; ++i) {
    auto a=s.draw(-90,-1);
    a.radius>>=s.rng()%40;
    const auto x=point(a,s.part());
    const auto e=cr::expm1_small(a);
    unknown+=!e.ok;
    misses+=!contains(e,cr::expm1_small(x));
    auto big=s.draw(-5,20);
    big.radius>>=30;
    const auto E=cr::exp_ball(big);
    unknown+=!E.ok;
    misses+=!contains(E,cr::exp_ball(point(big,s.part())));
    auto y=s.draw(-500,500);
    y.negative=false; y.radius>>=20;
    const auto L=cr::log_ball(y);
    unknown+=!L.ok;
    misses+=!contains(L,cr::log_ball(point(y,s.part())));
    const auto l=cr::log1p_ball(a);
    if (l.ok) misses+=!contains(l,cr::log1p_ball(x));
  }
  CHECK(misses==0);
  CHECK(unknown<3000);
}

TEST_CASE("rounding agrees with hardware products, quotients and sums") {
  std::mt19937_64 rng(7);
  int wrong=0, undecided=0;
  for (int i=0; i<300000; ++i) {
    const int spread=i%2 ? 1000 : 5;
    const double a=std::ldexp(static_cast<double>(rng()>>11),static_cast<int>(rng()%static_cast<Word>(spread))-553);
    const double b=std::ldexp(static_cast<double>((rng()>>11)|1),static_cast<int>(rng()%static_cast<Word>(spread))-553);
    double v=0;
    const auto A=cr::from_double<4>(a), B=cr::from_double<4>(b);
    wrong+=!cr::round_ball(cr::multiply(A,B),v) || v!=a*b;
    if (cr::round_ball(cr::divide(A,B),v)) wrong+=v!=a/b; else ++undecided;
    const double c=std::ldexp(b,static_cast<int>(rng()%120)-60);
    if (cr::round_ball(cr::subtract(A,cr::from_double<4>(c)),v)) wrong+=v!=a-c; else ++undecided;
  }
  CHECK(wrong==0);
  CHECK(undecided==0);
}

TEST_CASE("ties go to even and an omitted term decides them") {
  double v=0;
  auto tie=cr::from_integer<2>((Word(1)<<53)+1);
  CHECK(cr::round_ball(tie,v)); CHECK(v==0x1p53);
  CHECK(cr::round_ball(cr::add_tiny(tie,1),v)); CHECK(v==0x1p53+2);
  CHECK(cr::round_ball(cr::add_tiny(cr::negate(tie),1),v)); CHECK(v==-0x1p53);
  CHECK(cr::round_ball(cr::add_tiny(cr::negate(tie),-1),v)); CHECK(v==-0x1p53-2);
  tie.radius=1;
  CHECK_FALSE(cr::round_ball(tie,v));
  CHECK(cr::round_ball(cr::from_integer<2>(1,-1075),v)); CHECK(v==0);
  CHECK(cr::round_ball(cr::add_tiny(cr::from_integer<2>(1,-1075),1),v)); CHECK(v==0x1p-1074);
  CHECK(cr::round_ball(cr::from_integer<2>((Word(1)<<54)-1,970),v)); CHECK(v==kInf);
  CHECK(cr::round_ball(cr::add_tiny(cr::from_integer<2>((Word(1)<<54)-1,970),-1),v));
  CHECK(v==std::numeric_limits<double>::max());
  CHECK(cr::round_ball(cr::add_tiny(Ball<2>{},-1),v)); CHECK(word(v)==Word(1)<<63);
}

TEST_CASE("every reference row is correctly rounded") {
  CHECK(wrong_rows()==0);
}

TEST_CASE("the result does not depend on the floating-point rounding mode") {
  const int saved=std::fegetround();
  for (int mode : {FE_UPWARD,FE_DOWNWARD,FE_TOWARDZERO}) {
    REQUIRE(std::fesetround(mode)==0);
    const int wrong=wrong_rows();
    std::fesetround(saved);
    CHECK(wrong==0);
  }
}

TEST_CASE("exact values and boundaries match the package functions") {
  const double nan=std::numeric_limits<double>::quiet_NaN();
  int differ=0;
  for (int family=0; family<3; ++family)
    for (int function : {0,4,8})
      for (int flags : {0,16,32,48})
        for (double x : {-kInf,-1.0,-0.0,0.0,1.0,2.0,kInf,nan})
          for (double a : {-1.0,0.0,1.0,2.0,kInf,nan})
            for (double b : {-1.0,0.0,1.0,2.0,kInf,nan}) {
              const int code=family+function+flags;
              const auto got=rounded(code,x,a,b);
              const double old=current(code,x,a,b);
              const bool same=std::isnan(old) ? got.status==cr::Status::Invalid && std::isnan(got.value)
                  : got.status==cr::Status::Rounded && (got.value==old || std::fabs(got.value-old)<=1e-14*std::fabs(old));
              if (!same && ++differ<=10)
                MESSAGE("code ",code," x ",x," a ",a," b ",b," got ",got.value," package ",old);
            }
  CHECK(differ==0);
}

// The package functions against the oracle, in units of the last place.
TEST_CASE("package exp densities and logistic quantiles stay within two units in the last place") {
  namespace cr=cppunivariate::correct_rounding;
  namespace d=cppunivariate::distributions;
  const auto close=[](double value, double exact) {
    return std::fabs(value-exact)<=2*(std::nextafter(std::fabs(exact),INFINITY)-std::fabs(exact));
  };
  for (int i=0; i<=300; ++i) {
    const double offset=0.49*std::pow(10.0,-i/20.0);
    for (double p : {0.5-offset,0.5+offset}) for (bool lower : {false,true})
      CHECK(close(d::qlogis(p,0,1,lower,false),cr::qlogis(p,0,1,lower,false).value));
    const double rate=std::pow(10.0,i/2.0-75), x=(0.37+i*1.9)/rate;
    CHECK(close(d::dexp(x,rate,false),cr::dexp(x,rate,false).value));
  }
}
