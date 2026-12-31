// Bounded joint and single-hold coefficient certification. See kumar64.md.
#pragma once
#include "exact64.hpp"
#include "nbinom_cut.hpp"

namespace certified64::kumar {
enum class Hold { Neither, A, B };
struct Work { unsigned bits = 0, probes = 0; };

namespace detail {
typedef counts::nb::Int Int;
typedef counts::nb::Rat Rat;
typedef counts::nb::Bounds Box;
typedef std::uint64_t Word;
constexpr Word one = Word(1023) << 52;
constexpr Word infinity = Word(2047) << 52;

inline double value(Word w) {
  double x;
  std::memcpy(&x, &w, sizeof x);
  return x;
}

// Exact nearest-even rounding of a nonnegative rational. The significand
// can carry into the next binade, including the overflow sentinel.
inline Word nearest(Int p, Int q) {
  if (p == 0) return 0;
  int e = int(boost::multiprecision::msb(p)) - int(boost::multiprecision::msb(q));
  if (e >= 0 ? p < (q << e) : (p << -e) < q) --e;
  if (e > 1023) return infinity;
  e = std::max(e, -1022);
  if (e <= 52) p <<= 52-e;
  else q <<= e-52;
  Int z = p/q;
  const Int twice = 2*(p%q);
  if (twice > q || (twice == q && (z & 1) != 0)) ++z;
  return (Word(e+1022) << 52) + z.convert_to<Word>();
}

inline Box product(const Box& a, const Box& b) {
  const Int ll = a.lo*b.lo, lh = a.lo*b.hi, hl = a.hi*b.lo, hh = a.hi*b.hi;
  return {std::min({ll,lh,hl,hh}), std::max({ll,lh,hl,hh})};
}

struct Grid {
  unsigned bits;
  Int unit;
  explicit Grid(unsigned p) : bits(p), unit(Int(1) << p) {}

  // Enclose unit*exp(-t/unit) between integers by range
  // reduction, an alternating series and outward-rounded squaring.
  Box exponential(const Int& t) const {
    if (t >= bits*unit) return {0,1};  // e > 2
    unsigned k = 0;
    while (t > (unit << k)) ++k;
    const Int x = t >> k;
    Int term = unit, sum = unit;
    unsigned j = 0;
    while (term != 0) {
      ++j;
      term = ((term*x) >> bits)/j;
      if (j & 1) sum -= term;
      else sum += term;
    }
    // Each truncated term misses by <2 grid units (the first is exact,
    // subsequent errors contract by at least 1/2). The first zero term
    // bounds the remaining alternating tail. Rounding x costs at most 1.
    const Int slack = 2*j+1;
    Box q{sum-slack, sum+slack};
    if (q.lo < 0) q.lo = 0;
    if (q.hi > unit) q.hi = unit;
    for (unsigned i=0; i<k; ++i) {
      q.lo = (q.lo*q.lo) >> bits;
      q.hi = (q.hi*q.hi+unit-1) >> bits;
    }
    return q;
  }

  Box log_gap(const Box& q) const {
    // -log(1-q) is increasing. For tiny q, the elementary bounds
    // q <= -log(1-q) <= q/(1-q) save a full logarithm.
    if (q.hi*q.hi <= unit)
      return {q.lo, (q.hi*unit+unit-q.hi-1)/(unit-q.hi)};
    return {counts::nb::log_bounds(Rat(unit,unit-q.lo),bits).lo,
            counts::nb::log_bounds(Rat(unit,unit-q.hi),bits).hi};
  }
};

struct Probe {
  Box g{0,0};
  int sign = 0;
};

struct Problem : Grid {
  Hold hold;
  Int fixed, n;
  std::vector<Box> distances;
  Work& work;

  Problem(unsigned p, Hold h, Work& w) : Grid(p), hold(h), work(w) {}

  bool prepare(cppunivariate::span xs, Word held) {
    n = unit*xs.size();
    if (hold != Hold::Neither) {
      const auto d = exact::unpack(held);
      const Int v = Int(d.mantissa) << (d.shift+bits);
      fixed = v >> 1074;
      if ((fixed << 1074) != v) return false;
    }
    distances.reserve(xs.size());
    for (double x : xs) {
      const auto d = exact::unpack(exact::bits(x));
      const Rat reciprocal(Int(1) << (1074-d.shift), d.mantissa);
      distances.push_back(counts::nb::log_bounds(reciprocal,bits));
    }
    return true;
  }

  // Clear the positive denominator G in the joint score. G, H and T
  // have one grid factor each, the final score has two.
  std::optional<Probe> probe(const Int& a) {
    ++work.probes;
    Probe out;
    Box t{0,0}, h{0,0};
    for (const auto& z : distances) {
      const Int lo = (a*z.lo) >> bits, hi = (a*z.hi+unit-1) >> bits;
      const Box q{exponential(hi).lo, exponential(lo).hi};
      if (q.hi >= unit) return std::nullopt;
      if (hold != Hold::B) {
        const auto g = log_gap(q);
        out.g.lo += g.lo;
        out.g.hi += g.hi;
      }
      if (hold == Hold::A) continue;
      t.lo += lo;
      t.hi += hi;
      h.lo += lo*q.lo/(unit-q.lo);
      h.hi += (hi*q.hi+unit-q.hi-1)/(unit-q.hi);
    }
    if (hold == Hold::A) return out;
    const Box g = hold == Hold::B ? Box{unit,unit} : out.g;
    const Int numerator = hold == Hold::B ? fixed : n;
    const auto base = product({n-t.hi,n-t.lo},g);
    const auto slope = product({numerator-g.hi,numerator-g.lo},h);
    if (base.lo+slope.lo > 0) out.sign = 1;
    if (base.hi+slope.hi < 0) out.sign = -1;
    return out;
  }

  Result<2> finish(Word a, Word b) const {
    if (a == infinity || b == infinity) return {Status::OutOfRange};
    return {Status::Certified, std::array<double,2>{value(a),value(b)}, a != 0 && b != 0};
  }

  Result<2> solve(Word held) {
    if (hold == Hold::A) {
      const auto p = probe(fixed);
      if (!p || p->g.hi <= 0) return {};
      const Word b = nearest(n,p->g.hi);
      if (b == infinity) return {Status::OutOfRange};
      if (p->g.lo > 0 && nearest(n,p->g.lo) == b) return finish(held,b);
      return {};
    }
    Int lo = 0, hi = hold == Hold::B && fixed < unit ? fixed : unit;
    Int g_left = 0, g_right = 0;
    bool bracketed = false;
    for (unsigned i=0; i<2304; ++i) {
      const Int a = bracketed ? Int((lo+hi)/2) : hi;
      if (a == lo) return {};
      const auto p = probe(a);
      if (!p || !p->sign) return {};
      if (p->sign > 0) {
        lo = a;
        if (hold == Hold::Neither) {
          g_left = p->g.hi;
          if (g_left > 0 && nearest(n,g_left) == infinity) return {Status::OutOfRange};
        }
        if (!bracketed) { hi *= 2; continue; }
      } else {
        bracketed = true;
        hi = a;
        g_right = p->g.lo;
      }
      if (lo == 0) continue;
      const Word first = nearest(lo,unit);
      if (first != nearest(hi,unit)) continue;
      if (hold == Hold::B) return finish(first,held);
      // shape(a)=n/G(a) is increasing. Use the entire root bracket.
      if (g_left > 0 && g_right > 0) {
        const Word second = nearest(n,g_left);
        if (second == nearest(n,g_right)) return finish(first,second);
      }
    }
    return {};
  }
};
}  // namespace detail

[[nodiscard]] inline Result<2> fit(cppunivariate::span xs, Hold hold = Hold::Neither,
                                   double fixed = 0, Work* diagnostics = nullptr) {
  const auto word = exact::bits(fixed);
  if (diagnostics) *diagnostics = {};
  if (hold != Hold::Neither && hold != Hold::A && hold != Hold::B) return {Status::Invalid};
  if (xs.empty() || (hold != Hold::Neither && (!word || word >= detail::infinity)))
    return {Status::Invalid};
  bool constant = true;
  for (double x : xs) {
    const auto u = exact::bits(x);
    if (!u || u >= detail::one) return {Status::Invalid};
    if (u != exact::bits(xs[0])) constant = false;
  }
  if (constant && hold == Hold::Neither) return {Status::Unbounded};
  Work work;
  for (unsigned bits : {128u, 256u, 512u, 1280u, 2304u}) {
    work.bits = bits;
    detail::Problem problem(bits,hold,work);
    if (!problem.prepare(xs,word)) continue;
    const auto result = problem.solve(word);
    if (diagnostics) *diagnostics = work;
    if (result.status != Status::Unresolved) return result;
  }
  return {};
}
}  // namespace certified64::kumar
