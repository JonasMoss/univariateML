// Joint count-model research pilot. Optional Boost.Multiprecision dependency.
#pragma once
#include "exact64.hpp"
#include "nbinom_cut.hpp"
#include "pig_cut.hpp"
#include <vector>

namespace certified64::counts {
enum class Model { Pig, NegativeBinomial };
enum class Verdict { Certified, Excluded, Unresolved, Invalid, Multiple, Unattained };

// Optional diagnostics accumulated across verification and search.
struct Work : nb::LogWork { unsigned passes = 0, cuts = 0; };

namespace detail {
typedef boost::multiprecision::cpp_int Int;
typedef boost::multiprecision::cpp_rational Rat;
typedef std::uint64_t Word;
constexpr Word low = Word(1023-64) << 52;
constexpr Word high = Word(1023+64) << 52;

inline Rat cut(Word word) {
  const auto d = exact::unpack(word);
  const Int odd = 2*d.mantissa+1;
  if (d.shift >= 1075) return Rat(odd << (d.shift-1075));
  return Rat(odd, Int(1) << (1075-d.shift));
}

struct Sample {
  Work* work;
  explicit Sample(Work* w = nullptr) : work(w) {}
  std::size_t n;
  Rat mean;
  std::vector<std::size_t> freq, tail;

  std::optional<Status> prepare(cppunivariate::ispan xs) {
    if (xs.empty()) return Status::Invalid;
    n = xs.size();
    if (n > 2147483647) return Status::Unresolved;
    std::uint64_t total = 0;
    Int squares = 0;
    int maximum = 0;
    static_assert(std::numeric_limits<int>::digits <= 31);
    if (work) ++work->passes;
    for (int x : xs) {
      if (x < 0) return Status::Invalid;
      total += x;
      squares += std::uint64_t(x)*x;
      maximum = std::max(maximum, x);
    }
    if (!total) return Status::Multiple;
    if (n*(squares-total) <= Int(total)*total) return Status::Unattained;
    if (maximum > 256) return Status::Unresolved;
    mean = Rat(total, n);
    freq.assign(maximum+1, 0);
    std::size_t degree = 0;
    if (work) ++work->passes;
    for (int x : xs)
      if (freq[x]++ == 0) degree += x;
    if (degree > 1024) return Status::Unresolved;
    tail.resize(maximum);
    std::size_t remaining = n;
    for (std::size_t j = 0; j < tail.size(); ++j) {
      remaining -= freq[j];
      tail[j] = remaining;
    }
    return std::nullopt;
  }

  std::optional<int> sign(Model model, int coord, Word word) const {
    if (work) ++work->cuts;
    const Rat q = cut(word);
    if (model == Model::Pig) {
      if (coord == 0) return (mean > q) - (mean < q);
      return shape_sign(freq, mean, q);
    }
    if (coord == 0) return nb::size_sign(tail, n, mean, q, work);
    if (q >= 1) return -1;
    return nb::size_sign(tail, n, mean, mean*q/(1-q), work);
  }
};

// True iff the nearest-even word lies above w.
template<class Sign>
inline std::optional<bool> above(Sign sign, Word w) {
  const auto c = sign(w);
  if (!c) return std::nullopt;
  return *c > 0 || (*c == 0 && (w & 1));
}

template<class Sign>
inline std::optional<Word> search(Sign sign, Word seed) {
  Word lo = low, hi = high;
  if (lo <= seed && seed <= hi) {
    // Probe distances 1,2,4,... from the proposal. Only signs discard words.
    const auto up = above(sign, seed);
    if (!up) return std::nullopt;
    if (*up) {
      if (seed == hi) return std::nullopt;
      lo = seed+1;
      for (Word step = 1; step < hi-seed; step *= 2) {
        const auto more = above(sign, seed+step);
        if (!more) return std::nullopt;
        if (!*more) { hi = seed+step; break; }
        lo = seed+step+1;
      }
    } else {
      hi = seed;
      for (Word step = 1; step <= seed-lo; step *= 2) {
        const auto more = above(sign, seed-step);
        if (!more) return std::nullopt;
        if (*more) { lo = seed-step+1; break; }
        hi = seed-step;
      }
    }
  }
  while (lo < hi) {
    const Word mid = lo+(hi-lo)/2;
    const auto up = above(sign, mid);
    if (!up) return std::nullopt;
    if (*up) lo = mid+1;
    else hi = mid;
  }
  // Search may have clipped at a budget endpoint. Replay both cuts.
  const auto l = above(sign, lo-1), r = above(sign, lo);
  if (!l || !r || !*l || *r) return std::nullopt;
  return lo;
}
}  // namespace detail

inline Result<2> fit(Model model, cppunivariate::ispan xs, std::array<double,2> seed = {},
                     Work* work = nullptr) {
  detail::Sample sample(work);
  if (auto stop = sample.prepare(xs)) return {*stop};
  std::array<double,2> out;
  for (int i = 0; i < 2; ++i) {
    const auto w = detail::search([&](detail::Word u) { return sample.sign(model,i,u); },
                                  exact::bits(seed[i]));
    if (!w) return {Status::Unresolved};
    std::memcpy(&out[i], &*w, sizeof(double));
  }
  return {Status::Certified, out};
}

inline Verdict verify(Model model, cppunivariate::ispan xs, std::array<double,2> candidate,
                     Work* work = nullptr) {
  detail::Sample sample(work);
  if (auto stop = sample.prepare(xs)) {
    switch (*stop) {
      case Status::Invalid: return Verdict::Invalid;
      case Status::Multiple: return Verdict::Multiple;
      case Status::Unattained: return Verdict::Unattained;
      default: return Verdict::Unresolved;
    }
  }
  for (double z : candidate)
    if (!(z > 0) || !std::isfinite(z)) return Verdict::Excluded;
  if (model == Model::NegativeBinomial && candidate[1] > 1) return Verdict::Excluded;
  for (double z : candidate)
    if (exact::bits(z) < detail::low || exact::bits(z) > detail::high) return Verdict::Unresolved;
  for (int i = 0; i < 2; ++i) {
    const auto w = exact::bits(candidate[i]);
    const auto sign = [&](detail::Word u) { return sample.sign(model,i,u); };
    const auto l = detail::above(sign,w-1), r = detail::above(sign,w);
    if (!l || !r) return Verdict::Unresolved;
    if (!*l || *r) return Verdict::Excluded;
  }
  return Verdict::Certified;
}
}  // namespace certified64::counts
