// Standalone, untrusted U1 witness producer. Only use a result after checking
// its record against the original request with the independent Lean verifier.
#include "../native/fit64.hpp"
#include <boost/multiprecision/cpp_bin_float.hpp>
#include <charconv>
#include <cmath>
#include <cstdint>
#include <cstring>
#include <iostream>
#include <sstream>
#include <string>
#include <string_view>
#include <vector>

namespace {
typedef boost::multiprecision::cpp_bin_float_100 Real;
typedef boost::multiprecision::cpp_int Integer;
typedef std::uint64_t Word;
const Integer grid("100000000000000000000000000");
const Integer limit("10000000000000000000000000000000000000000");

struct Box {
  Integer lo, hi;
};

std::ostream& operator<<(std::ostream& out, const Box& box) {
  return out << ' ' << box.lo << ' ' << box.hi;
}

Integer scaled_floor(const Real& x) {
  return floor(x * Real(grid)).convert_to<Integer>();
}

Box log_box(const Real& z) {
  const auto i = scaled_floor(z);
  return {i - 1, i + 2};
}

// Covers 6 34 requires both log endpoints and both power arguments
// within [-6,6]. This also keeps the emitted numerators well below 10^40.
bool power(std::ostream& out, const Integer& k, const Box& z) {
  const Integer g2 = grid * grid;
  if (z.lo < -6 * grid || z.hi > 6 * grid ||
      k * z.lo < -6 * g2 || k * z.hi > 6 * g2) return false;
  const Real factor = Real(k) / Real(g2);
  out << Box{scaled_floor(exp(factor * Real(z.lo))) - 1,
             scaled_floor(exp(factor * Real(z.hi))) + 2};
  return true;
}

bool probe(std::ostream& out, const Integer& k, const std::vector<Box>& zs,
           const Real& cut) {
  if (k <= 0 || k >= limit) return false;
  out << ' ' << k;
  for (const auto& z : zs)
    if (!power(out, k, z)) return false;
  const auto cut_log = log_box(log(cut));
  out << cut_log;
  return power(out, k, cut_log);
}

Real midpoint(double x, double toward) {
  // Form the dyadic midpoint before taking any logarithm.
  return (Real(x) + Real(std::nextafter(x, toward))) / 2;
}

bool refine(const std::vector<Real>& logs, Real mean, Real& lo, Real& hi) {
  for (int i = 0; i < 84; ++i) {
    const Real k = (lo + hi) / 2;
    Real sum = 0, weighted = 0;
    for (const auto& z : logs) {
      if (abs(k * z) > 7) return false;
      const Real w = exp(k * z);
      sum += w;
      weighted += w * z;
    }
    if (1 / k + mean > weighted / sum) lo = k;
    else hi = k;
  }
  return true;
}

bool witness(std::ostream& out, cppunivariate::span xs, double shape, double scale) {
  if (!(shape > 0 && shape < 1e14 && scale > 0.002 && scale < 404)) return false;
  std::vector<Real> logs;
  std::vector<Box> zs;
  Real mean = 0;
  for (double x : xs) {
    if (!(x > 0.002 && x < 404)) return false;
    logs.push_back(log(Real(x)));
    mean += logs.back();
    zs.push_back(log_box(logs.back()));
    out << zs.back();
  }
  mean /= xs.size();

  // Bisect the decreasing profile score inside the proposed shape cell.
  // At shape < 10^14 the cell width is at most 1/64, so 84 steps
  // leave less than one grid unit. Widen as in check_weibull.py.
  Real lo = midpoint(shape, 0), hi = midpoint(shape, INFINITY);
  if (!refine(logs, mean, lo, hi)) return false;
  return probe(out, scaled_floor(lo) - 10000, zs, midpoint(scale, 0)) &&
         probe(out, scaled_floor(hi) + 10000, zs, midpoint(scale, INFINITY));
}

#include "exact.hpp"
#include "inverse.hpp"
#include "rectangle.hpp"

std::string profile_reply(cppunivariate::span xs, certified64::Family family,
                          double threshold) {
  using certified64::Family;
  const auto result = certified64::fit(xs, family, threshold);
  if (result.status != certified64::Status::Certified || !result.coefficients ||
      !result.in_domain) return "defer";
  const auto [first, second] = *result.coefficients;
  if (!std::isfinite(first) || !std::isfinite(second) || second <= 0 ||
      (family != Family::Gumbel && family != Family::Logistic && first <= 0))
    return "defer";
  std::ostringstream out;
  out << "ok " << certified64::exact::bits(first) << ' '
      << certified64::exact::bits(second) << " 1";
  bool ready = false;
  switch (family) {
    case Family::Weibull:
      ready = witness(out, xs, first, second);
      break;
    case Family::Frechet:
    case Family::Gumbel:
      ready = inverse_witness(out, xs, first, second, family == Family::Frechet, threshold);
      break;
    case Family::Logistic:
    case Family::LogLogistic:
      ready = rectangle(out, xs, first, second, family == Family::LogLogistic);
      break;
    default: break;
  }
  return ready ? out.str() : "defer";
}

bool number(std::string_view& rest, Word& value) {
  if (rest.empty() || rest.front() != ' ') return false;
  rest.remove_prefix(1);
  const auto token = rest.substr(0, rest.find(' '));
  if (token.empty() || (token.size() > 1 && token.front() == '0')) return false;
  const auto end = token.data() + token.size();
  const auto parsed = std::from_chars(token.data(), end, value);
  rest.remove_prefix(token.size());
  return parsed.ec == std::errc{} && parsed.ptr == end;
}

std::string reply(const std::string& line) {
  using certified64::Family;
  std::string_view rest(line);
  if (rest.substr(0, 3) != "U1 ") return "error";
  rest.remove_prefix(3);
  const auto name = rest.substr(0, rest.find(' '));
  rest.remove_prefix(name.size());
  Word n, fixed = 0;
  if (!number(rest, n) || n == 0 || n > 64) return "error";
  std::vector<Word> words(n);
  for (auto& word : words)
    if (!number(rest, word)) return "error";
  if (name == "frechet" || name == "normal_mean" || name == "normal_sd" ||
      name == "halfnormal_center" || name == "halfnormal_spread" ||
      name == "laplace" || name == "binomial" || name == "negbinomial" ||
      name == "discrete_laplace") {
    if (!number(rest, fixed)) return "error";
  }
  if (!rest.empty()) return "error";
  Family family;
  if (name == "weibull") family = Family::Weibull;
  else if (name == "gumbel") family = Family::Gumbel;
  else if (name == "frechet") family = Family::Frechet;
  else if (name == "logistic") family = Family::Logistic;
  else if (name == "loglogistic") family = Family::LogLogistic;
  else {
    const auto result = exact_reply(name, words, fixed);
    return result == "error" ? "error" : line + " " + result;
  }
  std::vector<double> xs;
  for (const auto word : words) xs.push_back(word_double(word));
  return line + " " + profile_reply({xs.data(), xs.size()}, family, word_double(fixed));
}
}  // namespace

int main() {
  constexpr std::size_t max_line = 65536;
  std::string line;
  char c;
  while (std::cin.get(c)) {
    if (c == '\n') {
      std::cout << (line.size() > max_line ? "error" : reply(line)) << '\n';
      line.clear();
    } else if (line.size() <= max_line) {
      line.push_back(c);
    }
  }
  if (!line.empty()) std::cout << "error\n";
  return std::cin.bad() || !std::cout ? 1 : 0;
}
