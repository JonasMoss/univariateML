// Standalone, untrusted U1 witness producer. Only use a result after checking
// its record against the original request with the independent Lean verifier.
#include "../native/fit64.hpp"
#include <boost/multiprecision/cpp_bin_float.hpp>
#include <algorithm>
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

const Integer fine_grid = pow(Integer(10), 42);
const Integer fine_limit = pow(Integer(10), 62);

struct Box {
  Integer lo, hi;
};

std::ostream& operator<<(std::ostream& out, const Box& box) {
  return out << ' ' << box.lo << ' ' << box.hi;
}

Integer scaled_floor(const Real& x, const Integer& unit = grid) {
  return floor(x * Real(unit)).convert_to<Integer>();
}

Box log_box(const Real& z, const Integer& unit = grid) {
  const auto i = scaled_floor(z, unit);
  return {i - 1, i + 2};
}

struct ProbeGrid {
  const Integer& unit;
  const Integer& bound;
  int radius;
};

// Screen the residual bound on the proposed grid. Multiplication by
// n*k*grid (k is the positive integer numerator) clears the denominators
// of 1/shape + mean(z) - z[i]. The weight denominator is common too.
// Gumbel uses padded observation boxes here and exact points in Lean.
bool separated(const Integer& unit, const Integer& k, const std::vector<Box>& zs,
               const std::vector<Box>& weights, bool lower) {
  const Integer n = zs.size();
  Integer sum = 0, residual = 0;
  for (const auto& z : zs) sum += lower ? z.lo : z.hi;
  const Integer common = n * unit * unit + sum * k;
  for (std::size_t i = 0; i < zs.size(); ++i) {
    const Integer term = common - n * k * (lower ? zs[i].hi : zs[i].lo);
    const auto& w = weights[i];
    residual += term * ((lower == (term >= 0)) ? w.lo : w.hi);
  }
  return lower ? residual >= 0 : residual <= 0;
}

// Only the exponential arguments move. Keep the original log boxes for
// the data, score residual and public cut checks. Apply the same multiplier
// exp(-k * shift) to every weight and the cut power within this probe.
bool probe(std::ostream& out, const ProbeGrid& cfg, const Integer& k,
           const std::vector<Box>& zs,
           const Real& log_cut, bool logged, bool lower, bool& clear) {
  if (k <= 0 || k >= cfg.bound) return false;
  const Box cut_log = log_box(log_cut, cfg.unit);
  Integer low = cut_log.lo, high = cut_log.hi;
  for (const auto& z : zs) {
    low = std::min(low, z.lo);
    high = std::max(high, z.hi);
  }
  // LogCheck on Weibull and Fréchet still uses the original endpoints.
  // Gumbel uses exact observations and negative location cuts directly.
  if (logged && cfg.radius == 6 && (low < -6 * cfg.unit || high > 6 * cfg.unit)) return false;
  if (low <= -cfg.bound || high >= cfg.bound) return false;
  const Integer g2 = cfg.unit * cfg.unit;
  const Integer radius = cfg.radius * g2;
  Integer shift = 0;
  if (k * low < -radius || k * high > radius) {
    shift = (low + high) / 2;
    if (k * (low - shift) < -radius || k * (high - shift) > radius) return false;
    if (shift != 0) out << " shift " << shift;
  }
  const Real factor = Real(k) / Real(g2);
  auto power = [&](const Box& z) {
    return Box{scaled_floor(exp(factor * Real(z.lo - shift)), cfg.unit) - 1,
               scaled_floor(exp(factor * Real(z.hi - shift)), cfg.unit) + 2};
  };
  out << ' ' << k;
  std::vector<Box> weights;
  weights.reserve(zs.size());
  for (const auto& z : zs) {
    weights.push_back(power(z));
    out << weights.back();
  }
  out << cut_log << power(cut_log);
  clear = separated(cfg.unit, k, zs, weights, lower);
  return true;
}

// Move a probe farther from the root only when its residual sign is
// inconclusive. Never change the proposed public words. The verifier
// still checks both shape cuts, both residual signs and both scale cuts.
bool padded_probe(std::ostream& out, const ProbeGrid& cfg, const Real& root, const Real& edge,
                  const std::vector<Box>& zs, const Real& log_cut, bool logged, bool lower) {
  const Integer base = scaled_floor(root, cfg.unit);
  // For close observations the residual uncertainty from the transformed
  // sample is amplified by k² in the inferred root. Start on that scale.
  // At small shape a small absolute change in k can move the log
  // power mean across a public cut. Start closer and retain sign retries.
  Integer initial = cfg.radius == 16 && root < 0.01 ? 100 : 10000;
  if (cfg.unit == fine_grid && root > 1)
    initial *= ceil(root * root).convert_to<Integer>();
  std::string original;
  for (Integer pad = initial; pad < cfg.bound; pad *= 16) {
    Integer k = base;
    if (lower) k -= pad;
    else k += pad;
    if (!original.empty() && (lower ? Real(k) <= edge * Real(cfg.unit) : Real(k) >= edge * Real(cfg.unit)))
      break;
    std::ostringstream trial;
    bool clear = false;
    if (!probe(trial, cfg, k, zs, log_cut, logged, lower, clear)) break;
    if (clear) {
      out << trial.str();
      return true;
    }
    if (original.empty()) original = trial.str();
  }
  out << original;
  return !original.empty();
}

Real midpoint(double x, double toward) {
  // Form the dyadic midpoint before taking any logarithm.
  return (Real(x) + Real(std::nextafter(x, toward))) / 2;
}

bool refine(const std::vector<Real>& logs, Real mean, Real& lo, Real& hi) {
  const auto range = std::minmax_element(logs.begin(), logs.end());
  const Real mid = (*range.first + *range.second) / 2;
  // Keep the original bisection on already supported samples.
  const Real shift = hi * std::max(abs(*range.first), abs(*range.second)) > 6 ? mid : Real(0);
  for (int i = 0; i < 84; ++i) {
    const Real k = (lo + hi) / 2;
    Real sum = 0, weighted = 0;
    for (const auto& z : logs) {
      const Real t = k * (z - shift);
      if (abs(t) > 7) return false;
      const Real w = exp(t);
      sum += w;
      weighted += w * z;
    }
    if (1 / k + mean > weighted / sum) lo = k;
    else hi = k;
  }
  return true;
}

// Ordinary records retain their compact grid. Large k magnifies input
// uncertainty, small k can leave less than the initial pad inside its cell.
// Wide logged samples instead need a larger reduction factor in LogCheck.
bool scalar_witness(std::ostream& out, const std::vector<Real>& logs,
                    Real lo, Real hi, const Real& lower, const Real& upper, bool logged) {
  bool wide = logged && (abs(lower) >= 6 || abs(upper) >= 6);
  for (const auto& z : logs) wide = wide || (logged && abs(z) >= 6);
  const bool fine = hi > 1e6 || lo < 1e-4;
  if (fine) {
    // A Fréchet threshold can leave adjacent input words much closer
    // together than the scale cuts. Each probe has its own shift, so
    // test the span including just its own cut before widening the range.
    const auto ends = std::minmax_element(logs.begin(), logs.end());
    auto span = [&](const Real& cut) {
      return std::max(*ends.second, cut) - std::min(*ends.first, cut);
    };
    wide = wide || hi * std::max(span(lower), span(upper)) > 12;
  }
  const ProbeGrid cfg{fine ? fine_grid : grid, fine ? fine_limit : limit, wide ? 16 : 6};
  if (fine) out << (wide ? " finewide" : " fine");
  else if (wide) out << " wide";
  std::vector<Box> zs;
  Real mean = 0;
  for (const auto& z : logs) {
    mean += z;
    zs.push_back(log_box(z, cfg.unit));
    if (logged) out << zs.back();
  }
  const Real left = lo, right = hi;
  if (!refine(logs, mean / logs.size(), lo, hi)) return false;
  return padded_probe(out, cfg, lo, left, zs, lower, logged, true) &&
         padded_probe(out, cfg, hi, right, zs, upper, logged, false);
}

bool witness(std::ostream& out, cppunivariate::span xs, double shape, double scale) {
  if (!(shape > 0 && shape < 1e20 && scale > 0 &&
        std::isfinite(std::nextafter(scale, INFINITY)))) return false;
  std::vector<Real> logs;
  for (double x : xs) {
    if (!(x > 0)) return false;
    logs.push_back(log(Real(x)));
  }
  return scalar_witness(out, logs, midpoint(shape, 0), midpoint(shape, INFINITY),
                        log(midpoint(scale, 0)), log(midpoint(scale, INFINITY)), true);
}

#include "exact.hpp"
// For real-line families, express a large or small spread in its own
// binade. The decoder obtains this exact power of two from the spread word.
double witness_unit(std::ostream& out, double location, double spread) {
  if (std::isnormal(spread) && (spread > 0x1p40 ||
      (spread < 0x1p-40 && std::abs(location) < 0x1p-40))) {
    out << " scaled";
    return std::ldexp(1., std::ilogb(spread));
  }
  return 1.;
}

#include "inverse.hpp"
#include "rectangle.hpp"
#include "held_cuts.hpp"
#include "held_reflect.hpp"
#include "cauchy.hpp"
#include "asymmetric.hpp"
#include "huber.hpp"
#include "gompertz.hpp"

struct HeldModel {
  std::string_view name;
  certified64::Family family;
  certified64::Free free;
};

// Diagnostics describe production only. Lean independently decides acceptance.
std::string_view native_reason(certified64::Status status) {
  switch (status) {
    case certified64::Status::Invalid: return "invalid";
    case certified64::Status::Unbounded: return "unbounded";
    case certified64::Status::Unresolved: return "unresolved";
    default: return "other";
  }
}

std::string held_reply(cppunivariate::span xs, HeldModel model, double fixed, double threshold,
                       std::string_view& reason) {
  using certified64::Family;
  const bool center = model.free == certified64::Free::Center;
  if (center && model.family == Family::Logistic) {
    Word word;
    if (held_reflect(xs, fixed, word))
      return "ok " + std::to_string(word) + " 1 reflect";
  }

  const auto result = certified64::fit_held(xs, model.family, model.free, fixed, threshold);
  reason = native_reason(result.status);
  if (result.status != certified64::Status::Certified || !result.coefficients ||
      !result.in_domain) return "defer";
  const double value = result.coefficients->front();
  const bool location = center && (model.family == Family::Logistic || model.family == Family::Gumbel);
  if (!std::isfinite(value) || (!location && value <= 0)) return "defer";
  std::ostringstream out;
  out << "ok " << certified64::exact::bits(value) << " 1 cuts";
  reason = "witness";
  if (!held_cuts(out, xs, model.family, center, fixed, threshold, value)) return "defer";
  return out.str();
}

std::string profile_reply(cppunivariate::span xs, certified64::Family family,
                          double threshold, std::string_view& reason,
                          std::string& joint_words) {
  using certified64::Family;
  const auto result = certified64::fit(xs, family, threshold);
  reason = native_reason(result.status);
  if (result.status != certified64::Status::Certified || !result.coefficients ||
      !result.in_domain) return "defer";
  const auto [first, second] = *result.coefficients;
  if (!std::isfinite(first) || !std::isfinite(second) || second <= 0 ||
      (family != Family::Gumbel && family != Family::Logistic && first <= 0))
    return "defer";
  std::ostringstream out;
  out << "ok " << certified64::exact::bits(first) << ' '
      << certified64::exact::bits(second) << " 1";
  // Keep diagnostic words off the wire even when no witness can be built.
  joint_words = " " + std::to_string(certified64::exact::bits(first)) +
                " " + std::to_string(certified64::exact::bits(second));
  reason = "witness";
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

std::string reply(const std::string& line, std::string_view& reason, std::string& joint_words,
                  std::string* asymmetric_audit) {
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
  if (name == "huber") {
    if (!number(rest, fixed) || !rest.empty()) return "error";
    reason = "unresolved";
    return line + " " + huber_fit::propose(words, fixed);
  }
  if (name == "gompertz") {
    if (!rest.empty()) return "error";
    reason = "unresolved";
    return line + " " + gompertz_fit::propose(words);
  }
  if (name == "cauchy") {
    if (!rest.empty()) return "error";
    reason = "unresolved";
    return line + " " + cauchy_payload(words);
  }
  if (name == "gb2" || name == "fpareto" || name == "burr" ||
      name == "pareto4" || name == "invburr") {
    // Inverse Burr reverses the two shapes of the transformed objective.
    Word a, b = certified64::exact::bits(1.), threshold = 0;
    if (!number(rest, a)) return "error";
    if ((name == "gb2" || name == "fpareto") && !number(rest, b)) return "error";
    if ((name == "pareto4" || name == "fpareto") && !number(rest, threshold)) return "error";
    if (!rest.empty()) return "error";
    if (name == "invburr") std::swap(a, b);
    reason = "unresolved";
    return line + " " + asymmetric_payload(words, a, b, threshold, asymmetric_audit);
  }
  // Rational searches have the same compact outcome payload as exact fits.
  const bool two_holds = name == "lst_scale" || name == "std_sd" || name == "ht_scale";
  if (two_holds || name == "ht" || name == "hcauchy" || name == "fatigue" ||
      name == "cauchy_scale" || name == "hcauchy_scale") {
    Word shape = 0;
    if ((name != "hcauchy" && !number(rest, fixed)) ||
        (two_holds && !number(rest, shape)) || !rest.empty()) return "error";
    std::vector<double> xs;
    for (const auto word : words) xs.push_back(word_double(word));
    const cppunivariate::span x{xs.data(), xs.size()};
    const auto hold = word_double(fixed);
    reason = "unresolved";
    if (name == "fatigue")
      return line + " " + exact_payload(certified64::fatigue(x, hold));
    if (name == "ht" || name == "hcauchy")
      return line + " " + exact_payload(certified64::half_student(x, name == "ht" ? hold : 1.));
    const auto law = name == "std_sd" ? certified64::StudentLaw::Standardized :
                     name == "ht_scale" || name == "hcauchy_scale" ?
                       certified64::StudentLaw::Half : certified64::StudentLaw::Ordinary;
    const double nu = two_holds ? word_double(shape) : 1.;
    return line + " " + exact_payload(certified64::student_scale(x, hold, nu, law));
  }
  using certified64::Free;
  static constexpr HeldModel held[] = {
    {"weibull_scale", Family::Weibull, Free::Center},
    {"weibull_shape", Family::Weibull, Free::Shape},
    {"frechet_scale", Family::Frechet, Free::Center},
    {"frechet_shape", Family::Frechet, Free::Shape},
    {"gumbel_location", Family::Gumbel, Free::Center},
    {"gumbel_scale", Family::Gumbel, Free::Spread},
    {"logistic_location", Family::Logistic, Free::Center},
    {"logistic_scale", Family::Logistic, Free::Spread},
    {"loglogistic_scale", Family::LogLogistic, Free::Center},
    {"loglogistic_shape", Family::LogLogistic, Free::Shape},
  };
  for (const auto& model : held) {
    if (name != model.name) continue;
    Word threshold = 0;
    if (!number(rest, fixed) ||
        (model.family == Family::Frechet && !number(rest, threshold)) ||
        !rest.empty()) return "error";
    std::vector<double> xs;
    for (const auto word : words) xs.push_back(word_double(word));
    return line + " " + held_reply({xs.data(), xs.size()}, model,
                                   word_double(fixed), word_double(threshold), reason);
  }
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
    reason = "unresolved";  // Exact fits only defer on an unresolved native result.
    const auto result = exact_reply(name, words, fixed);
    return result == "error" ? "error" : line + " " + result;
  }
  std::vector<double> xs;
  for (const auto word : words) xs.push_back(word_double(word));
  return line + " " + profile_reply({xs.data(), xs.size()}, family, word_double(fixed), reason, joint_words);
}
}  // namespace

int main(int argc, char* argv[]) {
  const bool audit = argc == 2 && std::string_view(argv[1]) == "--audit-joint";
  const bool shapes = argc == 2 && std::string_view(argv[1]) == "--audit-asymmetric";
  const bool diagnostics = audit || shapes || (argc == 2 && std::string_view(argv[1]) == "--diagnostics");
  if (argc != 1 && !diagnostics) return 2;
  constexpr std::size_t max_line = 65536;
  std::string line;
  auto emit = [&](bool complete) {
    std::string_view reason = "other";
    std::string joint_words;
    std::string stage;
    const auto record = complete && line.size() <= max_line
        ? reply(line, reason, joint_words, shapes ? &stage : nullptr) : "error";
    std::cout << record << '\n';
    if (diagnostics) {
      if (record == "error") reason = "error";
      else if (record != line + " defer") reason = "proposal";
      else if (!stage.empty()) reason = stage;
      std::cerr << reason << (audit ? joint_words : "") << '\n';
    }
  };
  char c;
  while (std::cin.get(c)) {
    if (c == '\n') {
      emit(true);
      line.clear();
    } else if (line.size() <= max_line) {
      line.push_back(c);
    }
  }
  if (!line.empty()) emit(false);
  return std::cin.bad() || !std::cout || (diagnostics && !std::cerr) ? 1 : 0;
}
