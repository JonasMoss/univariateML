// Included inside produce.cpp's anonymous namespace.
#pragma once

double word_double(Word w) {
  double x;
  static_assert(sizeof x == sizeof w);
  std::memcpy(&x, &w, sizeof x);
  return x;
}

// Decode U1 two's complement without an out-of-range unsigned-to-signed cast.
std::int64_t word_int64(Word w) {
  return w >> 63 ? -1 - static_cast<std::int64_t>(~w) : static_cast<std::int64_t>(w);
}

template<std::size_t N>
std::string exact_payload(const certified64::Result<N>& result) {
  using certified64::Status;
  switch (result.status) {
    case Status::Invalid: return "invalid";
    case Status::Unbounded: return "unbounded";
    case Status::Multiple: return "multiple";
    case Status::Unattained: return "unattained";
    case Status::OutOfRange: return "overflow";
    case Status::Unresolved: return "defer";
    case Status::Certified:
      if (!result.coefficients) return "defer";
      std::ostringstream out;
      out << "ok";
      for (double v : *result.coefficients) out << ' ' << certified64::exact::bits(v);
      out << ' ' << result.in_domain;
      return out.str();
  }
  return "defer";
}

std::string exact_reply(std::string_view family, const std::vector<Word>& words, Word fixed) {
  using namespace certified64;
  if (family == "poisson" || family == "geometric" || family == "binomial" ||
      family == "negbinomial" || family == "discrete_laplace") {
    std::vector<std::int64_t> counts;
    counts.reserve(words.size());
    for (Word w : words) counts.push_back(word_int64(w));
    const Counts x{counts.data(), counts.size()};
    if (family == "poisson") return exact_payload(fit_counts(x, CountFamily::Poisson));
    if (family == "geometric") return exact_payload(fit_counts(x, CountFamily::Geometric));
    if (family == "binomial") return exact_payload(fit_binomial(x, word_int64(fixed)));
    if (family == "negbinomial")
      return exact_payload(fit_negative_binomial(x, word_double(fixed)));
    return exact_payload(fit_discrete_laplace(x, word_int64(fixed)));
  }

  std::vector<double> values;
  values.reserve(words.size());
  for (Word w : words) values.push_back(word_double(w));
  const cppunivariate::span x{values.data(), values.size()};
  if (family == "normal") return exact_payload(fit(x, Family::Normal));
  if (family == "halfnormal") return exact_payload(fit(x, Family::HalfNormal));
  if (family == "exponential") return exact_payload(fit_exponential(x));
  if (family == "rayleigh") return exact_payload(fit_rayleigh(x));

  const double hold = word_double(fixed);
  if (family == "normal_mean" || family == "normal_sd")
    return exact_payload(fit_held(x, Family::Normal,
                                  family == "normal_mean" ? Free::Center : Free::Spread, hold));
  if (family == "halfnormal_center" || family == "halfnormal_spread")
    return exact_payload(fit_held(x, Family::HalfNormal,
                                  family == "halfnormal_center" ? Free::Center : Free::Spread, hold));
  if (family == "laplace") return exact_payload(fit_held(x, Family::Laplace, Free::Spread, hold));
  return "error";
}
