// Read one histogram per line: name k (value count)* hint budget.
#include "cppunivariate/distributions/binom/tbinom_mle.hpp"
#include "cppunivariate/distributions/binom/zib_mle.hpp"

#include <algorithm>
#include <iomanip>
#include <iostream>
#include <limits>
#include <string>
#include <vector>

namespace bd = cppunivariate::binom_detail;
using Real = cppunivariate::ExtendedReal;

void box(const char* kind, const std::string& name, Real chart, Real radius,
         Real lo, Real hi, const bd::ModelEnclosure& enclosure) {
  std::cout << kind << ' ' << name << ' ' << chart << ' ' << radius << ' ' << lo << ' ' << hi
            << ' ' << enclosure.value.value << ' ' << enclosure.value.error
            << ' ' << enclosure.slope.value << ' ' << enclosure.slope.error << '\n';
}

void audit(const std::string& name, const bd::IncrementData& data,
           std::uint64_t n, std::uint64_t sum, int m, std::uint64_t hint) {
  const auto far = bd::far_model(data, n, sum, m);
  const std::uint64_t far_start = 3 * (std::uint64_t(m) + 1) + 1;
  const bool mean_top = sum + n > n * static_cast<std::uint64_t>(m);
  const auto top = mean_top ? (data.sum + data.n) / data.n * (1 + 4 * bd::scan_eps) : Real(m);
  for (const Real w : {Real(m) + 1, Real(m) + 1.5, Real(m) + 2, Real(m) + 8, Real(far_start)}) {
    const auto inc = bd::point_increment(data, w);
    std::cout << "point " << name << ' ' << w << ' ' << inc.value << ' ' << inc.error << '\n';
  }
  for (std::uint64_t a = std::uint64_t(m) + 8; a < far_start;) {
    const auto b = std::min(far_start, 2 * a - std::uint64_t(m) - 2);
    const auto model = bd::near_model(data, Real(a), Real(b), mean_top, top);
    if (model.degree >= 0) {
      for (const auto& range : {std::pair<Real, Real>{-1, 1}, {-1, -0.99}, {-0.83, -0.80},
                               {-0.001, 0.001}, {0.86, 0.89}, {0.99, 1}}) {
        box("near", name, model.centre, model.radius, range.first, range.second,
            bd::enclose_model(model.c, model.e, model.degree, range.first, range.second,
                             model.r0, model.r1));
      }
    }
    a = b;
  }
  if (far.degree < 0) return;
  for (const std::uint64_t w : {far_start, 2 * far_start, 9 * far_start,
                               std::max(far_start, hint), std::uint64_t{9007199254740991ULL}}) {
    const Real x = far.scale / Real(w);
    for (const auto& range : {std::pair<Real, Real>{0, x}, {x / 2, x}, {x, x}}) {
      box("far", name, far.scale, 0, range.first, range.second,
          bd::far_enclosure(far, range.first, range.second));
    }
  }
  for (const auto size : {std::uint64_t(m), std::uint64_t(m) + 1,
                          std::uint64_t(m) + 2, std::max(std::uint64_t(m), hint),
                          std::uint64_t{9007199254740991ULL}}) {
    const auto h = bd::profile_bound(data.values, data.counts, n, sum, size, size);
    std::cout << "height " << name << ' ' << size << ' ' << h.value << ' ' << h.error << '\n';
  }
}

template<class Result>
void show_fit(const char* kind, const std::string& name, const Result& fit) {
  const auto claim = cppunivariate::outcome(fit);
  std::cout << kind << ' ' << name << ' ' << (int)claim.kind << ' ' << fit.size << ' ' << fit.prob
            << ' ' << fit.logLik << ' ' << claim.certified << ' ' << claim.uniqueness_known
            << ' ' << claim.unique << '\n';
}

int main(int argc, char** argv) {
  std::cout << std::setprecision(std::numeric_limits<Real>::max_digits10 + 3);
  const std::string mode = argc > 1 ? argv[1] : "cert";
  std::string name;
  int k;
  while (std::cin >> name >> k) {
    std::vector<int> values(k), counts(k);
    std::uint64_t n = 0, sum = 0, hint;
    std::int64_t budget;
    for (int i = 0; i < k; ++i) {
      std::cin >> values[i] >> counts[i];
      n += counts[i];
      sum += std::uint64_t(values[i]) * counts[i];
    }
    std::cin >> hint >> budget;
    const bd::IncrementData data{{values.data(), values.size()}, {counts.data(), counts.size()},
                                 Real(n), Real(sum)};
    const auto m = values.back();
    if (mode == "audit") {
      audit(name, data, n, sum, m, hint);
    } else if (mode == "fit") {
      if (n > 2000000) return 1;
      std::vector<int> x;
      for (int i = 0; i < k; ++i) x.insert(x.end(), counts[i], values[i]);
      const cppunivariate::ispan sample{x.data(), x.size()};
      show_fit("base", name, cppunivariate::binom_mle(sample, NAN, 1e-10, budget));
      show_fit("window", name, cppunivariate::tbinom_design_mle(sample, -0.5, INFINITY, NAN, NAN, 1e-10, budget));
      show_fit("zib", name, cppunivariate::zib_mle(sample, 1e-10, budget, NAN, NAN, 0));
    } else {
      const auto cert = bd::taylor_certificate(data.values, data.counts, n, sum, hint, budget);
      std::cout << name << ' ' << cert.complete << ' ' << cert.size << ' ' << cert.models
                << ' ' << cert.pieces << ' ' << cert.points << ' ' << cert.heights << ' ' << cert.used << '\n';
    }
  }
}
