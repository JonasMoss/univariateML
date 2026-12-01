#include "cppunivariate/distributions/hyper/mle.hpp"

#include <cstdlib>
#include <iomanip>
#include <iostream>
#include <string>
#include <type_traits>

namespace hc = cppunivariate::hyper_cert;
namespace um = cppunivariate;

namespace {

std::vector<double> read_sample(unsigned cells) {
  std::vector<double> x;
  for (unsigned j = 0; j < cells; ++j) {
    std::uint64_t value, count;
    std::cin >> value >> count;
    x.insert(x.end(), count, static_cast<double>(value));
  }
  return x;
}

void print_bounds(hc::Bounds b) {
  std::cout << ' ' << b.lo << ' ' << b.hi;
}

void print_fit(double k, double N, double m, const std::vector<double>& x) {
  const auto fit = um::hyper_mle({x.data(), x.size()}, k, N, m);
  const auto outcome = um::outcome(fit);
  std::cout << static_cast<int>(fit.status) << ' ' << static_cast<int>(outcome.kind)
      << ' ' << outcome.certified << ' ' << outcome.uniqueness_known
      << ' ' << outcome.unique << ' ' << fit.m << ' ' << fit.N << ' ' << fit.k
      << ' ' << fit.logLik << ' ' << fit.iterations << ' ' << fit.tie << ' '
      << static_cast<int>(fit.stop_detail.limit_model) << ' '
      << fit.stop_detail.limit_loglik << ' ' << fit.stop_detail.loglik_lower
      << ' ' << fit.stop_detail.loglik_upper << ' ' << fit.stop_detail.budget_exhausted
      << ' ' << fit.stop_detail.candidates.size() << ' ' << unsigned(fit.maximizers.size);
  for (std::size_t j = 0; j < fit.maximizers.size; ++j) {
    std::visit([](const auto& piece) {
      using Piece = std::decay_t<decltype(piece)>;
      if constexpr (std::is_same_v<Piece, um::Points>) {
        std::cout << " P " << unsigned(piece.size);
        for (std::size_t i = 0; i < piece.size; ++i)
          for (unsigned axis = 0; axis < 3; ++axis)
            std::cout << ' ' << piece.values[i].estimate.values[axis];
      } else if constexpr (std::is_same_v<Piece, um::Relation>) {
        std::cout << " R " << static_cast<int>(piece.form) << ' ' << unsigned(piece.driver)
            << ' ' << unsigned(piece.dependent) << ' ' << piece.level.numerator << ' '
            << piece.level.denominator;
        for (unsigned axis = 0; axis < 3; ++axis)
          std::cout << ' ' << piece.axes[axis].range.lower << ' ' << piece.axes[axis].range.upper;
      } else {
        std::cout << " B";
        for (unsigned axis = 0; axis < 3; ++axis)
          std::cout << ' ' << piece.axes[axis].range.lower << ' ' << piece.axes[axis].range.upper;
      }
    }, fit.maximizers.pieces[j].value);
  }
  std::cout << '\n';
}

} // namespace

int main() {
  std::cout << std::setprecision(17);
  std::string op;
  while (std::cin >> op) {
    if (op == "fit") {
      std::string k, N, m;
      unsigned cells;
      std::cin >> k >> N >> m >> cells;
      print_fit(std::stod(k), std::stod(N), std::stod(m), read_sample(cells));
    } else if (op == "log") {
      std::string z;
      std::cin >> z;
      const double value = std::strtod(z.c_str(), nullptr);
      print_bounds(hc::log_point(value));
      std::cout << '\n';
    } else if (op == "ratio") {
      std::uint64_t a, b;
      std::cin >> a >> b;
      const hc::Sample x({1}, {1}, 1);
      hc::Scan scan(x);
      print_bounds(scan.log_fraction(a, b));
      std::cout << '\n';
    } else if (op == "product") {
      unsigned n;
      std::cin >> n;
      hc::Product product;
      int work = 0;
      for (unsigned i = 0; i < n; ++i) {
        std::uint64_t factor;
        std::cin >> factor;
        if (!product.multiply(factor, work)) return 1;
      }
      for (auto digit : product.digits) std::cout << ' ' << digit;
      std::cout << '\n';
    } else if (op == "sign") {
      unsigned n;
      std::cin >> n;
      const hc::Sample x({1}, {1}, 1);
      hc::Scan scan(x);
      const int sign = scan.exact_sign([&](const auto& emit) {
        for (unsigned i = 0; i < n; ++i) {
          std::uint64_t base, power;
          int side;
          std::cin >> base >> power >> side;
          emit(base, power, side);
        }
        return true;
      });
      std::cout << sign << ' ' << scan.work << '\n';
    } else if (op == "capacity") {
      const std::vector<double> observations{0, 1};
      const auto c = um::hyper_detail::tabulate({observations.data(), observations.size()});
      const hc::Sample x(c.value, c.count, c.h);
      hc::Scan scan(x);
      for (std::uint64_t j = 1; j <= 14; ++j) {
        if (!scan.consider({2*j, j, 1})) return 1;
        if (j == 6 || j == 7 || j == 12 || j == 13)
          std::cout << j << ' ' << scan.capacity << ' '
              << bool(um::hyper_detail::finite_fit(c, scan, false, false)) << '\n';
      }
      hc::Scan reflected(x);
      for (std::uint64_t j = 2; j <= 8; ++j)
        if (!reflected.consider({2*j, j, 1})) return 1;
      std::cout << reflected.capacity << ' '
          << bool(um::hyper_detail::finite_fit(c, reflected, true, false)) << '\n';
    } else if (op == "bounds") {
      std::uint64_t size, N, m, k;
      unsigned cells;
      std::cin >> size >> N >> m >> k >> cells;
      const auto observations = read_sample(cells);
      const auto c = um::hyper_detail::tabulate({observations.data(), observations.size()});
      const hc::Sample x(c.value, c.count, c.h);
      hc::Scan scan(x);
      hc::Height face{hc::Kind::Binomial, {0, 0, size}, {}};
      hc::Height urn{hc::Kind::Urn, {N, m, k}, {}};
      if (!scan.height(face) || !scan.height(urn)) return 1;
      const auto tail = hc::population_tail(x, size);
      print_bounds(face.log);
      print_bounds(urn.log);
      print_bounds(tail.first);
      std::cout << ' ' << tail.remainder << ' ' << hc::poisson_corner(x)
          << ' ' << scan.compare(urn, face) << '\n';
    } else if (op == "corner") {
      unsigned cells;
      std::cin >> cells;
      const auto observations = read_sample(cells);
      const auto c = um::hyper_detail::tabulate({observations.data(), observations.size()});
      const hc::Sample x(c.value, c.count, c.h);
      std::cout << hc::poisson_corner(x) << '\n';
    } else if (op == "trace") {
      unsigned cells;
      std::cin >> cells;
      const auto observations = read_sample(cells);
      const auto c = um::hyper_detail::tabulate({observations.data(), observations.size()});
      const auto fit = um::hyper_mle({observations.data(), observations.size()}, NAN, NAN, NAN);
      const auto chosen_size = std::isfinite(fit.m) && std::isfinite(fit.k) ?
          static_cast<std::uint64_t>(std::min(fit.m, fit.k)) : 0;
      const hc::Sample x(c.value, c.count, c.h);
      hc::Scan scan(x);
      const auto poisson = scan.poisson();
      const auto corner = hc::poisson_corner(x);
      auto size = x.value.back();
      int chosen_comparison = hc::undecided;
      for (; size < corner; ++size) {
        hc::Height b{hc::Kind::Binomial, {0, 0, size}, {}};
        if (!scan.height(b) || !hc::slice(scan, b, poisson, true)) break;
        if (size == chosen_size) chosen_comparison = scan.compare(scan.best, poisson);
      }
      std::cout << chosen_size << ' ' << corner << ' ' << size << ' '
          << chosen_comparison << ' ' << scan.work << '\n';
    } else if (op == "member") {
      double m, N, k;
      unsigned cells;
      std::cin >> m >> N >> k >> cells;
      const auto x = read_sample(cells);
      const auto fit = um::hyper_mle({x.data(), x.size()}, NAN, NAN, NAN);
      std::cout << fit.maximizers.contains({{{m, N, k}}}) << '\n';
    } else {
      return 2;
    }
  }
}
