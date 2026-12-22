// Included by asymmetric.hpp. Propose profile brackets in coordinates
// relative to an observed log excess. Lean checks every response bound.
#pragma once

namespace asym_tail {
const asym::Grid slope{pow(Integer(10),48), pow(Integer(10),370), 0, 0, ""};
const asym::Grid local{pow(Integer(10),350), pow(Integer(10),380), 0, 0, ""};

// The pivot intercept is d = k*(pivot-c). Normalizing the response by
// m = min(A,B) and using lambda = k*m*span keeps the spread score finite
// in the saturated regime. For large shapes use sqrt(min(A,B)) instead
// since the derivative at the response zero is A*B/(A+B).
struct Problem {
  Real A, B, m, span;
  std::vector<Real> y;
  std::vector<Real> error{};

  void set_logs(const std::vector<Real>& logs, const Real& pivot) {
    const Box z = asym::log_interval(pivot);
    for (const auto& x : logs) {
      y.push_back((x-pivot)/span);
      // TailProfile.offsets treats repeats as exact zeros. Otherwise
      // the checker subtracts the two transmitted log intervals.
      const Box w = asym::log_interval(x);
      const Real lo = Real(w.lo-z.hi)/Real(asym::log_grid.unit);
      const Real hi = Real(w.hi-z.lo)/Real(asym::log_grid.unit);
      error.push_back(x == pivot ? Real(0) : std::max((x-pivot)-lo, hi-(x-pivot)));
    }
  }

  bool face(const Real& k, const Real& delta, std::ostream& out) const {
    const Real log2 = log(Real(2));
    for (std::size_t i = 0; i < y.size(); ++i) {
      const Real t = k*(y[i]*span-delta), u = k*error[i];
      if (abs(t)-u > 1600) {
        out << (t > 0 ? " 4097 0 0" : " -4097 0 0");
      } else {
        // The reduced exponential has derivative at most 2 exp(u) < 3
        // here. Keep padding for log 2 reduction and Taylor replay.
        if (u > Real("0.1")) return false;
        const int e = int(floor(t/log2));
        const Real pad = std::max(Real("1e-34"), 3*u + 4*asym::scale_grid.padding);
        out << ' ' << e << asym::around(asym::scale_grid, exp(t-e*log2), pad);
      }
    }
    return true;
  }

  struct Scores {
    Real f, g, fd, fl, gd, gl;
  };

  Scores scores(const Real& d, const Real& lambda) const {
    const Real n = y.size();
    Scores s{0, -n/lambda, 0, 0, 0, n/(lambda*lambda)};
    for (const auto& x : y) {
      const Real t = d+lambda*x/m;
      const Real e = abs(t) > 1600 ? Real(0) : exp(-abs(t));
      const Real r = (t >= 0 ? A-B*e : A*e-B)/((1+e)*m);
      const Real u = (A+B)*e/((1+e)*(1+e)*m);
      s.f += r;
      s.g += x*r;
      s.fd += u;
      s.fl += u*x/m;
      s.gd += x*u;
      s.gl += x*x*u/m;
    }
    return s;
  }

  bool solve(Real& d, Real& lambda) const {
    d = log(B/A);
    lambda = 1;
    if (m < 1) {
      // Start with all nonpivot responses at their limiting values.
      Real mass = 0, balance = 0, ties = 0;
      for (const auto& x : y) {
        mass += abs(x)*(x < 0 ? B : A)/m;
        if (x < 0) balance += B;
        else if (x > 0) balance -= A;
        else ++ties;
      }
      const Real r = balance/ties;
      if (!(r > -B && r < A)) return false;
      d = log((B+r)/(A-r));
      lambda = y.size()/mass;
    }
    for (int i = 0; i < 64; ++i) {
      const auto s = scores(d, lambda);
      if (abs(s.f) + abs(s.g)*lambda < Real("1e-55")) return true;
      const Real det = s.fd*s.gl-s.fl*s.gd;
      if (!(det > 0)) return false;
      const Real dd = (s.f*s.gl-s.g*s.fl)/det;
      const Real dl = (s.g*s.fd-s.f*s.gd)/det;
      const Real damp = std::max({Real(1), abs(dd), 2*abs(dl)/lambda});
      d -= dd/damp;
      lambda -= dl/damp;
    }
    return false;
  }

  // At fixed power the intercept score is monotone. Restore each
  // exponential separately or send a one-sided saturation witness.
  bool probe(const Integer& power, Real d, Box& offset, std::ostream& out) const {
    const Real k = Real(power)/Real(slope.unit);
    for (int i = 0; i < 6; ++i) {
      const auto s = scores(d, k*m*span);
      if (!(s.fd > 0)) return false;
      d -= s.f/s.fd;
      if (abs(s.f) < s.fd*Real("1e-40")) break;
    }
    const auto residual = scores(d, k*m*span);
    if (!(abs(residual.f) < residual.fd*Real("1e-32"))) return false;
    // The typical standardized deviation shrinks with increasing shapes.
    const Real radius = m > 1 ? Real("1e-31") : Real("1e-29");
    offset = asym::around(local, -d/k, radius/k);
    if (offset.lo <= -local.bound || offset.hi >= local.bound) return false;
    for (const auto& end : {offset.lo, offset.hi})
      if (!face(k, Real(end)/Real(local.unit), out)) return false;
    return true;
  }
};

std::string propose(const std::vector<Real>& logs, const Real& A, const Real& B,
                    const rect::Rat& minimum, const rect::Rat& maximum,
                    const std::vector<Word>& xs, double mu, bool narrow = false) {
  auto sorted = logs;
  std::sort(sorted.begin(), sorted.end());
  // At saturation the observations below the pivot contribute -B,
  // those above contribute A. The A/(A+B) quantile can balance both.
  const Real small = std::min(A,B);
  std::size_t j = A < B ? 0 : A > B ? sorted.size()-1 : sorted.size()/2;
  if (small < 1) {
    j = 0;
    while (j+1 < sorted.size() && (j+1)*B <= (sorted.size()-j-1)*A) ++j;
  }
  const Real pivot = sorted[j];
  const auto index = std::find(logs.begin(), logs.end(), pivot)-logs.begin();
  Problem problem{A, B, small > 1 ? sqrt(small) : small, sorted.back()-sorted.front(), {}};
  if (!(problem.span > 0)) return "defer";
  problem.set_logs(logs, pivot);
  std::vector<Box> z;
  for (const auto& x : logs) z.push_back(asym::log_interval(x));
  Real d, lambda;
  if (!problem.solve(d, lambda)) return "defer";
  const Real k = lambda/(problem.m*problem.span), delta = -d/k, c = pivot+delta;
  const double power = double(k);
  if (!(power > 0) || !std::isfinite(power)) return "defer";
  // For large unequal shapes, location uncertainty is multiplied by
  // both the response derivative and the offset from the response zero.
  // Widen the power bracket while still checking the rounding cell.
  const Real eps = small > 1 && !narrow ? Real("1e-18") : Real("1e-24");
  const Box precision = asym::around(slope, k, eps*k);
  if (!asym::fits(slope, precision, power)) return "defer";
  const Real radius = 8*eps*(problem.span+abs(delta)) + Real("1e-44");
  const Box center = asym::around(asym::fine, delta, radius);
  if (center.lo <= -asym::fine.bound || center.hi >= asym::fine.bound) return "defer";
  const Real lo = Real(z[index].lo)/Real(asym::log_grid.unit)
                  + Real(center.lo)/Real(asym::fine.unit);
  const Real hi = Real(z[index].hi)/Real(asym::log_grid.unit)
                  + Real(center.hi)/Real(asym::fine.unit);
  const Real log2 = log(Real(2));
  const bool boundary = lo > 1024*log2 || hi < -1075*log2;
  std::ostringstream out;
  Box result;
  bool pivot_scale = false;
  std::vector<std::size_t> mirror;
  if (boundary) {
    out << (c > 0 ? "scaleoverflow " : "scalezero ") << certified64::exact::bits(power)
        << " tailboundary ";
  } else {
    const double scale = double(exp(c));
    if (!(scale > 0) || !std::isfinite(scale)) return "defer";
    const int exponent = std::ilogb(scale);
    result = asym::powers(asym::scale_grid, lo-exponent*log2, hi-exponent*log2);
    if (asym::fits(asym::scale_grid, result, scale, exponent)) {
      out << "ok " << certified64::exact::bits(power) << ' ' << certified64::exact::bits(scale)
          << " 1 asymtail " << exponent << ' ';
    } else if (const Word tie = A == B ? asym_pair::midpoint_word(minimum*maximum, scale) : 0) {
      const rect::Rat product = minimum*maximum;
      std::vector<std::size_t> order;
      for (std::size_t i = 0; i < xs.size(); ++i) order.push_back(i);
      std::sort(order.begin(), order.end(), [&](auto i, auto j) {
        return word_double(xs[i]) < word_double(xs[j]);
      });
      mirror.resize(xs.size());
      auto excess = [&](std::size_t i) -> rect::Rat {
        return rect::Rat(word_double(xs[i]))-rect::Rat(mu);
      };
      for (std::size_t i = 0; i < xs.size(); ++i) {
        const auto l = order[i], r = order[xs.size()-1-i];
        if (excess(l)*excess(r) != product) return "defer";
        mirror[l] = r;
      }
      out << "ok " << certified64::exact::bits(power) << ' ' << tie << " 1 asymreflect ";
    } else {
      // A large log shape ratio can make the transported scale box
      // straddle a rounding cut. Retry the narrower power bracket
      // before resorting to a one-sided scale check.
      if (small > 1 && !narrow) return propose(logs, A, B, minimum, maximum, xs, mu, true);

      // At a pivot midpoint the location score determines which
      // neighbour owns the fit, regardless of significand parity.
      using rect::Rat;
      const bool above = pivot == sorted.back() && 2*logs.size()*B < A;
      if (!above && !(pivot == sorted.front() && 2*logs.size()*A < B)) return "defer";
      const Rat& excess = above ? maximum : minimum;
      double w = double(excess);
      if (!(w > 0) || !std::isfinite(w)) return "defer";
      const double toward = std::nextafter(w, above ? INFINITY : 0.);
      if (!std::isfinite(toward)) return "defer";
      const Rat edge = Rat(w)+Rat(toward);
      if (above ? 2*excess >= edge : 2*excess <= edge) w = toward;
      const double next = std::nextafter(w, INFINITY);
      if (!(w > 0) || !std::isfinite(next)) return "defer";
      const Rat left = Rat(w)+Rat(std::nextafter(w, 0.)), right = Rat(w)+Rat(next);
      if (above) {
        // M < scale <= M/(1-center.hi) from exp(-d) >= 1-d.
        if (2*excess < left || 2*excess >= right*(1-Rat(center.hi)/asym::fine.unit))
          return "defer";
      } else if (2*excess > right || 2*excess*(1+Rat(center.lo)/asym::fine.unit) <= left) {
        return "defer";
      }
      pivot_scale = true;
      out << "ok " << certified64::exact::bits(power) << ' ' << certified64::exact::bits(w)
          << " 1 asympivot ";
    }
  }
  Box bottom, top;
  std::ostringstream faces;
  if (!problem.probe(precision.lo, d, bottom, faces) ||
      !problem.probe(precision.hi, d, top, faces)) return "defer";
  out << index;
  for (const auto& x : z) out << x;
  for (auto i : mirror) out << ' ' << i;
  out << center << precision << bottom << top << faces.str();
  if (!boundary && !pivot_scale && mirror.empty()) out << result;
  return out.str();
}
}  // namespace asym_tail
