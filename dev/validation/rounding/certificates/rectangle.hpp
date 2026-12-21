// Included inside the private namespace of produce.cpp. These are untrusted
// proposals for Logistic.Check and LogLogistic.Check, including reflection.
#pragma once

namespace rect {
const Integer fine = pow(Integer(10), 60);
const Integer bound = pow(Integer(10), 80);

Integer down(const Real& x) {
  return floor(x * Real(fine)).convert_to<Integer>();
}

Box around(const Real& x, const Real& radius) {
  return {down(x - radius), down(x + radius) + 1};
}

// Refine the native proposal using the two scores in location and precision
// coordinates. Lean independently verifies the resulting witness.
bool refine(const std::vector<Real>& ys, Real& c, Real& k, int radius) {
  for (int step = 0; step < 4; ++step) {
    Real f = 0, g = 0, fc = 0, fk = 0, gc = 0, gk = 0;
    if (!(k > 0)) return false;
    for (const Real& y : ys) {
      const Real z = y - c;
      if (abs(k * z) > radius + 1) return false;
      const Real p = 1 - 2 / (1 + exp(k * z));
      const Real dp = (1 - p * p) / 2;
      f += p;
      g += z * p - 1 / k;
      fc -= k * dp;
      fk += z * dp;
      gc -= p + k * z * dp;
      gk += z * z * dp + 1 / (k * k);
    }
    const Real det = fc * gk - gc * fk;
    if (det == 0) return false;
    c -= (f * gk - g * fk) / det;
    k -= (g * fc - f * gc) / det;
  }
  return k > 0;
}

struct Range {
  Real lo, hi;
};

using Rat = boost::multiprecision::cpp_rational;
struct Interval {
  Rat lo, hi;
};

bool face(std::vector<Box>& boxes, const std::vector<Interval>& data, Box c, Box k,
          ProbeGrid mode) {
  const Real cl = Real(c.lo) / Real(fine), ch = Real(c.hi) / Real(fine);
  const Real kl = Real(k.lo) / Real(fine), kh = Real(k.hi) / Real(fine);
  for (const auto& y : data) {
    // k is positive, so only its endpoint choice depends on the sign.
    const Real a = Real(y.lo) - ch, b = Real(y.hi) - cl;
    const Real lo = a * (a < 0 ? kh : kl);
    const Real hi = b * (b < 0 ? kl : kh);
    if (lo < -mode.radius || hi > mode.radius) return false;
    boxes.push_back({scaled_floor(exp(lo), mode.unit) - 1,
                     scaled_floor(exp(hi), mode.unit) + 2});
  }
  return true;
}

bool faces(std::vector<Box>& boxes, const std::vector<Interval>& data,
           const Box& c, const Box& k, ProbeGrid mode) {
  boxes.clear();
  return face(boxes, data, {c.lo, c.lo}, k, mode) &&
         face(boxes, data, {c.hi, c.hi}, k, mode) &&
         face(boxes, data, c, {k.lo, k.lo}, mode) &&
         face(boxes, data, c, {k.hi, k.hi}, mode);
}

// Evaluate the score signs on the actual rational boxes, as in
// LogisticInterval.lean. This only selects a proposal. Lean still checks
// all transcendental enclosures, face signs and public rounding cuts.
bool signs(const std::vector<Box>& boxes, const std::vector<Interval>& data,
           const Box& c, const Box& k, ProbeGrid mode) {
  auto response = [&](const Integer& e) -> Rat {
    return Rat(e - mode.unit) / (e + mode.unit);
  };
  const auto n = data.size();
  Rat left = 0, right = 0;
  for (std::size_t i = 0; i < n; ++i) {
    left += response(boxes[i].lo);
    right += response(boxes[n+i].hi);
  }
  if (left < 0 || right > 0) return false;

  const Rat cl = Rat(c.lo) / fine, ch = Rat(c.hi) / fine;
  for (bool top : {false, true}) {
    Rat score = -Rat(n) * fine / (top ? k.hi : k.lo);
    for (std::size_t i = 0; i < n; ++i) {
      const auto& e = boxes[(top ? 3 : 2)*n + i];
      const Rat a = data[i].lo - ch, b = data[i].hi - cl;
      const Rat l = response(e.lo), h = response(e.hi);
      // Upper product bound at the bottom, lower bound at the top.
      const Rat al = a*l, ah = a*h, bl = b*l, bh = b*h;
      score += top ? std::min({al, ah, bl, bh}) : std::max({al, ah, bl, bh});
    }
    if (top ? score < 0 : score > 0) return false;
  }
  return true;
}
}  // namespace rect

bool propose_rectangle(std::ostream& out, cppunivariate::span xs, double first,
                       double second, bool logged, ProbeGrid mode) {
  const Integer cap = (mode.radius == 16 ? 1500 : 6) * mode.unit;
  const double unit = logged ? 1. : witness_unit(out, first, second);
  if (xs.empty() || !(second > 0)) return false;
  std::vector<Real> ys;
  std::vector<rect::Interval> data;
  for (double x : xs) {
    if (logged) {
      if (!(x > 0)) return false;
      ys.push_back(log(Real(x)));
      const Box z = log_box(ys.back(), mode.unit);
      if (z.lo < -cap || z.hi > cap) return false;
      out << z;
      data.push_back({rect::Rat(z.lo) / mode.unit, rect::Rat(z.hi) / mode.unit});
    } else {
      ys.push_back(Real(x) / unit);
      const rect::Rat t = rect::Rat(x) / unit;
      data.push_back({t, t});
    }
  }
  if (logged) {
    if (!std::isfinite(std::nextafter(second, INFINITY))) return false;
    const Box lower = log_box(log(midpoint(second, 0)), mode.unit);
    const Box upper = log_box(log(midpoint(second, INFINITY)), mode.unit);
    if (lower.lo < -cap || upper.hi > cap) return false;
    out << lower << upper;
  }

  Real c = logged ? log(Real(second)) : Real(first) / unit;
  Real k = logged ? Real(first) : Real(unit) / second;
  auto opposite = [&](std::size_t i) -> Real {
    const Real a(xs[i]), b(xs[xs.size() - i - 1]);
    return logged ? a * b : (a + b) / unit;
  };
  const Real pair = opposite(0);
  bool paired = true;
  for (std::size_t i = 1; i < xs.size(); ++i)
    if (opposite(i) != pair) paired = false;

  Box cb;
  if (paired) {
    // Start exactly at the proposed symmetry center even when the rounded
    // location is one of two adjacent observations. Lean checks the pairing.
    c = (logged ? log(pair) : pair) / 2;
    if (logged) {
      const Box z = log_box(log(pair), mode.unit);
      if (z.lo < -cap || z.hi > cap) return false;
      const Integer factor = rect::fine / (2 * mode.unit);
      cb = {z.lo * factor, z.hi * factor};
    } else {
      const Integer t = rect::down(c);
      paired = Real(t) == c * Real(rect::fine);
      cb = {t, t};
    }
  }
  if (!rect::refine(ys, c, k, mode.radius)) return false;
  // The center radius grows as 1/k. Tighten both coordinates together
  // for broad log samples, retaining headroom above the face grid.
  const Real radius(logged && mode.radius == 16 && k < 0.01 ? "1e-23" : "1e-21");
  if (!paired) cb = rect::around(c, Real("1.4") * radius / k);
  const Box kb = rect::around(k, radius * k);
  if (cb.lo <= -rect::bound || cb.hi >= rect::bound ||
      kb.lo <= 0 || kb.hi >= rect::bound) return false;
  std::vector<Box> boxes;
  if (!rect::faces(boxes, data, cb, kb, mode)) return false;
  // Vertical signs may need a wider center interval, horizontal signs a
  // narrower one. Keep the original on failure and preserve exact symmetry.
  if (!paired && !rect::signs(boxes, data, cb, kb, mode)) {
    std::vector<Box> trial;
    for (int percent : {110, 105, 115, 95, 90, 120, 85, 125}) {
      const Integer step = (cb.hi - cb.lo) * (percent - 100) / 200;
      const Box candidate{cb.lo - step, cb.hi + step};
      if (candidate.lo <= -rect::bound || candidate.hi >= rect::bound) continue;
      if (rect::faces(trial, data, candidate, kb, mode) &&
          rect::signs(trial, data, candidate, kb, mode)) {
        cb = candidate;
        boxes.swap(trial);
        break;
      }
    }
  }
  out << ' ' << paired << cb << kb;
  for (const auto& b : boxes) out << b;
  return true;
}

bool rectangle(std::ostream& out, cppunivariate::span xs, double first,
               double second, bool logged) {
  if (!logged) return propose_rectangle(out, xs, first, second, false, {grid, limit, 6});

  // A shape k multiplies each logged observation error by k. Switch grids
  // before this consumes the 1e-21 relative width of the proposed rectangle.
  const bool tight = first > 10000;
  std::ostringstream attempt;
  const ProbeGrid cfg{tight ? fine_grid : grid, tight ? fine_limit : limit, 6};
  if (propose_rectangle(attempt, xs, first, second, true, cfg)) {
    if (tight) out << " fine";
    out << attempt.str();
    return true;
  }
  // Wider log and residual ranges use the original grid and a larger m.
  out << " wide";
  return propose_rectangle(out, xs, first, second, true, {grid, limit, 16});
}
