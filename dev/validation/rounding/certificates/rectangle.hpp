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
// coordinates. All four face inequalities are left to independent replay.
bool refine(const std::vector<Real>& ys, Real& c, Real& k) {
  for (int step = 0; step < 4; ++step) {
    Real f = 0, g = 0, fc = 0, fk = 0, gc = 0, gk = 0;
    if (!(k > 0)) return false;
    for (const Real& y : ys) {
      const Real z = y - c;
      if (abs(k * z) > 7) return false;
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

bool face(std::ostream& out, const std::vector<Range>& data, Box c, Box k) {
  const Real cl = Real(c.lo) / Real(fine), ch = Real(c.hi) / Real(fine);
  const Real kl = Real(k.lo) / Real(fine), kh = Real(k.hi) / Real(fine);
  for (const auto& y : data) {
    // k is positive, so only its endpoint choice depends on the sign.
    const Real a = y.lo - ch, b = y.hi - cl;
    const Real lo = a * (a < 0 ? kh : kl);
    const Real hi = b * (b < 0 ? kl : kh);
    if (lo < -6 || hi > 6) return false;
    out << Box{scaled_floor(exp(lo)) - 1, scaled_floor(exp(hi)) + 2};
  }
  return true;
}
}  // namespace rect

bool rectangle(std::ostream& out, cppunivariate::span xs, double first,
               double second, bool logged) {
  if (xs.empty() || !(second > 0)) return false;
  std::vector<Real> ys;
  std::vector<rect::Range> data;
  for (double x : xs) {
    if (logged) {
      if (!(x > 0)) return false;
      ys.push_back(log(Real(x)));
      const Box z = log_box(ys.back());
      if (z.lo < -6 * grid || z.hi > 6 * grid) return false;
      out << z;
      data.push_back({Real(z.lo) / Real(grid), Real(z.hi) / Real(grid)});
    } else {
      ys.emplace_back(x);
      data.push_back({x, x});
    }
  }
  if (logged) {
    if (!(second > 0.002 && second < 404)) return false;
    const Box lower = log_box(log(midpoint(second, 0)));
    const Box upper = log_box(log(midpoint(second, INFINITY)));
    if (lower.lo < -6 * grid || upper.hi > 6 * grid) return false;
    out << lower << upper;
  }

  Real c = logged ? log(Real(second)) : Real(first);
  Real k = logged ? Real(first) : 1 / Real(second);
  auto opposite = [&](std::size_t i) -> Real {
    const Real a(xs[i]), b(xs[xs.size() - i - 1]);
    return logged ? a * b : a + b;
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
      const Box z = log_box(log(pair));
      if (z.lo < -6 * grid || z.hi > 6 * grid) return false;
      const Integer factor = rect::fine / (2 * grid);
      cb = {z.lo * factor, z.hi * factor};
    } else {
      const Integer t = rect::down(c);
      paired = Real(t) == c * Real(rect::fine);
      cb = {t, t};
    }
  }
  if (!rect::refine(ys, c, k)) return false;
  const Real radius("1e-21");
  if (!paired) cb = rect::around(c, Real("1.4") * radius / k);
  const Box kb = rect::around(k, radius * k);
  if (cb.lo <= -rect::bound || cb.hi >= rect::bound ||
      kb.lo <= 0 || kb.hi >= rect::bound) return false;
  out << ' ' << paired << cb << kb;
  return rect::face(out, data, {cb.lo, cb.lo}, kb) &&
         rect::face(out, data, {cb.hi, cb.hi}, kb) &&
         rect::face(out, data, cb, {kb.lo, kb.lo}) &&
         rect::face(out, data, cb, {kb.hi, kb.hi});
}
