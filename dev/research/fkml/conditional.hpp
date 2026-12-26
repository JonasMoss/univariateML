// Conditional location-scale dual bound for the standalone interval workers.
#pragma once
#include "local_derivatives.hpp"

// Tangent in standardized position, expanded around the shape midpoint.
struct Plane {
  I q, qa, qb, ell, ea, eb, g;
  double error, spread;
  Plane(double p, I a, I b) {
    I L = logp(p), R = ln(1 - I(p));
    Primitive A(L, a.mid()), B(R, b.mid());
    q = A.q - B.q;
    qa = A.first;
    qb = 0 - B.first;
    I X = expi((a.mid() - 1) * L), Y = expi((b.mid() - 1) * R), D = X + Y;
    I w = X / D, v = Y / D;
    ea = 0 - w * L;
    eb = 0 - v * R;
    ell = 0 - log_interval(D);
    g = (1 - a.mid()) * sq(w) / expi(a.mid() * L) - (1 - b.mid()) * sq(v) / expi(b.mid() * R);
    I W = inv(1 + expi((b - 1) * R - (a - 1) * L)), Vv = 1 - W;
    I U = expi((0 - a) * L), T = expi((0 - b) * R);
    I mix = 2 * ((1 - a) * W * U + (1 - b) * Vv * T) * W * Vv;
    I ga = sq(W) * U * (0 - 1 - (1 - a) * L) + mix * L;
    I gb = 0 - sq(Vv) * T * (0 - 1 - (1 - b) * R) - mix * R;
    // Regroup the repeated terms with W + Vv = 1. Either enclosure
    // suffices for each partial derivative, so use the smaller magnitude.
    I ga2 = sq(W) * U * ((2 * Vv - 1) * (1 - a) * L - 1) + 2 * W * sq(Vv) * (1 - b) * T * L;
    I gb2 = sq(Vv) * T * (1 + (1 - 2 * W) * (1 - b) * R) - 2 * Vv * sq(W) * (1 - a) * U * R;
    spread = (I(min(ga.mag(), ga2.mag())) * a.rad() + I(min(gb.mag(), gb2.mag())) * b.rad()).h;
    error = (I(Primitive(L, a.l).second.mag()) * sq(a.rad()) * .5 +
             I(Primitive(R, b.l).second.mag()) * sq(b.rad()) * .5)
                .h;
  }
};

namespace profile_dual {

// Find trial probabilities for a fixed shape. These iterations only affect
// the tightness of the bound. The certificate re-evaluates every anchor.
bool anchors(const vector<I> &x, double a, double b, double t, double r, vector<double> &p) {
  size_t n = x.size();
  double left = a > 0 ? 1 / a : numeric_limits<double>::infinity();
  double right = b > 0 ? 1 / b : numeric_limits<double>::infinity();
  if (!(t > -left && t + r < right)) {
    r = min(r, .95 * (left + right));
    t = clamp(t, -.99 * left, .99 * right - r);
  }
  for (int step = 0; step < 12; ++step) {
    double g = 0, h = n / r, tt = 0, tr = 0, rr = n / (r * r);
    for (size_t i = 0; i < n; ++i) {
      double y = x[i].mid(), z = t + r * y;
      double u = p[i], lo = 0, hi = 1;
      for (int j = 0; j < 32; ++j) {
        double v = 1 - u;
        double err = primitive(u, a) - primitive(v, b) - z;
        if (abs(err) < 1e-12)
          break;
        (err < 0 ? lo : hi) = u;
        u -= err / (pow(u, a - 1) + pow(v, b - 1));
        if (!(u > lo && u < hi))
          u = .5 * (lo + hi);
      }
      if (!(u > 1e-10 && u < 1 - 1e-10))
        return false;
      p[i] = u;
      double v = 1 - u, X = pow(u, -a), Y = pow(v, -b);
      double w = v * Y / (v * Y + u * X), q = 1 - w;
      double l = (1 - a) * w * X, s = (1 - b) * q * Y;
      double slope = w * l - q * s;
      double k = a * w * w * l * X + b * q * q * s * Y + 2 * w * q * (l + s) * (l + s);
      g += slope;
      h += y * slope;
      tt += k;
      tr += y * k;
      rr += y * y * k;
    }
    if (abs(g) + abs(h) < 1e-9 * n)
      return true;
    double det = tt * rr - tr * tr;
    if (!(det > 0))
      return false;
    double dt = (rr * g - tr * h) / det, dr = (tt * h - tr * g) / det;
    double f = 1;
    while (!(r + f * dr > 0 && t + f * dt > -left &&
             t + r + f * (dt + dr) < right)) {
      f *= .5;
      if (f < 1e-6)
        return false;
    }
    t += f * dt;
    r += f * dr;
  }
  return false;
}

// -h'' on a probability interval around p. The D lower bound converts
// a probability radius to a guaranteed radius in standardized position.
struct Residual {
  I origin, curvature;
  double mismatch, radius;
};

double remainder(double p, I a, I b, double mismatch, Residual &term) {
  for (double fraction : {.09, .35, .75}) {
    double d = fraction * min(p, 1 - p);
    I L = ln(p + sym(d)), R = ln(1 - (p + sym(d)));
    I X = expi((0 - a) * L), Y = expi((0 - b) * R);
    I w = inv(1 + expi((b - 1) * R - (a - 1) * L));
    I v = 1 - w;
    I l = (1 - a) * w * X, s = (1 - b) * v * Y;
    I curvature = a * sq(w) * l * X + b * sq(v) * s * Y + 2 * w * v * sq(l + s);
    I D = expi((a - 1) * L) + expi((b - 1) * R);
    if ((curvature * D * d).l >= mismatch && curvature.l > 0) {
      term.curvature = curvature;
      term.radius = (D * d).l;
      term.mismatch = mismatch;
      return (.5 * sq(I(mismatch)) / curvature).h;
    }
  }
  return numeric_limits<double>::infinity();
}

// Only accept a square root proposal after checking the outward inequality.
double root_upper(I q) {
  double u = sqrt(max(0., q.h)) * (1 + 1e-12) + 1e-100;
  check(sq(I(u)).l >= q.h);
  return u;
}

struct Profile {
  double upper = numeric_limits<double>::infinity();
  I shift, rate; // centered coordinates z = shift + rate * (y - 1/2)
};

// A negative shape may still have a log-concave central portion. Check
// that every competing observation lies beyond a certified cutoff.
double cutoff(I a, I b, double smallest) {
  if (a.l >= 0)
    return 0;
  double u = 1.001 * pow(-a.l / (2 - a.l), 1 / (1 - a.l));
  I L = logp(u);
  if (((2 - I(a.l)) * expi((1 - I(a.l)) * L)).l < -a.l ||
      (Primitive(L, a.h).q - Primitive(ln(1 - I(u)), b.l).q).h > smallest)
    return 1;
  return u;
}

Profile bound(const vector<I> &x, I a, I b, const vector<BoundarySearch::Box> &boxes,
              double threshold) {
  check(a.mag() <= 1 && b.mag() <= 1 && x.size() >= 2 && !boxes.empty());
  // The supporting planes use dyadic cell centers and half widths.
  for (I side : {a, b})
    check((side - side.mid()).mag() <= side.rad());
  double low = 0, high = 0;
  if (a.l < 0 || b.l < 0) {
    // The worker sorts observations before normalizing them.
    I span(x.front().l, x.back().h);
    for (auto box : boxes) {
      I z = (span - box.m) / box.s;
      low = min(low, z.l);
      high = max(high, z.h);
    }
  }
  double l = cutoff(a, b, low), h = cutoff(b, a, -high);
  if (l + h >= 1)
    return {};
  auto seed = boxes[boxes.size() / 2];
  double r = 1 / seed.s.mid(), t = -seed.m.mid() * r;
  vector<double> p(x.size(), .5);
  if (!anchors(x, a.mid(), b.mid(), t, r, p))
    return {};
  vector<Residual> terms(x.size());
  I C, A, B, H, sum;
  for (size_t i = 0; i < x.size(); ++i) {
    if (p[i] < l || (1 - I(p[i])).l < h)
      return {};
    Plane plane(p[i], a, b);
    // The final exact slope is the negative sum of the preceding ones.
    I slope = i + 1 == x.size() ? 0 - sum : I(plane.g.mid());
    I mismatch = plane.g - slope + sym(plane.spread);
    terms[i].origin = plane.q + plane.qa * (a - a.mid()) + plane.qb * (b - b.mid()) +
                      sym(plane.error);
    double extra = remainder(p[i], a, b, mismatch.mag(), terms[i]);
    if (!isfinite(extra))
      return {};
    sum = sum + slope;
    H = H + slope * x[i];
    C = C + plane.ell - slope * plane.q + I(slope.mag()) * plane.error + extra;
    A = A + plane.ea - slope * plane.qa;
    B = B + plane.eb - slope * plane.qb;
  }
  if (H.h >= 0)
    return {};
  double n = x.size();
  Profile result;
  I optimum = I(n) / (0 - H);
  result.upper = (C + A * (a - a.mid()) + B * (b - b.mid()) +
                  n * (log_interval(optimum) - 1)).h;
  if (result.upper < threshold)
    return result;

  // A competitor has at most this much total loss against the dual.
  I gap = I(result.upper) - threshold;
  I e = gap / n;
  double radius = (e + root_upper(sq(e) + 2 * e)).h;
  if (radius >= .5)
    return result;
  I rate = optimum * (1 + sym(radius));
  I shift;
  bool found = false;
  for (size_t i = 0; i < terms.size(); ++i) {
    const auto &term = terms[i];
    double d = (I(term.mismatch) / term.curvature +
                root_upper(2 * gap / term.curvature)).h;
    if (d >= term.radius)
      continue;
    I limit = term.origin + sym(d) - rate * (x[i] - .5);
    shift = found ? I(max(shift.l, limit.l), min(shift.h, limit.h)) : limit;
    found = true;
  }
  if (found) {
    result.shift = shift;
    result.rate = rate;
  }
  return result;
}
} // namespace profile_dual
