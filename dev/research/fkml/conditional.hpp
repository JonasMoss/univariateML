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
bool anchors(const vector<I> &x, double a, double b, double t, double r, vector<double> &p,
             bool face = false) {
  size_t n = x.size();
  double left = a > 0 ? 1 / a : numeric_limits<double>::infinity();
  double right = b > 0 ? 1 / b : numeric_limits<double>::infinity();
  if (!(t > -left && t + r < right)) {
    r = min(r, .95 * (left + right));
    t = clamp(t, -.99 * left, .99 * right - r);
  }
  if (face) {
    t = -left;
    r = min(r, .95 * (left + right));
  }
  for (int step = 0; step < 28; ++step) {
    double g = 0, h = n / r, tt = 0, tr = 0, rr = n / (r * r);
    for (size_t i = face; i < n; ++i) {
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
    if (face) {
      g = tr = 0;
      tt = 1;
    }
    if (abs(g) + abs(h) < 1e-9 * n)
      return true;
    double det = tt * rr - tr * tr;
    if (!(det > 0))
      return false;
    double dt = (rr * g - tr * h) / det, dr = (tt * h - tr * g) / det;
    double f = 1;
    while (!(r + f * dr > 0 && (face || t + f * dt > -left) &&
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

// When the curvature test is inconclusive, bracket the maximum of
// h(z)-k*z by its slope. Concavity is global for nonnegative shapes.
double bracket(double p, I a, I b, I slope, I mismatch) {
  if (a.l < 0 || b.l < 0)
    return numeric_limits<double>::infinity();
  auto distance = [&](bool left) {
    for (double factor : {1.5, 4., 32., 1024., 1e6}) {
      double u = p / (p + (1 - p) * (left ? factor : 1 / factor));
      if (!(left ? 0 < u && u < p : p < u && u < 1))
        break;
      I L = logp(u), R = ln(1 - I(u));
      I w = inv(1 + expi((b - 1) * R - (a - 1) * L));
      I g = (1 - a) * sq(w) * expi((0 - a) * L) -
            (1 - b) * sq(1 - w) * expi((0 - b) * R);
      if (left ? g.l >= slope.h : g.h <= slope.l) {
        // Q' decreases in each shape, so the lower corner maximizes distance.
        I delta = Primitive(L, a.l).q - Primitive(R, b.l).q -
                  Primitive(logp(p), a.l).q + Primitive(ln(1 - I(p)), b.l).q;
        return delta.mag();
      }
    }
    // A finite support endpoint is also a valid bracket.
    if (left ? a.l > 0 : b.l > 0) {
      I q = Primitive(logp(p), a.l).q - Primitive(ln(1 - I(p)), b.l).q;
      return (left ? inv(a.l) + q : inv(b.l) - q).h;
    }
    return numeric_limits<double>::infinity();
  };
  double l = distance(true), r = distance(false);
  if (!isfinite(l) || !isfinite(r))
    return numeric_limits<double>::infinity();
  return (mismatch * I(-l, r)).h;
}

// Only accept a square root proposal after checking the outward inequality.
double root_upper(I q) {
  double u = sqrt(max(0., q.h)) * (1 + 1e-12) + 1e-100;
  check(sq(I(u)).l >= q.h);
  return u;
}

struct Profile {
  double upper = numeric_limits<double>::infinity();
  I contact_gap;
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
              double threshold, bool face = false) {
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
  if (face && (a.l <= 0 || x.front().l > 0 || x.front().h < 0))
    return {};
  if ((r > 50 || !anchors(x, a.mid(), b.mid(), t, r, p, face)) &&
      !anchors(x, a.mid(), b.mid(), -1., 2., p, face)) {
    // Wide initial covers can leave Newton far from either endpoint.
    if (a.l < 0 || b.l < 0 || a.h - a.l > 1. / 256 || face)
      return {};
    double left = .8 / max(.25, a.mid()), right = .8 / max(.25, b.mid());
    if (!anchors(x, a.mid(), b.mid(), -left, left + right, p))
      return {};
  }
  vector<Residual> terms(x.size());
  I C, A, B, H, sum;
  // On a zero-shape side the limiting tail slope has magnitude one.
  // Balance at a central observation so both extreme slopes can be clipped.
  bool axis = a.l >= 0 && b.l >= 0 && (a.l == 0 || b.l == 0);
  size_t last = axis && !face ? x.size() / 2 : x.size() - 1;
  for (size_t j = face; j < x.size(); ++j) {
    size_t i = j == last ? x.size() - 1 : (j == x.size() - 1 ? last : j);
    if (p[i] < l || (1 - I(p[i])).l < h)
      return {};
    Plane plane(p[i], a, b);
    // Balance the last processed slope, or the minimum for a face trial.
    I slope = !face && i == last ? 0 - sum : I(plane.g.mid());
    I mismatch = plane.g - slope + sym(plane.spread);
    terms[i].origin = plane.q + plane.qa * (a - a.mid()) + plane.qb * (b - b.mid()) +
                      sym(plane.error);
    double extra = remainder(p[i], a, b, mismatch.mag(), terms[i]);
    if (!isfinite(extra)) {
      if (axis && (face || i != last)) {
        if (a.l == 0 && slope.h > 1 - 2 * a.h)
          slope = 1 - 2 * a.h;
        if (b.l == 0 && slope.l < 2 * b.h - 1)
          slope = 2 * b.h - 1;
        mismatch = plane.g - slope + sym(plane.spread);
      }
      extra = bracket(p[i], a, b, slope, mismatch);
    }
    if (!isfinite(extra))
      return {};
    sum = sum + slope;
    H = H + slope * x[i];
    C = C + plane.ell - slope * plane.q + I(slope.mag()) * plane.error + extra;
    A = A + plane.ea - slope * plane.qa;
    B = B + plane.eb - slope * plane.qb;
  }
  I weight;
  if (face) {
    // Balance the remaining slopes at the minimum. With gap u >= 0,
    // h <= -log(2) + d log(u/2), d=(1-a)/2. Reserve 1/16 of the
    // weight to localize u, maximizing the rest over u analytically.
    weight = 0 - sum;
    if (weight.l <= 0)
      return {};
    I d = (1 - a) * .5;
    auto correction = [&](double v) {
      return v <= 0 ? 0. : (v * (log_interval(I(v) / (1.875 * weight)) - 1)).h;
    };
    // Convex in d, so the endpoint secant is an upper bound.
    double lo = max(0., d.l), hi = d.h;
    I slope = (I(correction(hi)) - correction(lo)) / (I(hi) - lo);
    C = C - logtwo + weight / a.mid() + correction(lo) +
        slope * ((1 - I(a.mid())) * .5 - lo);
    A = A - weight / (a.mid() * a) - .5 * slope;
    H = H + weight * x.front();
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
  bool found = face;
  if (face) {
    result.contact_gap = I(0, (16 * gap / weight).h);
    shift = result.contact_gap - inv(a) - rate * (x.front() - .5);
  }
  for (size_t i = face; i < terms.size(); ++i) {
    const auto &term = terms[i];
    if (term.curvature.l <= 0)
      continue;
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
