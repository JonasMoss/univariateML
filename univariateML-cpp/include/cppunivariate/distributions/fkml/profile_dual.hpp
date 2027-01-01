#pragma once
#include "../../core/libm.hpp"
#include "profile_boundary.hpp"
#include <optional>

namespace cppunivariate::fkml::profile {

// Tangent in standardized position, expanded around the shape midpoint.
struct Plane {
  I q, qa, qb, ell, ea, eb, g, gradient_a, gradient_b;
  I remainder;
  double spread;
  // A fixed-sign slope only needs curvature on the way to the mode.
  double power(I a, I b) const {
    double j = std::max({0., g.h <= -spread ? 0. : -a.l, g.l >= spread ? 0. : -b.l});
    return j > 0 ? (I(j) / (1 + I(j))).h : 0;
  }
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
    gradient_a = I(std::max(ga.l, ga2.l), std::min(ga.h, ga2.h));
    gradient_b = I(std::max(gb.l, gb2.l), std::min(gb.h, gb2.h));
    spread = (I(std::min(ga.mag(), ga2.mag())) * a.rad() + I(std::min(gb.mag(), gb2.mag())) * b.rad()).h;
    // The left primitive is concave in shape, the subtracted right
    // primitive convex. Keep their Taylor errors on opposite sides.
    auto error = [](I logp, I shape) {
      I t = shape.l * logp;
      if (t.mag() <= .125) {
        // Bound exp(t u) on 0 <= u <= 1 by its endpoint chord.
        I moment = I(1) / 12 + expi(t) / 4;
        return (I(moment.h) * logp.mag() * sq(logp) * sq(shape.rad()) * .5).h;
      }
      return (I(Primitive(logp, shape.l).second.mag()) * sq(shape.rad()) * .5).h;
    };
    remainder = I(-error(L, a), error(R, b));
  }
};

namespace profile_dual {

// Find trial probabilities for a fixed shape. These iterations only affect
// the tightness of the bound. The certificate re-evaluates every anchor.
inline bool anchors(const std::vector<I> &x, double a, double b, double t, double r, std::vector<double> &p,
             bool face, std::array<double, 2>& center) {
  std::size_t n = x.size();
  double left = a > 0 ? 1 / a : std::numeric_limits<double>::infinity();
  double right = b > 0 ? 1 / b : std::numeric_limits<double>::infinity();
  if (!(t > -left && t + r < right)) {
    r = std::min(r, .95 * (left + right));
    t = std::clamp(t, -.99 * left, .99 * right - r);
  }
  // Near the uniform corner both gaps are small. Start at gaps
  // proportional to the endpoint penalties. Only trial points depend
  // on this choice, and the dual rechecks every slope by intervals.
  bool corner = a > .75 && b > .75;
  if (corner) {
    t = -left + (face ? 0 : (1 - a) / n);
    r = right - t - (1 - b) / n;
  } else if (face) {
    t = -left;
    r = std::min(r, .95 * (left + right));
  }
  for (int step = 0; step < 28; ++step) {
    double g = 0, h = n / r, tt = 0, tr = 0, rr = n / (r * r);
    for (std::size_t i = face; i < n; ++i) {
      double y = x[i].mid(), z = t + r * y;
      double u = p[i], lo = 0, hi = 1;
      for (int j = 0; j < 32; ++j) {
        double v = 1 - u;
        double err = primitive(u, a) - primitive(v, b) - z;
        if (std::abs(err) < 1e-12)
          break;
        (err < 0 ? lo : hi) = u;
        u -= err / (libm::pow(u, a - 1) + libm::pow(v, b - 1));
        if (!(u > lo && u < hi))
          u = .5 * (lo + hi);
      }
      if (!(u > 1e-13 && u < 1 - 1e-13))
        return false;
      p[i] = u;
      double v = 1 - u, X = libm::pow(u, -a), Y = libm::pow(v, -b);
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
    if (std::abs(g) + std::abs(h) < (corner ? 1e-6 : 1e-9) * n) {
      center = {t, r};
      return true;
    }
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

inline double remainder(double p, I a, I b, double mismatch, Residual &term) {
  for (double fraction : {.09, .35, .75}) {
    double d = fraction * std::min(p, 1 - p);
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
  return std::numeric_limits<double>::infinity();
}

// When the curvature test is inconclusive, bracket the maximum of
// h(z)-k*z by its slope. Concavity is global for nonnegative shapes.
inline double bracket(double p, I a, I b, I slope, I mismatch) {
  if (a.l < 0 || b.l < 0)
    return std::numeric_limits<double>::infinity();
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
    return std::numeric_limits<double>::infinity();
  };
  double l = distance(true), r = distance(false);
  if (!std::isfinite(l) || !std::isfinite(r))
    return std::numeric_limits<double>::infinity();
  return (mismatch * I(-l, r)).h;
}

// Only accept a square root proposal after checking the outward inequality.
inline double root_upper(I q) {
  double u = std::sqrt(std::max(0., q.h)) * (1 + 1e-12) + 1e-100;
  check(sq(I(u)).l >= q.h);
  return u;
}

struct Profile {
  double upper = std::numeric_limits<double>::infinity();
  bool power = false;
  I contact_gap;
  I shift, rate; // z = shift + rate * (y - pivot)
  double pivot = .5;
};

// Q(u,a.h,b.l) bounds the start of the concave portion from above.
struct Cutoff {
  double probability = 0, position = 0;
  Cutoff(I a, I b) {
    if (a.l >= 0)
      return;
    double u = 1.001 * libm::pow(-a.l / (2 - a.l), 1 / (1 - a.l));
    I L = logp(u);
    check(((2 - I(a.l)) * expi((1 - I(a.l)) * L)).l >= -a.l);
    probability = u;
    position = (Primitive(L, a.h).q - Primitive(ln(1 - I(u)), b.l).q).h;
  }
};

// A joint quadratic upper bound for the whole inherited nuisance cover.
// Write the affine displacement as u + (y-pivot)v around the trial fit.
struct Quadratic {
  I loss, shift_score, rate_score, m00, m01, m11;
  I shift_a, rate_a, shift_b, rate_b, aa, ab, bb, la, lb;
  void add(I y, double curvature, const Plane &p, I z0, I slope) {
    I c = curvature;
    // Expand (m + dg)(e - dq) - c(e - dq)^2/2 in the shared shape
    // deviations. The interval e includes the quantile Taylor remainder.
    I e = z0 - p.q - p.remainder, m = p.g - slope;
    loss = loss + m * e - .5 * c * sq(e);
    la = la + p.gradient_a * e - (m - c * e) * p.qa;
    lb = lb + p.gradient_b * e - (m - c * e) * p.qb;
    aa = aa - (p.gradient_a + .5 * c * p.qa) * p.qa;
    bb = bb - (p.gradient_b + .5 * c * p.qb) * p.qb;
    ab = ab - p.gradient_a * p.qb - p.gradient_b * p.qa - c * p.qa * p.qb;
    // Keep the common shape deviations until after summing the scores.
    I gradient = m - c * e;
    I ga = p.gradient_a + c * p.qa, gb = p.gradient_b + c * p.qb;
    shift_a = shift_a + ga;
    rate_a = rate_a + y * ga;
    shift_b = shift_b + gb;
    rate_b = rate_b + y * gb;
    shift_score = shift_score + gradient;
    rate_score = rate_score + gradient * y;
    m00 = m00 + c;
    m01 = m01 + c * y;
    m11 = m11 + c * sq(y);
  }

  Profile solve(I base, I H, double n, I shift, double r, double rate_max,
                double threshold, I da, I db) {
    Profile result;
    // log(v) <= v-1 - (v-1)^2 / (2 max(v,1)).
    m11 = m11 + I(n) / (I(r) * std::max(r, rate_max));
    rate_score = rate_score + H + I(n) / r;
    I det = m00 * m11 - sq(m01);
    if (m00.l <= 0 || det.l <= 0)
      return {};
    // Complete both squares while retaining the linear shape scores.
    // Only range the two shape variables after forming the profile gain.
    I ratio = m01 / m00, schur = det / m00;
    I h = rate_score - ratio * shift_score;
    I ha = rate_a - ratio * shift_a, hb = rate_b - ratio * shift_b;
    I v = (h + ha * da + hb * db) / schur;
    I u = (shift_score + shift_a * da + shift_b * db) / m00 - ratio * v;
    I gain = .5 * (sq(shift_score) / m00 + sq(h) / schur);
    la = la + shift_score * shift_a / m00 + h * ha / schur;
    lb = lb + shift_score * shift_b / m00 + h * hb / schur;
    aa = aa + .5 * (sq(shift_a) / m00 + sq(ha) / schur);
    bb = bb + .5 * (sq(shift_b) / m00 + sq(hb) / schur);
    ab = ab + shift_a * shift_b / m00 + ha * hb / schur;
    gain = gain + la * da + lb * db + aa * I(0, sq(da).h) +
           bb * I(0, sq(db).h) + ab * da * db;
    result.upper = (base + loss + H * r + n * log_positive(r) + gain).h;
    result.power = true;
    if (result.upper >= threshold) {
      I gap = 2 * (I(result.upper) - threshold);
      result.shift = shift + u + sym(root_upper(gap * m11 / det));
      result.rate = r + v + sym(root_upper(gap * m00 / det));
    }
    return result;
  }
};

// Uniform lower bounds on -h'' in probability bands, with guaranteed
// minimum standardized lengths. Only used in the shape-only search.
struct Curvature {
  struct Band {
    double l, h, d, c;
  };
  std::vector<Band> bands;
  struct Grid {
    double lo, hi;
    I L, R;
  };
  Curvature(I a, I b) {
    static const auto grid = [] {
      std::vector<Grid> result;
      double lo = 0;
      for (int i = -64; i <= 65; ++i) {
        double hi = i == 65 ? 1 : 1 / (1 + std::exp(-i * .125));
        I p(lo, hi);
        if (lo == 0 || hi == 1)
          result.push_back({lo, hi, 0, 0});
        else
          result.push_back({lo, hi, ln(p), ln(1 - p)});
        lo = hi;
      }
      return result;
    }();
    bands.reserve(grid.size());
    for (auto [lo, hi, L, R] : grid) {
      if (lo == 0 || hi == 1)
        bands.push_back({lo, hi, 2, -.25});
      else {
        I X = expi((0 - a) * L), Y = expi((0 - b) * R);
        I w = inv(1 + expi((b - 1) * R - (a - 1) * L)), v = 1 - w;
        I f = (1 - a) * w * X + (1 - b) * v * Y;
        I c = a * (1 - a) * w * sq(w * X) + b * (1 - b) * v * sq(v * Y) + 2 * w * v * sq(f);
        I D = expi((a - 1) * L) + expi((b - 1) * R);
        bands.push_back({lo, hi, D.l, std::max(-.25, c.l)});
      }
    }
  }
  double bound(double p, I dist) const {
    int j = std::lower_bound(bands.begin(), bands.end(), p,
                        [](const Band &b, double v) { return b.h < v; }) -
            bands.begin();
    double result = 1e20;
    for (int dir : {-1, 1}) {
      double length = dir == 1 ? dist.h : -dist.l;
      if (length <= 0)
        continue;
      // Shorten bands to guaranteed widths. Integrate the running
      // minimum against the Taylor weight 2(1-u) over [0,1].
      double covered = 0, cur = 1e20;
      I total;
      for (int i = j; i >= 0 && i < int(bands.size()); i += dir) {
        auto b = bands[i];
        cur = std::min(cur, b.c);
        double span = std::max(0., (I(std::min(b.h, dir == 1 ? 1. : p)) - std::max(b.l, dir == 1 ? p : 0.)).l);
        double end = std::min(length, std::max(covered, (I(covered) + I(span) * b.d).l));
        I l = I(covered) / length, r = I(end) / length;
        total = total + cur * (r - l) * (2 - l - r);
        covered = end;
        if (covered == length)
          break;
      }
      if (covered < length)
        total = total - .25 * sq(1 - I(covered) / length);
      result = std::min(result, total.l);
    }
    return result == 1e20 ? -2 : result;
  }
};

inline Profile bound(const std::vector<I> &x, I a, I b, const std::vector<BoundarySearch::Box> &boxes,
              double threshold, bool face = false, bool integrated = false, bool wide = false,
              double pivot = .5) {
  if (!check(a.mag() <= 1 && b.mag() <= 1 && x.size() >= 2 && !boxes.empty())) return {};
  // The supporting planes use dyadic cell centers and half widths.
  for (I side : {a, b})
    check((side - side.mid()).mag() <= side.rad());
  Cutoff left_cut(a, b), right_cut(b, a);
  I start, finish;
  double rate_max = 0;
  double k = std::max({0., -a.l, -b.l});
  if (k > 0) {
    k = (I(k) / (1 + I(k))).h;
    // A competitor's entire affine path lies between the interpolated
    // endpoint bounds, even for a disconnected inherited cover.
    bool first = true;
    for (auto box : boxes) {
      rate_max = std::max(rate_max, inv(box.s).h);
      I lo = (0 - box.m) / box.s, hi = (1 - box.m) / box.s;
      start = first ? lo : I(std::min(start.l, lo.l), std::max(start.h, lo.h));
      finish = first ? hi : I(std::min(finish.l, hi.l), std::max(finish.h, hi.h));
      first = false;
    }
    // A work cutoff only. Wider covers keep the subdivision search.
    if (std::max(start.mag(), finish.mag()) > (wide ? 1024 : 50))
      return {};
  }
  bool power = false;
  auto seed = boxes[boxes.size() / 2];
  double r = 1 / seed.s.mid(), t = -seed.m.mid() * r;
  std::vector<double> p(x.size(), .5);
  if (face && (a.l <= 0 || x.front().l > 0 || x.front().h < 0))
    return {};
  std::array<double, 2> center{};
  // On a wide single-box cover a quartile match can keep the
  // numerical anchors near the cluster while the extremes move.
  if (integrated && wide && !face && k > 0) {
    std::size_t j = x.size() / 4;
    double width = x[x.size() - 1 - j].mid() - x[j].mid();
    if (width > 0) {
      double lo = primitive(.25, a.mid()) - primitive(.75, b.mid());
      double hi = primitive(.75, a.mid()) - primitive(.25, b.mid());
      r = (hi - lo) / width;
      t = lo - r * x[j].mid();
    }
  }
  if ((r > (wide ? 1024 : 50) || !anchors(x, a.mid(), b.mid(), t, r, p, face, center)) &&
      !anchors(x, a.mid(), b.mid(), -1., 2., p, face, center)) {
    // Wide initial covers can leave Newton far from either endpoint.
    if (a.l < 0 || b.l < 0 || a.h - a.l > 1. / 256 || face)
      return {};
    double left = .8 / std::max(.25, a.mid()), right = .8 / std::max(.25, b.mid());
    if (!anchors(x, a.mid(), b.mid(), -left, left + right, p, false, center))
      return {};
  }
  std::vector<Residual> terms(x.size());
  I C, A, B, H, sum, penalty;
  Quadratic quad;
  std::optional<Curvature> chart;
  if (integrated && k > 0 && !face)
    chart.emplace(a, b);
  // On a zero-shape side the limiting tail slope has magnitude one.
  // Balance at a central observation so both extreme slopes can be clipped.
  bool axis = a.l >= 0 && b.l >= 0 && (a.l == 0 || b.l == 0);
  std::size_t last = axis && !face ? x.size() / 2 : x.size() - 1;
  for (std::size_t j = face; j < x.size(); ++j) {
    std::size_t i = j == last ? x.size() - 1 : (j == x.size() - 1 ? last : j);
    I z;
    bool central = true;
    if (k > 0) {
      z = (1 - x[i]) * start + x[i] * finish;
      if (wide && boxes.size() == 1)
        z = (x[i] - boxes[0].m) / boxes[0].s;
      central = (a.l >= 0 || (p[i] >= left_cut.probability && z.l >= left_cut.position)) &&
                (b.l >= 0 || ((1 - I(p[i])).l >= right_cut.probability &&
                              -z.h >= right_cut.position));
    }
    Plane plane(p[i], a, b);
    // Balance the last processed slope, or the minimum for a face trial.
    I slope = !face && i == last ? 0 - sum : I(plane.g.mid());
    I mismatch = plane.g - slope + sym(plane.spread);
    terms[i].origin = plane.q + plane.qa * (a - a.mid()) + plane.qb * (b - b.mid()) +
                      plane.remainder;
    double extra = central ? remainder(p[i], a, b, mismatch.mag(), terms[i])
                           : std::numeric_limits<double>::infinity();
    if (k > 0 && !face) {
      I dist = z - terms[i].origin;
      double curvature;
      if (std::isfinite(extra)) {
        auto &term = terms[i];
        curvature = term.curvature.l;
        if (dist.mag() > term.radius) {
          // Integrate curvature to the verified radius, then use
          // concavity up to the end of the covered interval.
          I f = I(term.radius) / dist.mag();
          curvature = (term.curvature * f * (2 - f)).l;
        }
      } else {
        // h'' <= k(h')^2 gives a quadratic upper bound even in a
        // convex tail. Require a positive tangent denominator throughout.
        power = true;
        I g = plane.g + sym(plane.spread);
        double power_k = plane.power(a, b);
        double v = (power_k * g * dist).h;
        if (v >= .875) {
          if (!chart)
            return {};
          curvature = -2;
        } else {
          I u = std::max(0., v);
          curvature = -(power_k * sq(I(g.mag())) * (1 + 2 * u / (3 * (1 - u)))).h;
        }
        extra = 0; // The joint bound accounts for this residual.
      }
      if (chart) {
        curvature = std::max(curvature, chart->bound(p[i], dist));
        power = true;
      }
      I z0 = center[0] + center[1] * x[i];
      quad.add(x[i] - pivot, curvature, plane, z0, slope);
    } else if (!central) {
      return {};
    }
    if (!std::isfinite(extra)) {
      if (axis && (face || i != last)) {
        if (a.l == 0 && slope.h > 1 - 2 * a.h)
          slope = 1 - 2 * a.h;
        if (b.l == 0 && slope.l < 2 * b.h - 1)
          slope = 2 * b.h - 1;
        mismatch = plane.g - slope + sym(plane.spread);
      }
      extra = bracket(p[i], a, b, slope, mismatch);
    }
    if (!std::isfinite(extra))
      return {};
    sum = sum + slope;
    H = H + slope * x[i];
    C = C + plane.ell - slope * plane.q - slope * plane.remainder;
    penalty = penalty + extra;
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
    double lo = std::max(0., d.l), hi = d.h;
    I slope = (I(correction(hi)) - correction(lo)) / (I(hi) - lo);
    C = C - logtwo + weight / a.mid() + correction(lo) +
        slope * ((1 - I(a.mid())) * .5 - lo);
    A = A - weight / (a.mid() * a) - .5 * slope;
    H = H + weight * x.front();
  }
  if (H.h >= 0)
    return {};
  double n = x.size();
  if (power) {
    quad.la = quad.la + A;
    quad.lb = quad.lb + B;
    auto result = quad.solve(C, H, n, center[0] + pivot * I(center[1]), center[1], rate_max,
                             threshold, a - a.mid(), b - b.mid());
    result.pivot = pivot;
    return result;
  }
  C = C + penalty;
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
  for (std::size_t i = face; i < terms.size(); ++i) {
    const auto &term = terms[i];
    if (term.curvature.l <= 0)
      continue;
    double d = (I(term.mismatch) / term.curvature +
                root_upper(2 * gap / term.curvature)).h;
    if (d >= term.radius)
      continue;
    I limit = term.origin + sym(d) - rate * (x[i] - .5);
    shift = found ? I(std::max(shift.l, limit.l), std::min(shift.h, limit.h)) : limit;
    found = true;
  }
  if (found) {
    result.shift = shift;
    result.rate = rate;
  }
  return result;
}
} // namespace profile_dual

}  // namespace cppunivariate::fkml::profile
