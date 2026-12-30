// Exhaustive four-parameter search for the ordinary-sample worker.
// See peaks.md for the supporting inequality and coverage argument.
#pragma once
#include "affine_profile.hpp"
#include "mode_profile.hpp"
#include <optional>

// Add a linear combination of shift and rate directions to each
// shape direction. The midpoint Hessian only chooses the basis.
// Recompute the entire interval Hessian in that basis.
struct Shear {
  V shift{}, rate{0, 1, 0, 0};
  Shear() = default;
  Shear(const M &h, bool face) {
    double u = h[0][0].mid(), v = h[1][0].mid(), w = h[1][1].mid();
    if (face) {
      rate[3] = -h[1][3].mid() / w;
      return;
    }
    double det = u * w - v * v;
    for (int j : {2, 3}) {
      double x = h[0][j].mid(), y = h[1][j].mid();
      shift[j] = (v * y - w * x) / det;
      rate[j] = (v * x - u * y) / det;
    }
  }
};

M neighborhood_hessian(const vector<I> &x, V box, Shear basis = {}, bool face = false) {
  // Coordinates z = t + r*x
  auto [t, r, a, b] = box;
  check(r.l > 0 && a.mag() <= 1 && b.l >= -1 && b.h < 1);
  M h{};
  for (auto y : x) {
    I z = t + r * y;
    // Q grows in the left shape and decreases in the right.
    auto root = [&](double l, double m, double n) {
      bool flip = l > primitive(.5, m) - primitive(.5, n);
      return flip ? 1 - probability(-l, n, m) : probability(l, m, n);
    };
    I p(root(z.l, a.h, b.l).l, root(z.h, a.l, b.h).h);
    I L = ln(p), R = ln(1 - p);
    I X = expi((0 - a) * L), Y = expi((0 - b) * R);
    I w = inv(1 + expi((b - 1) * R - (a - 1) * L)), v = 1 - w;
    I c = 1 - a, d = 1 - b;
    I g = c * sq(w) * X - d * sq(v) * Y;
    I f = c * w * X + d * v * Y;
    I second = 0 - a * c * sq(w * X) * w - b * d * sq(v * Y) * v - 2 * w * v * sq(f);
    I ga = sq(w) * X * (0 - 1 - c * L) + 2 * w * v * f * L;
    I gb = sq(v) * Y * (1 + d * R) - 2 * w * v * f * R;
    Primitive al(L.l, a.l), ah(L.h, a.h), bl(R.l, b.l), bh(R.h, b.h);
    V u{1, y, 0 - I(ah.first.l, al.first.h), I(bh.first.l, bl.first.h)};
    for (int j : {2, 3})
      u[j] = u[j] + basis.shift[j] + y * basis.rate[j];
    V q{0, 0, ga, gb}, l{0, 0, L, 0 - R};
    for (int i = 0; i < 4; ++i)
      for (int j = 0; j <= i; ++j)
        h[i][j] = h[j][i] =
            h[i][j] + second * u[i] * u[j] + q[i] * u[j] + q[j] * u[i] - w * v * l[i] * l[j];
    h[2][2] = h[2][2] - g * I(al.second.l, ah.second.h);
    h[3][3] = h[3][3] + g * I(bl.second.l, bh.second.h);
  }
  I curvature = (int(x.size()) + int(face)) / sq(r);
  for (int i = 1; i < 4; ++i)
    for (int j = 1; j <= i; ++j)
      h[i][j] = h[j][i] = h[i][j] - curvature * basis.rate[i] * basis.rate[j];
  return h;
}

bool negative_definite(M h) {
  for (int i = 0; i < 4; ++i) {
    if (h[i][i].h >= 0)
      return false;
    for (int j = i + 1; j < 4; ++j)
      for (int k = i + 1; k < 4; ++k)
        h[j][k] = h[j][k] + h[j][i] * h[i][k] / (0 - h[i][i]);
  }
  return true;
}
bool strictly_concave(const vector<I> &x, V box) {
  M h = neighborhood_hessian(x, box);
  return negative_definite(h) || negative_definite(neighborhood_hessian(x, box, Shear(h, false)));
}
// For long tails the interval Hessian over a single block can be too
// wide. Verify the same strict inequality on a closed cover instead.
bool concave_cover(const vector<I> &data, V box, int dimensions, int stop = 0) {
  if (dimensions == stop)
    return strictly_concave(data, box);
  int j = dimensions - 1;
  I side = box[j];
  box[j] = I(side.l, side.mid());
  if (!concave_cover(data, box, j, stop))
    return false;
  box[j] = I(side.mid(), side.h);
  return concave_cover(data, box, j, stop);
}

struct Mesh {
  I a, b;
  double delta;
  optional<TailEnvelope> envelope;
  struct Anchor : Plane {
    I origin, constant, left, right;
    double k;
    Anchor(double p, I a, I b) : Plane(p, a, b) {
      origin = q + qa * (a - a.mid()) + qb * (b - b.mid());
      constant = ell - g * q - g * remainder;
      left = ea - g * qa;
      right = eb - g * qb;
      k = power(a, b);
    }
  };
  struct Item {
    int key;
    Anchor plane;
  };
  vector<Item> planes;
  Mesh(I A, I B) : a(A), b(B) { delta = max(1e-8, 1.6 * max(a.rad(), b.rad())); }
  // A logit grid supplies trial points only. Each tangent is valid
  // independently of how close the selected point is to the inverse.
  const Anchor &at(double z) {
    auto it = lower_bound(planes.begin(), planes.end(), z,
                          [](const Item &p, double y) { return p.plane.q.mid() < y; });
    int lo = it == planes.begin() ? -int(10 / delta) - 1 : (it - 1)->key;
    int hi = it == planes.end() ? int(10 / delta) + 1 : it->key;
    while (hi - lo > 1) {
      int i = lo + (hi - lo) / 2;
      double p = 1 / (1 + exp(-i * delta));
      if (primitive(p, a.mid()) - primitive(1 - p, b.mid()) < z)
        lo = i;
      else
        hi = i;
    }
    if (it != planes.begin() && (it - 1)->key == lo)
      return (it - 1)->plane;
    if (it != planes.end() && it->key == hi)
      return it->plane;
    Item item{lo, Anchor(1 / (1 + exp(-(lo + .5) * delta)), a, b)};
    check(it == planes.begin() || (it - 1)->plane.q.mid() <= item.plane.q.mid());
    check(it == planes.end() || item.plane.q.mid() <= it->plane.q.mid());
    return planes.insert(it, item)->plane;
  }
};

struct Peaks {
  using Box = BoundarySearch::Box;
  BoundarySearch &search;
  vector<I> &x;
  int depth = 0;
  int sweep_limit = 0, sweeps = 0, swept = 0;
  int attempts = 0, pruned = 0, contracted = 0, concave_fallbacks = 0;
  int tail_splits = 0, deep_bounds = 0, deep_contracted = 0;
  int power_bounds = 0, power_pruned = 0, power_contracted = 0;
  bool shape_only = false;
  double max_rate = 0;
  bool contact = false;
  bool uniform = false;
  bool lower_face = false;
  bool wide = false;
  double pivot = .5;
  V region;
  Peaks(BoundarySearch &s) : search(s), x(s.x) {}
  // Upper bound outside the already verified local region.
  double rival(Mesh &mesh, I m, I s) {
    check(--search.remaining >= 0);
    if ((mesh.a.l > 0 && (s - m * mesh.a).h < 0) || (mesh.b.l > 0 && (s - (1 - m) * mesh.b).h < 0))
      return -numeric_limits<double>::infinity();

    if (mesh.a.l >= region[2].l && mesh.a.h <= region[2].h && mesh.b.l >= region[3].l &&
        mesh.b.h <= region[3].h) {
      I t = contact ? inv(mesh.a) - m / s : (pivot - m) / s, r = inv(s);
      if (t.l >= region[0].l && t.h <= region[0].h && r.l >= region[1].l && r.h <= region[1].h)
        return -numeric_limits<double>::infinity();
    }
    return upper_bound_loglik(mesh, m, s);
  }

  double penalty(const Mesh &mesh, I z) {
    double far = max(z.l, -z.h);
    double cost = far > 1 ? log_interval(1 + sq(I(far))).l : logtwo.l;
    return mesh.envelope ? max(cost, mesh.envelope->cost(z)) : cost;
  }

  double upper_bound_loglik(Mesh &mesh, I m, I s) {
    I r = inv(s), da = mesh.a - mesh.a.mid(), db = mesh.b - mesh.b.mid();
    I C, G, H, A, B;
    bool endpoint = contact && mesh.a.l >= .875 && (inv(mesh.a) - m * r).h < .05;
    I gap;
    if (endpoint) {
      gap = inv(mesh.a) - m * r;
      gap.l = max(0., gap.l);
      if (gap.h < 0)
        return -numeric_limits<double>::infinity();
    }
    for (size_t i = endpoint; i < x.size(); ++i) {
      auto y = x[i];
      I z = (y - m) * r;
      double target = z.mid();
      const auto &initial = mesh.at(target);
      double offset = (abs(initial.qa.l) + abs(initial.qb.l)) * mesh.a.rad() + z.rad();
      const auto &p = initial.g.mag() * offset > .35
                          ? mesh.at(target + copysign(offset, initial.g.mid()))
                          : initial;
      I diff = z - p.origin;
      I dist = diff - p.remainder;
      I excess = I(p.spread) * dist.mag();
      double k = p.k;
      if (k > 0) {
        I d = (p.g + sym(p.spread)) * dist;
        // Fall back to the universal density cap before the supporting
        // line of the inverse density power approaches zero.
        I u = max(0., (k * d).h);
        if (u.h >= .75) {
          double cost = penalty(mesh, z);
          if (!isfinite(cost))
            return -cost;
          C = C - cost;
          continue;
        }
        excess = excess + .5 * k * sq(I(d.mag())) * (1 + 2 * u / (3 * (1 - u)));
      }
      if (excess.h > .05) {
        double cost = penalty(mesh, z);
        if (!isfinite(cost))
          return -cost;
        if (p.ell.h + p.g.mid() * diff.mid() + excess.h > -cost) {
          C = C - cost;
          continue;
        }
      }
      C = C + p.constant + excess;
      G = G + p.g;
      H = H + p.g * y;
      A = A + p.left;
      B = B + p.right;
    }
    // Sum slopes before taking ranges. All observations share the
    // same shapes, location and reciprocal scale.
    I base = C + A * da + B * db;
    I slope = H - G * m;
    if (endpoint) {
      // z = r*y + gap - 1/a. Keep the support constraint when
      // optimizing the common location term.
      // The gap is at least p + p^a/a. Bound p by gap / divisor,
      // then use weighted AM-GM on D >= p^(a-1) + 1.
      double cap = max(1e-30, gap.h * .5);
      I divisor = 1 + expi((mesh.a.h - 1) * logp(cap)) / mesh.a.h;
      double w = 1 / (1 + pow(cap, 1 - mesh.a.mid()));
      I entropy = I(w) * logp(w) + (1 - I(w)) * ln(1 - I(w));
      I gradient = A + G / (mesh.a.mid() * mesh.a);
      // At fixed gap the remaining bound is affine in a. A tangent
      // to log(gap) bounds its maximum at either shape endpoint.
      auto bound = [&](double a) {
        I d = I(w) * (1 - a);
        double g0 = clamp(d.mid() / max(1e-30, -G.h), max(1e-30, gap.l), max(1e-30, gap.h));
        return (gradient * (a - mesh.a.mid()) + d * (logp(g0) - log_interval(divisor) - 1) +
                (G + d / g0) * gap)
            .h;
      };
      base = C + entropy - G / mesh.a.mid() + max(bound(mesh.a.l), bound(mesh.a.h)) + B * db;
      slope = H;
    }
    double N = x.size();
    double r0 = clamp(-N / min(-1e-60, slope.h), r.l, r.h);
    I upper = base + N * log_positive(r0) - N + (slope + I(N) / r0) * r;
    return upper.h;
  }
  // A shape cell owns a cover of the location-scale pairs still in contention.
  // Its key bounds the profiled likelihood outside the verified local region.
  struct Cell {
    I a, b;
    int level;
    double upper;
    vector<Box> boxes;
    bool operator<(const Cell &other) const { return upper < other.upper; }
  };
  double pending = numeric_limits<double>::infinity();

  // Return one upper bound for the entire shape rectangle. Only the
  // contact search can use the gap coordinate to prove local containment.
  profile_dual::Profile profile(I a, I b, const vector<Box> &boxes) {
    double cap = numeric_limits<double>::infinity();
    if (a.l > 0 && b.l > 0) {
      // Supported data span one unit, so rate <= 1/a + 1/b and D >= 2.
      cap = (I(x.size()) * (log_interval(inv(a.l) + inv(b.l)) - logtwo)).h;
      if (cap < search.threshold) {
        profile_dual::Profile result;
        result.upper = cap;
        return result;
      }
    }
    // Only propagate a face enclosure on cells approaching that face.
    bool face = contact && (1 - a.h) <= 2 * a.rad();
    auto proof = profile_dual::bound(x, a, b, boxes, search.threshold, face, shape_only, wide, pivot);
    if (face && !isfinite(proof.upper))
      proof = profile_dual::bound(x, a, b, boxes, search.threshold, false, shape_only);
    // At nonnegative shapes the boxes supply only a numerical seed.
    // A reflected endpoint trial can reject a cell even if Newton fails.
    if (a.l >= 0 && b.l >= 0 && !isfinite(proof.upper) && max(a.l, b.l) >= .75) {
      if (a.l >= b.l && !face) {
        cap = min(cap, profile_dual::bound(x, a, b, boxes, search.threshold, true).upper);
      } else if (b.l > a.l) {
        vector<I> reflected;
        for (auto it = x.rbegin(); it != x.rend(); ++it)
          reflected.push_back(1 - *it);
        cap = min(cap, profile_dual::bound(reflected, b, a, boxes, search.threshold, true).upper);
      }
    }
    // The span and reflected bounds alone need not converge on refinement.
    if (cap < search.threshold || isfinite(proof.upper))
      proof.upper = min(proof.upper, cap);
    return proof;
  }

  // Enclose the inherited nuisance cover in centered affine coordinates.
  // Only a strict exclusion changes the cover.
  bool sweep(I a, I b, const vector<Box> &boxes) {
    check(--search.remaining >= 0);
    ++sweeps;
    try {
      check(!boxes.empty() && search.threshold > 0);
      I shift, rate;
      for (const auto &box : boxes) {
        I r = inv(box.s), t = (.5 - box.m) * r;
        if (&box == &boxes.front()) {
          rate = r;
          shift = t;
        } else {
          rate = I(min(rate.l, r.l), max(rate.h, r.h));
          shift = I(min(shift.l, t.l), max(shift.h, t.h));
        }
      }
      vector<I> centered;
      for (I y : x) centered.push_back(y - .5);
      double cutoff = search.threshold;
      double upper = mode_profile::Sample::sweep<64>(
          centered, a, b, shift, rate, nextafter(cutoff, 0.), cutoff);
      if (upper < cutoff) {
        ++swept;
        return true;
      }
    } catch (const runtime_error &) {
      // Inconclusive. Subdivide the inherited boxes as usual.
    }
    return false;
  }

  // At a double contact the two endpoint penalties can each
  // absorb one support gap. See contact_fit.md.
  bool uniform_corner(I a, I b) const {
    double n = x.size();
    I excess = (inv(a) + inv(b)) * .5 - 1;
    auto coefficient = [&](I shape, bool right) {
      I c = 1 - shape;
      I bound = n / I(shape.l) + log_interval(I(c.h) / (2 * n)) - 1;
      for (size_t i = 1; i < x.size(); ++i) {
        I y = right ? 1 - x[x.size() - 1 - i] : x[i];
        bound = bound + logp(min(1., (y + excess).h));
      }
      return bound.h;
    };
    double u = coefficient(a, false), v = coefficient(b, true);
    return (u < 0 && v < 0) || (u * (1 - a) + v * (1 - b)).h < 0;
  }

  // Pair the outer observations to cancel location and optimize
  // the resulting log-plus-linear upper bound over all rates.
  bool exclude_nonnegative() const {
    int n = x.size();
    I span;
    for (int k = 1; k <= n / 2; ++k) {
      span = span + x[n-k] - x[k-1];
      if (span.l <= 0)
        continue;
      I upper = n * (log_interval(I(n) / span) - 1) + 2*k*(1.25 - logtwo) -
                (n-2*k)*logtwo;
      if (upper.h < search.threshold)
        return true;
    }
    return false;
  }

  void refine(vector<Cell> &heap, const Cell &parent, I a, I b) {
    int level = parent.level + 1;
    // Near a root, fast series error can dominate the likelihood gap.
    precise = level >= 19;
    depth = max(depth, level);
    Cell child{a, b, level, parent.upper, {}};
    bool concave = a.l >= 0 && b.l >= 0;
    if (wide && level == 1 && concave) {
      check(--search.remaining >= 0);
      if (exclude_nonnegative())
        return;
    }
    if (level < 3 && (concave || shape_only)) {
      child.boxes = parent.boxes;
    } else if (level < 3) {
      Envelope env(a, b);
      for (auto box : parent.boxes)
        search.collect(env, false, box.m, box.s, level ? 2 : 3, child.boxes);
    } else {
      // Try one dual bound for the whole shape cell. The size and depth
      // cutoffs only control when this extra work is likely to pay off.
      bool try_dual = shape_only ? level >= 6 : level >= 5 && (parent.boxes.size() >= 5 || level >= 7);
      if (concave || try_dual) {
        check(--search.remaining >= 0);
        ++attempts;
        if (uniform && min(a.l, b.l) >= .5 && uniform_corner(a, b)) {
          ++pruned;
          return;
        }
        try {
          auto proof = profile(a, b, parent.boxes);
          bool deep = proof.power && min(a.l, b.l) < -.5;
          deep_bounds += deep;
          power_bounds += proof.power;
          double upper = proof.upper;
          if (upper < search.threshold) {
            ++pruned;
            power_pruned += proof.power;
            return;
          }
          child.upper = min(child.upper, upper);
          // A loose power enclosure can stall refinement. Require its
          // relative rate radius to shrink with the dyadic shape cells.
          bool narrow = proof.rate.rad() < min(.1, 8 * a.rad()) * proof.rate.l;
          if (proof.rate.l > 0 && (!proof.power || narrow || (shape_only && level >= 11))) {
            // The dual gap covers every competitive nuisance pair. Replace
            // the old boxes by this enclosure and bisect only the shapes.
            I shift = proof.shift;
            if (pivot != proof.pivot)
              shift = shift + (I(pivot) - proof.pivot) * proof.rate;
            if (contact && a.l > 0)
              shift = proof.contact_gap.h > 0 ? proof.contact_gap : shift - .5 * proof.rate + inv(a);
            if ((!contact || a.l > 0) && a.l >= region[2].l && a.h <= region[2].h && b.l >= region[3].l &&
                b.h <= region[3].h && shift.l >= region[0].l &&
                shift.h <= region[0].h && proof.rate.l >= region[1].l &&
                proof.rate.h <= region[1].h) {
              ++pruned;
              power_pruned += proof.power;
              return;
            }
            I m = proof.pivot - proof.shift / proof.rate;
            I s = inv(proof.rate);
            if (shape_only && wide) {
              // Both enclosures cover every competitor. Never expand a
              // tight polygon hull when passing on a looser dual bound.
              check(parent.boxes.size() == 1);
              const Box &old = parent.boxes.front();
              if (m.h < old.m.l || m.l > old.m.h || s.h < old.s.l || s.l > old.s.h)
                return;
              m = I(max(old.m.l, m.l), min(old.m.h, m.h));
              s = I(max(old.s.l, s.l), min(old.s.h, s.h));
            }
            child.boxes.push_back({m, s});
            ++contracted;
            power_contracted += proof.power;
            deep_contracted += deep;
          } else if (concave && isfinite(upper)) {
            child.boxes = parent.boxes;
          }
        } catch (const runtime_error &) {
          // No valid dual bound. Retain the full inherited cover.
        }
      }
      // On coarse concave cells an inconclusive trial can simply pass
      // the entire cover on to smaller shape rectangles.
      if (child.boxes.empty() && concave && level <= 8)
        child.boxes = parent.boxes;
      if (child.boxes.empty() && shape_only) {
        if ((!concave && level >= 4) || (wide && level >= 9)) {
          check(parent.boxes.size() == 1);
          Box box = parent.boxes.front();
          Mesh mesh(a, b);
          if (level >= 6 && rival(mesh, box.m, box.s) < search.threshold)
            return;
          check(--search.remaining >= 0);
          ++sweeps;
          double step = level <= 4 ? .75 : level == 5 ? .6 : level == 6 ? .5 : .375;
          if (wide && level >= 10)
            step = level < 14 ? .25 : .125;
          affine_profile::Polygon polygon(a, b, step, wide);
          if (polygon.exclude(x, search.threshold, max_rate, box)) {
            ++swept;
            return;
          }
          child.boxes.push_back(box);
        } else
          child.boxes = parent.boxes;
      }
      if (child.boxes.empty()) {
        check(!shape_only);
        if (concave)
          ++concave_fallbacks;
        // A coarse, skewed shape cell can still have many nuisance
        // boxes. Bound the extra work independently of the node budget.
        if (sweeps < sweep_limit && !concave && level == 4 && abs(a.l - b.l) >= 1 &&
            parent.boxes.size() >= 20 && sweep(a, b, parent.boxes))
          return;
        Mesh mesh(a, b);
        if (level <= 5 && parent.boxes.size() >= 6)
          mesh.envelope.emplace(a, b);
        double cap = search.threshold;
        auto retain = [&](I m, I s, double bound) {
          if (bound >= search.threshold) {
            child.boxes.push_back({m, s});
            cap = max(cap, bound);
          }
        };
        for (auto box : parent.boxes) {
          I m = box.m, s = box.s;
          // Test the entire inherited box before splitting. At coarse
          // levels balance location width against twice the scale width.
          double whole = rival(mesh, m, s);
          if (whole < search.threshold)
            continue;
          if (!concave)
            ++tail_splits;
          auto split = [&](I u, I v) { retain(u, v, min(whole, rival(mesh, u, v))); };
          if (level <= 5 && m.rad() <= 2 * s.rad()) {
            split(m, I(s.l, s.mid()));
            split(m, I(s.mid(), s.h));
          } else {
            for (I u : {I(m.l, m.mid()), I(m.mid(), m.h)}) {
              if (level <= 5) {
                split(u, s);
              } else {
                split(u, I(s.l, s.mid()));
                split(u, I(s.mid(), s.h));
              }
            }
          }
        }
        child.upper = min(child.upper, cap);
      }
    }
    if (child.boxes.empty())
      return;
    check(level < (shape_only || lower_face ? 31 : contact ? 26 : 22));
    heap.push_back(std::move(child));
    push_heap(heap.begin(), heap.end());
  }

  // Convert the surviving profile cap back to the original sample units.
  double global_upper(double local, I normalization) const {
    if (!isfinite(pending))
      return pending;
    return max(local, (I(pending) - normalization).h);
  }

  void run(V fit, const vector<double> &raw) {

    auto extremes = minmax_element(raw.begin(), raw.end());
    I width = I(*extremes.second) - *extremes.first;
    I center = I(*extremes.first) + width * .5;
    lower_face = fit[2].l == -1 || fit[3].l == -1;
    wide = lower_face || (shape_only && min(fit[2].l, fit[3].l) < -.5);
    if (lower_face || (wide && (width / fit[1]).l > 32)) {
      pivot = ((fit[0] - *extremes.first) / width).mid();
      center = *extremes.first + pivot * width;
    }
    vector<I> data;
    for (auto y : x)
      data.push_back(y - pivot);
    for (double h = .01; h > 1e-8; h *= .5) {
      V block{(center - fit[0]) / fit[1] + sym(h * 2), width / fit[1] + sym(h * width.l / fit[1].l),
              fit[2] + sym(h), fit[3] + sym(h)};
      try {
        for (int j : {2,3})
          if (fit[j].l == -1) block[j].l = -1;
        int dimensions = min(fit[2].l, fit[3].l) < -.5 ? 4 : 0;
        if (concave_cover(data, block, dimensions, shape_only && dimensions ? 2 : 0)) {
          region = block;
          break;
        }
      } catch (const runtime_error &) {
        // Retry with a smaller neighborhood. No box has been excluded.
      }
    }
    check(region[1].l > 0);
    cover();
  }
  // On a = 1 monotonicity reduces location to contact. On a = -1
  // use tangent bounds after two preliminary levels of probability bins.
  bool edge(double a, I b, int level, const vector<Box> &boxes) {
    vector<Box> keep;
    if (a == 1 || level < 2) {
      Envelope env(a, b);
      int splits = a == 1 ? (level == 0 ? 3 : 1) : (level == 0 ? 4 : 2);
      for (auto box : boxes)
        search.collect(env, a == 1, box.m, box.s, splits, keep);
    } else {
      Mesh mesh(a, b);
      mesh.envelope.emplace(a, b);
      auto possible = [&](I m, I s) {
        check(--search.remaining >= 0);
        return upper_bound_loglik(mesh, m, s) >= search.threshold;
      };
      for (auto box : boxes) {
        I m = box.m, s = box.s;
        if (!possible(m, s))
          continue;
        for (I u : {I(m.l, m.mid()), I(m.mid(), m.h)})
          for (I v : {I(s.l, s.mid()), I(s.mid(), s.h)})
            if (possible(u, v))
              keep.push_back({u, v});
      }
    }
    if (keep.empty())
      return true;
    if (level == 9)
      return false;
    return edge(a, I(b.l, b.mid()), level + 1, keep) && edge(a, I(b.mid(), b.h), level + 1, keep);
  }

  bool exclude_edges(const vector<double> &raw, I ll, int limit) {
    search.prepare(raw, ll, limit);
    vector<Box> boxes = initial_boxes();
    for (int flip = 0; flip < 2; ++flip) {
      if (!edge(1, I(-1, 1), 0, boxes) || !edge(-1, I(-1, 1), 0, boxes))
        return false;
      for (I &v : x)
        v = 1 - v;
      reverse(x.begin(), x.end());
    }
    return true;
  }

  vector<Box> initial_boxes() const {
    vector<Box> boxes;
    for (double scale = .5; scale > search.smallest; scale *= .5)
      boxes.push_back({I(-1, 2), I(scale * .5, scale)});

    return boxes;
  }

  void cover() {
    vector<Cell> heap;
    if (shape_only)
      max_rate = affine_profile::rate_limit(x, search.threshold);
    vector<Box> seed =
        shape_only ? vector<Box>{{I(-1, 2), I(search.smallest, .5)}} : initial_boxes();
    refine(heap, {0, 0, -1, pending, seed}, I(-1, 1), I(-1, 1));
    while (!heap.empty()) {
      // Keep this bound in force until ALL children have been processed.
      // It also dominates every untouched sibling on interruption.
      pending = heap.front().upper;
      pop_heap(heap.begin(), heap.end());
      Cell top = std::move(heap.back());
      heap.pop_back();
      I a = top.a, b = top.b;
      for (I u : {I(a.l, a.mid()), I(a.mid(), a.h)})
        for (I v : {I(b.l, b.mid()), I(b.mid(), b.h)})
          refine(heap, top, u, v);
    }
    pending = search.threshold;
  }
};
