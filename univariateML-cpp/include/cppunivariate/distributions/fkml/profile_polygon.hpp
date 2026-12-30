#pragma once
#include "profile_dual.hpp"
#include <utility>

namespace cppunivariate::fkml::profile {

// See dev/research/fkml/affine_profile.md for the majorization and coverage arguments.

namespace affine_profile {
struct Knot {
  double z, h;
  I slope;
};

struct Event {
  double rate;
  double jump;
  bool operator<(const Event &o) const { return rate < o.rate; }
};

struct Polygon {
  std::vector<Knot> knots;
  double group_width = 0;
  bool wide;
  // Use a trial logit mesh, with anchors between adjacent knots.
  Polygon(I a, I b, double step, bool wide = false) : wide(wide) {
    if (!check(a.mag() <= 1 && b.mag() <= 1 && step >= .125 && step <= 1)) return;
    group_width = std::min(std::max(a.rad(), b.rad()) * 1.25, .08);
    double inf = std::numeric_limits<double>::infinity();
    auto prob = [](double u) { return 1 / (1 + std::exp(-u)); };
    auto q = [&](double u) {
      double p = prob(u);
      return primitive(p, a.mid()) - primitive(1 - p, b.mid());
    };
    auto add = [&](double z) { knots.push_back({z, -inf, 0}); };
    int count = int(6 / step);
    add(q(-count * step));
    for (int i = -count; i < count; ++i) {
      double l = knots.back().z, r = q((i + 1) * step);
      if (!check(l < r)) return;
      Plane p(prob((i + .5) * step), a, b);
      double k = p.power(a, b);
      I da = a - a.mid(), db = b - b.mid();
      I C = p.ell - p.g * p.q + (p.ea - p.g * p.qa) * da + (p.eb - p.g * p.qb) * db -
            p.g * p.remainder;
      I origin = p.q + p.qa * da + p.qb * db + p.remainder;
      auto cap = [&](double z) {
        I d = z - origin;
        I u = k * (p.g + sym(p.spread)) * d;
        if (u.h >= .95)
          return inf;
        I v = std::max(0., u.h);
        return (C + p.g * z + p.spread * I(d.mag()) +
                .5 * k * sq(I(((p.g + sym(p.spread)) * d).mag())) * (1 + 2 * v / (3 * (1 - v))))
            .h;
      };
      double x = cap(l), y = cap(r);
      if (std::max(x, y) > -logtwo.l)
        x = y = -logtwo.l;
      if (l >= 1 || r <= -1) {
        double xl = -log_interval(1 + sq(I(l))).l, yr = -log_interval(1 + sq(I(r))).l;
        if (xl + yr < x + y) {
          x = xl;
          y = yr;
        }
      }
      knots.back().h = std::max(knots.back().h, x);
      add(r);
      knots.back().h = y;
    }
    for (int side : {-1, 1}) {
      if (side == -1)
        std::reverse(knots.begin(), knots.end());
      double z = side * knots.back().z;
      double shape = side == -1 ? a.l : b.l;
      if (shape > 0) {
        double end = inv(shape).h;
        if (end > z) {
          // Tail from a fixed anchor with known outward slope.
          Plane p(prob(side * count * step), a, b);
          I g = p.g + sym(p.spread);

          I origin = p.q + p.qa * (a - a.mid()) + p.qb * (b - b.mid()) + p.remainder;
          I h = p.ell + p.ea * (a - a.mid()) + p.eb * (b - b.mid());
          auto cap = [&](double t) {
            return (side * g).h <= 0 ? (h + g * (side * t - origin)).h : -logtwo.l;
          };
          knots.back().h = std::max(knots.back().h, cap(z));
          add(side * end);
          // Keep the exterior constant below its incident vertex,
          // even when the tangent at a distant endpoint is very low.
          knots.back().h = std::max(-512., cap(end));
        }
        add(side * (std::max(z, end) + 1));
        knots.back().h = -512;
      } else {
        if (!check(z >= 1)) return;
        Plane p(prob(side * count * step), a, b);
        I g = p.g + sym(p.spread);
        I origin = p.q + p.qa * (a - a.mid()) + p.qb * (b - b.mid()) + p.remainder;
        I h = p.ell + p.ea * (a - a.mid()) + p.eb * (b - b.mid());
        double k = p.power(a, b);
        auto tail = [&](double v) {
          I d = g * (side * v - origin);
          if (k == 0)
            return (h + d).h;
          if ((k * d).h >= 1)
            return inf;
          return (h - log_interval(1 - k * d) / k).h;
        };
        auto cap = [](double v) { return -log_interval(1 + sq(I(v))).l; };
        while (z < 0x1p26) {
          double l = tail(z), r = tail(2 * z);
          if (l + r > cap(z) + cap(2 * z)) {
            l = cap(z);
            r = cap(2 * z);
          }
          knots.back().h = std::max(knots.back().h, l);
          z *= 2;
          add(side * z);
          knots.back().h = std::max(-512., r);
        }
      }
      if (side == -1)
        std::reverse(knots.begin(), knots.end());
    }
    check(knots.front().h <= knots[1].h && knots.back().h <= knots[knots.size() - 2].h);
    for (std::size_t i = 1; i < knots.size(); ++i) {
      auto &l = knots[i - 1], &r = knots[i];
      l.slope = (I(r.h) - l.h) / (I(r.z) - l.z);
    }
  }
  bool exclude(const std::vector<I> &data, double threshold, double limit,
               BoundarySearch::Box &box) const {
    if (!check(limit >= 2 && limit <= 0x1p24 && data.size() >= 4)) return false;
    double min_m = 2, max_m = -1, min_r = limit, max_r = 0;
    I rates = inv(box.s);
    limit = std::min(limit, rates.h);
    double start = std::max(2., rates.l);
    if (limit < start)
      return true;
    int n = data.size(), m = knots.size();
    // Jensen with curvature bounded by 1/4. Charge the within-group variance
    // once as a quadratic in rate. Round group means to points
    // and compensate with the Lipschitz constant of the polygon.
    std::vector<I> x;
    std::vector<int> weight;
    I quadratic;
    // Bound the within-group spread in standardized coordinates.
    double floor_width = n <= 30 || (wide && group_width < .0002) ? 0. : .032;
    double span = wide && group_width < .01 ? .5 : 5.;
    double width = std::min(std::max(group_width, floor_width), span / limit);
    for (int i = 0; i < n;) {
      int j = i + 1;
      // Keep the sample extremes at their own support constraints.
      while (i > 0 && j < n - 1 && data[j].h - data[i].l <= width)
        ++j;
      I mean = data[i];
      if (j > i + 1) {
        for (int t = i + 1; t < j; ++t)
          mean = mean + data[t];
        mean = mean / (j - i);
        for (int t = i; t < j; ++t)
          quadratic = quadratic + .125 * sq(data[t] - mean);
      }
      x.push_back(mean);
      weight.push_back(j - i);
      i = j;
    }
    int groups = x.size();
    double lip = 0;
    for (auto &p : knots)
      lip = std::max(lip, p.slope.mag());
    I error;
    for (int i = 0; i < groups; ++i)
      error = error + I(weight[i]) * lip * (x[i] - x[i].mid()).mag();
    check((n * (log_positive(limit) + std::max(knots.front().h, knots.back().h)) + error * limit +
           quadratic * sq(I(limit)))
              .h < threshold);
    std::vector<Event> events;
    // At fixed rate the sum is convex between downward bends.
    // Include uncertain bends and visit every translated copy.
    std::vector<int> active;
    for (int k = 1; k < m - 1; ++k)
      if (knots[k - 1].slope.h > knots[k].slope.l)
        active.push_back(k);
    std::vector<double> changes(m);
    for (int j = 0; j < m; ++j)
      changes[j] = (knots[j].slope - (j ? knots[j - 1].slope : I(0))).h;
    std::vector<I> gaps(m);
    for (std::size_t id = 0; id < active.size(); ++id) {
      int k = active[id];
      for (int j = 0; j < m; ++j)
        gaps[j] = j > k ? I(knots[j].z) - knots[k].z : I(knots[k].z) - knots[j].z;
      for (int i = 0; i < groups; ++i) {
        I pivot = x[i];
        auto neighbors = [&](I scale) {
          double low = -1, high = 2;
          if (id + 1 < active.size())
            low = (I(pivot.mid()) - knots[active[id + 1]].z * scale).l;
          if (id)
            high = (I(pivot.mid()) - knots[active[id - 1]].z * scale).h;
          if (i > 0 && x[i - 1].mid() < pivot.mid())
            low = std::max(low, (I(x[i - 1].mid()) - knots[k].z * scale).l);
          if (i + 1 < groups && x[i + 1].mid() > pivot.mid())
            high = std::min(high, (I(x[i + 1].mid()) - knots[k].z * scale).h);
          return std::make_pair(low, high);
        };
        auto range = neighbors(inv(I(start, limit)));
        if (range.first > box.m.h || range.second < box.m.l)
          continue;
        events.clear();
        double slope = error.h, base = (I(n) * knots[k].h).h;
        for (int t = 0; t < groups; ++t) {
          I y = x[t];
          if (y.mid() == pivot.mid())
            continue;
          bool right = y.mid() > pivot.mid();
          I d = right ? I(y.mid()) - pivot.mid() : I(pivot.mid()) - y.mid();
          if (!check(d.l > 0)) return false;
          I weighted = d * weight[t];
          int dir = right ? 1 : -1, j = k + dir;
          I initial = I(knots[k].z) + dir * d * start;
          while (j >= 0 && j < m && (right ? knots[j].z < initial.l : knots[j].z > initial.h))
            j += dir;
          int anchor = j - dir;
          I gradient = right ? knots[anchor].slope : j < 0 ? I(0) : knots[j].slope;
          if (anchor != k) {
            I offset =
                I(knots[anchor].h) - knots[k].h + gradient * (I(knots[k].z) - knots[anchor].z);
            base = up(base + (weight[t] * offset).h);
          }
          slope = up(slope + (weighted * (right ? gradient : 0 - gradient)).h);
          for (; j >= 0 && j < m; j += dir) {
            I dz = gaps[j];
            if (dz.l > up(limit * d.h))
              break;
            // Increase the hinge coefficient, then move the bend
            // earlier for a gain and later for a loss.
            double jump = up(changes[j] * (changes[j] > 0 ? weighted.h : weighted.l));
            double rate = jump > 0 ? dn(dz.l / d.h) : up(dz.h / d.l);
            if (rate < limit)
              events.push_back({rate, jump});
          }
        }
        std::sort(events.begin(), events.end());
        double lo = start;
        auto possible = [&](double hi) {
          if (hi < lo)
            return;
          double r = slope >= 0 ? hi : std::clamp(-n / slope, lo, hi);
          // Tangent to n log(rate) at r. Only upper endpoints
          // are needed because all rates are positive.
          double linear = up(slope + up(n / r));
          double constant = up(up(base + up(n * log_positive(r).h)) - n);
          double cap = up(up(constant + up(linear * (linear > 0 ? hi : lo))) +
                          up(quadratic.h * up(hi * hi)));
          if (cap >= threshold) {
            // A competitive point can be between bends. Include
            // both neighboring intervals using any known bend on
            // each side, then intersect with the inherited hull.
            I scale = inv(I(lo, hi));
            auto [low, high] = neighbors(scale);
            if (low <= box.m.h && high >= box.m.l) {
              min_m = std::min(min_m, low);
              max_m = std::max(max_m, high);
              min_r = std::min(min_r, lo);
              max_r = std::max(max_r, hi);
            }
          }
          lo = hi;
        };
        for (auto e : events) {
          possible(e.rate);
          slope = up(slope + e.jump);
          base = up(base - dn(e.jump * e.rate));
        }
        possible(limit);
      }
    }
    if (max_r < min_r)
      return true;
    box.m = I(std::max(box.m.l, min_m), std::min(box.m.h, max_m));
    box.s = inv(I(min_r, max_r));
    return false;
  }
};
// The (k+1)st nearest observation is at least half the minimum
// k-rank spacing from any location. Use every rank simultaneously.
inline double rate_limit(const std::vector<I> &x, double threshold) {
  int n = x.size();
  double limit = 0x1p24;
  std::vector<double> gaps;
  for (int k = 1; k < n; ++k) {
    double gap = 1;
    for (int i = k; i < n; ++i)
      gap = std::min(gap, (x[i] - x[i - k]).l);
    gaps.push_back(std::max(0., gap * .5));
  }
  for (double r = limit / 2; r >= 2; r /= 2) {
    I cap = n * log_positive(r) - logtwo;
    int far = 0;
    for (double gap : gaps) {
      I d = I(gap) * r;
      if (sq(d).l >= 2) {
        ++far;
        cap = cap - log_interval(sq(d));
      } else
        cap = cap - logtwo;
    }
    if (2 * far <= n || cap.h >= threshold)
      break;
    limit = r;
  }
  return limit;
}
} // namespace affine_profile

}  // namespace cppunivariate::fkml::profile
