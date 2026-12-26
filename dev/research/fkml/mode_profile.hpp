// Finite profile of a stepped density envelope. See mode_profile.md.
#pragma once
#include "local_derivatives.hpp"

namespace mode_profile {
struct Step {
  double knot, cost;
  double total; // downward-rounded prefix sum
};

// A ray fixes one observation at a left knot. The other standardized
// observations are affine in rate along that ray.
struct Ray {
  struct Event {
    double rate, change;
    bool operator<(const Event &other) const {
      return rate != other.rate ? rate < other.rate : change < other.change;
    }
  };
  vector<Event> events;
  double penalty, end;
  void reset(double base, double limit) {
    events.clear();
    penalty = base;
    end = limit;
  }

  // Count a strict penalty only where a + b*r > 0 is certain.
  void charge(double a, double b, double cost) {
    if (a > 0) {
      penalty = dn(penalty + cost);
      if (b < 0 && (I(a) + I(b) * end).l <= 0)
        events.push_back({max(0., dn(a / -b)), -cost});
    } else if (b > 0 && (I(a) + I(b) * end).h > 0) {
      double r = up(-a / b);
      if (r < end)
        events.push_back({r, cost});
    }
  }

  double best(int n, double start = 0) {
    sort(events.begin(), events.end());
    double upper = -numeric_limits<double>::infinity();
    for (auto event : events) {
      // At a tie, remove every expiring penalty before adding any
      // new one. The value at the knot dominates the left limit.
      if (event.change > 0 && event.rate > 0 && event.rate >= start)
        upper = max(upper, (n * log_positive(event.rate) - penalty).h);
      penalty = dn(penalty + event.change);
    }
    return max(upper, (n * log_positive(end) - penalty).h);
  }
};

struct Sample {
  vector<I> x;
  I normalization;
  double outside;
  static constexpr double limit = 0x1p36;
  explicit Sample(vector<double> raw) {
    for (double y : raw) check(isfinite(y));
    sort(raw.begin(), raw.end());
    int n = raw.size();
    check(n >= 3 && raw.front() < raw.back());
    I span = I(raw.back()) - raw.front();
    normalization = n * log_interval(span);
    for (double y : raw)
      x.push_back((I(y) - raw.front()) / span - .5);
    // For r >= limit, at most k points lie within gap/2 of the
    // location. The resulting product decreases like r^(2k-n).
    outside = numeric_limits<double>::infinity();
    for (int k = 1; 2 * k < n; ++k) {
      double gap = 1;
      for (int i = k; i < n; ++i)
        gap = min(gap, (x[i] - x[i-k]).l);
      if (gap > 0) {
        I tail = 4 / (sq(I(gap)) * limit);
        outside = min(outside, (k * log_positive(limit / 2) + (n-k) * log_interval(tail)).h);
      }
    }
    check(isfinite(outside));
    // For r <= limit and |shift| > limit all |z| >= limit/2.
    outside = max(outside, (n * log_positive(4 / limit)).h);
  }

  // Invert at the two opposite shape corners that bracket each CDF.
  double witness(I a, I b, double shift, double rate) const {
    check(a.mag() <= 1 && b.mag() <= 1 && isfinite(shift) && rate > 0 && isfinite(rate));
    try {
      I ll = int(x.size()) * log_positive(rate) - normalization;
      for (I y : x) {
        I z = shift + rate * y, l = a, h = b;
        if (z.mid() > 0) {
          z = 0 - z;
          swap(l, h);
        }
        I u(probability(z.l, l.h, h.l).l, probability(z.h, l.l, h.h).h);
        ll = ll - log_interval(expi((l - 1) * ln(u)) + expi((h - 1) * ln(1 - u)));
      }
      return ll.l;
    } catch (const runtime_error &) {
      return -numeric_limits<double>::infinity();
    }
  }

  template<int bins> double bound(I a, I b, I shift = I(-limit, limit)) const {
    check(shift.mag() <= limit);
    double u = sweep<bins>(x, a, b, shift, I(0, limit), outside);
    return (I(u) - normalization).h;
  }

  // In normalized units. floor is a valid starting upper bound for
  // omitted regions. A finite cutoff permits an inconclusive early exit.
  template<int bins>
  static double sweep(const vector<I> &x, I a, I b, I shift, I rate, double floor,
                      double cutoff = numeric_limits<double>::infinity()) {
    check(a.mag() <= 1 && b.mag() <= 1 && rate.l >= 0 && rate.h > rate.l && rate.h <= limit);
    ProbabilityTable<bins, true> table(a, b);
    int n = x.size();
    check(n >= 3);
    array<vector<Step>, 2> sides;
    double base = table.penalty[table.peak];
    for (bool left : {true, false}) {
      auto &steps = sides[left];
      double previous = base, total = 0;
      auto add = [&](double knot, double value) {
        double increment = (I(value) - previous).l;
        if (increment > 0) {
          total = dn(total + increment);
          steps.push_back({left ? -knot : knot, increment, total});
          previous = value;
        }
      };
      if (left) {
        for (int j = table.peak; j > 0; --j)
          add(table.lower[j], table.penalty[j-1]);
      } else {
        for (int j = table.peak; j + 1 < bins; ++j)
          add(table.upper[j], table.penalty[j+1]);
      }
      double edge = left ? table.lower[0] : table.upper[bins-1];
      if (isfinite(edge)) {
        add(edge, 128);
      } else {
        // Beyond the outer grid knot, continue with the universal cap.
        double last = left ? -table.lower[1] : table.upper[bins-2];
        for (double z = 1; z <= 2 * limit; z *= 2)
          if (z >= last)
            add(left ? -z : z, log_positive(1 + z*z).l);
      }
    }

    double upper = floor;
    int k = max(1, n / 4);
    double gap = 1;
    for (int i = k; i < n; ++i)
      gap = min(gap, (x[i] - x[i-k]).l);
    Ray ray;
    // For each side count knots strictly below the signed position.
    auto count = [](const vector<Step> &side, double z) {
      return lower_bound(side.begin(), side.end(), z,
                         [](const Step &s, double v) { return s.knot < v; }) - side.begin();
    };
    // A slab can be dropped before generating a single event. Otherwise
    // only steps whose state can change on the slab enter the sweep.
    for (double lo = rate.l; lo < rate.h;) {
      double hi = min(rate.h, max(2., lo * 2));
      I slab(lo, hi);
      lo = hi;
      if (gap > 1e-30 && slab.l >= 2) {
        I tail = 4 / (sq(I(gap)) * slab.l);
        double cap = (k * log_positive(slab.l / 2) + (n-k) * log_interval(tail)).h;
        if (cap <= upper) break;
      }
      I gain = n * log_positive(hi);
      double initial = (n * I(base)).l;
      if ((gain - initial).h <= upper) continue;
      auto visit = [&](double knot, I pivot) {
        I t = knot - pivot * slab;
        if (t.h < shift.l || t.l > shift.h) return;
        double fixed = initial;
        for (I y : x) {
          I z = knot + (y - pivot) * slab;
          for (int left : {0, 1}) {
            const auto &side = sides[left];
            auto first = count(side, left ? -z.h : z.l);
            if (first) fixed = dn(fixed + side[first-1].total);
          }
          if ((gain - fixed).h <= upper) return;
        }
        ray.reset(fixed, hi);
        for (I y : x) {
          I d = y - pivot;
          I z = knot + d * slab;
          for (int left : {0, 1}) {
            const auto &side = sides[left];
            double low = left ? -z.h : z.l, high = left ? -z.l : z.h;
            auto first = count(side, low);
            for (size_t j = first; j < side.size() && side[j].knot < high; ++j)
              ray.charge((I(left ? -knot : knot) - side[j].knot).l,
                         left ? -d.h : d.l, side[j].cost);
          }
        }
        ray.charge((I(shift.l) - knot).l, pivot.l, n * 128.);
        ray.charge((I(knot) - shift.h).l, -pivot.h, n * 128.);
        upper = max(upper, ray.best(n, slab.l));
      };
      visit(shift.l, 0);
      if (shift.l < 0 && shift.h > 0) visit(0, 0);
      if (shift.h > shift.l)
        for (I pivot : x) {
          I range = shift + pivot * slab;
          for (auto step : sides[1]) {
            if (-step.knot < range.l) break;
            if (-step.knot <= range.h) visit(-step.knot, pivot);
            if (upper >= cutoff) return numeric_limits<double>::infinity();
          }
        }
    }
    return upper;
  }
};
} // namespace mode_profile
