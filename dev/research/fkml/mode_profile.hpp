// Finite profile of a stepped density envelope. See mode_profile.md.
#pragma once
#include "local_derivatives.hpp"

namespace mode_profile {
struct Step {
  double knot, cost;
  bool left; // charge if z < knot, otherwise charge if z > knot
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

  double best(int n) {
    sort(events.begin(), events.end());
    double upper = -numeric_limits<double>::infinity();
    for (auto event : events) {
      // At a tie, remove every expiring penalty before adding any
      // new one. The value at the knot dominates the left limit.
      if (event.change > 0 && event.rate > 0)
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
    check(a.mag() <= 1 && b.mag() <= 1 && shift.mag() <= limit);
    ProbabilityTable<bins, true> table(a, b);
    int n = x.size();
    vector<Step> steps;
    double base = table.penalty[table.peak];
    for (bool left : {true, false}) {
      double previous = base;
      auto add = [&](double knot, double value) {
        double increment = (I(value) - previous).l;
        if (increment > 0) {
          steps.push_back({knot, increment, left});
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

    double upper = outside;
    Ray ray;
    auto visit = [&](double knot, I pivot) {
      // shift = knot - pivot*r. Exclude points outside the requested
      // strip with a penalty larger than the entire possible gain.
      ray.reset((n * I(base)).l, limit);
      ray.charge((I(shift.l) - knot).l, pivot.l, n * 128.);
      ray.charge((I(knot) - shift.h).l, -pivot.h, n * 128.);
      for (I y : x) {
        I d = y - pivot;
        for (auto step : steps) {
          if (step.left)
            ray.charge((I(step.knot) - knot).l, -d.h, step.cost);
          else
            ray.charge((I(knot) - step.knot).l, d.l, step.cost);
        }
      }
      upper = max(upper, ray.best(n));
    };
    visit(shift.l, 0);
    if (shift.h > shift.l)
      for (I pivot : x)
        for (auto step : steps)
          if (step.left)
            visit(step.knot, pivot);
    return (I(upper) - normalization).h;
  }
};
} // namespace mode_profile
