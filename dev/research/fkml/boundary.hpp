// Single-translation-unit interval workers only. See local_fit.md.
#pragma once
#include "stationary.hpp"

inline I log_positive(double t) {
  check(t > 0 && isfinite(t));
  int e;
  double m = frexp(t, &e);
  return logp(m) + e * logtwo;
}
inline I log_interval(I t) { return {log_positive(t.l).l, log_positive(t.h).h}; }

// Probability bins cover a shape rectangle, including degenerate edge slices.
template <int bins, bool clustered> struct ProbabilityTable {
  static_assert(bins >= 16 && bins <= 1024 && (bins & (bins - 1)) == 0);
  // Dyadic knots and complements are exactly representable. Concentrate
  // the smaller table near 0 and 1, where the denominator varies fastest.
  static double grid(int i) {
    if (!clustered)
      return double(i) / bins;
    double u = double(min(i, bins - i)) / bins;
    double v = 2 * u * u;
    return i <= bins / 2 ? v : 1 - v;
  }

  array<double, bins> lower, upper, penalty;
  int peak;

  ProbabilityTable(I a, I b) {
    // Enclose Q at the probability grid, increasing in a and decreasing in b. The outer ends
    // can be unbounded. In the contact case Q(0) is exactly -1.
    lower[0] = a.l > 0 ? -inv(a.l).h : -numeric_limits<double>::infinity();
    upper[bins - 1] = b.l > 0 ? inv(b.l).h : numeric_limits<double>::infinity();
    auto term = [](I L, double shape) {
      if (shape == 0)
        return L;
      I v = expi(shape * L) - 1;
      return shape > 0 ? v / shape : (0 - v) / (-shape);
    };
    for (int k = 1; k < bins; ++k) {
      double p = grid(k);
      I l = logp(p);
      lower[k] = (term(l, a.l) - term(logp(1 - p), b.h)).l;
      upper[k - 1] = (term(l, a.h) - term(logp(1 - p), b.l)).h;
    }
    for (int k = 1; k < bins; ++k)
      upper[k] = max(upper[k], upper[k - 1]);
    for (int k = bins - 2; k >= 0; --k)
      lower[k] = min(lower[k], lower[k + 1]);
    for (int k = 0; k < bins; ++k) {
      I x = expi((I(a.h) - 1) * logp(grid(k + 1)));
      I y = expi((I(b.h) - 1) * logp(grid(bins - k)));
      penalty[k] = log_interval(x + y).l;
    }
    // Monotone minorants allow constant-time range minima after lookup.
    peak = min_element(penalty.begin(), penalty.end()) - penalty.begin();
    for (int k = 1; k < peak; ++k)
      penalty[k] = min(penalty[k - 1], penalty[k]);
    for (int k = bins - 2; k > peak; --k)
      penalty[k] = min(penalty[k + 1], penalty[k]);
  }

  double cost(I z) const {
    int lo = lower_bound(upper.begin(), upper.end(), z.l) - upper.begin();
    int hi = upper_bound(lower.begin(), lower.end(), z.h) - lower.begin() - 1;
    if (lo > hi)
      return numeric_limits<double>::infinity();
    double bound = penalty[clamp(peak, lo, hi)];
    double far = max(z.l, -z.h);
    if (far > 3)
      bound = max(bound, log_interval(1 + sq(I(far))).l);
    return bound;
  }
};

using Envelope = ProbabilityTable<1024, false>;
using TailEnvelope = ProbabilityTable<256, true>;

struct BoundarySearch {
  vector<I> x;
  int remaining;
  double threshold;
  double smallest;

  struct Box {
    I m, s;
  };
  void collect(const Envelope &env, bool contact, I m, I s, int depth, vector<Box> &keep) {
    check(--remaining >= 0);
    I inverse = inv(s);
    int size = x.size();
    // Use consecutive groups first, then individual observations.
    for (int stride = max(1, size / 24);; stride = 1) {
      I upper = 0 - log_interval(s) * size;
      for (int i = 0; i < size; i += stride) {
        int j = min(size, i + stride);
        I v(x[i].l, x[j - 1].h);
        I z = contact ? v * inverse - 1 : (v - m) * inverse;
        double cost = env.cost(z);
        if (!isfinite(cost))
          return;
        upper = upper - I(cost) * (j - i);
      }
      if (upper.h < threshold)
        return;
      if (stride == 1)
        break;
    }
    if (depth == 0) {
      keep.push_back({m, s});
    } else if (contact || s.rad() > m.rad()) {
      collect(env, contact, m, I(s.l, s.mid()), depth - 1, keep);
      collect(env, contact, m, I(s.mid(), s.h), depth - 1, keep);
    } else {
      collect(env, contact, I(m.l, m.mid()), s, depth - 1, keep);
      collect(env, contact, I(m.mid(), m.h), s, depth - 1, keep);
    }
  }

  void prepare(vector<double> values, I ll, int budget_limit, bool uniform = false) {
    // Error in this one logarithm persists through every refinement.
    precise = true;
    remaining = budget_limit;
    sort(values.begin(), values.end());
    int count = values.size(), k = count / 4;
    check(k > 0);
    I width = I(values.back()) - values.front();
    threshold = uniform ? 0 : (ll + count * log_interval(width)).l;
    precise = false;
    check(uniform || threshold > 0);
    for (double v : values)
      x.push_back((I(v) - values.front()) / width);
    double gap = 1;
    for (int i = k; i < count; ++i)
      gap = min(gap, (x[i] - x[i - k]).l);
    check(gap > 0);
    smallest = 0x1p-24;
    // At most k observations are within gap/2 of the location.
    I tail = 4 * I(smallest) / sq(I(gap));
    check(tail.h < .5 / smallest);
    check(((count - k) * log_interval(tail) - k * log_positive(2 * smallest)).h < threshold);
  }
};
