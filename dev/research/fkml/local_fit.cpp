// Strict local and global FKML proofs. See local_fit.md and peaks.md.
#include "peaks.hpp"
#include <fstream>

namespace {
M precondition(M h) {
  double w[4][8]{};
  for (int i = 0; i < 4; ++i) {
    for (int j = 0; j < 4; ++j)
      w[i][j] = h[i][j].mid();
    w[i][4 + i] = 1;
  }
  for (int i = 0; i < 4; ++i) {
    double d = w[i][i];
    check(d < 0);
    for (double &v : w[i])
      v /= d;
    for (int j = 0; j < 4; ++j)
      if (i != j) {
        double f = w[j][i];
        for (int k = 0; k < 8; ++k)
          w[j][k] -= f * w[i][k];
      }
  }
  M c;
  for (int i = 0; i < 4; ++i)
    for (int j = 0; j < 4; ++j)
      c[i][j] = w[i][4 + j];
  return c;
}

V multiply(M c, V x) {
  V y{};
  for (int i = 0; i < 4; ++i)
    for (int j = 0; j < 4; ++j)
      y[i] = y[i] + c[i][j] * x[j];
  return y;
}

V certify(const vector<I> &data, V p, bool contact = false) {
  // Contract only the free scores. Pad the fixed coordinate with
  // a negative square, then verify its original inward derivative.
  int fixed = p[2].l == -1 ? 2 : p[3].l == -1 ? 3 : -1;
  auto evaluate = [&](V v) {
    if (contact) {
      v[0] = -1;
      v[2] = 1;
    }
    if (fixed < 0)
      return derivatives(data, v, contact);
    v[fixed] = -1;
    auto result = derivatives(data, v, contact);
    result.g[fixed] = 0;
    for (int j = 0; j < 4; ++j)
      result.H[fixed][j] = result.H[j][fixed] = j == fixed ? -1 : 0;
    return result;
  };
  for (int it = 0; it < 7; ++it) {
    auto s = evaluate(p);
    auto step = multiply(precondition(s.H), s.g);
    double change = 0;
    for (int i = 0; i < 4; ++i) {
      change = max(change, abs(step[i].mid()));
      p[i] = p[i].l - step[i].mid();
    }
    if (change < 1e-13)
      break;
  }
  auto center = evaluate(p);
  M c = precondition(center.H);
  auto step = multiply(c, center.g);
  // Close to a second contact, a wide trial box can obscure the
  // curvature of the face. The full contraction test still applies.
  double radius = 1e-8;
  if (contact)
    radius = min(radius, max(1e-12, 4 * max(step[1].mag(), step[3].mag())));
  V box;
  for (int i = 0; i < 4; ++i)
    box[i] = p[i] + sym(radius);
  auto H = evaluate(box).H;
  // Strict concavity by interval Schur complements.
  M h = H;
  for (int i = 0; i < 4; ++i) {
    check(h[i][i].h < 0);
    for (int j = i + 1; j < 4; ++j)
      for (int k = i + 1; k < 4; ++k)
        h[j][k] = h[j][k] + h[j][i] * h[i][k] / (0 - h[i][i]);
  }
  M residual{};
  for (int i = 0; i < 4; ++i)
    for (int j = 0; j < 4; ++j) {
      residual[i][j] = i == j;
      for (int k = 0; k < 4; ++k)
        residual[i][j] = residual[i][j] - c[i][k] * H[k][j];
    }
  // The interval image encloses theta - C score(theta). A strict
  // self-map with row norm below one has a unique score zero.
  for (int it = 0; it < 4; ++it) {
    V next;
    for (int i = 0; i < 4; ++i) {
      I y = p[i] - step[i], norm;
      for (int j = 0; j < 4; ++j) {
        y = y + residual[i][j] * (box[j] - p[j]);
        norm = norm + residual[i][j].mag();
      }
      if (!it)
        check(norm.h < 1 && y.l > box[i].l && y.h < box[i].h);
      next[i] = I(max(y.l, box[i].l), min(y.h, box[i].h));
    }
    box = next;
  }
  if (contact) {
    box[0] = -1;
    box[2] = 1;
  }
  if (fixed >= 0) {
    box[fixed] = -1;
    check(derivatives(data, box, contact).g[fixed].h < 0);
  }
  return box;
}
// Smooth part excludes the minimum. Bound its gap and shape scores
// over the path to the face, then check curvature on the face.
V contact_region(const vector<I> &x, I r, I b, bool shape_only) {
  vector<I> rest(x.begin() + 1, x.end());
  check(rest.front().l > 0);
  for (double h = .005; h > 1e-9; h *= .5)
    try {
      I R = r + sym(h), B = b + sym(h), A(1 - h, 1);
      if (b.l == -1) B.l = -1;
      check(B.l >= -1 && B.h < 1);
      I gap(0, h), T = gap - inv(A);
      I gap_score, shape_score;
      for (I y : rest) {
        I z = T + R * y;
        auto root = [](double z, double a, double b) {
          return z > primitive(.5, a) - primitive(.5, b) ? 1 - probability(-z, b, a)
                                                         : probability(z, a, b);
        };
        I p(root(z.l, A.h, B.l).l, root(z.h, A.l, B.h).h);
        I L = ln(p), Q = ln(1 - p);
        I w = inv(1 + expi((B - 1) * Q - (A - 1) * L));
        I g = (1 - A) * sq(w) * expi((0 - A) * L) - (1 - B) * sq(1 - w) * expi((0 - B) * Q);
        gap_score = gap_score + g;
        I qa(Primitive(L.h, A.h).first.l, Primitive(L.l, A.l).first.h);
        shape_score = shape_score - w * L + g * (inv(sq(A)) - qa);
      }
      if (gap_score.h >= 0 || shape_score.l <= .5 * logp(.5 * h).h)
        continue;
      // Verify curvature on a cover of the whole face rectangle.
      // Splitting reduces interval widening in the Schur complement.
      auto concave = [&](auto &&self, I u, I v, int depth) -> bool {
        auto negative = [](const M &h) {
          return h[1][1].h < 0 && (h[3][3] + sq(h[1][3]) / (0 - h[1][1])).h < 0;
        };
        V cell{-1, u, 1, v};
        M H = neighborhood_hessian(rest, cell, {}, true);
        if (negative(H) || negative(neighborhood_hessian(rest, cell, Shear(H, true), true)))
          return true;
        if (!depth)
          return false;
        if (shape_only)
          return self(self, u, I(v.l, v.mid()), depth - 1) &&
                 self(self, u, I(v.mid(), v.h), depth - 1);
        for (I t : {I(u.l, u.mid()), I(u.mid(), u.h)})
          for (I w : {I(v.l, v.mid()), I(v.mid(), v.h)})
            if (!self(self, t, w, depth - 1))
              return false;
        return true;
      };
      if (concave(concave, R, B, shape_only ? 4 : 3))
        return {I(-1, h), R, A, B};
    } catch (const runtime_error &) {
    }
  throw runtime_error("contact region");
}

// Both the single and double contacts retain a local certificate
// when the global search stops early. Use the same binary protocol.
void finish_contact(Peaks &tree, int limit, V bounds, V value, I ll, double upper, I constant,
                    ofstream &out) {
  double unique = 0;
  try {
    tree.cover();
    unique = 1;
  } catch (const runtime_error &) {
    // Keep the strict local certificate on an incomplete search.
  }
  for (I v : bounds)
    for (double d : {v.l, v.h})
      out.write(reinterpret_cast<char *>(&d), sizeof d);
  for (I v : value)
    out.write(reinterpret_cast<char *>(&v.l), sizeof v.l);
  for (double d : {ll.l, ll.h, 0., 0., unique, double(limit - max(0, tree.search.remaining)),
                   double(tree.depth), tree.global_upper(max(upper, ll.h), constant),
                   double(tree.attempts), double(tree.pruned), double(tree.contracted),
                   double(tree.concave_fallbacks), double(tree.power_bounds),
                   double(tree.power_pruned), double(tree.power_contracted),
                   double(tree.deep_bounds), double(tree.deep_contracted), double(tree.tail_splits),
                   double(tree.sweeps), double(tree.swept)})
    out.write(reinterpret_cast<char *>(&d), sizeof d);
  check(bool(out));
}

void certify_uniform(const vector<double> &raw, double tol, int limit, bool shape_only,
                     ofstream &out) {
  auto ends = minmax_element(raw.begin(), raw.end());
  I width = I(*ends.second) - *ends.first;
  check(width.l > 0);
  I scale = .5 * width, location = *ends.first + scale;
  double mu = location.mid();
  double sigma = max((I(mu) - *ends.first).h, (I(*ends.second) - mu).h);
  check((location - mu).mag() <= (I(tol) * max(scale.l, max(location.l, -location.h))).l);
  check((scale - sigma).mag() <= (I(tol) * scale.l).l);
  double n = raw.size();
  I constant = n * log_interval(width);
  I ll = -n * log_interval(2 * I(sigma));
  BoundarySearch search;
  search.prepare(raw, 0, limit, true);
  Peaks tree(search);
  tree.uniform = true;
  tree.shape_only = shape_only;
  V bounds{location, I(scale.l, max(scale.h, sigma)), 1, 1};
  // Enclose the rounded representative and the exact span optimum.
  ll.h = max(ll.h, -constant.l);
  finish_contact(tree, limit, bounds, {mu, sigma, 1, 1}, ll, -constant.l, constant, out);
}

void certify_contact(vector<double> raw, double s, double b, bool flip, double tol, int limit,
                     int sweep_limit, bool shape_only, ofstream &out) {
  if (flip)
    for (double &v : raw)
      v = -v;
  sort(raw.begin(), raw.end());
  double low = raw.front();
  I width = I(raw.back()) - low;
  vector<I> rest;
  for (size_t i = 1; i < raw.size(); ++i)
    rest.push_back((I(raw[i]) - low) / width);
  check(rest.front().l > 0);
  V box = certify(rest, {-1, (width / s).mid(), 1, b}, true);
  I scale = width / box[1];
  V bounds{low + scale, scale, 1, box[3]};
  double sigma = scale.mid(), mu = (I(low) + sigma).l;
  V value{mu, sigma, 1, box[3].mid()};
  for (int i = 0; i < 4; ++i)
    check((bounds[i] - value[i]).mag() <=
          (I(tol) * max(i < 2 ? scale.l : 1., max(bounds[i].l, -bounds[i].h))).l);

  // Enclose the exact contact witness and the returned feasible
  // representative, whose rounded location may leave a tiny gap.
  int n = raw.size();
  I r = width / sigma, shift = (I(low) - mu) / sigma;
  I gap = 1 + shift;
  check(gap.h < .5);
  I constant = n * log_interval(width);
  auto face = derivatives(rest, {-1, r, 1, value[3]}, true);
  I witness = face.ll - constant;
  I ll = derivatives(rest, {shift, r, 1, value[3]}, true).ll - constant;
  ll = ll + logtwo - log_interval(1 + expi((value[3] - 1) * ln(I((1 - I(gap.h) * .5).l, 1))));
  I maximum = witness + face.g[1] * (box[1] - r) + face.g[3] * (box[3] - value[3]);
  BoundarySearch search;
  search.prepare(raw, witness, limit);
  Peaks tree(search);
  tree.shape_only = shape_only;
  tree.sweep_limit = int(sweep_limit);
  tree.contact = true;
  tree.region = contact_region(search.x, box[1], box[3], shape_only);
  check(tree.region[1].l <= r.l && r.h <= tree.region[1].h);
  if (flip) {
    bounds[0] = I(-bounds[0].h, -bounds[0].l);
    value[0] = -mu;
    swap(bounds[2], bounds[3]);
    swap(value[2], value[3]);
  }
  finish_contact(tree, limit, bounds, value, ll, maximum.h, constant, out);
}
} // namespace

// Native binary64 handoff from the standalone R interface.
int main(int argc, char **argv) try {
  check(argc == 3 && numeric_limits<double>::is_iec559 && numeric_limits<double>::digits == 53 &&
        fegetround() == FE_TONEAREST);
#ifdef __FAST_MATH__
  check(false);
#endif
  precise = true;
  ifstream in(argv[1], ios::binary);
  auto read_value = [&]() {
    double x;
    check(bool(in.read(reinterpret_cast<char *>(&x), sizeof x)) && isfinite(x));
    return x;
  };
  double count = read_value(), tol = read_value(), m = read_value(), s = read_value(),
         a = read_value(), b = read_value();
  double limit = read_value();
  check(limit >= 0 && limit <= numeric_limits<int>::max() && limit == floor(limit));
  check(count >= 3 && count <= 10000 && count == floor(count) && tol > 0 && tol < 1 && s > 0);
  vector<I> data;
  vector<double> raw;
  for (int i = 0; i < count; ++i) {
    raw.push_back(read_value());
    data.push_back((I(raw.back()) - m) / s);
  }
  double sweep_limit = read_value();
  bool shape_only = in.peek() != EOF && read_value() == 1;
  check(sweep_limit >= 0 && sweep_limit <= numeric_limits<int>::max() &&
        sweep_limit == floor(sweep_limit));
  if (a == 1 || b == 1) {
    ofstream out(argv[2], ios::binary);
    if (a == 1 && b == 1)
      certify_uniform(raw, tol, int(limit), shape_only, out);
    else
      certify_contact(raw, s, a == 1 ? b : a, b == 1, tol, int(limit), int(sweep_limit), shape_only,
                    out);
    return 0;
  }
  auto box = certify(data, {0, 1, a, b});
  I scale = I(s) / box[1];
  V bounds = {m - box[0] * scale, scale, box[2], box[3]};
  V value;
  for (int i = 0; i < 4; ++i) {
    value[i] = bounds[i].mid();
    double floor_value = i < 2 ? scale.l : 1;
    check((bounds[i] - value[i]).mag() <=
          (I(tol) * max({floor_value, bounds[i].l, -bounds[i].h})).l);
  }
  I r = I(s) / value[1], t = (m - value[0]) / value[1];
  auto result = derivatives(data, {t, r, value[2], value[3]});
  I ll = result.ll - count * log_positive(s);
  ofstream out(argv[2], ios::binary);
  for (I v : bounds)
    for (double d : {v.l, v.h})
      out.write(reinterpret_cast<char *>(&d), sizeof d);
  for (I v : value)
    out.write(reinterpret_cast<char *>(&v.l), sizeof v.l);
  for (double d : {ll.l, ll.h})
    out.write(reinterpret_cast<char *>(&d), sizeof d);
  BoundarySearch search;
  double prepared = 0;
  try {
    if (shape_only || a == -1 || b == -1) {
      search.prepare(raw, ll, int(limit));
      prepared = 1;
    } else
      prepared = Peaks(search).exclude_edges(raw, ll, int(limit));
  } catch (const runtime_error &) {
  }
  double used = limit - max(0, search.remaining);
  double unique = 0, depth = 0, maximum = numeric_limits<double>::infinity();
  Peaks tree(search);
  tree.shape_only = shape_only;
  tree.sweep_limit = int(sweep_limit);
  if (prepared && search.remaining > 0) {
    try {
      tree.run(bounds, raw);
      unique = 1;
    } catch (const runtime_error &) {
      // No promotion on any unresolved box or arithmetic failure.
    }
    if (isfinite(tree.pending)) {
      // The tangent bounds the local optimum even on a partial search.
      V representative{t, r, value[2], value[3]};
      I bound = ll;
      for (int i = 0; i < 4; ++i)
        bound = bound + result.g[i] * (box[i] - representative[i]);
      auto ends = minmax_element(raw.begin(), raw.end());
      I width = I(*ends.second) - *ends.first;
      maximum = tree.global_upper(max(ll.h, bound.h), count * log_interval(width));
    }
    depth = tree.depth;
  }
  double extra = limit - used - max(0, search.remaining);
  for (double d : {prepared, used, unique, extra, depth, maximum,
                   double(tree.attempts), double(tree.pruned), double(tree.contracted),
                   double(tree.concave_fallbacks), double(tree.power_bounds),
                   double(tree.power_pruned), double(tree.power_contracted),
                   double(tree.deep_bounds), double(tree.deep_contracted), double(tree.tail_splits),
                   double(tree.sweeps), double(tree.swept)})
    out.write(reinterpret_cast<char *>(&d), sizeof d);
  check(bool(out));
  return 0;
} catch (const exception &) {
  return 1;
}
