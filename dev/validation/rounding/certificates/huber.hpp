// Exact active-set search. Lean independently checks the input-order tags.
#pragma once
namespace huber_fit {
using rect::Rat;

// s² = Ls + C. Compare p + qs with zero without taking a square root.
struct Root {
  Rat L, C;
  int sign(const Rat& p, const Rat& q) const {
    if (q == 0) return (p > 0) - (p < 0);
    const Rat t = -p/q;
    const Rat v = t <= 0 ? Rat(1) : Rat(C + t*(L-t));
    return (q > 0 ? 1 : -1) * ((v > 0) - (v < 0));
  }
  Word rounded(Rat p, Rat q) const {
    const bool neg = sign(p, q) < 0;
    if (neg) { p = -p; q = -q; }
    Word lo = 0, hi = 0x7ff0000000000000ULL;
    while (hi - lo > 1) {
      const Word mid = lo + (hi-lo)/2;
      if (sign(p - Rat(word_double(mid)), q) >= 0) lo = mid;
      else hi = mid;
    }
    const Rat upper = hi == 0x7ff0000000000000ULL
        ? Rat(Integer(1) << 1024) : Rat(word_double(hi));
    const int cmp = sign(p - (Rat(word_double(lo)) + upper)/2, q);
    const Word mag = cmp > 0 || (cmp == 0 && lo%2) ? hi : lo;
    return mag | (Word(neg) << 63);
  }
};

std::string propose(const std::vector<Word>& xs, Word cutoff) {
  const double epsilon = word_double(cutoff);
  if (!(epsilon > 0) || !std::isfinite(epsilon)) return "defer";
  const Rat e(epsilon);
  const int n = static_cast<int>(xs.size()), h = n/2;
  std::vector<int> order;
  std::vector<Rat> data;
  for (int i = 0; i < n; ++i) {
    const double y = word_double(xs[i]);
    if (!std::isfinite(y)) return "defer";
    order.push_back(i);
    data.emplace_back(y);
  }
  std::sort(order.begin(), order.end(), [&](int i, int j) { return data[i] < data[j]; });
  const auto x = [&](int i) -> const Rat& { return data[order[i]]; };
  if (x(0) == x(n-1)) return "unbounded";
  std::vector<Rat> sum(n+1), sq(n+1);
  for (int i = 0; i < n; ++i) {
    sum[i+1] = sum[i] + x(i);
    sq[i+1] = sq[i] + x(i)*x(i);
  }
  auto record = [&](const Root& s, const Rat& a, const Rat& b, int i, int j) {
    const Word m = s.rounded(a,b), scale = s.rounded(0,1);
    std::vector<int> tags(n);
    for (int k = 0; k < n; ++k) tags[order[k]] = k < i ? 1 : k >= j ? 2 : 0;
    std::ostringstream out;
    out << "ok " << m << ' ' << scale << ' ' << (scale != 0) << " core";
    for (int tag : tags) out << ' ' << tag;
    return out.str();
  };
  if (n%2 == 0) {
    const Rat s = e*(sum[n] - 2*sum[h])/n;
    const Rat left = x(h-1)+e*s, right = x(h)-e*s;
    if (left < right) return "multiple";
    if (left == right) return record({s,0}, left, 0, h, h);
  }
  for (int i = 0; i < n; ++i) {
    for (int j = i+1; j <= n; ++j) {
      const Rat a = (sum[j]-sum[i])/(j-i), b = e*(n-j-i)/(j-i);
      const Rat t = i*a-sum[i] + sum[n]-sum[j]-(n-j)*a;
      const Root s{e*t/n, (sq[j]-sq[i]-(j-i)*a*a)/n};
      if (i && s.sign(x(i-1)-a, e-b) > 0) continue;
      if (j < n && s.sign(x(j)-a, -e-b) < 0) continue;
      if (s.sign(x(i)-a, e-b) < 0 || s.sign(x(j-1)-a, -e-b) > 0) continue;
      return record(s,a,b,i,j);
    }
  }
  return "defer";
}
}  // namespace huber_fit
