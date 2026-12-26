#pragma once

#include <boost/multiprecision/cpp_int.hpp>
#include <cstddef>
#include <numeric>
#include <utility>
#include <vector>

namespace certified64::counts {
namespace pig_detail {

// Each pair denotes a + b sqrt(d). Even when d is a square, multiplying
// through by positive denominators works without inverting a conjugate.
struct Pair {
  boost::multiprecision::cpp_int a, b;
};

inline int sign(const Pair& x, const boost::multiprecision::cpp_int& d) {
  if (x.a.sign() == 0) return x.b.sign();
  if (x.b.sign() == 0 || x.a.sign() == x.b.sign()) return x.a.sign();
  const boost::multiprecision::cpp_int diff = x.a*x.a - d*x.b*x.b;
  return x.a.sign()*diff.sign();
}

inline Pair multiply(const Pair& x, const Pair& y, const boost::multiprecision::cpp_int& d) {
  return {x.a*y.a + d*x.b*y.b, x.a*y.b + x.b*y.a};
}

struct Ratio {
  Pair num, den;
};

// Combine terms in a balanced tree to limit repeated wide multiplications.
inline Ratio sum(const std::vector<Ratio>& terms, std::size_t lo, std::size_t hi,
                 const boost::multiprecision::cpp_int& d) {
  if (hi-lo == 1) return terms[lo];
  const std::size_t mid = lo + (hi-lo)/2;
  const Ratio x = sum(terms, lo, mid, d);
  const Ratio y = sum(terms, mid, hi, d);
  const Pair u = multiply(x.num, y.den, d);
  const Pair v = multiply(y.num, x.den, d);
  return {{u.a+v.a, u.b+v.b}, multiply(x.den, y.den, d)};
}
}  // namespace pig_detail

// Sign of the unique joint PIG shape MLE minus a positive rational cut.
// The caller checks overdispersion, bounds work and supplies the exact mean.
// freq[k] is the multiplicity of k, including the zero and one slots.
inline int shape_sign(const std::vector<std::size_t>& freq,
                      const boost::multiprecision::cpp_rational& mean,
                      const boost::multiprecision::cpp_rational& cut) {
  const auto n = std::accumulate(freq.begin(), freq.end(), std::size_t{0});
  const boost::multiprecision::cpp_rational t = cut/mean, z2 = t*t + 2*cut;
  const boost::multiprecision::cpp_int N = numerator(z2), D = denominator(z2), d = N*D;

  // count_pig.py compares n(mean+t-z) with the sum of the E_k.
  // E_0 = E_1 = 0. For k=m+1 >= 2, E_k = m-z+z² B_(m-1)/B_m.
  // Subtracting the m-z terms leaves n-freq[0]+n*t-(freq[0]+freq[1])*z.
  const boost::multiprecision::cpp_int den = denominator(t);
  std::vector<pig_detail::Ratio> terms;
  terms.push_back({{((n-freq[0])*den + n*numerator(t))*D, -den*(freq[0]+freq[1])},
                   {den*D, 0}});

  // Store C_m = D^ceil(m/2) B_m, with z = sqrt(d)/D.
  // B_0 = 1, B_1 = 1+z, B_m = (2m-1)B_(m-1) + z² B_(m-2).
  pig_detail::Pair prev{1, 0}, cur{D, 1};
  for (std::size_t m = 1; m+1 < freq.size(); ++m) {
    if (m > 1) {
      boost::multiprecision::cpp_int h = 2*m-1;
      if (m%2) h *= D;
      pig_detail::Pair next{h*cur.a + N*prev.a, h*cur.b + N*prev.b};
      prev = std::move(cur);
      cur = std::move(next);
    }
    if (!freq[m+1]) continue;
    const boost::multiprecision::cpp_int factor = -N*freq[m+1];
    const boost::multiprecision::cpp_int scale = m%2 ? 1 : D;
    terms.push_back({{factor*prev.a, factor*prev.b}, {scale*cur.a, scale*cur.b}});
  }
  return pig_detail::sign(pig_detail::sum(terms, 0, terms.size(), d).num, d);
}

}  // namespace certified64::counts
