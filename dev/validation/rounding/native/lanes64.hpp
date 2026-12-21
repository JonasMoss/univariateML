// Eight independent double-double evaluations for the profile64 pilot.
// Included from profile64.hpp after the scalar helpers and tables.
#pragma once
#include <immintrin.h>

namespace profile64::detail::lanes {
inline __m512d splat(double x) { return _mm512_set1_pd(x); }

struct Pair {
  __m512d hi, lo;
  Pair(__m512d h, __m512d l) : hi(h), lo(l) {}
  explicit Pair(__m512d h) : Pair(h,_mm512_setzero_pd()) {}
  explicit Pair(double h) : Pair(splat(h)) {}
  explicit Pair(DD x) : Pair(splat(x.hi),splat(x.lo)) {}
};

inline Pair sum(__m512d a, __m512d b) {
  const auto s = a+b, z = s-a;
  return {s,(a-(s-z))+(b-z)};
}
inline Pair operator-(Pair a) { return {-a.hi,-a.lo}; }
inline Pair operator+(Pair a, Pair b) {
  const auto s = sum(a.hi,b.hi);
  return sum(s.hi,s.lo+(a.lo+b.lo));
}
inline Pair operator-(Pair a, Pair b) { return a+(-b); }
inline Pair operator*(Pair a, Pair b) {
  const auto p = a.hi*b.hi;
  const auto e = _mm512_fmsub_pd(a.hi,b.hi,p);
  return sum(p,e+(a.hi*b.lo+a.lo*b.hi));
}
inline Pair operator/(Pair a, Pair b) {
  const auto q = a.hi/b.hi;
  const auto rem = _mm512_fnmadd_pd(q,b.hi,a.hi)+(a.lo-q*b.lo);
  return sum(q,rem/b.hi);
}
inline Pair scale_by(Pair a, __m512d k) {
  return {_mm512_scalef_pd(a.hi,k),_mm512_scalef_pd(a.lo,k)};
}
inline __m512d nearest(__m512d a) {
  return _mm512_roundscale_pd(a,_MM_FROUND_TO_NEAREST_INT|_MM_FROUND_NO_EXC);
}

template<std::size_t N>
inline Pair lookup(const DD (&grid)[N], __m256i index) {
  static_assert(sizeof(DD)==16 && offsetof(DD,lo)==8);
  const auto offsets = _mm256_slli_epi32(index,1);
  return {_mm512_i32gather_pd(offsets,grid,8),
          _mm512_i32gather_pd(_mm256_add_epi32(offsets,_mm256_set1_epi32(1)),grid,8)};
}

// Select the reduced argument before evaluating the common atanh series.
// A gap of zero uses the small branch, including on padded lanes.
inline Pair logarithm(Pair gap, Pair base) {
  const auto small = _mm512_cmp_pd_mask(gap.hi,0.003*base.hi,_CMP_LE_OQ);
  const auto ratio = Pair(1.)+gap/base;
  const auto k = _mm512_getexp_pd(ratio.hi);
  const auto m = scale_by(ratio,-k);
  const auto j = nearest(128.*m.hi);
  const Pair c(j*(1./128));
  const auto grid = lookup(log_grid,_mm512_cvttpd_epi32(j-128.));
  const auto offset = Pair(k)*Pair(ln2)+grid;
  Pair num = m-c, den = m+c;
  if (small) {
    const auto alt = Pair(2.)*base+gap;
    num = {_mm512_mask_mov_pd(num.hi,small,gap.hi),_mm512_mask_mov_pd(num.lo,small,gap.lo)};
    den = {_mm512_mask_mov_pd(den.hi,small,alt.hi),_mm512_mask_mov_pd(den.lo,small,alt.lo)};
  }
  const auto z = num/den, q = z*z;
  const Pair tail(1./5+q.hi*(1./7+q.hi/9.));
  const Pair third(DD{0x1.5555555555555p-2,0x1.5555555555555p-56});
  const auto series = (Pair(2.)*z)*(Pair(1.)+q*(third+q*tail));
  const auto normal = offset+series;
  return {_mm512_mask_mov_pd(normal.hi,small,series.hi),
          _mm512_mask_mov_pd(normal.lo,small,series.lo)};
}

inline Pair exponential8(Pair x) {
  const auto k = nearest(x.hi*(128/ln2.hi));
  const auto j = _mm256_and_si256(_mm512_cvttpd_epi32(k),_mm256_set1_epi32(127));
  const auto grid = lookup(exp_grid,j);
  const auto r = x-Pair(k*(1./128))*Pair(ln2);
  const Pair tail(1./24+r.hi*(1./120+r.hi*(1./720+r.hi*(1./5040+r.hi/40320.))));
  const Pair sixth(DD{0x1.5555555555555p-3,0x1.5555555555555p-57});
  const auto p = Pair(1.)+r*(Pair(1.)+r*(Pair(.5)+r*(sixth+r*tail)));
  return scale_by(grid*p,(k-_mm512_cvtepi32_pd(j))*(1./128));
}

// Pairwise merge after reducing up to 16 rows down each column.
inline DD horizontal(Pair a) {
  for (int step : {4,2,1}) {
    const auto idx = _mm512_xor_si512(_mm512_set_epi64(7,6,5,4,3,2,1,0),
                                      _mm512_set1_epi64(step));
    a = a+Pair(_mm512_permutexvar_pd(idx,a.hi),_mm512_permutexvar_pd(idx,a.lo));
  }
  return {_mm512_cvtsd_f64(a.hi),_mm512_cvtsd_f64(a.lo)};
}

inline Sums reduce(cppunivariate::span high, cppunivariate::span low, DD inverse) {
  if (high.size()>128) {
    const auto n = 8*((high.size()+7)/16);
    const auto a = reduce({high.data(),n},{low.data(),n},inverse);
    const auto b = reduce({high.data()+n,high.size()-n},{low.data()+n,low.size()-n},inverse);
    return {a.t+b.t,a.w+b.w,a.wt+b.wt,a.wt2+b.wt2};
  }
  Pair st(0.), sw(0.), swt(0.), swt2(0.);
  for (std::size_t i=0; i<high.size(); i+=8) {
    const __mmask8 mask = (1u<<std::min<std::size_t>(8,high.size()-i))-1;
    const Pair v(_mm512_maskz_loadu_pd(mask,high.data()+i),
                 _mm512_maskz_loadu_pd(mask,low.data()+i));
    const auto t = v*Pair(inverse);
    const auto exp = exponential8(-t);
    const Pair w(_mm512_maskz_mov_pd(mask,exp.hi),_mm512_maskz_mov_pd(mask,exp.lo));
    const auto wt = w*t;
    st = st+t;
    sw = sw+w;
    swt = swt+wt;
    swt2 = swt2+wt*t;
  }
  return {horizontal(st),horizontal(sw),horizontal(swt),horizontal(swt2)};
}

inline void transform(cppunivariate::span x, double low, double high, DD anchor,
                      profile32::Family family, std::vector<double>& main,
                      std::vector<double>& correction) {
  const bool weibull = family==profile32::Family::Weibull;
  for (std::size_t i=0; i<x.size(); i+=8) {
    const __mmask8 mask = (1u<<std::min<std::size_t>(8,x.size()-i))-1;
    const auto v = _mm512_mask_loadu_pd(splat(weibull ? high : low),mask,x.data()+i);
    const auto gap = weibull ? sum(splat(high),-v) : sum(v,splat(-low));
    const auto d = family==profile32::Family::Gumbel ? gap :
                   logarithm(gap,weibull ? Pair(v) : Pair(anchor));
    _mm512_mask_storeu_pd(main.data()+i,mask,d.hi);
    _mm512_mask_storeu_pd(correction.data()+i,mask,d.lo);
  }
}
}  // namespace profile64::detail::lanes
