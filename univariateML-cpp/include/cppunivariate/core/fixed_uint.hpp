#pragma once
#include <array>
#include <cassert>
#include <cstddef>
#include <cstdint>

// Unsigned little-endian magnitudes for bounded exact comparisons.
// Callers must prove every intermediate fits, including the final carry.
namespace cppunivariate::fixed_uint {
template<std::size_t N> struct Magnitude {
  std::array<std::uint64_t,N> word{};

  void add(std::size_t i, std::uint64_t value) {
    while (value && i<N) {
      const auto old = word[i];
      word[i] += value;
      value = word[i] < old;
      ++i;
    }
    assert(!value);
  }

  void deposit(std::uint64_t value, std::size_t bit) {
    const auto i = bit/64, shift = bit%64;
    add(i,value<<shift);
    if (shift) add(i+1,value>>(64-shift));
  }
};

// Portable 64 x 64 -> 128 by four 32-bit products.
inline std::array<std::uint64_t,2> product(std::uint64_t a, std::uint64_t b) {
  const std::uint64_t al = a&0xffffffffu, ah = a>>32;
  const std::uint64_t bl = b&0xffffffffu, bh = b>>32;
  std::uint64_t lo = al*bl, hi = ah*bh;
  for (auto cross : {al*bh, ah*bl}) {
    const auto old = lo;
    lo += cross<<32;
    hi += (cross>>32) + (lo<old);
  }
  return {lo,hi};
}

template<std::size_t N>
inline int compare(const Magnitude<N>& a, const Magnitude<N>& b) {
  for (std::size_t i=N; i>0; --i)
    if (a.word[i-1]!=b.word[i-1]) return a.word[i-1]>b.word[i-1] ? 1 : -1;
  return 0;
}

template<std::size_t N>
inline Magnitude<N> difference(const Magnitude<N>& a, const Magnitude<N>& b) {
  Magnitude<N> out;
  std::uint64_t borrow = 0;
  for (std::size_t i=0; i<N; ++i) {
    const auto first = a.word[i]-b.word[i];
    out.word[i] = first-borrow;
    borrow = a.word[i]<b.word[i] || first<borrow;
  }
  assert(!borrow);
  return out;
}

template<std::size_t N>
inline Magnitude<N> multiply(const Magnitude<N>& a, const Magnitude<N>& b) {
  Magnitude<N> out;
  for (std::size_t i=0; i<N; ++i) if (a.word[i]) {
    for (std::size_t j=0; j<N; ++j) if (b.word[j]) {
      const auto parts = product(a.word[i],b.word[j]);
      out.add(i+j,parts[0]);
      out.add(i+j+1,parts[1]);
    }
  }
  return out;
}
}  // namespace cppunivariate::fixed_uint
