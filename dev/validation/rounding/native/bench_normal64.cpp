// Paired single-thread normal MLE benchmarks, including bitwise agreement.
#include "fit64.hpp"
#include "cppunivariate/distributions/norm/mle.hpp"
#include <chrono>
#include <cstdio>
#include <cstdlib>
#include <random>

namespace {
typedef cppunivariate::span Sample;
typedef std::vector<std::vector<double>> Bank;
struct Pair { double mean, sd; };

Pair two_pass(Sample x) {
  double sum = 0, squares = 0;
  for (double v : x) sum += v;
  const double mean = sum/x.size();
  for (double v : x) squares += (v-mean)*(v-mean);
  return {mean,std::sqrt(squares/x.size())};
}

Pair welford(Sample x) {
  double mean = 0, squares = 0;
  std::size_t n = 0;
  for (double v : x) {
    const double d = v-mean;
    mean += d/++n;
    squares += d*(v-mean);
  }
  return {mean,std::sqrt(squares/n)};
}

Pair package(Sample x) {
  const auto r = cppunivariate::norm_mle(x);
  if (r.status!=cppunivariate::NormStatus::Ok) std::abort();
  return {r.mean,r.sd};
}

Pair certified(Sample x) {
  const auto r = certified64::fit(x,certified64::Family::Normal);
  if (!r.coefficients || !r.in_domain) std::abort();
  return {r.coefficients->front(),r.coefficients->back()};
}

// Experimental finalization for the benchmark only. The approximate quotient
// or square root merely picks a word. Both exact cell tests must pass.
namespace ex = certified64::exact;
Pair seeded(Sample x) {
  if (!certified64::supported_environment() || !ex::valid(x)) std::abort();
  ex::Sum sum, squares;
  for (double v : x) {
    sum.add(v);
    squares.product(v,v);
  }
  const auto n = ex::integer(x.size());
  const auto s = sum.magnitude();
  const auto variance = difference(multiply(n,squares.positive),multiply(s,s));
  if (compare(variance,ex::UInt{})==0) std::abort();
  const auto pick = [&](const ex::UInt& a, bool root) {
    int i = int(a.word.size())-1;
    while (i>0 && !a.word[i]) --i;
    const double lead = double(a.word[i]) + (i ? double(a.word[i-1])*0x1p-64 : 0.);
    const double guess = std::ldexp((root ? std::sqrt(lead) : lead)/x.size(),
                                   (root ? 32 : 64)*i-1074);
    const auto lhs = ex::shifted(a,root ? 2 : 1);
    const auto denominator = root ? multiply(n,n) : n;
    const auto above_cut = [&](ex::Word w) {
      const auto d = ex::unpack(w);
      const auto cut = ex::integer(2*d.mantissa+1,d.shift);
      const int sign = compare(lhs,multiply(denominator,root ? multiply(cut,cut) : cut));
      return sign>0 || (sign==0 && (w&1));
    };
    auto w = ex::bits(guess);
    for (int j=0; j<3 && w<UINT64_C(0x7ff0000000000000); ++j) {
      if (above_cut(w)) ++w;
      else if (w && !above_cut(w-1)) --w;
      else {
        double result;
        std::memcpy(&result,&w,sizeof result);
        return result;
      }
    }
    const auto fallback = ex::ratio(a,denominator,root ? 2148 : 1074,root);
    if (!fallback.coefficients) std::abort();
    return fallback.coefficients->front();
  };
  const double mean = pick(s,false);
  return {sum.below_zero() ? -mean : mean,pick(variance,true)};
}

// Same validation and exact sums, excluding postprocessing. Read all limbs
// once to keep both accumulators observable. This is a cost diagnostic.
Pair accumulate_only(Sample x) {
  if (!certified64::exact::valid(x)) std::abort();
  certified64::exact::Sum sum, squares;
  for (double v : x) {
    sum.add(v);
    squares.product(v,v);
  }
  std::uint64_t a=0, b=0;
  for (unsigned i=0; i<sum.positive.word.size(); ++i) {
    a ^= sum.positive.word[i]^sum.negative.word[i];
    b ^= squares.positive.word[i];
  }
  return {double(a),double(b)};
}

struct Method {
  const char* name;
  Pair (*fit)(Sample);
  unsigned means=0, scales=0, pairs=0;
  unsigned repeats=1;
  std::array<double,12> times{};
};

volatile double sink_mean, sink_sd;

double batch(const Method& method, const Bank& bank) {
  const auto start = std::chrono::steady_clock::now();
  for (unsigned j=0; j<method.repeats; ++j) {
    for (const auto& row : bank) {
      const auto r = method.fit({row.data(),row.size()});
      sink_mean = r.mean;
      sink_sd = r.sd;
    }
  }
  return std::chrono::duration<double,std::micro>(
    std::chrono::steady_clock::now()-start).count();
}

void measure(const char* label, const Bank& bank) {
  std::array<Method,6> methods{{
    {"two_pass",two_pass}, {"welford",welford}, {"package",package},
    {"exact",certified}, {"seeded",seeded}, {"accumulate_only",accumulate_only}
  }};
  for (const auto& row : bank) {
    const Sample x{row.data(),row.size()};
    const auto ref = certified(x);
    for (auto& m : methods) if (m.fit!=accumulate_only) {
      const auto r = m.fit(x);
      const bool mean = certified64::exact::bits(ref.mean)==certified64::exact::bits(r.mean);
      const bool scale = certified64::exact::bits(ref.sd)==certified64::exact::bits(r.sd);
      if (m.fit==seeded && !(mean && scale)) std::abort();
      m.means += mean;
      m.scales += scale;
      m.pairs += mean && scale;
    }
  }
  for (auto& m : methods)
    while (batch(m,bank)<1000) m.repeats *= 2;
  for (unsigned j=0; j<12; ++j) {
    for (unsigned k=0; k<methods.size(); ++k) {
      auto& m = methods[(j+k)%methods.size()];
      m.times[j] = batch(m,bank)/(bank.size()*m.repeats);
    }
  }
  for (auto& m : methods) {
    std::sort(m.times.begin(),m.times.end());
    std::printf("%s,%zu,%s,%zu,%zu,%.6f,%.6f,%.6f,",label,bank.front().size(),
                m.name,bank.size(),bank.size()*m.repeats,
                (m.times[5]+m.times[6])/2,m.times.front(),m.times.back());
    if (m.fit==accumulate_only) std::puts(",,");
    else std::printf("%u,%u,%u\n",m.means,m.scales,m.pairs);
  }
}
}  // namespace

int main() {
  std::mt19937_64 rng(97);
  std::normal_distribution<double> gaussian;
  std::puts("data,n,method,samples,fits_per_batch,median_us,min_us,max_us,mean_matches,sd_matches,pair_matches");
  for (std::size_t n : {10,100,1000,10000,100000}) {
    Bank bank(64,std::vector<double>(n));
    for (auto& row : bank) for (double& v : row) v = gaussian(rng);
    measure("normal",bank);
    for (auto& row : bank) for (double& v : row) v += 0x1p40;
    measure("offset",bank);
  }
}
