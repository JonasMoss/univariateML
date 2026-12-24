// Reads 32-byte calls from stdin and writes 32-byte answers to stdout, or times
// both implementations on the same calls: driver [time].
#include "cppunivariate/correct_rounding/dpqr.hpp"
#include "cppunivariate/distributions/exp/dpqr.hpp"
#include "cppunivariate/distributions/logis/dpqr.hpp"
#include "cppunivariate/distributions/weibull/dpqr.hpp"
#include <algorithm>
#include <chrono>
#include <cstdio>
#include <cstring>
#include <map>
#include <vector>

namespace cr=cppunivariate::correct_rounding;
namespace old=cppunivariate::distributions;
struct Call { std::int64_t code; double x, a, b; };  // family+4*function+16*lower+32*log
struct Answer { double value, current; std::int64_t status, bits; };

cr::Result rounded(const Call &c) {
  const bool lower=c.code&16, log=c.code&32;
  switch (c.code&15) {
    case 0: return cr::dexp(c.x,c.a,log);
    case 4: return cr::pexp(c.x,c.a,lower,log);
    case 8: return cr::qexp(c.x,c.a,lower,log);
    case 1: return cr::dweibull(c.x,c.a,c.b,log);
    case 5: return cr::pweibull(c.x,c.a,c.b,lower,log);
    case 9: return cr::qweibull(c.x,c.a,c.b,lower,log);
    case 2: return cr::dlogis(c.x,c.a,c.b,log);
    case 6: return cr::plogis(c.x,c.a,c.b,lower,log);
    default: return cr::qlogis(c.x,c.a,c.b,lower,log);
  }
}
double current(const Call &c) {
  const bool lower=c.code&16, log=c.code&32;
  switch (c.code&15) {
    case 0: return old::dexp(c.x,c.a,log);
    case 4: return old::pexp(c.x,c.a,lower,log);
    case 8: return old::qexp(c.x,c.a,lower,log);
    case 1: return old::dweibull(c.x,c.a,c.b,log);
    case 5: return old::pweibull(c.x,c.a,c.b,lower,log);
    case 9: return old::qweibull(c.x,c.a,c.b,lower,log);
    case 2: return old::dlogis(c.x,c.a,c.b,log);
    case 6: return old::plogis(c.x,c.a,c.b,lower,log);
    default: return old::qlogis(c.x,c.a,c.b,lower,log);
  }
}

template <typename F> double nanoseconds(const std::vector<Call> &calls, F f) {
  double best=1e300;
  for (int k=0; k<5; ++k) {
    volatile double sink=0;
    double sum=0;
    const auto t=std::chrono::steady_clock::now();
    for (const auto &c : calls) sum+=f(c);
    sink=sum; (void)sink;
    best=std::min(best,std::chrono::duration<double,std::nano>(std::chrono::steady_clock::now()-t).count());
  }
  return best/static_cast<double>(calls.size());
}

int main(int argc, char **) {
  std::vector<Call> calls;
  Call c;
  while (std::fread(&c,sizeof c,1,stdin)==1) calls.push_back(c);
  if (argc<2) {
    for (const auto &q : calls) {
      const auto r=rounded(q);
      const Answer a{r.value,current(q),static_cast<int>(r.status),r.bits};
      std::fwrite(&a,sizeof a,1,stdout);
    }
    return 0;
  }
  std::map<std::int64_t,std::vector<Call>> groups;
  for (const auto &q : calls) groups[(q.code&15)+(q.code&32)].push_back(q);
  std::puts("family,function,log,calls,rounded_ns,current_ns");
  const char *family[]={"exp","weibull","logis"};
  for (const auto &g : groups)
    std::printf("%s,%c,%d,%zu,%.0f,%.0f\n",family[g.first&3],"dpq"[(g.first>>2)&3],
      static_cast<int>(g.first>>5),g.second.size(),
      nanoseconds(g.second,[](const Call &q) { return rounded(q).value; }),
      nanoseconds(g.second,[](const Call &q) { return current(q); }));
}
