// Paired timings for #97. Each end-to-end policy recomputes the proposal.
#include "../count_ordinary.hpp"
#include "count64.hpp"
#include <stdexcept>

namespace {
namespace cc = certified64::counts;
using count_ordinary::Fit;
using count_ordinary::bits;
using cppunivariate::ispan;
using Model = cc::Model;
using Pair = std::array<double,2>;
using Result = certified64::Result<2>;
using Status = certified64::Status;

bool same(Fit a, Fit b) {
  return a.status == b.status && bits(a.first) == bits(b.first) && bits(a.second) == bits(b.second);
}
bool same(Result a, Result b) {
  return a.status == b.status && a.coefficients == b.coefficients;
}
bool same(cc::Verdict a, cc::Verdict b) { return a == b; }

template<class Run, class Expected>
void measure(Run run, Expected expected) {
  using namespace std::chrono;
  std::array<long long,21> times;
  if (!same(run(), expected)) throw std::runtime_error("warmup mismatch");
  for (auto& elapsed : times) {
    const auto start = steady_clock::now();
    const auto answer = run();
    elapsed = duration_cast<nanoseconds>(steady_clock::now()-start).count();
    if (!same(answer, expected)) throw std::runtime_error("inconsistent answer");
  }
  std::sort(times.begin(),times.end());
  std::cout << ' ' << times[10] << ' ' << times[19];
}

void words(Pair pair) {
  for (double z : pair)
    std::cout << ' ' << std::hex << std::setfill('0') << std::setw(16) << bits(z) << std::dec;
}

void bench(Model model, ispan x) {
  Fit (*volatile ordinary)(ispan) = model == Model::Pig ? count_ordinary::pig : count_ordinary::nbinom;
  const Fit proposal = ordinary(x);
  const Pair seed{proposal.first, proposal.second};
  const auto check = [&](cc::Work* work) { return cc::verify(model,x,seed,work); };
  const auto cold = [&](cc::Work* work) { return cc::fit(model,x,{},work); };
  const auto pipeline = [&](bool verify_first, cc::Work* work) -> Result {
    const Fit raw = ordinary(x);
    if (raw.status != "ok") return cold(work);
    const Pair pair{raw.first, raw.second};
    if (verify_first && cc::verify(model,x,pair,work) == cc::Verdict::Certified)
      return {Status::Certified, pair};
    return cc::fit(model,x,pair,work);
  };
  cc::Work wc, wv, ws, wf;
  const auto expected = cold(&wc);
  const auto verdict = check(&wv);
  if (!same(pipeline(false,&ws),expected) || !same(pipeline(true,&wf),expected))
    throw std::runtime_error("pipeline mismatch");
  std::cout << proposal.status;
  words(seed);
  switch (verdict) {
    case cc::Verdict::Certified: std::cout << " certified"; break;
    case cc::Verdict::Excluded: std::cout << " excluded"; break;
    case cc::Verdict::Multiple: std::cout << " zero"; break;
    case cc::Verdict::Unattained: std::cout << " poisson"; break;
    case cc::Verdict::Unresolved: std::cout << " inconclusive"; break;
    default: throw std::runtime_error("invalid verdict");
  }
  switch (expected.status) {
    case Status::Certified: std::cout << " certified"; break;
    case Status::Multiple: std::cout << " zero"; break;
    case Status::Unattained: std::cout << " poisson"; break;
    case Status::Unresolved: std::cout << " inconclusive"; break;
    default: throw std::runtime_error("unexpected status");
  }
  if (expected.status == Status::Certified) words(expected.coefficients.value());
  else if (expected.coefficients) throw std::runtime_error("leaked coefficients");
  else std::cout << " - -";
  measure([&]{ return ordinary(x); }, proposal);
  measure([&]{ return check(nullptr); }, verdict);
  measure([&]{ return cold(nullptr); }, expected);
  measure([&]{ return pipeline(false,nullptr); }, expected);
  measure([&]{ return pipeline(true,nullptr); }, expected);
  for (auto w : {wv,wc,ws,wf})
    std::cout << ' ' << w.passes << ' ' << w.cuts << ' ' << w.bits << ' ' << w.retries;
  std::cout << '\n';
}
}  // namespace

int main() {
  if (std::fegetround() != FE_TONEAREST) return 1;
  std::string line;
  while (std::getline(std::cin,line)) {
    std::istringstream in(line);
    std::string family;
    int n;
    if (!(in >> family >> n) || (family != "pig" && family != "nbinom") || n <= 0) return 1;
    std::vector<int> xs(n);
    for (int& x : xs) if (!(in >> x) || x < 0) return 1;
    if (!(in >> std::ws).eof()) return 1;
    bench(family == "pig" ? Model::Pig : Model::NegativeBinomial, {xs.data(), xs.size()});
  }
  return !std::cin.eof() || !std::cout;
}
