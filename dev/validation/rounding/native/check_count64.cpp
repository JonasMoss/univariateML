// Standalone differential-test driver. See count64.md for the line protocol.
#include "count64.hpp"
#include <cassert>
#include <chrono>
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
namespace cc = certified64::counts;
typedef cc::detail::Word Word;
typedef std::array<double,2> Pair;

void self_test() {
  typedef cc::detail::Rat Rat;
  const Rat delta(1, cc::detail::Int(1) << 300);
  for (int k : {2,3}) {
    std::vector<std::size_t> freq(k+1);
    freq[0] = 13;
    freq[k] = k == 2 ? 3 : 7;
    const Rat mu = k == 2 ? Rat(3,8) : Rat(21,20);
    const Rat root = k == 2 ? Rat(3,32) : Rat(21,50);
    for (int i : {-1,0,1}) assert(cc::shape_sign(freq,mu,root+i*delta) == -i);
  }
  for (Word w : {cc::detail::low, certified64::exact::bits(1.), cc::detail::high}) {
    for (Word target : {w-1,w}) {
      auto cmp = [target](Word u) -> std::optional<int> { return (target>u)-(target<u); };
      for (Word seed : {cc::detail::low, w, cc::detail::high})
        assert(cc::detail::search(cmp,seed) == w);
    }
  }
  auto fail = [](Word) -> std::optional<int> { return std::nullopt; };
  assert(!cc::detail::search(fail,0));
}

const char* label(cc::Verdict v) {
  switch (v) {
    case cc::Verdict::Certified: return "certified";
    case cc::Verdict::Excluded: return "excluded";
    case cc::Verdict::Multiple: return "zero";
    case cc::Verdict::Unattained: return "poisson";
    case cc::Verdict::Invalid: return "invalid";
    default: return "inconclusive";
  }
}

bool check(const std::string& line, bool time) {
  std::istringstream in(line);
  std::string family;
  Word a,b;
  if (!(in >> family >> std::hex >> a >> b >> std::dec) ||
      (family != "pig" && family != "nbinom")) return false;
  std::vector<int> xs;
  while (!(in >> std::ws).eof()) {
    int x;
    if (!(in >> x)) return false;
    xs.push_back(x);
  }
  const auto model = family == "pig" ? cc::Model::Pig : cc::Model::NegativeBinomial;
  const cppunivariate::ispan sample{xs.data(),xs.size()};
  Pair seed;
  std::memcpy(&seed[0],&a,8);
  std::memcpy(&seed[1],&b,8);
  const auto result = cc::fit(model,sample,seed);
  const auto verdict = cc::verify(model,sample,seed);
  if ((result.status == certified64::Status::Certified) != result.coefficients.has_value())
    return false;
  if (!result.coefficients) {
    if ((result.status == certified64::Status::Invalid && verdict != cc::Verdict::Invalid) ||
        (result.status == certified64::Status::Multiple && verdict != cc::Verdict::Multiple) ||
        (result.status == certified64::Status::Unattained && verdict != cc::Verdict::Unattained) ||
        (result.status == certified64::Status::Unresolved && verdict != cc::Verdict::Unresolved))
      return false;
    std::cout << label(verdict) << " - -\n";
    return true;
  }
  const Pair fit = *result.coefficients;
  if (cc::verify(model,sample,fit) != cc::Verdict::Certified) return false;
  std::cout << label(verdict) << std::hex << ' ' << certified64::exact::bits(fit[0])
            << ' ' << certified64::exact::bits(fit[1]) << std::dec;
  if (time) {
    std::array<long long,21> ns;
    for (auto& elapsed : ns) {
      const auto t = std::chrono::steady_clock::now();
      const auto again = cc::fit(model,sample,seed);
      elapsed = std::chrono::duration_cast<std::chrono::nanoseconds>(
          std::chrono::steady_clock::now()-t).count();
      if (again.coefficients != result.coefficients) return false;
    }
    std::sort(ns.begin(),ns.end());
    std::cout << ' ' << ns[10] << ' ' << ns[19];
  }
  std::cout << '\n';
  return true;
}
}  // namespace

int main(int argc, char** argv) {
  self_test();
  if (argc > 2 || (argc == 2 && std::string(argv[1]) != "--time")) return 1;
  std::string line;
  while (std::getline(std::cin,line))
    if (!check(line,argc == 2)) return 1;
  return std::cin.eof() ? 0 : 1;
}
