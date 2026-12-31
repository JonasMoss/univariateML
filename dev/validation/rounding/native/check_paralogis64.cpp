// Direct or inverse, joint or shape, held word (zero for joint), data words.
#include "paralogis64.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
namespace p = certified64::paralogis;
using certified64::Status;

template<std::size_t N>
bool report(const certified64::Result<N>& r) {
  if ((r.status == Status::Certified) != r.coefficients.has_value()) return false;
  if (!r.coefficients && r.in_domain) return false;
  switch (r.status) {
    case Status::Certified: std::cout << "certified"; break;
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::Unbounded: std::cout << "unbounded"; break;
    case Status::OutOfRange: std::cout << "out_of_range"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
    default: return false;
  }
  if (r.coefficients) {
    for (const double& x : *r.coefficients) {
      std::uint64_t w;
      std::memcpy(&w,&x,sizeof w);
      std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0') << w;
    }
  }
  std::cout << std::dec << ' ' << r.in_domain << '\n';
  return true;
}

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string model, hold;
  std::uint64_t w;
  if (!(in >> model >> hold >> std::hex >> w)) return false;
  if (model != "direct" && model != "inverse") return false;
  const auto m = model == "direct" ? p::Model::Direct : p::Model::Inverse;
  const double fixed = p::detail::value(w);
  std::vector<double> xs;
  while (!(in >> std::ws).eof()) {
    if (!(in >> w)) return false;
    xs.push_back(p::detail::value(w));
  }
  const cppunivariate::span data{xs.data(),xs.size()};
  if (hold == "joint") return report(p::fit(data,m));
  if (hold == "shape") return report(p::held_shape(data,m,fixed));
  return false;
}
}  // namespace

int main() {
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
