// Direct or inverse, scale in hex, observation words in hex.
#include "paralogis_shape64.hpp"
#include <iomanip>
#include <iostream>
#include <sstream>
#include <string>

namespace {
namespace p = certified64::paralogis_shape;
using certified64::Status;

bool run(const std::string& line) {
  std::istringstream in(line);
  std::string model;
  std::uint64_t w;
  if (!(in >> model >> std::hex >> w)) return false;
  if (model != "direct" && model != "inverse") return false;
  const auto m = model == "direct" ? p::Model::Direct : p::Model::Inverse;
  const double scale = p::detail::value(w);
  std::vector<double> xs;
  while (!(in >> std::ws).eof()) {
    if (!(in >> w)) return false;
    xs.push_back(p::detail::value(w));
  }
  const auto r = p::fit({xs.data(),xs.size()},m,scale);
  if ((r.status == Status::Certified) != r.coefficients.has_value()) return false;
  if (!r.coefficients && r.in_domain) return false;
  switch (r.status) {
    case Status::Certified: std::cout << "certified"; break;
    case Status::Invalid: std::cout << "invalid_input"; break;
    case Status::Unresolved: std::cout << "inconclusive"; break;
    default: return false;
  }
  if (r.coefficients) {
    std::memcpy(&w,&(*r.coefficients)[0],sizeof w);
    std::cout << ' ' << std::hex << std::setw(16) << std::setfill('0') << w;
  }
  std::cout << std::dec << ' ' << r.in_domain << '\n';
  return true;
}
}  // namespace

int main() {
  std::string line;
  while (std::getline(std::cin,line)) if (!run(line)) return 1;
}
