#pragma once
#include "../../core/span.hpp"
#include "../../core/stop_detail.hpp"
#include "../../core/work_budget.hpp"
#include "../../core/precision.hpp"
#include <cmath>
#include <map>

namespace cppunivariate { namespace mixed_count {
struct Sample {
  std::map<int,std::size_t> frequency;
  ExtendedReal n,mean=0,variance=0,positive=0,sumlogs=0;
  explicit Sample(ispan x):n(x.size()) {
    for (int y:x) ++frequency[y];
    if (!valid()) return;
    for (const auto& item:frequency) {
      mean+=ExtendedReal(item.first)*item.second;
      if (item.first>0) {
        positive+=item.second;
        sumlogs+=item.second*std::log(ExtendedReal(item.first));
      }
    }
    mean/=n;
    for (const auto& item:frequency) {
      const ExtendedReal delta=item.first-mean;
      variance+=item.second*delta*delta;
    }
    variance/=n;
  }
  bool valid() const {return n>0 && frequency.begin()->first>=0;}

  // For a constant or adjacent sample, the likelihood derivative
  // from the Poisson fit toward ANY mixed Poisson is nonpositive.
  bool adjacent() const {
    return frequency.rbegin()->first-frequency.begin()->first<=1;
  }
};
} } // namespace cppunivariate::mixed_count
