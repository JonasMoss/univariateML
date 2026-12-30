#pragma once

#include "checked_search.hpp"
#include "profile_search.hpp"

namespace cppunivariate::fkml::profile {

// A local witness remains useful even if the search cannot eliminate
// every rival. Only exhaustion of the entire covering proves uniqueness.
struct Exclusion {
  int nodes = 0;
  bool exhausted = false;
  bool retried = false;
  bool unique = false;
  // These are likelihood bounds only. The LocalProof coefficient box
  // applies globally only after uniqueness has been established.
  double lower = -std::numeric_limits<double>::infinity();
  double upper = std::numeric_limits<double>::infinity();
};

inline bool exclude(span x, const proof::LocalProof& witness, bool shape_only,
                    int budget, Exclusion& result) {
  Attempt attempt(true);
  if (!proof::supported() || x.size() < 4 || x.size() > 10000 || budget <= result.nodes ||
      !witness.loglik.valid()) return false;
  V bounds;
  for (int i = 0; i < 4; ++i)
    bounds[i] = I(witness.coefficients[i].l, witness.coefficients[i].h);
  if (!valid || !(bounds[1].l > 0)) return false;
  const bool left = bounds[2].l == 1, right = bounds[3].l == 1;
  const bool uniform = left && right;
  const bool single = left != right;
  std::vector<double> raw(x.begin(), x.end());
  if (right && !left) {
    for (double& v : raw) v = -v;
    bounds[0] = I(-bounds[0].h, -bounds[0].l);
    std::swap(bounds[2], bounds[3]);
  }
  BoundarySearch search;
  search.prepare(raw, I(witness.loglik.l, witness.loglik.h), budget - result.nodes, uniform);
  if (!valid) return false;

  Peaks tree(search);
  tree.shape_only = shape_only;
  tree.uniform = uniform;
  tree.contact = single;
  if (single) {
    // The local calculation allows ties. This stronger neighborhood
    // argument uses one minimum and strictly interior other observations.
    if (!(search.x[1].l > 0)) return false;
    const auto ends = std::minmax_element(raw.begin(), raw.end());
    const I rate = (I(*ends.second) - *ends.first) / bounds[1];
    if (!valid) return false;
    tree.region = contact_region(search.x, rate, bounds[3], shape_only);
    if (!valid) return false;
    tree.cover();
  } else if (uniform) {
    tree.cover();
  } else {
    tree.run(bounds, raw);
  }
  result.nodes = budget - search.remaining;
  result.exhausted = !valid && search.remaining == 0;
  if (valid) {
    result.upper = witness.loglik.h;
  } else if (std::isfinite(tree.pending)) {
    // The heap retains the parent's valid upper bound until all four
    // children have been processed. Convert it independently of any
    // arithmetic error in the unfinished child.
    Attempt conversion(true);
    const auto ends = std::minmax_element(raw.begin(), raw.end());
    const I constant = static_cast<double>(raw.size()) * log_interval(I(*ends.second) - *ends.first);
    const double upper = tree.global_upper(witness.loglik.h, constant);
    if (valid) result.upper = std::min(result.upper, upper);
  }
  return valid;
}

inline Exclusion compare(span x, const proof::LocalProof& witness, int budget) {
  Exclusion result;
  result.lower = witness.loglik.l;
  const auto& v = witness.coefficients;
  const bool lower_contact = (v[2].l == 1 && v[3].h == -1) || (v[3].l == 1 && v[2].h == -1);
  const bool shapes = x.size() < 1000 && !lower_contact;
  result.unique = exclude(x, witness, shapes, budget, result);
  if (!result.unique && shapes && result.nodes < budget) {
    result.retried = true;
    result.unique = exclude(x, witness, false, budget, result);
  }
  return result;
}

}  // namespace cppunivariate::fkml::profile

namespace cppunivariate::fkml {

struct BoundedFit {
  FitResult fit;
  proof::LocalProof local;
  profile::Exclusion comparison;
};

// Holds are handled by the restricted checks. The full-square comparison
// here applies only when all four coordinates are free.
inline BoundedFit bounded_search(span x, const Holds& holds, double tol, int budget) {
  BoundedFit result{};
  auto& fit = result.fit;
  fit = checked_search(x, holds, tol, budget, result.local);
  if (fit.status != FitStatus::local || holds.mu || holds.sigma || holds.a || holds.b)
    return result;
  result.comparison = profile::compare(x, result.local, budget - fit.evaluations);
  fit.evaluations += result.comparison.nodes;
  if (result.comparison.unique) fit.status = FitStatus::certified;
  else if (result.comparison.exhausted || fit.evaluations >= budget) fit.status = FitStatus::budget;
  return result;
}

}  // namespace cppunivariate::fkml
