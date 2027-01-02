#pragma once
#include <string>
#include <vector>
#include <utility>
#include <cmath>
#include <sstream>
#include <iomanip>
#include <memory>
#include <algorithm>
#include "cppunivariate/core/span.hpp"
#include "cppunivariate/core/stop_detail.hpp"
#include "cppunivariate/core/outcome.hpp"
#include "maximizer_set.hpp"
namespace umvl_binding {
// Payload tags retain adapter validation context; they never decide a rendered stop.
enum class PayloadKind { None, Comparison, Limit, Nonexistence, Budget, Numerical, Unresolved, Tolerance, Conditioning };
inline PayloadKind outcome_payload(const cppunivariate::FitOutcome& o) {
  switch(o.kind) {
    case cppunivariate::OutcomeKind::Estimate:return PayloadKind::None;
    case cppunivariate::OutcomeKind::Limit:return PayloadKind::Limit;
    case cppunivariate::OutcomeKind::Nonexistence:return PayloadKind::Nonexistence;
    case cppunivariate::OutcomeKind::Budget:return PayloadKind::Budget;
    case cppunivariate::OutcomeKind::Failure:break;
  }
  switch(o.reason) {
    case cppunivariate::OutcomeReason::InvalidInput:
    case cppunivariate::OutcomeReason::InvalidArgument:
    case cppunivariate::OutcomeReason::Unsupported:return PayloadKind::None;
    case cppunivariate::OutcomeReason::Unresolved:return PayloadKind::Unresolved;
    default:return PayloadKind::Numerical;
  }
}
struct NamedCandidate {
  std::vector<std::pair<std::string,double>> estimates;
  double loglik_lower=NAN,loglik_upper=NAN;
  std::string model;
};
struct FitResult {
  std::vector<std::pair<std::string, double>> estimates;
  double logLik = NAN;
  int iterations = 0;
  std::vector<std::string> fixed;
  std::string error;
  std::vector<std::string> warnings;
  std::vector<std::pair<std::string, std::string>> restricted;
  std::vector<std::pair<std::string, double>> extra;
  std::vector<std::pair<std::string, std::vector<double>>> extra_vectors;
  bool has_iterations = false;
  bool has_fixed = false;
  bool has_restricted = false;
  std::string error_kind, model;
  PayloadKind payload_kind=PayloadKind::None;
  double attainable_tol=NAN;
  // Shared outcome of the fit (dev/design/consolidation.md). outcome_set is
  // false for adapters that do not report one yet. outcome_override marks a
  // stop the adapter imposed on a core result that claimed success.
  cppunivariate::FitOutcome outcome{};
  bool outcome_set=false, outcome_override=false;
  int core_status=-1;
  std::vector<NamedCandidate> candidates;
  // Allocate only when a typed set is present. Keep ordinary and nested
  // adapter results small, including on the WebAssembly stack.
  std::shared_ptr<const cppunivariate::MaximizerSet> maximizer_set;
  std::vector<NamedCandidate> maximizers;
  std::string outcome_message;
  std::vector<std::pair<std::string,double>> limit_estimates;
  double limit_loglik=NAN,loglik_lower=NAN,loglik_upper=NAN,segment_loglik_upper=NAN;
  double root_radius=NAN;  // Optional scalar-root certificate evidence for replay.
};
// The adapters use only %s, %g and fixed decimal %f diagnostics. Construct
// strings without host I/O, exceptions, varargs or an R formatting dependency.
template <typename T>
inline void message_argument(std::string& pattern, const T& value) {
  const std::size_t first = pattern.find('%');
  if (first == std::string::npos) return;
  std::size_t last = first + 1;
  int precision = 6;
  if (last < pattern.size() && pattern[last] == '.') {
    precision = 0;
    ++last;
    while (last < pattern.size() && pattern[last] >= '0' && pattern[last] <= '9') {
      precision = precision * 10 + pattern[last] - '0';
      ++last;
    }
  }
  if (last >= pattern.size()) return;
  std::ostringstream stream;
  stream << std::setprecision(precision);
  if (pattern[last] == 'f') stream << std::fixed;
  stream << value;
  pattern.replace(first, last - first + 1, stream.str());
}
template <typename... T>
inline std::string binding_message(std::string pattern, const T&... values) {
  (message_argument(pattern, values), ...);
  return pattern;
}
inline FitResult failure(const std::string& message, const std::vector<std::string>& warnings = {}) {
  FitResult result; result.error = message; result.warnings = warnings; return result;
}
// Binding condition kind, derived exclusively from the shared outcome.
inline std::string outcome_kind(const cppunivariate::FitOutcome& o) {
  switch(o.kind) {
    case cppunivariate::OutcomeKind::Estimate:return "";
    case cppunivariate::OutcomeKind::Limit:return "limit";
    case cppunivariate::OutcomeKind::Nonexistence:return "nomle";
    case cppunivariate::OutcomeKind::Budget:return "budget";
    case cppunivariate::OutcomeKind::Failure:break;
  }
  switch(o.reason) {
    case cppunivariate::OutcomeReason::InvalidInput:
    case cppunivariate::OutcomeReason::InvalidArgument:return "invalid";
    case cppunivariate::OutcomeReason::Unsupported:return "unsupported";
    case cppunivariate::OutcomeReason::Tolerance:return "tolerance";
    case cppunivariate::OutcomeReason::Conditioning:return "conditioning";
    case cppunivariate::OutcomeReason::Unresolved:return "unresolved";
    default:return "numerical";
  }
}
inline std::string fit_maxset_json(const FitResult& out) {
  return out.error_kind.empty() && out.maximizer_set ? maxset_json(*out.maximizer_set, out.estimates) : "null";
}
// Sample the certified pieces while the adapter still has its data to score rows.
template <class Likelihood>
inline void attach_maximizer_set(FitResult& out, const cppunivariate::MaximizerSet& source,
                                 const std::string& model, Likelihood likelihood) {
  if (!source.size) return;
  auto storage = std::make_shared<cppunivariate::MaximizerSet>(source);
  out.maximizer_set = storage;
  auto& set = *storage;
  if (set.seal() != cppunivariate::MaxsetStatus::Ok || set.dimension != out.estimates.size() ||
      set.singleton()) return;
  cppunivariate::Coordinates selected;
  for (std::size_t i = 0; i < set.dimension; ++i) selected.values[i] = out.estimates[i].second;
  const auto add = [&](const cppunivariate::Coordinates& x, double ll) {
    if (!std::isfinite(ll)) return;
    auto values = out.estimates;
    for (std::size_t i = 0; i < values.size(); ++i) values[i].second = x.values[i];
    for (const auto& row : out.maximizers) if (row.estimates == values) return;
    out.maximizers.push_back({values, ll, ll, model});
  };
  if (!set.contains(selected)) return;
  add(selected, out.logLik);
  for (std::size_t k = 0; k < set.size; ++k) {
    const auto& piece = set.pieces[k].value;
    if (const auto* p = std::get_if<cppunivariate::Progression>(&piece)) {
      cppunivariate::Coordinates next;
      next.values[0] = p->first + p->spacing;
      if (std::isfinite(next.values[0])) add(next, likelihood(next.values));
    } else if (const auto* points = std::get_if<cppunivariate::Points>(&piece)) {
      for (std::size_t i = 0; i < points->size; ++i) {
        const auto& point = points->values[i].estimate;
        add(point, likelihood(point.values));
      }
    } else if (const auto* box = std::get_if<cppunivariate::Box>(&piece)) {
      const auto first = cppunivariate::box_witness(*box, set.dimension, false);
      const auto last = cppunivariate::box_witness(*box, set.dimension, true);
      if (first) add(*first, likelihood(first->values));
      if (last) add(*last, likelihood(last->values));
      if (first && last && first->values == last->values) {
        for (std::size_t i = 0; i < set.dimension; ++i) {
          const auto& axis = box->axes[i];
          if (std::isfinite(axis.range.upper) && std::isfinite(axis.range.lower)) continue;
          auto neighbor = *first;
          const double v = neighbor.values[i];
          const double direction = std::isfinite(axis.range.upper) ? -1 : 1;
          neighbor.values[i] = axis.integer ? v + direction : v + direction * std::max(1., std::abs(v) * .5);
          if (!cppunivariate::contains(*box, neighbor, set.dimension)) continue;
          add(neighbor, likelihood(neighbor.values));
          break;
        }
      }
    } else if (const auto* relation = std::get_if<cppunivariate::Relation>(&piece)) {
      const auto& range = relation->axes[relation->driver].range;
      std::array<double, 2> drivers{};
      if (relation->form == cppunivariate::RelationForm::CountRatio)
        drivers = {range.lower, range.upper};
      else if (relation->form == cppunivariate::RelationForm::TwoRankOdds)
        drivers = {0, 1};
      else if (relation->form == cppunivariate::RelationForm::AdjacentBinomial)
        drivers = {range.lower, range.lower + 1};
      else if (std::isfinite(range.lower) && std::isfinite(range.upper)) {
        drivers = {.5 * range.lower + .5 * range.upper,
                   .75 * range.lower + .25 * range.upper};
        if (relation->form != cppunivariate::RelationForm::Semicircle) {
          if (range.lower_closed) drivers[0] = range.lower;
          if (range.upper_closed) drivers[1] = range.upper;
        }
      } else {
        cppunivariate::Box domain;
        domain.axes = relation->axes;
        const auto first = cppunivariate::box_witness(domain, set.dimension, false);
        const auto last = cppunivariate::box_witness(domain, set.dimension, true);
        if (first) drivers[0] = first->values[relation->driver];
        if (last) drivers[1] = last->values[relation->driver];
      }
      for (double driver : drivers) {
        const auto witness = cppunivariate::relation_witness(*relation, set.dimension, driver);
        if (witness) add(*witness, likelihood(witness->values));
      }
    }
  }
}

// Render once at the host boundary; adapters retain numerical payloads and diagnostics.
inline FitResult render_fit(FitResult out) {
  out.error_kind=outcome_kind(out.outcome);
  out.extra.erase(std::remove_if(out.extra.begin(),out.extra.end(),
      [](const auto& item){return item.first=="certified";}),out.extra.end());
  if(out.outcome.kind==cppunivariate::OutcomeKind::Estimate) {
    // Adapters build every estimate payload (comparison_payload for comparisons).
    // An estimate without coefficients is an adapter defect: stop, visibly
    // disagreeing with the outcome, rather than return an empty estimate.
    const bool nonunique = out.outcome.uniqueness_known && !out.outcome.unique;
    if(out.estimates.empty() && !nonunique && !out.maximizer_set) {
      out.error_kind="unresolved";
      if(out.error.empty())out.error="The fit returned no coefficients.";
      return out;
    }
    out.outcome_message = out.error;
    if (nonunique || out.maximizer_set) {
      bool valid = nonunique && out.maximizer_set && out.maximizer_set->valid_dimension() &&
                   out.maximizer_set->dimension == out.estimates.size() &&
                   !out.maximizers.empty() && out.maximizers.front().estimates == out.estimates;
      for (std::size_t i = 0; i < out.estimates.size(); ++i) {
        const auto& name = out.estimates[i].first;
        valid = valid && !name.empty();
        for (std::size_t j = 0; j < i; ++j) valid = valid && out.estimates[j].first != name;
      }
      if (!valid) {
        out.error_kind = "numerical";
        out.error = "The fit returned an invalid maximizer set.";
        out.outcome = cppunivariate::FitOutcome::failure(cppunivariate::OutcomeReason::Evaluation);
        out.outcome_override = true;
        out.maximizer_set.reset();
        out.maximizers.clear();
        return out;
      }
      out.outcome_message = maxset_message(*out.maximizer_set, out.estimates);
    }
    out.error.clear();
  } else if(out.outcome.kind==cppunivariate::OutcomeKind::Limit && !out.outcome.certified) {
    const std::string sentence=" No improvement above the likelihood margin was found.";
    if(out.error.find(sentence)==std::string::npos)out.error+=sentence;
  }
  return out;
}
// Attach the core outcome and the family's raw status to a finished result.
inline FitResult with_outcome(FitResult out,const cppunivariate::FitOutcome& o,int status,
    const std::vector<std::pair<std::string,bool>>& requested_holds={}) {
  if(o.kind==cppunivariate::OutcomeKind::Estimate && out.payload_kind==PayloadKind::Comparison && !requested_holds.empty() && !out.estimates.empty()) {
    out.fixed.clear();out.has_fixed=true;
    for(const auto& held:requested_holds)if(held.second)out.fixed.push_back(held.first);
  }
  out.outcome=o;out.outcome_set=true;out.core_status=status;return out;
}
// A held value or control the adapter rejected before calling the core.
inline FitResult invalid_argument(FitResult out) {
  return with_outcome(std::move(out),cppunivariate::FitOutcome::failure(cppunivariate::OutcomeReason::InvalidArgument),-1);
}
// The adapter refuses a core result that claimed success (a core defect).
inline FitResult overridden(FitResult out,int status) {
  out=with_outcome(std::move(out),cppunivariate::FitOutcome::failure(cppunivariate::OutcomeReason::Evaluation),status);
  out.outcome_override=true;return out;
}
inline std::vector<std::pair<std::string,double>> named_coefficients(
    const std::vector<double>& values,const std::vector<std::string>& names) {
  std::vector<std::pair<std::string,double>> out;
  for(std::size_t i=0;i<values.size()&&i<names.size();++i)out.push_back({names[i],values[i]});
  return out;
}
inline std::string stop_model(cppunivariate::StopModel model) {
  switch(model) {
    case cppunivariate::StopModel::Weibull:return "weibull";
    case cppunivariate::StopModel::Pareto:return "pareto";
    case cppunivariate::StopModel::InvWeibull:return "invweibull";
    case cppunivariate::StopModel::Power:return "power";
    case cppunivariate::StopModel::Exp:return "exp";
    case cppunivariate::StopModel::InvExp:return "invexp";
    case cppunivariate::StopModel::Pois:return "pois";
    case cppunivariate::StopModel::Binom:return "binom";
    case cppunivariate::StopModel::Nbinom:return "nbinom";
    case cppunivariate::StopModel::Geom:return "geom";
    case cppunivariate::StopModel::Tpois:return "tpois";
    case cppunivariate::StopModel::Ztpois:return "ztpois";
    case cppunivariate::StopModel::Zmpois:return "zmpois";
    case cppunivariate::StopModel::Zip:return "zip";
    case cppunivariate::StopModel::Cmp:return "cmp";
    case cppunivariate::StopModel::PointMass:return "unavailable:point-mass";
    case cppunivariate::StopModel::TwoPoint:return "unavailable:two-point";
    case cppunivariate::StopModel::ShiftedNbinom:return "unavailable:translated-negative-binomial";
    case cppunivariate::StopModel::Norm:return "norm";
    case cppunivariate::StopModel::Lst:return "lst";
    case cppunivariate::StopModel::PowerGompertz:return "unavailable:power-gompertz";
    case cppunivariate::StopModel::ThresholdWeibull:return "unavailable:threshold-weibull";
    case cppunivariate::StopModel::TCollapsePath:return "unavailable:t-scale-collapse";
    case cppunivariate::StopModel::Unif:return "unif";
    case cppunivariate::StopModel::Hnorm:return "hnorm";
    case cppunivariate::StopModel::Laplace:return "laplace";
    case cppunivariate::StopModel::Lnorm:return "lnorm";
    case cppunivariate::StopModel::Sn:return "sn";
    case cppunivariate::StopModel::Ht:return "ht";
    case cppunivariate::StopModel::TranslatedExp:return "unavailable:translated-exponential";
    case cppunivariate::StopModel::TranslatedGamma:return "unavailable:translated-gamma";
    case cppunivariate::StopModel::AsinhNormal:return "unavailable:asinh-normal";
    case cppunivariate::StopModel::TranslatedExpAsinh:return "unavailable:translated-exp-asinh-normal";
    case cppunivariate::StopModel::ReflectedExpAsinh:return "unavailable:reflected-exp-asinh-normal";
    case cppunivariate::StopModel::ReflectedGamma:return "unavailable:reflected-gamma";
    case cppunivariate::StopModel::ReflectedExp:return "unavailable:reflected-exponential";
    case cppunivariate::StopModel::NbinomWindowBoundary:return "unavailable:negative-binomial-window-boundary";
    case cppunivariate::StopModel::TruncatedExp:return "unavailable:truncated-exponential";
    case cppunivariate::StopModel::ReflectedHnorm:return "unavailable:reflected-half-normal";
    case cppunivariate::StopModel::TranslatedInvGauss:return "unavailable:translated-inverse-gaussian";
    case cppunivariate::StopModel::ReflectedInvGauss:return "unavailable:reflected-inverse-gaussian";
    case cppunivariate::StopModel::AsymmetricLaplace:return "unavailable:asymmetric-laplace";
    case cppunivariate::StopModel::TranslatedGig:return "unavailable:translated-gig";
    case cppunivariate::StopModel::ReflectedGig:return "unavailable:reflected-gig";
    case cppunivariate::StopModel::TranslatedGigOne:return "unavailable:translated-gig-one";
    case cppunivariate::StopModel::ReflectedGigOne:return "unavailable:reflected-gig-one";
    case cppunivariate::StopModel::ReflectedHt:return "unavailable:reflected-half-t";
    case cppunivariate::StopModel::Trgamma:return "trgamma";
    case cppunivariate::StopModel::InvTrgamma:return "invtrgamma";
    case cppunivariate::StopModel::Dblpareto:return "dblpareto";
    case cppunivariate::StopModel::ShiftedDblpareto:return "unavailable:shifted-dblpareto";
    case cppunivariate::StopModel::ShiftedExp:return "unavailable:shifted-exp";
    case cppunivariate::StopModel::ShiftedWeibull:return "unavailable:shifted-weibull";
    case cppunivariate::StopModel::ShiftedInvWeibull:return "unavailable:shifted-invweibull";
    case cppunivariate::StopModel::ShiftedPareto:return "unavailable:shifted-pareto";
    case cppunivariate::StopModel::ShiftedPower:return "unavailable:shifted-power";
    case cppunivariate::StopModel::ShiftedLnorm:return "unavailable:shifted-lognormal";
    case cppunivariate::StopModel::ShiftedTrgamma:return "unavailable:shifted-trgamma";
    case cppunivariate::StopModel::ShiftedInvTrgamma:return "unavailable:shifted-invtrgamma";
    case cppunivariate::StopModel::UnitGamma:return "unavailable:unit-gamma";
    case cppunivariate::StopModel::HalfGed:return "unavailable:half-ged";
    case cppunivariate::StopModel::ReflectedHalfGed:return "unavailable:reflected-half-ged";
    case cppunivariate::StopModel::Gamma:return "gamma";
    case cppunivariate::StopModel::GhSkewT:return "unavailable:gh-skew-t";
    case cppunivariate::StopModel::PoissonInvGamma:return "unavailable:poisson-inverse-gamma";
    case cppunivariate::StopModel::VarianceGamma:return "vg";
    case cppunivariate::StopModel::InvGamma:return "invgamma";
    default:return "";
  }
}
inline std::vector<std::string> stop_names(const std::string& model,const std::vector<std::string>& names) {
  if(model=="unavailable:power-gompertz")return {"scale","shape"};
  if(model=="unavailable:threshold-weibull")return {"threshold","shape","endpoint_log_factor"};
  if(model=="weibull"||model=="invweibull")return {"shape","scale"};
  if(model=="pareto")return {"a","b","endpoint_log_factor"};
  if(model=="power")return {"alpha","beta","endpoint_log_factor"};
  if(model=="dblpareto")return {"scale","left_rate","right_rate"};
  if(model=="unavailable:shifted-dblpareto")return {"scale","left_rate","right_rate","min"};
  if(model=="exp")return {"rate"};
  if(model=="invexp")return {"scale"};
  if(model=="pois")return {"lambda"};
  if(model=="binom")return {"size","prob"};
  if(model=="nbinom")return {"size","prob"};
  if(model=="unavailable:negative-binomial-window-boundary")return {"size","min","max"};
  if(model=="geom")return {"prob"};
  if(model=="tpois")return {"lambda","a","b"};
  if(model=="ztpois")return {"lambda"};
  if(model=="zmpois")return {"lambda","p0"};
  if(model=="zip")return {"lambda","pi"};
  if(model=="unavailable:shifted-exp")return {"rate","min"};
  if(model=="unavailable:shifted-weibull")return {"shape","scale","min"};
  if(model=="unavailable:shifted-invweibull")return {"shape","scale","min"};
  if(model=="unavailable:shifted-pareto")return {"a","b","min","endpoint_log_factor"};
  if(model=="unavailable:shifted-power")return {"alpha","beta","min","endpoint_log_factor"};
  if(model=="unavailable:shifted-lognormal")return {"meanlog","sdlog","min"};
  if(model=="trgamma"||model=="invtrgamma")return {"shape1","shape2","scale"};
  if(model=="unavailable:shifted-trgamma"||model=="unavailable:shifted-invtrgamma")return {"shape1","shape2","scale","min"};
  if(model=="cmp")return {"lambda","nu"};
  if(model=="unavailable:point-mass")return {"point"};
  if(model=="unavailable:two-point")return {"lower","upper","prob"};
  if(model=="unavailable:translated-negative-binomial")return {"size","prob","shift"};
  if(model=="norm")return {"mean","sd"};
  if(model=="lst")return {"mu","sigma","df"};
  if(model=="unavailable:t-scale-collapse")return {"mu","df"};
  if(model=="unif")return {"min","max"};
  if(model=="hnorm")return {"mu","sigma"};
  if(model=="laplace")return {"mu","sigma"};
  if(model=="unavailable:asymmetric-laplace")return {"mu","left_rate","right_rate"};
  if(model=="unavailable:translated-gig"||model=="unavailable:reflected-gig")
    return {"threshold","lambda","chi","psi"};
  if(model=="unavailable:translated-gig-one"||model=="unavailable:reflected-gig-one")
    return {"mu","v","z"};
  if(model=="lnorm")return {"meanlog","sdlog"};
  if(model=="sn")return {"xi","omega","alpha"};
  if(model=="ht")return {"mu","nu","sigma"};
  if(model=="unavailable:translated-exponential")return {"mu","rate"};
  if(model=="unavailable:asinh-normal")return {"location","scale"};
  if(model=="unavailable:translated-exp-asinh-normal"||model=="unavailable:reflected-exp-asinh-normal")
    return {"mu","log_median","log_scale"};
  if(model=="unavailable:translated-gamma"||model=="unavailable:reflected-gamma")
    return {"mu","shape","rate"};
  if(model=="unavailable:reflected-exponential")return {"mu","rate"};
  if(model=="unavailable:truncated-exponential")return {"a","b","rate"};
  if(model=="unavailable:reflected-half-normal")return {"mu","sigma"};
  if(model=="unavailable:translated-inverse-gaussian" ||
     model=="unavailable:reflected-inverse-gaussian")return {"threshold","mean_distance","shape"};
  if(model=="unavailable:reflected-half-t")return {"mu","nu","sigma"};
  if(model=="unavailable:unit-gamma")return {"shape","scale","upper"};
  if(model=="unavailable:half-ged")return {"mu","scale","nu"};
  if(model=="unavailable:reflected-half-ged")return {"mu","scale","nu"};
  if(model=="gamma")return {"shape","scale"};
  if(model=="unavailable:gh-skew-t")return {"lambda","beta","delta","mu"};
  if(model=="unavailable:poisson-inverse-gamma")return {"shape","scale"};
  if(model=="vg")return {"lambda","alpha","beta","mu"};
  if(model=="invgamma")return {"alpha","beta"};
  return names;
}
// Candidate bounds describe evaluated finite witnesses. An unrepresentable
// face remains an ordinary numerical error; global upper bounds may be infinite.
inline bool finite_stop_payload(const cppunivariate::StopDetail& detail,PayloadKind kind) {
  if(kind==PayloadKind::Limit) {
    if(detail.limit_coef.empty() || !std::isfinite(detail.limit_loglik))return false;
    for(double v:detail.limit_coef)if(!std::isfinite(v))return false;
  }
  if((kind==PayloadKind::Comparison || kind==PayloadKind::Budget) && detail.candidates.empty())return false;
  for(const auto& candidate:detail.candidates) {
    if(!cppunivariate::valid_stop_coefficients(candidate.model,candidate.coef) ||
       !std::isfinite(candidate.loglik_lower) || !std::isfinite(candidate.loglik_upper) ||
       candidate.loglik_lower>candidate.loglik_upper)return false;
    for(double v:candidate.coef)if(!std::isfinite(v))return false;
  }
  return true;
}
inline FitResult stop_failure(FitResult out,const cppunivariate::StopDetail& detail,
    PayloadKind kind,const std::vector<std::string>& names,const std::string& model="") {
  out.payload_kind=kind;
  if(detail.accuracy_stop==cppunivariate::AccuracyStop::Tolerance) {
    out.payload_kind=PayloadKind::Tolerance;
    std::ostringstream value;value<<std::setprecision(17)<<detail.attainable_tol;
    out.error+=" tol must be at least "+value.str()+" here.";
  } else if(detail.accuracy_stop==cppunivariate::AccuracyStop::Conditioning)out.payload_kind=PayloadKind::Conditioning;
  out.attainable_tol=detail.attainable_tol;
  out.model=model.empty()?stop_model(detail.limit_model):model;
  out.limit_estimates=named_coefficients(detail.limit_coef,stop_names(out.model,names));
  out.segment_loglik_upper=detail.segment_loglik_upper;
  out.limit_loglik=detail.limit_loglik;out.loglik_lower=detail.loglik_lower;out.loglik_upper=detail.loglik_upper;
  for(const auto& candidate:detail.candidates) {
    const std::string id=stop_model(candidate.model);
    out.candidates.push_back({named_coefficients(candidate.coef,stop_names(id,names)),candidate.loglik_lower,candidate.loglik_upper,id});
  }
  return out;
}
struct Held {
  bool supplied = false;
  double value = NAN;
  std::size_t length = 1;
};
// How a comparison limit names its model and, for a package model, its fitter
// (retired Poisson variants are fitted through the mlpois modifiers).
inline std::string comparison_limit_advice(const std::string& model) {
  if(model=="zip")return "`mlpois(x, zero = \"inflated\")`";
  if(model=="ztpois")return "`mlpois(x, zero = \"truncated\")`";
  if(model=="zmpois")return "`mlpois(x, zero = \"modified\")`";
  if(model=="tpois")return "`mlpois(x, truncate = c(a, b))`";
  return "`ml"+model+"`";
}
inline std::string comparison_limit_sentence(const std::string& model) {
  const std::string shifted="unavailable:shifted-";
  if(model.compare(0,shifted.size(),shifted)==0) {
    const std::string law=model.substr(shifted.size());
    return " The best candidate is the "+law+" limit; use `ml"+
      (law=="lognormal"?"lnorm":law)+"(x - min)`.";
  }
  const std::string prefix="unavailable:";
  if(model.compare(0,prefix.size(),prefix)==0) {
    std::string law=model.substr(prefix.size());
    std::replace(law.begin(),law.end(),'-',' ');
    return " The best candidate is the "+law+" limit.";
  }
  return " The best candidate is the "+model+" limit; use "+comparison_limit_advice(model)+".";
}
// Payload of a comparison outcome (dev/design/consolidation.md, "Outcome
// model"), on the candidates stop_failure attached. `chosen` is the core's
// choice (cppunivariate::better_candidate with the family's point predicate),
// so payload and outcome agree. An estimate takes the chosen family point with
// held coefficients filled from the request, in the request's public order, and
// its point log likelihood (the core's accuracy predicate requires one). A
// limit names the chosen face with its coefficients and, when the candidate
// carries a point value, its log likelihood; a bound is never reported as one.
// Every candidate and the comparison bounds stay attached.
inline FitResult comparison_payload(FitResult out,const cppunivariate::FitOutcome& o,std::size_t chosen,
    const std::vector<std::pair<std::string,Held>>& request) {
  if(out.payload_kind!=PayloadKind::Comparison || chosen>=out.candidates.size())return out;
  const NamedCandidate c=out.candidates[chosen];
  if(o.kind==cppunivariate::OutcomeKind::Estimate) {
    out.estimates.clear();out.fixed.clear();out.has_fixed=true;
    for(const auto& item:request) {
      double value=NAN;
      for(const auto& e:c.estimates)if(e.first==item.first)value=e.second;
      if(item.second.supplied){value=item.second.value;out.fixed.push_back(item.first);}
      out.estimates.push_back({item.first,value});
    }
    out.logLik=c.loglik_lower==c.loglik_upper?c.loglik_lower:NAN;
  } else if(o.kind==cppunivariate::OutcomeKind::Limit) {
    out.model=c.model;out.limit_estimates=c.estimates;
    out.limit_loglik=c.loglik_lower==c.loglik_upper?c.loglik_lower:NAN;
    // Keep an existing message's own advice for this model rather than repeat it.
    const bool advised=c.model.compare(0,12,"unavailable:")!=0 &&
      (out.error.find("Use "+comparison_limit_advice(c.model))!=std::string::npos ||
       out.error.find("Use `ml"+c.model)!=std::string::npos || out.error.find("Use ml"+c.model)!=std::string::npos);
    if(!advised)out.error+=comparison_limit_sentence(c.model);
  }
  return out;
}
}
