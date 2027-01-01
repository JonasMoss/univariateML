#pragma once

#include "../../core/libm.hpp"
#include "dpqr.hpp"
#include "../../core/bfgs.hpp"
#include "../../core/span.hpp"
#include "../../core/likelihood_polish.hpp"
#include <queue>

namespace cppunivariate {

enum class NigStatus {
  Ok, Unbounded, NormalLimit, InvGaussLimit, InvalidData, InvalidFixed,
  NumericalFailure
};

struct NigResult {
  double alpha = NAN, beta = NAN, delta = NAN, mu = NAN, logLik = NAN;
  int iterations = 0;
  NigStatus status = NigStatus::NumericalFailure;
  bool limit_proved = false;
  // Conditional separation from the reachable competitive faces. This
  // establishes existence of a finite maximum, independently of its location.
  bool attainment_proved = false;
  double competing_boundary_loglik_upper = NAN;
  StopDetail stop_detail;
};

inline FitOutcome outcome(const NigResult& r) {
  switch (r.status) {
    case NigStatus::Ok: return FitOutcome::undetermined();
    case NigStatus::Unbounded: return FitOutcome::nonexistence(OutcomeReason::Unbounded);
    case NigStatus::NormalLimit:
    case NigStatus::InvGaussLimit: return FitOutcome::limit(r.limit_proved);
    case NigStatus::InvalidData: return FitOutcome::failure(OutcomeReason::InvalidInput);
    case NigStatus::InvalidFixed: return FitOutcome::failure(OutcomeReason::InvalidArgument);
    case NigStatus::NumericalFailure:
      if (r.stop_detail.accuracy_stop==AccuracyStop::Tolerance)
        return FitOutcome::failure(OutcomeReason::Tolerance);
      if (r.stop_detail.accuracy_stop==AccuracyStop::Conditioning)
        return FitOutcome::failure(OutcomeReason::Conditioning);
      return FitOutcome::failure(OutcomeReason::NoConvergence);
  }
  return FitOutcome::failure(OutcomeReason::Evaluation);
}

namespace nig_fit_detail {

typedef accuracy_detail::Jet Jet;
constexpr double log_two_pi = 1.83787706640934548356;

inline Jet square(const Jet& x) { return x*x; }

inline Jet root(const Jet& x) {
  const auto value=std::sqrt(x.v);
  return accuracy_detail::compose(x,value,.5/value,-.25/(x.v*value));
}

struct RadialExpansion {
  double value,first,second;
};

inline RadialExpansion radial_expansion(double inverse) {
  double term=1, sum=0, first=0, second=0;
  for (int k=1;k<=32;++k) {
    const double odd=2*k-1;
    term*=((4-odd*odd)/(8*k))*inverse;
    sum+=term;
    first-=k*term;
    second+=k*k*term;
    if (std::abs(term)<0x1p-57) break;
  }
  const double slope=first/(1+sum);
  return {std::log1p(sum),slope,second/(1+sum)-slope*slope};
}

// Derivatives of log(z exp(z) K1(z)) with respect to log(z).
inline Jet radial(const Jet& log_z) {
  const double z=static_cast<double>(std::exp(log_z.v));
  double slope=0, curvature=0;
  if (z>=32) {
    const auto expansion=radial_expansion(1/z);
    slope=.5+expansion.first;
    curvature=expansion.second;
  } else if (z>0) {
    const double ratio=std::exp(special::bessel_k01_log_scaled(0,z)-
                                special::bessel_k01_log_scaled(1,z));
    slope=z*(1-ratio);
    curvature=slope-z*(z*(ratio*ratio-1)+ratio);
  }
  return accuracy_detail::compose(log_z,
      special::bessel_k1_log_factor(static_cast<double>(log_z.v)),slope,curvature);
}

struct Profile {
  span x;
  double mean;
  std::array<double,4> held;
  std::array<bool,3> free;
  std::array<int,3> index{};
  int dimension=0;

  Profile(span data,double average,const std::array<double,4>& fixed)
      : x(data),mean(average),held(fixed),
        free{{std::isnan(held[0]),std::isnan(held[2]),std::isnan(held[3])}} {
    for (int i=0;i<3;++i) if (free[i]) index[dimension++]=i;
  }

  std::array<Jet,4> coefficients(const std::array<Jet,3>& q) const {
    const Jet d=free[1]?accuracy_detail::exp(q[1]):Jet(held[2]);
    const Jet m=free[2]?q[2]:Jet(held[3]);
    const Jet residual=Jet(mean)-m;
    Jet a,b,g;
    if (std::isnan(held[1])) {
      a=free[0]?accuracy_detail::exp(q[0]):Jet(held[0]);
      const Jet r=root(square(d)+square(residual));
      b=a*(residual/r);
      g=a*(d/r);
    } else {
      b=Jet(held[1]);
      if (free[0]) {
        g=accuracy_detail::exp(q[0]);
        a=root(square(b)+square(g));
      } else {
        a=Jet(held[0]);
        g=root((a-b)*(a+b));
      }
    }
    return {a,b,d,m};
  }

  Jet operator()(const std::array<Jet,3>& q) const {
    const auto p=coefficients(q);
    const Jet a=p[0], b=p[1], d=p[2], m=p[3];
    const Jet residual=Jet(mean)-m;
    Jet g;
    if (std::isnan(held[1])) g=a*d/root(square(d)+square(residual));
    else g=free[0]?accuracy_detail::exp(q[0]):root((a-b)*(a+b));
    if (!(a.v>std::abs(b.v)) || !(d.v>0)) return Jet(NAN);
    const Jet log_a=accuracy_detail::log(a), log_d=accuracy_detail::log(d);
    accuracy_detail::JetSum total;
    for (const double value:x) {
      const Jet y=Jet(value)-m;
      const Jet distance=root(square(d)+square(y));
      const Jet dot=d*g+y*b;
      const Jet cross=std::isnan(held[1])?g*Jet(value-mean):g*y-b*d;
      const Jet projection=a*distance;
      const Jet penalty=dot.v>=0 ? square(cross)/(projection+dot) : projection-dot;
      const Jet log_distance=accuracy_detail::log(distance);
      total.add(log_d-Jet(distributions::nig_detail::log_pi)-Jet(2)*log_distance
                +radial(log_a+log_distance)-penalty);
    }
    return total.value/Jet(x.size());
  }
};

struct Search {
  const Profile& profile;

  int dim() const { return profile.dimension; }

  template<class Input>
  Jet evaluate(Input input) const {
    std::array<Jet,3> q{};
    for (int i=0;i<dim();++i) q[profile.index[i]]=accuracy_detail::variable(input[i],profile.index[i],true);
    return profile(q);
  }

  template<class Input>
  double operator()(Input input) const { return static_cast<double>(-evaluate(input).v); }

  template<class Input,class Output>
  void gradient(Input input,Output output) const {
    const auto value=evaluate(input);
    for (int i=0;i<dim();++i) output[i]=static_cast<double>(-value.g[profile.index[i]]);
  }
};

// Mean, log standard deviation, asymmetry, and square root of noise.
// The stable normal/IG seam is useful for finding basins, but only the
// subsequent Newton solve in the tilt profile can accept a finite estimate.
struct MomentSearch {
  span x;

  int dim() const { return 4; }

  template<class Input>
  std::array<double,5> evaluate(Input q) const {
    const double c=q[0], scale=std::exp(q[1]), a=q[2], b=q[3]*q[3];
    std::array<accuracy_detail::ScalarSum,5> sum{};
    for (double value:x) {
      const double r=(value-c)/scale, p=libm::fma(a,r,1.);
      const double d=std::hypot(p,q[3]*r);
      if (!(d>0) || (b==0 && p<=0)) return {INFINITY,NAN,NAN,NAN,NAN};
      const double e=p>=0?r*r/(d+p):(d-p)/b;
      const double inverse=b/d;
      double correction, slope, divided_slope;
      if (inverse<=1./32) {
        const auto expansion=radial_expansion(inverse);
        correction=expansion.value; slope=expansion.first;
        divided_slope=inverse==0?-.375/d:slope/b;
      } else {
        const double log_z=-std::log(inverse);
        const auto factor=radial(Jet(log_z));
        const double z=1/inverse;
        const double ratio=std::exp(special::bessel_k01_log_scaled(0,z)-
                                    special::bessel_k01_log_scaled(1,z));
        correction=static_cast<double>(factor.v)-.5*log_z-.22579135264472743236;
        slope=z*(1-ratio)-.5;
        divided_slope=slope/b;
      }
      const double multiplier=(slope-1.5)/d;
      const double dr=multiplier*(a*p+b*r)/d-(r-a*e)/d;
      sum[0].add(q[1]+.5*log_two_pi+1.5*std::log(d)+e-correction);
      sum[1].add(dr/scale);
      sum[2].add(1+dr*r);
      sum[3].add(-(multiplier*p*r+r*e)/d);
      sum[4].add(-2*q[3]*((multiplier*r*r+e*e)/(2*d)-divided_slope));
    }
    std::array<double,5> result{};
    for (int i=0;i<5;++i) result[i]=static_cast<double>(sum[i].value/x.size());
    return result;
  }

  template<class Input>
  double operator()(Input q) const { return evaluate(q)[0]; }

  template<class Input,class Output>
  void gradient(Input q,Output output) const {
    const auto result=evaluate(q);
    for (int i=0;i<4;++i) output[i]=result[i+1];
  }
};

struct Face {
  double value=-INFINITY, threshold=NAN, mean=NAN, shape=NAN, upper=INFINITY;
  double inward=NAN;
  int sign=1;
  bool regular=false;
};

struct SideProfile {
  span x;
  double edge, distance, range, variance;
  std::size_t contacts;
  int sign;

  Face at(double gap) const {
    if (!(gap>0) || !std::isfinite(gap)) return {};
    accuracy_detail::ScalarSum logs, reciprocal;
    for (double value:x) {
      const double d=sign*(value-edge), y=d+gap;
      logs.add(std::log(y));
      reciprocal.add((d-distance)*(d-distance)/y);
    }
    const double mean=distance+gap;
    const double shape=mean*mean/static_cast<double>(reciprocal.value/x.size());
    const double score=.5*(std::log(shape)-log_two_pi-1)-1.5*static_cast<double>(logs.value/x.size());
    return {score,edge-sign*gap,mean,shape,INFINITY,NAN,sign};
  }

  double score(double gap) const {
    accuracy_detail::ScalarSum sum, weighted, weight;
    for (double value:x) {
      const double d=sign*(value-edge), y=d+gap, residual=d-distance;
      const double w=residual*residual/y;
      sum.add(d/y);
      weighted.add(w*(d/y));
      weight.add(w);
    }
    return static_cast<double>(.5*(3*sum.value/x.size()-weighted.value/weight.value
                                    -2*distance/(distance+gap)));
  }

  double inward(const Face& f) const {
    // In the moment chart, p = y/mean and r = (y-mean)/sd.
    const double sd=f.mean*std::sqrt(f.mean/f.shape);
    accuracy_detail::ScalarSum sum;
    for (double z:x) {
      const double p=sign*(z-f.threshold)/f.mean;
      const double r=(sign*(z-f.threshold)-f.mean)/sd;
      const double ratio=r/p, r2=ratio*ratio;
      sum.add(.375/p-.75*r2+p*r2*r2/8);
    }
    return static_cast<double>(sum.value/x.size());
  }

  double held_threshold_inward(const Face& f) const {
    // At fixed threshold the Gaussian noise score is (y*g)''/(2*g).
    // Convert from inverse tilt to the moment noise coordinate by the
    // mean distance. The IG shape and mean scores vanish on this face.
    const double ratio=f.shape/f.mean;
    accuracy_detail::ScalarSum sum;
    for (double z:x) {
      const double y=sign*(z-f.threshold), p=y/f.mean;
      const double residual=(y-f.mean)/f.mean;
      const double first=-1.5/p-.5*ratio*residual*(p+1)/(p*p);
      const double second=(1.5-ratio/p)/(p*p);
      sum.add(first+.5*p*(second+first*first));
    }
    return static_cast<double>(sum.value/x.size());
  }

  double cell_upper(double lo,double h) const {
    accuracy_detail::ScalarSum logs;
    for (double value:x) logs.add(std::log(sign*(value-edge)+lo));
    return .5*(std::log(h)-log_two_pi-1)-1.5*static_cast<double>(logs.value/x.size());
  }

  double small_upper(double gap) const {
    const double mass=static_cast<double>(contacts)/x.size();
    if (contacts>x.size()/3) return INFINITY;
    accuracy_detail::ScalarSum other;
    for (double value:x) if (value!=edge) other.add(std::log(sign*(value-edge)));
    return .5*(-std::log(mass)-log_two_pi-1)+std::log1p(gap/distance)
      +.5*(1-3*mass)*std::log(gap)-1.5*static_cast<double>(other.value/x.size());
  }
};

inline Face search_side(const SideProfile& profile,double held_mu,double normal,
                        double benchmark,int maxit) {
  if (!std::isnan(held_mu)) {
    auto face=profile.at(profile.sign*(profile.edge-held_mu));
    face.upper=face.value;
    if (std::isfinite(face.value)) {
      face.inward=profile.held_threshold_inward(face);
      face.regular=true;
    }
    return face;
  }
  const double low=std::ldexp(profile.range,-36), high=std::ldexp(profile.range,28);
  const int panels=64;
  std::array<double,panels+1> gaps{};
  std::array<Face,panels+1> grid{};
  Face best;
  for (int i=0;i<=panels;++i) {
    gaps[i]=std::exp(std::log(low)+(std::log(high)-std::log(low))*i/panels);
    grid[i]=profile.at(gaps[i]);
    if (grid[i].value>best.value) best=grid[i];
  }
  double previous=profile.score(gaps.front());
  for (int i=1;i<=panels;++i) {
    const double current=profile.score(gaps[i]);
    if (previous>0 && current<=0) {
      double l=std::log(gaps[i-1]), r=std::log(gaps[i]);
      for (std::int64_t j=0;j<solver_budget(maxit) && r-l>1e-12;++j) {
        const double mid=(l+r)/2;
        if (profile.score(std::exp(mid))>0) l=mid;
        else r=mid;
      }
      auto face=profile.at(std::exp((l+r)/2));
      face.regular=r-l<=1e-10;
      if (face.value>=best.value) best=face;
    }
    previous=current;
  }
  struct Cell {
    double lo,hi,upper;
    bool operator<(const Cell& other) const { return upper<other.upper; }
  };
  std::priority_queue<Cell> cells;
  const auto add_cell=[&](double l,double r,double h) {
    cells.push({l,r,profile.cell_upper(l,h)});
  };
  for (int i=0;i<panels;++i) add_cell(gaps[i],gaps[i+1],grid[i+1].shape);
  const double tails=std::max(profile.small_upper(gaps.front()),
      normal+std::log1p(profile.distance/gaps.back())+.5*std::log1p(profile.range/gaps.back()));
  const double margin=1e-8;
  // Close a separated comparison against a finite witness when possible.
  // A cell left on the queue preserves its upper bound at exhaustion.
  for (std::int64_t i=0;i<certificate_budget(maxit) &&
       cells.top().upper>std::max({benchmark,tails,best.value+margin});++i) {
    const auto cell=cells.top();
    const double mid=std::sqrt(cell.lo*cell.hi);
    if (!(mid>cell.lo && mid<cell.hi)) break;
    const auto point=profile.at(mid);
    if (point.value>best.value) best=point;
    cells.pop();
    add_cell(cell.lo,mid,point.shape);
    add_cell(mid,cell.hi,profile.at(cell.hi).shape);
    // A close face is selected numerically. Reserve subdivision for
    // comparisons that can establish separation from a finite witness.
    if (!(benchmark>best.value+margin)) break;
  }
  best.upper=std::max(tails,cells.top().upper);
  if (std::isfinite(best.value)) best.inward=profile.inward(best);
  return best;
}

// The zero-offset path at half mass. When both tail parameters are free
// the limiting tilt can be put on the closed cone before the scalar search.
inline double half_contact(span x,double atom,double alpha,double beta,int maxit) {
  ExtendedReal tilt=0;
  for (double value:x) tilt+=ExtendedReal(value)-atom;
  const auto tilt_at=[&](double a){return std::isnan(beta)?std::copysign(a,tilt):beta;};
  const auto at=[&](double a) {
    accuracy_detail::ScalarSum sum;
    const double b=tilt_at(a);
    for (double value:x) {
      const double y=value-atom, d=std::abs(y);
      sum.add(-distributions::nig_detail::log_pi);
      if (d>0) sum.add(special::bessel_k1_log_factor(std::log(a)+std::log(d))
          -2*std::log(d)-d*(a-std::copysign(1.,y)*b));
    }
    return static_cast<double>(sum.value/x.size());
  };
  if (!std::isnan(alpha)) return at(alpha);
  if (!std::isnan(beta)) return at(std::abs(beta));
  if (tilt==0) return at(0);
  const auto score=[&](double a) {
    accuracy_detail::ScalarSum sum;
    for (double value:x) {
      const double d=std::abs(value-atom), z=a*d;
      if (z>0) sum.add(d*std::exp(special::bessel_k01_log_scaled(0,z)-
                                 special::bessel_k01_log_scaled(1,z)));
    }
    return std::abs(tilt)-sum.value;
  };
  double lo=0, hi=1;
  for (std::int64_t i=0;i<solver_budget(maxit) && score(hi)>0;++i) {
    lo=hi;
    hi*=2;
  }
  for (std::int64_t i=0;i<solver_budget(maxit) && hi-lo>1e-12*hi;++i) {
    const double mid=lo+(hi-lo)/2;
    if (score(mid)>0) lo=mid;
    else hi=mid;
  }
  return std::max(at(lo),at(hi));
}

inline double third_contact(span x,double atom,bool held_location,int maxit) {
  double log_contact=1.5*(std::log(3.)-1)-.5*log_two_pi;
  if (held_location) {
    double lo=0, hi=2;
    for (std::int64_t i=0;i<solver_budget(maxit) && hi-lo>1e-12;++i) {
      const double a=(lo+hi)/2;
      const double ratio=std::exp(special::bessel_k01_log_scaled(0,a)-
                                  special::bessel_k01_log_scaled(1,a));
      if (a*ratio<1) lo=a;
      else hi=a;
    }
    const double a=(lo+hi)/2;
    log_contact=std::log(a)+special::bessel_k1_log_factor(std::log(a))-a-
                distributions::nig_detail::log_pi;
  }
  accuracy_detail::ScalarSum sum;
  for (double value:x) {
    const double d=std::abs(value-atom);
    sum.add(d==0?log_contact:-.5*log_two_pi-1.5*std::log(d));
  }
  return static_cast<double>(sum.value/x.size());
}

inline double evaluated_loglik(span x,const std::array<double,4>& p) {
  if (!distributions::nig_detail::valid(p[0],p[1],p[2],p[3])) return NAN;
  const distributions::nig_detail::Shape shape(p[0],p[1],p[2]);
  accuracy_detail::ScalarSum sum;
  for (double value:x) sum.add(distributions::nig_detail::log_density(
      shape,distributions::nig_detail::point(shape,value,p[2],p[3])));
  return static_cast<double>(sum.value);
}

} // namespace nig_fit_detail

inline NigResult nig_mle(span data,double tol=1e-10,int maxit=200,
                         double alpha=NAN,double beta=NAN,double delta=NAN,double mu=NAN) {
  namespace fit = nig_fit_detail;
  NigResult out;
  const bool free_a=std::isnan(alpha), free_b=std::isnan(beta);
  const bool free_d=std::isnan(delta), free_m=std::isnan(mu);
  if ((!free_a && (!(alpha>0) || !std::isfinite(alpha))) ||
      (!free_b && !std::isfinite(beta)) ||
      (!free_d && (!(delta>0) || !std::isfinite(delta))) ||
      (!free_m && !std::isfinite(mu)) || (!free_a && !free_b && !(alpha>std::abs(beta))) ||
      !(tol>0) || !std::isfinite(tol) || maxit<1) {
    out.status=NigStatus::InvalidFixed;
    return out;
  }
  if (data.empty()) {
    out.status=NigStatus::InvalidData;
    return out;
  }
  std::vector<double> sorted(data.begin(),data.end());
  double magnitude=0;
  for (double value:sorted) {
    if (!std::isfinite(value)) {
      out.status=NigStatus::InvalidData;
      return out;
    }
    magnitude=std::max(magnitude,std::abs(value));
  }
  std::sort(sorted.begin(),sorted.end());
  const double left=sorted.front(), right=sorted.back();
  const bool constant=left==right, matched=free_m || mu==left;
  if (constant && ((free_d && matched) || (free_a && (free_b || matched)))) {
    out.status=NigStatus::Unbounded;
    return out;
  }
  std::vector<std::pair<double,std::size_t>> critical_atoms;
  std::array<std::size_t,2> contacts{};
  std::vector<double> tied_atoms;
  std::size_t largest_tie=1;
  for (std::size_t i=0;i<sorted.size();) {
    std::size_t end=i+1;
    while (end<sorted.size() && sorted[end]==sorted[i]) ++end;
    const auto count=end-i;
    const bool extreme=i==0 || end==sorted.size();
    if (i==0) contacts[0]=count;
    if (end==sorted.size()) contacts[1]=count;
    if (!constant && free_d && (free_m || sorted[i]==mu)) {
      const std::size_t divisor=extreme && free_a && free_b ? 3 : 2;
      if (count>sorted.size()/divisor) {
        out.status=NigStatus::Unbounded;
        return out;
      }
      if (sorted.size()%divisor==0 && count==sorted.size()/divisor)
        critical_atoms.emplace_back(sorted[i],divisor);
    }
    if (count>largest_tie) {
      largest_tie=count;
      tied_atoms.clear();
    }
    if (count>1 && count==largest_tie) tied_atoms.push_back(sorted[i]);
    i=end;
  }
  if (!free_a && !free_b && !free_d && !free_m) {
    out.alpha=alpha; out.beta=beta; out.delta=delta; out.mu=mu;
    out.logLik=fit::evaluated_loglik(data,{alpha,beta,delta,mu});
    if (std::isfinite(out.logLik)) out.status=NigStatus::Ok;
    return out;
  }

  // Normalize by a power of two. Subtract on the original scale when
  // possible to retain nearby observations before rescaling.
  double spread=right-left;
  if (constant) spread=free_m || mu==left ? delta : std::abs(left-mu);
  if (!std::isfinite(spread)) spread=std::max(magnitude,free_m?0.:std::abs(mu));
  if (!(spread>0) || !std::isfinite(spread)) return out;
  int exponent=0;
  std::frexp(spread,&exponent);
  const auto normalize=[&](double value) {
    const double difference=value-left;
    return std::isfinite(difference)?std::scalbn(difference,-exponent):
        std::scalbn(value,-exponent)-std::scalbn(left,-exponent);
  };
  const auto location=[&](double value) {
    if (exponent<=1023) return libm::fma(value,std::scalbn(1.,exponent),left);
    return libm::fma(value,std::scalbn(1.,exponent-1),left/2)*2;
  };
  const double log_unit=exponent*distributions::nig_detail::log_two;
  const double n=static_cast<double>(data.size());
  std::vector<double> x;
  x.reserve(sorted.size());
  accuracy_detail::ScalarSum total, squares, cubes, fourth;
  bool atoms_preserved=true;
  for (std::size_t i=0;i<sorted.size();++i) {
    x.push_back(normalize(sorted[i]));
    if (i>0 && sorted[i]!=sorted[i-1] && x[i]==x[i-1]) atoms_preserved=false;
    total.add(x.back());
  }
  const double mean=static_cast<double>(total.value/n);
  for (double value:x) {
    const double r=value-mean, r2=r*r;
    squares.add(r2); cubes.add(r*r2); fourth.add(r2*r2);
  }
  const double variance=static_cast<double>(squares.value/n);
  const double sd=constant?1.:std::sqrt(variance);
  const std::array<double,4> held{{std::scalbn(alpha,exponent),std::scalbn(beta,exponent),
      std::scalbn(delta,-exponent),free_m?NAN:normalize(mu)}};
  for (int i=0;i<4;++i) {
    if (!std::isnan(held[i]) && !std::isfinite(held[i])) return out;
  }
  if ((!free_a && !(held[0]>0)) || (!free_d && !(held[2]>0))) return out;
  const span xs{x.data(),x.size()};
  const fit::Profile profile(xs,mean,held);
  double contact=-INFINITY;
  for (const auto& atom:critical_atoms) {
    const double z=normalize(atom.first);
    const double witness=atom.second==3?fit::third_contact(xs,z,!free_m,maxit):
        fit::half_contact(xs,z,held[0],held[1],maxit);
    contact=std::max(contact,witness);
  }
  const double normal=-.5*(fit::log_two_pi+1+std::log(variance));
  double normal_mean=mean, normal_sd=sd, normal_value=normal;
  const auto set_normal=[&](bool proved) {
    const double center=location(normal_mean), scale=std::scalbn(normal_sd,exponent);
    if (!(scale>0) || !std::isfinite(scale) || !std::isfinite(center)) return;
    const double normalized_center=normalize(center);
    const double normalized_scale=std::scalbn(scale,-exponent);
    accuracy_detail::ScalarSum chi_square;
    for (double value:x) {
      const double z=(value-normalized_center)/normalized_scale;
      chi_square.add(z*z);
    }
    const double ll=-n*(.5*fit::log_two_pi+std::log(scale))-.5*static_cast<double>(chi_square.value);
    auto detail=limit_detail({center,scale},ll,StopModel::Norm);
    if (detail.limit_coef.empty()) return;
    out.status=NigStatus::NormalLimit; out.limit_proved=proved;
    out.stop_detail=std::move(detail);
  };
  const bool normal_reachable=free_a && (free_d || (free_b && free_m));
  if (normal_reachable && !free_m && !free_b) {
    // The constraint is E[X]=mu+beta*variance.
    const double offset=mean-held[3];
    const double second=std::hypot(sd*(constant?0.:1.),offset);
    const double v=second*(2*second/(1+std::hypot(1.,2*held[1]*second)));
    normal_sd=std::sqrt(v);
    normal_mean=libm::fma(held[1],v,held[3]);
    normal_value=-.5*(fit::log_two_pi+std::log(v)+(variance+(mean-normal_mean)*(mean-normal_mean))/v);
  }
  if (normal_reachable && !free_m) {
    namespace exact = special::compensated_log;
    const auto lower=exact::sum(left,-mu), upper=exact::sum(mu,-right);
    const bool equidistant=constant || ((contacts[0]+contacts[1]==data.size()) &&
        lower.high==upper.high && lower.low==upper.low && std::isfinite(lower.high));
    if (equidistant) {
      set_normal(true);
      return out;
    }
  }

  std::vector<std::array<double,3>> starts;
  std::vector<std::array<double,4>> moment_starts;
  const double residual_scale=free_m?sd:std::hypot(sd,mean-held[3]);
  const double median=x[x.size()/2];
  const double skew=constant?0.:static_cast<double>(cubes.value/n)/(variance*sd);
  const double excess=constant?0.:static_cast<double>(fourth.value/n)/(variance*variance)-3;
  const auto add_moment=[&](double center,double scale,double asymmetry,double noise) {
    // A=beta/(alpha sqrt(delta gamma)), B=(gamma/alpha)^2/(delta gamma).
    // Map the moment chart to the coordinates of the concave tilt profile.
    if (free_a && free_b && free_d && free_m) {
      const double norm=std::hypot(asymmetry,std::sqrt(noise));
      const double a=norm/(scale*noise), d=scale*std::sqrt(noise)/(norm*norm);
      starts.push_back({std::log(a),std::log(d),center-scale*asymmetry/(norm*norm)});
    }
  };
  const auto add_start=[&](double center,double scale,double shape) {
    starts.push_back({std::log(shape/residual_scale),std::log(scale),center});
  };
  if (profile.dimension>0) {
    const double moment_skew=skew/3;
    if (free_a && free_b && free_d && free_m) {
      const double initial_noise=std::max(.001,excess/3-5*moment_skew*moment_skew);
      moment_starts={{mean,std::log(sd),moment_skew,std::sqrt(initial_noise)},
          {mean,std::log(sd),0,std::sqrt(.3)},{mean,std::log(sd),0,1.}};
    }
    add_start(mean,residual_scale,1);
    add_start(median,.3*residual_scale,.5);
    add_start(mean,3*residual_scale,3);
    if (free_m) {
      add_start(x.front(),.12*residual_scale,1);
      add_start(x.back(),.12*residual_scale,1);
      add_start(x[x.size()/4],.3*residual_scale,1);
      add_start(x[3*(x.size()/4)],.3*residual_scale,1);
      for (double atom:tied_atoms) add_start(normalize(atom),.12*residual_scale,1);
      if (free_a && free_b && !free_d && !constant) {
        const double a=std::clamp(moment_skew,-.45*sd/held[2],.45*sd/held[2]);
        if (a!=0) {
          const double ratio=2*held[2]*a/sd;
          const double root_noise=(a*ratio)/(1+std::sqrt(1-ratio*ratio));
          const double noise=root_noise*root_noise;
          const double shape=std::hypot(a,root_noise)/(sd*noise);
          add_start(mean-sd*a/(a*a+noise),held[2],shape*residual_scale);
        }
      }
    }
  } else {
    starts.push_back({});
  }

  fit::SideProfile right_side{xs,x.front(),mean-x.front(),x.back()-x.front(),variance,contacts[0],1};
  fit::SideProfile left_side{xs,x.back(),x.back()-mean,x.back()-x.front(),variance,contacts[1],-1};
  const bool side_reachable=free_a && free_b && free_d && !constant;
  fit::Face side;
  if (side_reachable) {
    for (const auto& direction:{right_side,left_side}) {
      const auto face=fit::search_side(direction,held[3],normal,-INFINITY,maxit);
      if (face.value>side.value) side=face;
      if (std::isfinite(face.value)) {
        const double scale=face.mean*std::sqrt(face.mean/face.shape);
        const double asymmetry=face.sign*std::sqrt(face.mean/face.shape);
        if (free_m) moment_starts.push_back({mean,std::log(scale),asymmetry,.01});
        if (!free_m) {
          const double d=std::sqrt(face.shape*.001*sd);
          add_start(held[3],d,face.shape/(d*d)*residual_scale);
        }
      }
    }
  }


  const double margin=1e-8;
  double best_checked=-INFINITY, best_witness=-INFINITY;
  fit::MomentSearch moment_search{xs};
  for (const auto& start:moment_starts) {
    BfgsControl ctl;
    ctl.maxit=maxit;
    ctl.grad_tol=1e-9;
    const auto result=bfgs_minimize(moment_search,start.data(),ctl);
    out.iterations=std::max(out.iterations,result.iterations);
    if (!std::isfinite(result.f)) continue;
    best_witness=std::max(best_witness,-result.f);
    const auto& p=result.theta;
    const double noise=p[3]*p[3];
    if (noise>1e-10 && -result.f>side.value+margin)
      add_moment(p[0],std::exp(p[1]),p[2],noise);
  }
  NigResult best;
  fit::Search search{profile};
  for (auto q:starts) {
    const auto coefficients=[&]() {
      std::array<fit::Jet,3> z{q[0],q[1],q[2]};
      return profile.coefficients(z);
    };
    if (profile.dimension>0) {
      std::array<double,3> parameters{};
      for (int i=0;i<profile.dimension;++i) parameters[i]=q[profile.index[i]];
      BfgsControl control;
      control.maxit=maxit;
      control.reltol=0;
      control.step_tol=0;
      control.grad_tol=1e-7;
      const auto result=bfgs_minimize(search,parameters.data(),control);
      out.iterations=std::max(out.iterations,result.iterations);
      for (int i=0;i<profile.dimension;++i) q[profile.index[i]]=result.theta[i];
      if (std::isfinite(result.f)) best_witness=std::max(best_witness,-result.f);
    }
    const auto local_coefficients=profile.coefficients({
        accuracy_detail::variable(q[0],0,free_a),
        accuracy_detail::variable(q[1],1,free_d),
        accuracy_detail::variable(q[2],2,free_m)});
    const std::array<ExtendedReal,4> local_scales{{
        local_coefficients[0].v,std::max(std::abs(local_coefficients[1].v),ExtendedReal(1)/sd),
        local_coefficients[2].v,std::max(std::abs(local_coefficients[3].v+std::scalbn(left,-exponent)),
                                         ExtendedReal(sd))}};
    ExtendedReal amplification=1;
    for (int i=0;i<4;++i) {
      ExtendedReal sensitivity=0;
      for (auto derivative:local_coefficients[i].g) sensitivity+=std::abs(derivative);
      amplification=std::max(amplification,sensitivity/local_scales[i]);
    }
    StopDetail detail;
    const bool polished=accuracy_detail::polish(
        q,profile.free,tol/static_cast<double>(amplification),maxit,profile,detail);
    if (std::isfinite(detail.attainable_tol)) detail.attainable_tol*=static_cast<double>(amplification);
    if (std::isfinite(detail.conditioning_bound)) detail.conditioning_bound*=static_cast<double>(amplification);
    const auto p=coefficients();
    const std::array<double,4> public_p{{
        free_a?static_cast<double>(std::scalbn(p[0].v,-exponent)):alpha,
        free_b?static_cast<double>(std::scalbn(p[1].v,-exponent)):beta,
        free_d?static_cast<double>(std::scalbn(p[2].v,exponent)):delta,
        free_m?location(static_cast<double>(p[3].v)):mu}};
    const double ll=fit::evaluated_loglik(data,public_p);
    const double value=ll/n+log_unit;
    if (!std::isfinite(value)) continue;
    best_witness=std::max(best_witness,value);
    if (!polished && !std::isfinite(detail.attainable_tol) &&
        !std::isfinite(detail.conditioning_bound)) continue;
    const double mu_scale=std::max(std::abs(public_p[3]),std::scalbn(sd,exponent));
    const double beta_scale=std::max(std::abs(public_p[1]),std::scalbn(1/sd,-exponent));
    const std::vector<double> scales{free_a?public_p[0]:0,free_b?beta_scale:0,
        free_d?public_p[2]:0,free_m?mu_scale:0};
    record_accuracy(detail,tol,{public_p.begin(),public_p.end()},ll,scales);
    if (!polished || detail.accuracy_stop!=AccuracyStop::None) {
      if (detail.accuracy_stop!=AccuracyStop::None) out.stop_detail=std::move(detail);
      continue;
    }
    if (value>best_checked) {
      best_checked=value;
      best.alpha=public_p[0]; best.beta=public_p[1]; best.delta=public_p[2]; best.mu=public_p[3];
      best.logLik=ll; best.status=NigStatus::Ok;
    }
  }

  double side_upper=side_reachable?INFINITY:-INFINITY;
  if (side_reachable && best_checked>side.value+margin) {
    // Probe for missed side maxima and bound both orientation suprema.
    side_upper=-INFINITY;
    for (const auto& direction:{right_side,left_side}) {
      const auto face=fit::search_side(direction,held[3],normal,best_checked-margin,maxit);
      side_upper=std::max(side_upper,face.upper);
      if (face.value>side.value) side=face;
    }
  }
  const double reachable_normal=normal_reachable?normal_value:-INFINITY;
  const double face_value=std::max({reachable_normal,side.value,contact});
  if (std::isfinite(best_checked) && best_checked>=std::max(best_witness,face_value)-margin) {
    const double upper=critical_atoms.empty() && atoms_preserved?
        std::max(reachable_normal,side_upper):INFINITY;
    best.competing_boundary_loglik_upper=n*(upper-log_unit+margin);
    best.attainment_proved=best_checked>upper+margin;
    best.iterations=out.iterations;
    return best;
  }
  // A signed side collar and a likelihood margin can nominate a numerical
  // limit. The interior global upper cover is still open.
  if (side.regular && side.value>std::max(reachable_normal,contact)+margin &&
      side.inward< -1e-5 && best_witness<=side.value+margin &&
      (best_witness>=side.value-margin || !free_m)) {
    const auto model=side.sign==1?StopModel::TranslatedInvGauss:StopModel::ReflectedInvGauss;
    const double threshold=free_m?location(side.threshold):mu;
    const double distance=std::scalbn(side.mean,exponent), shape=std::scalbn(side.shape,exponent);
    if (!(side.sign*(sorted[side.sign==1?0:sorted.size()-1]-threshold)>0)) return out;
    accuracy_detail::ScalarSum ll;
    for (double value:data)
      ll.add(distributions::dinvgauss(side.sign*(value-threshold),distance,shape,true));
    const double original_ll=static_cast<double>(ll.value);
    if (std::abs(original_ll/n+log_unit-side.value)>margin) return out;
    out.stop_detail=limit_detail({threshold,distance,shape},original_ll,model);
    if (!out.stop_detail.limit_coef.empty()) out.status=NigStatus::InvGaussLimit;
  } else if (contact<reachable_normal-margin && normal_reachable && (free_b?skew==0:true) &&
             reachable_normal>=side.value-margin && best_witness<=reachable_normal+margin &&
             best_witness>=reachable_normal-margin) {
    set_normal(false);
  }
  return out;
}

} // namespace cppunivariate
