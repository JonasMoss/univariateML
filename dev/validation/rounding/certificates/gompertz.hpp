// Joint Gompertz proposal. Only independent Lean replay accepts a bracket.
#pragma once
namespace gompertz_fit {
using rect::Rat;
std::string propose(const std::vector<Word>& xs) {
  Rat sum = 0, squares = 0;
  double top = 0;
  bool negative = false;
  for (Word w : xs) {
    const double v = word_double(w);
    if (!std::isfinite(v)) return "defer";
    if (v < 0) negative = true;
    top = std::max(top,v);
    sum += Rat(v);
    squares += Rat(v)*Rat(v);
  }
  if (negative) return "invalid";
  const int n = static_cast<int>(xs.size());
  if (n*squares == sum*sum) return "unbounded";
  if (n*squares >= 2*sum*sum) return "unattained";
  // Solve for t = growth * max(x), with the common exp(t) cancelled.
  std::vector<Real> y;
  for (Word w : xs) y.push_back(Real(word_double(w))/top);
  const Real mean = Real(sum)/top/n;
  auto score = [&](const Real& t, Real& hazard) -> Real {
    const Real e = t > 2048 ? Real(0) : exp(-t);
    Real den = -n*e, num = 0;
    for (const Real& z : y) {
      const Real r = t*(1-z);
      const Real weight = r > 2048 ? Real(0) : exp(-r);
      den += weight;
      num += z*weight;
    }
    hazard = den > 0 ? n*t*e/(top*den) : Real(-1);
    return (1+t*mean)*den - t*num;
  };
  Real a, lo = 0, hi = 1;
  while (score(hi,a) > 0) {
    hi *= 2;
    if (hi > ldexp(Real(1),80)) return "defer";
  }
  for (int i = 0; i < 180; ++i) {
    const Real mid = (lo+hi)/2;
    if (score(mid,a) > 0) lo = mid;
    else hi = mid;
  }
  if (lo < ldexp(Real(1),-44)) return "defer";
  int exponent;
  const Real growth = (lo+hi)/(2*Real(top));
  const Real mantissa = frexp(growth,&exponent);
  exponent -= 108;
  if (exponent < -1280 || exponent > 1024) return "defer";
  const Integer m = floor(ldexp(mantissa,108)).convert_to<Integer>();
  const Real l = ldexp(Real(m-1),exponent), u = ldexp(Real(m+2),exponent);
  Real al, au;
  if (score(l*top,al) <= 0 || score(u*top,au) >= 0 || au < 0) return "defer";
  const double hazard = double(al), b = double(l);
  if (!std::isfinite(hazard) || !std::isfinite(b) ||
      double(au) != hazard || double(u) != b) return "defer";
  std::ostringstream out;
  out << "ok " << certified64::exact::bits(hazard) << ' ' << certified64::exact::bits(b)
      << ' ' << (hazard > 0 && b > 0) << " growth " << m << ' ' << exponent;
  return out.str();
}
}  // namespace gompertz_fit
