// Included inside produce.cpp's private namespace. Only the U1 verifier
// authorizes a result. See Cauchy.Disk.Check.Accept for the rational tests.
#pragma once

namespace cauchy_disk {
typedef boost::multiprecision::cpp_rational Rat;
const Integer unit = pow(Integer(10), 50);
const Integer bound = pow(Integer(10), 80);

// Newton in the disk at m+is. For z=(x-m-is)/(x-m+is), solve
// n*w - sum(z^2)*conj(w) = sum(z), then take the tangent step 2is*w.
// Clamp and backtrack on the likelihood until the step is small.
bool refine(const std::vector<double>& x, Real& m, Real& s) {
  const Real n = x.size();
  for (int iter = 0; iter < 96; ++iter) {
    Real a = 0, b = 0, c = 0, d = 0;
    for (double y : x) {
      const Real t = y - m, den = t*t + s*s;
      const Real u = (t*t - s*s)/den, v = -2*s*t/den;
      a += u;
      b += v;
      c += u*u - v*v;
      d += 2*u*v;
    }
    const Real det = n*n - c*c - d*d;
    if (!(det > 0)) return false;
    const Real dm = -2*((n-c)*b + d*a)/det;
    const Real ds = 2*((n+c)*a + d*b)/det;
    const Real norm = abs(dm) + abs(ds);
    if (norm < Real("1e-70")) return true;
    Real step = norm > 0.5 ? Real(0.5)/norm : Real(1);
    for (int trial = 0; ; ++trial, step /= 2) {
      if (trial == 24) return false;
      const Real l = m + s*step*dm, t = s*(1 + step*ds);
      Real ratio = 1;
      if (norm > Real("1e-35")) {
        for (double y : x)
          ratio *= (s*((y-l)*(y-l) + t*t))/(t*((y-m)*(y-m) + s*s));
      }
      if (ratio <= 1) {
        m = l;
        s = t;
        break;
      }
    }
  }
  return false;
}

// Round the length of (a,b)/den up to a whole number of grid units.
Integer length(const Integer& a, const Integer& b, const Integer& den) {
  const Integer square = (a*a + b*b)*unit*unit;
  Integer k = sqrt(square) / den;
  if (k*k*den*den < square) ++k;
  return k;
}

// Recompute both moments with exact integers, sharing the denominator
// across real and imaginary parts. No floating point error budget enters.
bool moments(const std::vector<double>& x, const Rat& factor, const Integer& m, const Integer& s,
             Integer& radius, Integer& first, Integer& second) {
  Integer a = 0, b = 0, c = 0, d = 0, den = 1;
  for (double y : x) {
    const Rat value = Rat(y)/factor;
    const Integer t = numerator(value)*unit - m*denominator(value);
    const Integer h = s*denominator(value);
    const Integer u = t*t - h*h, v = -2*h*t, z = t*t + h*h;
    a = z*a + u*den;
    b = z*b + v*den;
    c = z*z*c + (u*u - v*v)*den*den;
    d = z*z*d + 2*u*v*den*den;
    den *= z;
  }
  first = length(a, b, den);
  second = length(c, d, den*den);
  const Integer n = x.size(), gap = n*unit - second;
  if (gap <= 0) return false;
  // Leave half the linear margin for the second-order remainder.
  radius = 1 + (2*first*unit)/gap;
  return radius < unit && (radius*gap - first*unit)*(unit-radius) >= 2*n*radius*radius*unit;
}

// Strict inclusion suffices here. Defer on any endpoint tie.
bool inside(double y, const Rat& lo, const Rat& hi) {
  const double inf = std::numeric_limits<double>::infinity();
  if (!std::isfinite(y) || y == 0) return false;
  // The neighbours beyond the finite words have magnitudes 2^1024.
  const double a = std::nextafter(y, -inf), b = std::nextafter(y, inf);
  const Rat left = std::isfinite(a) ? Rat(a) : Rat(-(Integer(1) << 1024));
  const Rat right = std::isfinite(b) ? Rat(b) : Rat(Integer(1) << 1024);
  return left + Rat(y) < 2*lo && 2*hi < Rat(y) + right;
}

// A common dilation preserves the disk moments and dimensionless radius.
// Check the output cells in the original units, without rescaling words.
std::string certificate(const std::vector<double>& x, const Real& m, const Real& s,
                        bool reflected, double mu, int e) {
  const Integer M = scaled_floor(ldexp(m, -e), unit), S = scaled_floor(ldexp(s, -e), unit);
  if (abs(M) >= bound || S <= 0 || S >= bound) return "defer";
  const Rat factor = e < 0 ? Rat(1, Integer(1) << -e) : Rat(Integer(1) << e);
  Integer R, U, V;
  if (!moments(x, factor, M, S, R, U, V)) return "defer";
  const Rat center = M*factor/unit, scale = S*factor/unit;
  const Rat width = 2*scale*R/(unit-R);
  const double sigma = static_cast<double>(s);
  if ((!reflected && !inside(mu, center-width, center+width)) ||
      !inside(sigma, scale*(unit-R)/(unit+R), scale*(unit+R)/(unit-R))) return "defer";
  std::ostringstream out;
  out << "ok " << certified64::exact::bits(mu) << ' ' << certified64::exact::bits(sigma)
      << " 1 ";
  if (e == 0) out << "disk ";
  else out << "disk2 " << e << ' ';
  out << M << ' ' << S << ' ' << R << ' ' << U << ' ' << V;
  return out.str();
}

std::string propose(const std::vector<Word>& xs) {
  std::vector<double> x;
  for (Word w : xs) {
    const double y = word_double(w);
    if (!std::isfinite(y)) return "defer";
    x.push_back(y);
  }
  if (x.empty()) return "defer";
  std::sort(x.begin(), x.end());
  // Equal finite values, including signed zeros, form one atom.
  std::size_t largest = 0, levels = 0;
  for (std::size_t i = 0; i < x.size();) {
    std::size_t end = i + 1;
    while (end < x.size() && x[end] == x[i]) ++end;
    largest = std::max(largest, end - i);
    ++levels;
    i = end;
  }
  if (2*largest > x.size()) return "unbounded";
  if (2*largest == x.size()) return levels == 2 ? "multiple" : "unattained";
  const auto mid = x.size()/2;
  // A positive disk cannot isolate a midpoint. Exact reflection about
  // the mean fixes location, including when it lies on a rounding cut.
  const Rat twice_center = Rat(x.front()) + Rat(x.back());
  bool reflected = true;
  for (std::size_t i = 0; i <= mid; ++i)
    if (Rat(x[i]) + Rat(x[x.size()-1-i]) != twice_center) {
      reflected = false;
      break;
    }
  Real m = (Real(x[mid]) + x[(x.size()-1)/2])/2;
  std::vector<Real> distances;
  for (double y : x) distances.push_back(abs(y - m));
  std::sort(distances.begin(), distances.end());
  Real s = distances[mid];
  if (!(s > 0) || !refine(x, m, s)) return "defer";
  double mu = static_cast<double>(m);
  if (reflected) {
    namespace exact = certified64::exact;
    exact::Sum total;
    total.add(x.front());
    total.add(x.back());
    const auto midpoint = exact::mean(total, exact::integer(2));
    if (!midpoint.coefficients) return "defer";
    mu = (*midpoint.coefficients)[0];
    m = (Real(x.front()) + x.back())/2;
  }
  auto record = certificate(x, m, s, reflected, mu, 0);
  if (record != "defer") return record;
  // Normalize the grid around the larger fitted coordinate. The moment
  // test uses the original inputs divided exactly by the same power of two.
  int exponent;
  frexp(std::max(abs(m), s), &exponent);
  const int e = std::clamp(exponent-1, -1074, 1023);
  return e == 0 ? "defer" : certificate(x, m, s, reflected, mu, e);
}
}  // namespace cauchy_disk

std::string cauchy_payload(const std::vector<Word>& xs) {
  return cauchy_disk::propose(xs);
}
