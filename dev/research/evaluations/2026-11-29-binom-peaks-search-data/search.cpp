// Standalone binomial profile search. No package headers are used.
#include <algorithm>
#include <array>
#include <cassert>
#include <cfenv>
#include <cfloat>
#include <cmath>
#include <cstdint>
#include <cstdlib>
#include <gmpxx.h>
#include <iomanip>
#include <iostream>
#include <numeric>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

namespace {
typedef long long Integer;
typedef __int128 Wide;
typedef long double Real;

constexpr Integer offset_limit = 1LL << 34;
constexpr Real relative_allowance = 0x1p-49L;
constexpr std::size_t exact_bit_limit = 8000000;

struct Interval {
    Real center;
    Real radius;
    int sign() const {
        return (center > radius) - (center < -radius);
    }
};

template <int start = 0>
Real atanh_series(Real x) {
    const Real square = x*x;
    Real sum = 0;
    for (int j = 19; j >= start; --j)
        sum = 1.L/(2*j+1) + square*sum;
    return sum;
}

Real log_ratio(Real a, Real b) {
    if (a <= 2*b && b <= 2*a) {
        const Real x = (a-b)/(a+b);
        return 2*x*atanh_series(x);
    }
    int exponent = 0;
    const Real f = 2*std::frexp(a/b, &exponent);
    const Real x = (f-1)/(f+1);
    constexpr Real log_two = 0xb.17217f7d1cf79acp-4L;
    return (exponent-1)*log_two + 2*x*atanh_series(x);
}

// 1 - x log(1+1/x). The second branch avoids cancellation as x grows.
Real entropy_loss(Integer x_num, Integer n) {
    const Real x = Real(x_num)/n;
    if (x_num < n)
        return 1 - x*log_ratio(x_num+n, x_num);
    const Real r = Real(n)/(2*Real(x_num)+n);
    return r*(1-2*x*r*r*atanh_series<1>(r));
}

struct Sample {
    Integer n = 0;
    Integer m;
    Integer d1 = 0;
    Integer d2 = 0;
    std::vector<std::pair<Integer,Integer>> counts; // deficit, multiplicity

    explicit Sample(Integer maximum) : m(maximum) {}

    void add(Integer y, Integer c) {
        counts.emplace_back(y,c);
        n += c;
        d1 += c*y;
        d2 += c*y*y;
    }

    Integer gap() const {
        return n*n*m - n*(d1+d2) + d1*d1;
    }

    // Descartes variation bound after two Laplace transforms.
    int zeros_bound() const {
        if (n*m-d1 < n || m == 1)
            return 1;
        if (d1 < n) {
            Integer top = counts.front().second;
            return 2*d1 > 2*n-top ? 2 : 0;
        }
        const Integer j = d1/n;
        const Integer r = d1%n;
        Integer left = 0;
        Integer right = 0;
        for (auto [y,c] : counts) {
            if (y < j)
                left += (j-y)*c;
            if (y > j)
                right += c;
        }
        const auto square = [](Integer x) -> Wide { return Wide(x)*x; };
        const Wide at_j = 2*Wide(left)*n - square(n-r);
        const Wide max_right = at_j + square(std::max<Integer>(0,r-right));
        if (!r || at_j >= 0 || max_right <= 0)
            return 1;
        // One further integral of the signed density is nonnegative
        // through the left ramp under this sufficient condition.
        Wide square_loss = 0;
        for (auto [y,c] : counts) {
            if (y < j)
                square_loss += c*square(d1-n*y);
        }
        return 3*square_loss >= Wide(n)*n*n ? 1 : 3;
    }

    Interval increment(Integer s, bool shifted = true) const {
        const Integer ns = n*s;
        const Real p = shifted ? entropy_loss(ns+n*m,n) : 0;
        const Real q = entropy_loss(ns+d1,n);
        Real center = p-q;
        Real magnitude = p+q;
        for (auto [y,c] : counts) {
            const Real term = Real(c)*log_ratio(ns+d1+n, ns+n*(y+1))/n;
            center += term;
            magnitude += std::abs(term);
        }
        return {center, relative_allowance*magnitude};
    }

    Interval slope(Integer s) const {
        const Real a = Real(n*s+d1)/n;
        const Real b = s+m+1;
        const Real r = Real(n*m-d1)/(2*Real(n)*a*b+Real(n*m-d1));
        const Real positive = 2*r*atanh_series(r);
        Real negative = 0;
        for (auto [y,c] : counts)
            negative += Real(c)*(m-y)/(Real(n)*b*(s+y+1));
        return {positive-negative, relative_allowance*(positive+negative)};
    }

    // Only used to conclude a decreasing slope when there are <=2 zeros.
    // The atanh series for slope() needs r <= 1/3.
    int slope_sign(Integer s) const {
        if (n*m-d1 > Wide(n*s+d1)*(s+m+1))
            return 0;
        return slope(s).sign();
    }

    Real curvature_bound(Integer a, Integer b) const {
        const Real da = Real(n*a+d1)/n;
        const Real db = Real(n*b+d1)/n;
        const Real ra = 1/(da*(da+1));
        const Real rb = 1/(db*(db+1));
        const Real ma = a+m;
        const Real mb = b+m;
        Real high = 1/(ma*(ma+1)*(ma+1));
        Real low = 1/(mb*(mb+1)*(mb+1));
        for (auto [y,c] : counts) {
            const Real x = a+y+1;
            const Real z = b+y+1;
            high += Real(c)/(n*x*x);
            low += Real(c)/(n*z*z);
        }
        Real bound = std::max(high-rb,ra-low) +
                     relative_allowance*(high+ra);
        if (a > 0) {
            const Real x = a;
            const Real noncancelling = (4*Real(d1)/n+4)/(x*x*x);
            bound = std::min(bound, noncancelling*(1+relative_allowance));
        }
        return bound;
    }

    Integer tail() const {
        const Integer r = m-1;
        Wide p2 = 0;
        Wide p3 = 0;
        for (auto [y,c] : counts) {
            const Wide x = m-y;
            p2 += c*x*(x-1)*(2*x-1)/6;
            const Wide triangular = x*(x-1)/2;
            p3 += c*triangular*triangular;
        }
        const Wide sum = n*m-d1;
        const Wide coefficient = std::max<Wide>(0,3*Wide(n)*n*p2 - sum*sum*sum);
        const Wide lead = 3*Wide(n)*gap();
        const auto negative = [&](Integer z) {
            return lead*z*(z-r) > 2*coefficient*(z-r) + 6*Wide(n)*n*p3;
        };
        Integer lo = r;
        Integer hi = m;
        while (hi < offset_limit && !negative(hi))
            hi *= 2;
        if (hi >= offset_limit)
            return -1;
        while (hi-lo > 1) {
            const Integer mid = (lo+hi)/2;
            if (negative(mid))
                hi = mid;
            else
                lo = mid;
        }
        return hi-m;
    }

    // Exact adjacent cross-products or exact peak heights, with a bit cap.
    int exact_compare(Integer a, Integer b) const {
        const Integer za = a+m;
        const Integer zb = b+m;
        const Integer fa = n*a+d1;
        const Integer fb = n*b+d1;
        const Integer aa = n*za;
        const Integer bb = n*zb;
        if ((Real(aa)+bb+fa+fb)*std::ceil(std::log2(Real(bb)+1)) +
            Real(n)*za+Real(n)*zb > exact_bit_limit)
            return 2;
        const auto power = [](Integer base, Integer exponent) {
            mpz_class result;
            mpz_ui_pow_ui(result.get_mpz_t(),base,exponent);
            return result;
        };
        const auto choose_product = [&](Integer z) {
            mpz_class product = 1;
            for (auto [y,c] : counts) {
                mpz_class binom;
                mpz_bin_uiui(binom.get_mpz_t(),z,m-y);
                mpz_pow_ui(binom.get_mpz_t(),binom.get_mpz_t(),c);
                product *= binom;
            }
            return product;
        };
        const mpz_class left = power(fb,fb)*power(aa,aa)*choose_product(zb);
        const mpz_class right = power(fa,fa)*power(bb,bb)*choose_product(za);
        return (left > right)-(left < right);
    }

    int sign(Integer s) const {
        const int certified = increment(s).sign();
        return certified ? certified : exact_compare(s,s+1);
    }
};

struct Profile {
    std::vector<std::pair<Integer,int>> runs;
    std::vector<Integer> peaks;
    Integer evaluated = 0;
    Integer blocks = 0;
    Integer tail = -1;
    bool closed = true;

    void add(Integer a, int sign) {
        if (sign == 2) {
            closed = false;
            return;
        }
        if (runs.empty() || sign != runs.back().second) {
            if (sign < 0 && (runs.empty() || runs.back().second > 0))
                peaks.push_back(a);
            runs.emplace_back(a,sign);
        }
    }

    void cover(const Sample& sample, Integer a, Integer b) {
        if (!closed || blocks >= 500000) {
            closed = false;
            return;
        }
        ++blocks;
        const Interval left = sample.increment(a);
        if (a == b) {
            ++evaluated;
            add(a,left.sign() ? left.sign() : sample.exact_compare(a,a+1));
            return;
        }
        const Interval right = sample.increment(b);
        evaluated += 2;
        if (left.sign() && left.sign() == right.sign()) {
            const Real width = b-a;
            const Real error = sample.curvature_bound(a,b)*width*width/8;
            if (std::min(std::abs(left.center)-left.radius,
                         std::abs(right.center)-right.radius) >
                         error*(1+4*relative_allowance)) {
                add(a,left.sign());
                return;
            }
        }
        const Integer mid = (a+b)/2;
        cover(sample,a,mid);
        cover(sample,mid+1,b);
    }

    void cover_all(const Sample& sample, int zeros) {
        add(0,sample.sign(0));
        ++evaluated;
        if (!closed)
            return;
        if (zeros <= 2 && runs.front().second < 0 && sample.slope_sign(0) < 0)
            return;
        tail = sample.tail();
        if (tail < 0) {
            closed = false;
            return;
        }
        Integer first = 1;
        for (Integer end = 1; first < tail; end *= 2) {
            const Integer last = std::min(tail-1,end);
            cover(sample,first,last);
            if (!closed)
                return;
            if (zeros <= 2 && runs.back().second < 0 &&
                (runs.size() >= 2 || sample.slope_sign(last) < 0))
                return;
            first = last+1;
        }
        add(tail,-1);
    }
};

int peak_order(const Sample& sample, Integer peak) {
    // Small peak offsets give a cheap signed sum. Exact cross-multiplication
    // settles overlaps and covers larger distances below its bit limit.
    if (peak <= 20000) {
        Real sum = 0;
        Real abs_sum = 0;
        Real error = 0;
        for (Integer s = 0; s < peak; ++s) {
            const Interval term = sample.increment(s);
            sum += term.center;
            abs_sum += std::abs(term.center);
            error += term.radius;
        }
        if (std::abs(sum) > error*(1+relative_allowance*peak) +
                            (relative_allowance+peak*0x1p-62L)*abs_sum)
            return (sum > 0) - (sum < 0);
    }
    return sample.exact_compare(0,peak);
}

void print_sample(const Sample& s) {
    bool first = true;
    for (auto [y,c] : s.counts) {
        std::cout << (first ? "" : ",") << s.m-y << ':' << c;
        first = false;
    }
}

struct Totals {
    Integer underdispersed = 0;
    std::array<Integer,4> variations{};
    Integer inspected = 0;
    Integer unresolved = 0;
    Integer ties = 0;
    Integer bimodal = 0;
    Integer evaluations = 0;
};

void inspect(const Sample& sample, Totals& totals, Profile& profile) {
    ++totals.inspected;
    const int zeros = sample.zeros_bound();
    profile.cover_all(sample,zeros);
    totals.evaluations += profile.evaluated;
    if (!profile.closed) {
        ++totals.unresolved;
        std::cout << "open\t";
        print_sample(sample);
        std::cout << '\n';
        return;
    }
    for (auto [offset,sign] : profile.runs) {
        if (sign == 0) {
            ++totals.ties;
            std::cout << "increment_tie\t" << sample.m+offset << '\t';
            print_sample(sample);
            std::cout << '\n';
        }
    }
    if (profile.peaks.size() >= 2) {
        ++totals.bimodal;
        const Integer first = profile.peaks[0];
        const Integer second = profile.peaks[1];
        const int order = first == 0 ? peak_order(sample,second)
                                     : sample.exact_compare(first,second);
        totals.unresolved += order == 2;
        std::cout << "bimodal\t" << sample.n << '\t' << sample.m << '\t';
        print_sample(sample);
        std::cout << '\t' << sample.m+first << '\t' << sample.m+second
                  << '\t' << order << '\n';
    }
}

void summary(const Totals& totals, Integer n, Integer m) {
    std::cout << "summary\t" << n << '\t' << m << '\t'
              << totals.underdispersed;
    for (Integer count : totals.variations)
        std::cout << '\t' << count;
    std::cout << '\t' << totals.inspected << '\t' << totals.evaluations
              << '\t' << totals.ties << '\t' << totals.unresolved
              << '\t' << totals.bimodal << '\n';
}

void two_values(Integer n, Integer max_m) {
    Totals totals;
    for (Integer d = 1; d <= max_m; ++d) {
        for (Integer k = 1; k < n; ++k) {
            Sample sample(d);
            sample.add(0,n-k);
            sample.add(d,k);
            // g strictly increases with m at fixed deficits.
            const Integer first = std::max(d,d-sample.gap()/(n*n) +
                                               (sample.gap() <= 0));
            if (first > max_m)
                continue;
            totals.underdispersed += max_m-first+1;
            sample.m = std::max(first, (sample.d1+n-1)/n+1);
            if (sample.m > max_m || sample.zeros_bound() < 2)
                continue;
            totals.variations[2] += max_m-sample.m+1;
            const Integer lower = sample.m;
            sample.m = max_m;
            const int final_sign = sample.sign(0);
            if (final_sign == 0 || final_sign == 1)
                continue;
            Integer lo = lower-1;
            Integer hi = max_m;
            bool ambiguous = false;
            while (hi-lo > 1) {
                sample.m = (hi+lo)/2;
                const int sign = sample.sign(0);
                if (sign == 2) {
                    ambiguous = true;
                    break;
                }
                (sign < 0 ? hi : lo) = sample.m;
            }
            for (sample.m = ambiguous ? lower : hi; sample.m <= max_m; ++sample.m) {
                Profile profile;
                inspect(sample,totals,profile);
                // At fixed deficits every difference decreases with m.
                const bool nowhere_increasing = profile.closed &&
                    std::none_of(profile.runs.begin(),profile.runs.end(),
                                 [](const auto& run){ return run.second > 0; });
                if (nowhere_increasing)
                    break;
            }
        }
    }
    summary(totals,n,max_m);
}

struct Continuous {
    const Sample& sample;
    Real delta;
    Real mean;
    std::vector<Real> weights;
    Integer evaluations = 0;
    Integer boxes = 0;

    explicit Continuous(const Sample& input)
        : sample(input), delta(Real(sample.d1)/sample.n),
          mean(Real(sample.n*sample.m-sample.d1)/sample.n),
          weights(static_cast<std::size_t>(sample.m+1)) {
        for (auto [y,c] : sample.counts)
            for (Integer j = y+1; j <= sample.m; ++j)
                weights[j] += Real(c)/sample.n;
    }

    Interval score(Real s) {
        ++evaluations;
        const Real u = s+delta;
        const Real v = s+sample.m;
        Real negative;
        if (v <= 2*u) {
            const Real r = mean/(u+v);
            negative = 2*r*atanh_series(r);
        } else {
            negative = log_ratio(v,u);
        }
        Real positive = 0;
        for (Integer j = 1; j <= sample.m; ++j)
            positive += weights[j]/(s+j);
        return {positive-negative,relative_allowance*(positive+negative)};
    }

    Interval slope(Real s) const {
        const Real positive = mean/((s+delta)*(s+sample.m));
        Real negative = 0;
        for (Integer j = 1; j <= sample.m; ++j) {
            const Real t = s+j;
            negative += weights[j]/(t*t);
        }
        return {positive-negative,relative_allowance*(positive+negative)};
    }

    Real curvature_lower_error(Real left, Real right) const {
        // A bound on how far the score can bend above its secant.
        const Real u = left+delta;
        const Real v = right+sample.m;
        Real positive = 1/(v*v);
        for (Integer j = 1; j <= sample.m; ++j) {
            const Real t = right+j;
            positive += 2*weights[j]/(t*t*t);
        }
        const Real negative = 1/(u*u);
        return std::max<Real>(0,negative-positive+
                                relative_allowance*(negative+positive));
    }

    // Returns a strictly positive score point, 0 for a negative box, or -1
    // when the subdivision budget is exhausted.
    Real seek(Real a, Real b, Interval fa, Interval fb, int depth) {
        if (fa.sign() > 0)
            return a;
        if (fb.sign() > 0)
            return b;
        if (++boxes > 12000 || depth > 45)
            return -1;
        if (fa.sign() < 0 && fb.sign() < 0) {
            const Real width = b-a;
            const Real error = curvature_lower_error(a,b)*width*width/8;
            if (std::min(-fa.center-fa.radius,-fb.center-fb.radius) >
                error*(1+4*relative_allowance))
                return 0;
        }
        const Real mid = (a+b)/2;
        const Interval fm = score(mid);
        if (fm.sign() > 0)
            return mid;
        const Real left = seek(a,mid,fa,fm,depth+1);
        return left != 0 ? left : seek(mid,b,fm,fb,depth+1);
    }

    Real positive_after_endpoint(Interval initial) {
        if (initial.sign() != -1)
            return initial.sign() > 0 ? 0 : -1;
        if (slope(0).sign() < 0)
            return 0;
        const Integer tail = sample.tail();
        if (tail < 0)
            return -1;
        Real left = 0;
        Interval fl = initial;
        for (Integer right = 1; left < tail; right *= 2) {
            const Real r = std::min(right,tail);
            const Interval fr = score(r);
            const Real hit = seek(left,r,fl,fr,0);
            if (hit != 0)
                return hit;
            if (fr.sign() < 0 && slope(r).sign() < 0)
                return 0;
            left = r;
            fl = fr;
        }
        return 0;
    }

    // Profile per observation relative to the endpoint at a point on the
    // certified maximum bracket. A local derivative bound covers the box.
    Interval height(Real lower, Real upper) const {
        const Real s = (lower+upper)/2;
        const Real a = (s+delta)*log_ratio(s+delta,delta);
        const Real b = (s+sample.m)*log_ratio(s+sample.m,sample.m);
        const Real c = s*log_ratio(delta,sample.m);
        Real value = a-b+c;
        Real magnitude = std::abs(a)+std::abs(b)+std::abs(c);
        Real derivative = mean/((lower+delta)*(lower+sample.m));
        for (Integer j = 1; j <= sample.m; ++j) {
            const Real term = weights[j]*log_ratio(s+j,j);
            value += term;
            magnitude += term;
            const Real t = lower+j;
            derivative += weights[j]/(t*t);
        }
        const Real width = upper-lower;
        // Since f(root)=0, |f| <= width * sup |f'| on this bracket.
        const Real radius = relative_allowance*(magnitude+sample.m+s) +
                            (1+relative_allowance)*derivative*width*width;
        return {value,radius};
    }

    void maximum_bracket(Real positive, Real& left, Real& right) {
        left = positive;
        right = positive+1;
        while (right < offset_limit && score(right).sign() >= 0)
            right = 2*right;
        if (right >= offset_limit) {
            right = -1;
            return;
        }
        for (int i = 0; i < 42; ++i) {
            const Real mid = (left+right)/2;
            const int sign = score(mid).sign();
            if (!sign)
                return;
            (sign > 0 ? left : right) = mid;
        }
    }
};

void continuous_map(Integer n, Integer max_m) {
    Totals totals;
    for (Integer d = 2; d < n && d <= max_m; ++d) {
        for (Integer k = 1; k*d < n; ++k) {
            Sample sample(d);
            sample.add(0,n-k);
            sample.add(d,k);
            if (sample.zeros_bound() != 2)
                continue;
            const Integer lo = d-sample.gap()/(n*n)+(sample.gap() <= 0);
            const Integer first = std::max(d,lo);
            if (first > max_m)
                continue;
            totals.variations[2] += max_m-first+1;
            sample.m = max_m;
            if (Continuous(sample).score(0).sign() > 0)
                continue;
            Integer lower = first-1;
            Integer upper = max_m;
            while (upper-lower > 1) {
                sample.m = (upper+lower)/2;
                const int sign = Continuous(sample).score(0).sign();
                if (!sign) {
                    // Fall back to individual calls if the boundary overlaps.
                    upper = first;
                    break;
                }
                (sign < 0 ? upper : lower) = sample.m;
            }
            for (sample.m = upper; sample.m <= max_m; ++sample.m) {
                Continuous fit(sample);
                const Interval initial = fit.score(0);
                if (initial.sign() > 0)
                    continue;
                ++totals.inspected;
                const Real pos = fit.positive_after_endpoint(initial);
                if (pos > 0) {
                    Real left = 0, right = 0;
                    fit.maximum_bracket(pos,left,right);
                    const int order = right < 0 ? 0 : fit.height(left,right).sign();
                    if (order) {
                        ++totals.bimodal;
                        std::cout << "continuous\t" << n << '\t' << sample.m << '\t';
                        print_sample(sample);
                        std::cout << std::setprecision(22) << '\t' << left
                                  << '\t' << right << '\t' << order << '\n';
                    } else {
                        ++totals.unresolved;
                        std::cout << "open_height\t";
                        print_sample(sample);
                        std::cout << '\n';
                    }
                } else if (pos < 0) {
                    ++totals.unresolved;
                    std::cout << "open_score\t";
                    print_sample(sample);
                    std::cout << '\n';
                }
                totals.evaluations += fit.evaluations;
                if (pos == 0)
                    break; // Translation strictly decreases the score.
            }
        }
    }
    summary(totals,n,max_m);
}

Integer first_underdispersed(const Sample& sample) {
    return sample.m + (sample.gap() > 0
        ? 0 : -sample.gap()/(sample.n*sample.n)+1);
}

void check_first_shift(Sample sample, Totals& totals) {
    constexpr Integer shift_limit = 1LL << 24;
    ++totals.variations[2];
    const Interval asymptotic = sample.increment(0,false);
    if (asymptotic.sign() > 0)
        return;
    const Integer first = first_underdispersed(sample);
    Integer lo = first-1;
    Integer hi = shift_limit;
    bool ambiguous = asymptotic.sign() == 0;
    if (!ambiguous) {
        // The shift term is strictly between 1/[2(m+1)] and 1/(2m).
        // This estimate only selects the first probe.
        const Real estimate = -0.5L/asymptotic.center;
        sample.m = static_cast<Integer>(std::clamp(estimate,Real(first),
                                                   Real(shift_limit-1)));
        const int sign = sample.sign(0);
        ambiguous = sign == 2;
        if (sign < 0) {
            hi = sample.m;
            if (hi > first) {
                --sample.m;
                const int prior = sample.sign(0);
                ambiguous = prior == 2;
                if (prior >= 0)
                    lo = sample.m;
            }
        } else {
            lo = sample.m;
            ++sample.m;
            const int next = sample.sign(0);
            ambiguous = ambiguous || next == 2;
            if (next < 0)
                hi = sample.m;
            else
                lo = sample.m;
        }
        if (!ambiguous && hi == shift_limit) {
            sample.m = hi;
            ambiguous = sample.sign(0) != -1;
        }
    }
    while (!ambiguous && hi-lo > 1) {
        sample.m = (hi+lo)/2;
        const int sign = sample.sign(0);
        if (sign == 2)
            ambiguous = true;
        else
            (sign < 0 ? hi : lo) = sample.m;
    }
    if (ambiguous) {
        ++totals.unresolved;
        std::cout << "open_shift\t";
        print_sample(sample);
        std::cout << '\n';
        return;
    }
    sample.m = hi;
    Profile profile;
    inspect(sample,totals,profile);
    if (profile.closed && profile.peaks.size() < 2 &&
        std::any_of(profile.runs.begin(),profile.runs.end(),
                    [](const auto& run){ return run.second > 0; })) {
        ++totals.unresolved;
        std::cout << "open_shift_plateau\t";
        print_sample(sample);
        std::cout << '\n';
    }
}

void two_minimum(Integer n) {
    Totals totals;
    for (Integer d = 1; d < n; ++d) {
        for (Integer k = 1; k*d < n; ++k) {
            Sample sample(d);
            sample.add(0,n-k);
            sample.add(d,k);
            if (sample.zeros_bound() == 2)
                check_first_shift(sample,totals);
        }
    }
    summary(totals,n,0);
}

void continuous_first_shift(Sample sample, Totals& totals) {
    constexpr Integer limit = 5000;
    constexpr Real gamma = 0.5772156649015328606065120900824L;
    ++totals.variations[2];
    Real expectation = 0;
    for (auto [y,c] : sample.counts) {
        Real harmonic = 0;
        for (Integer j = 1; j <= y; ++j)
            harmonic += 1.L/j;
        expectation += harmonic*c/sample.n;
    }
    const Real log_delta = log_ratio(sample.d1,sample.n);
    const Interval asymptotic{gamma+log_delta-expectation,
                              relative_allowance*(gamma-log_delta+expectation)};
    if (asymptotic.sign() > 0)
        return;
    const auto unresolved = [&]() {
        ++totals.unresolved;
        std::cout << "open_continuous_shift\t";
        print_sample(sample);
        std::cout << '\n';
    };
    if (!asymptotic.sign()) {
        unresolved();
        return;
    }
    Integer lo = first_underdispersed(sample)-1;
    Integer hi = limit;
    sample.m = hi;
    if (Continuous(sample).score(0).sign() != -1) {
        unresolved();
        return;
    }
    while (hi-lo > 1) {
        sample.m = (hi+lo)/2;
        const int sign = Continuous(sample).score(0).sign();
        if (!sign) {
            unresolved();
            return;
        }
        (sign < 0 ? hi : lo) = sample.m;
    }
    sample.m = hi;
    Continuous fit(sample);
    const Real pos = fit.positive_after_endpoint(fit.score(0));
    ++totals.inspected;
    if (pos < 0) {
        unresolved();
    } else if (pos > 0) {
        Real lower = 0, upper = 0;
        fit.maximum_bracket(pos,lower,upper);
        const int order = upper < 0 ? 0 : fit.height(lower,upper).sign();
        if (order) {
            ++totals.bimodal;
            std::cout << "continuous\t" << sample.n << '\t' << sample.m << '\t';
            print_sample(sample);
            std::cout << std::setprecision(22) << '\t' << lower << '\t'
                      << upper << '\t' << order << '\n';
        } else {
            unresolved();
        }
    }
    totals.evaluations += fit.evaluations;
}

struct DeficitPartitions {
    Integer n;
    int max_distinct;
    bool continuous;
    Totals totals;
    std::vector<std::pair<Integer,Integer>> parts;

    void visit(Integer remaining, Integer lowest, Integer used) {
        if (remaining == 0) {
            if (parts.back().first < 2)
                return;
            Sample sample(parts.back().first);
            sample.add(0,n-used);
            for (auto [y,c] : parts)
                sample.add(y,c);
            ++totals.underdispersed; // shapes, each underdispersed eventually
            if (sample.zeros_bound() == 2) {
                if (continuous)
                    continuous_first_shift(sample,totals);
                else
                    check_first_shift(sample,totals);
            }
            return;
        }
        if (static_cast<int>(parts.size()) == max_distinct)
            return;
        for (Integer y = lowest; y <= remaining; ++y) {
            const Integer max_count = std::min(n-1-used,remaining/y);
            for (Integer count = 1; count <= max_count; ++count) {
                const Integer next = remaining-count*y;
                if (next > 0 && (next <= y || used+count == n-1))
                    continue;
                parts.emplace_back(y,count);
                visit(next,y+1,used+count);
                parts.pop_back();
            }
        }
    }

    void run() {
        for (Integer total = n/2+1; total < n; ++total)
            visit(total,1,0);
        summary(totals,n,max_distinct);
    }
};

void remaining_shape(Integer n, Integer last_m) {
    std::vector<std::pair<Integer,Integer>> counts;
    Integer y = 0;
    Integer count = 0;
    while (std::cin >> y >> count)
        counts.emplace_back(y,count);
    if (counts.empty() || !std::is_sorted(counts.begin(),counts.end()) ||
        counts.front().first != 0)
        std::abort();
    Sample sample(counts.back().first);
    for (auto [deficit,frequency] : counts)
        sample.add(deficit,frequency);
    if (sample.n != n)
        std::abort();
    Totals totals;
    bool closed = false;
    for (sample.m = first_underdispersed(sample); sample.m <= last_m; ++sample.m) {
        ++totals.underdispersed;
        Profile profile;
        inspect(sample,totals,profile);
        if (!profile.closed || profile.peaks.size() >= 2)
            break;
        if (std::none_of(profile.runs.begin(),profile.runs.end(),
                         [](const auto& run) { return run.second > 0; })) {
            closed = true;  // Every later translation decreases every increment.
            std::cout << "shift_tail\t" << sample.m << '\n';
            break;
        }
    }
    if (!closed && !totals.bimodal) {
        ++totals.unresolved;
        std::cout << "open_larger_deficit\t";
        print_sample(sample);
        std::cout << '\n';
    }
    summary(totals,n,last_m);
}

struct Enumeration {
    Integer n;
    Integer m;
    Integer d = 0;
    std::vector<Integer> ys;
    Totals totals;

    void visit(Integer remaining, Integer sum, Integer squares) {
        if (remaining == 0) {
            const Integer gap = n*n*m - n*(sum+squares) + sum*sum;
            if (gap <= 0)
                return;
            ++totals.underdispersed;
            ys.push_back(d);
            Sample sample(m);
            for (std::size_t i = 0; i < ys.size();) {
                const auto last = std::upper_bound(ys.begin()+i,ys.end(),ys[i]);
                const auto j = last-ys.begin();
                sample.add(ys[i],j-i);
                i = j;
            }
            ys.pop_back();
            const int zeros = sample.zeros_bound();
            ++totals.variations[zeros];
            if (zeros >= 2) {
                const int initial = sample.sign(0);
                if (zeros == 2 && (initial == 0 || initial == 1))
                    return;
                Profile profile;
                inspect(sample,totals,profile);
            }
            return;
        }
        const Integer k = n-remaining;
        const Integer denominator = 2*k;
        const Integer numerator = std::clamp(2*sum-n,denominator*ys.back(),
                                              denominator*d);
        // Relax all remaining deficits to their common real-valued optimum.
        const Wide sd = Wide(sum)*denominator+Wide(remaining)*numerator;
        const Wide qd = Wide(squares)*denominator*denominator +
                         Wide(remaining)*numerator*numerator;
        if (Wide(n)*n*m*denominator*denominator -
            Wide(n)*(sd*denominator+qd) + sd*sd <= 0)
            return;
        const Integer start = ys.back();
        for (Integer y = start; y <= d; ++y) {
            ys.push_back(y);
            visit(remaining-1,sum+y,squares+y*y);
            ys.pop_back();
        }
    }

    void run() {
        // Reserve the fixed final deficit in the moments, add it to ys
        // immediately before the leaf is processed.
        for (d = 1; d <= m; ++d) {
            ys.assign(1,0);
            visit(n-2,d,d*d);
        }
        summary(totals,n,m);
    }

};
}

int main(int argc, char** argv) {
    static_assert(FLT_RADIX == 2 && LDBL_MANT_DIG >= 64);
    if (argc != 4 || std::fegetround() != FE_TONEAREST)
        return 2;
    const std::string command = argv[1];
    const Integer n = std::stoll(argv[2]);
    const Integer m = std::stoll(argv[3]);
    if (n < 2 || n > 2000 || m < 1 || m > 5000)
        return 2;
    if (command == "map")
        two_values(n,m);
    else if (command == "continuous-map" && m <= 250)
        continuous_map(n,m);
    else if (command == "two-minimum")
        two_minimum(n);
    else if (command == "deficits")
        DeficitPartitions{n,static_cast<int>(m),false,{}, {}}.run();
    else if (command == "continuous-deficits" && n <= 24)
        DeficitPartitions{n,static_cast<int>(m),true,{}, {}}.run();
    else if (command == "remaining-shape")
        remaining_shape(n,m);
    else if (command == "exhaustive")
        Enumeration{n,m,0,{}, {}}.run();
    else
        return 2;
}
