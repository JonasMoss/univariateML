# Conditional binary64 fits

This Python/Arb research pilot checks the rounding of the real maximum
likelihood estimate with specific parameters fixed. It adds 16 configurations
to [the verifier](README.md). It makes no claim about the unrestricted models,
the package implementation or a machine-checked proof. An unresolved comparison
at the precision limit returns `inconclusive`.

From this directory with the rounding dependencies available, try

```python
from transformed import verify
verify([1., 2., 4.], "trgamma", held={"shape2": 2.})
verify([1.], "gompertz", held={"a": 2.})  # unattained
```

All samples are finite and nonempty. Held parameters are positive finite
binary64 values except for the two locations. A certified rounded value can
lie outside the open parameter domain. Check `candidate_in_domain` separately.

## Fixed locations

Let D be the exact sum of absolute deviations from the held location.

* For `laplace` hold real binary64 `mu`. The scale score has sign
  D − nσ, so the unique estimate of `sigma` is D/n for D > 0.
  At D = 0 the likelihood is unbounded as σ decreases to zero.
* For `dlaplace` hold integer `location`. Observations are signed integers too.
  For 0 < p < 1 the score for `scale` has sign D(1 − p²) − 2np,
  strictly decreasing with a unique zero if D > 0. At D = 0 the supremum
  is unattained as p decreases to zero. At a rational cut r/q compare
  D(q − r)(q + r) with 2nrq using integers.

## Fixed powers

The [native pilot](native/trgamma64.md) verifies the free first shape with
power and scale fixed in either family.
The [free-scale pilot](native/powergamma64.md) covers the remaining four fixed-power cases.

For `trgamma` set p to the held `shape2`. For `invtrgamma` negate it.
The positive observations raised to p have a gamma model with shape
k = `shape1` and gamma scale c^p for public scale c = `scale`.
The Jacobian is independent of k and c. Write B(c) = mean(x^p)/c^p.

* With k also held, solve B(c) = k. Compare directly with rational
  powers for integer |p| ≤ 16 to resolve exact ties.
* With c also held, solve ψ(k) = p mean(log(x/c)). The digamma function
  increases from negative to positive infinity.
* With both free, the [gamma profile](transformed.md) gives
  F(k) = log(k) − ψ(k) = G, where G = log(mean(x^p)) − mean(p log x).
  Strict Jensen gives G > 0 for nonconstant data and F decreases from
  infinity to zero. Constant data give an unbounded likelihood in this
  joint fit. Both singly free fits still have unique maxima.

Normalize by A = max(x) for p > 0 or min(x) for p < 0. With t = p log(x/A),
L = log(mean(exp(t))), compute G = L − mean(t) and log B(c) = L + p log(A/c).
This keeps all normalized exponents nonpositive. Use log1p and expm1 near
zero. For a trial scale c the sign of the fitted scale minus c is
−sign(p) sign(F(B(c)) − G). Bound the shape first using
1/(2k) < F(k) < 1/k to avoid exponentiating huge log moments. The lower
bound follows from Binet's formula and the upper from
ψ(k+1) > ∫[k,k+1] ψ(t) dt = log(k) and the digamma recurrence.

## Reciprocal means

For each row the log likelihood in the free parameter r is
n log r − r sum(y) plus a constant. The unique fit is 1/mean(y) for
positive sum(y). Observations are positive except as specified below.

| Family | Held | Free | y |
| --- | --- | --- | --- |
| lomax | lambda | kappa | log(1 + lambda x) |
| kumar | a | b | −log(1 − x^a), 0 < x < 1 |
| burr | shape2, scale | shape1 | log(1 + (x/scale)^shape2) |
| invburr | shape2, scale | shape1 | log(1 + (scale/x)^shape2) |
| gompertz | b | a | expm1(bx)/b, x ≥ 0 |

The [conditional Gompertz pilot](native/gompertzheld64.md) checks both holds
and distinguishes their all-zero outcomes.

For Gompertz all zeros give an unbounded likelihood with b held.
Multiply both sides of the rate comparison by exp(−b max(x)) to
avoid explosive exponentials. In the first four rows the positive sum
is a logarithm of an algebraic number since binary64 powers are rational.
By Hermite–Lindemann it is transcendental, so an exact dyadic halfway
case is impossible in those rows.

The [held Lomax pilot](native/lomax64.md) checks either hold in C++ and Lean.
The [Burr pilot](native/burrrate64.md) checks both Burr rows above.

## Holding the other coefficient

* **Lomax** with fixed kappa. The score multiplied by lambda is
  (1 + kappa) sum(1/(1 + lambda x)) − n kappa. It decreases from n to
  −n kappa. Resolve interval overlap with exact rational arithmetic.
* **Kumaraswamy** with fixed b. For t = −a log x the score multiplied by
  a is sum(1 − t + (b − 1) f(t)), with f(t) = t/expm1(t).
  Since −1 < f′(t) < 0 for t > 0 (use exp(t) > 1 + t and
  exp(−t) > 1 − t), this decreases from nb to negative infinity.
* **Gompertz** with fixed a. All zeros make every b > 0 a maximizer.
  Otherwise the score sum(x) − a sum(∫[0,x] u exp(bu) du) strictly
  decreases to negative infinity. Compute its initial value
  S₀ = sum(x) − a sum(x²)/2 exactly. If S₀ ≤ 0 the supremum is
  unattained at the exponential limit b ↓ 0. Otherwise there is one root.
  Subtract the correction from S₀ using the series for
  ∫[0,1] u (exp(bxu) − 1) du near zero. For t = b max(x) above
  4096 + bit_length(number of positive observations m), the score
  is negative. After multiplication by b² the positive term is below
  m 2^3072 for binary64 rounding cuts, while a(t − 1) exp(t) alone
  exceeds it since a ≥ 2^−1074 and e > 2^(4/3).

## Reproduction

```sh
python3 -m unittest check_absolute_distance check_exponential_rates check_power_gamma
python3 check_conditional.py
```

The second check compares 128 ordinary fits with 240-bit mpmath calculations,
reverses the samples, excludes 288 adjacent wrong proposals and replays
[24 records](conditional.jsonl). All ordinary fits certified at 96 bits.
The reference calculations are numerical cross-checks.

For h = 2^−1074, holding shape2 = 2 and shape1 = 3/2 in trgamma on
(h,h,h,h,h,2h,3h,3h) gives scale 3h/2 exactly. The same tie occurs for
invtrgamma on (h,2h) with shape1 = 45/32. Both round to 2h by ties-to-even.
For Gompertz with a = 2, adding h to the sample (1) as a second observation
changes an unattained supremum into a unique positive fit rounding to h.
