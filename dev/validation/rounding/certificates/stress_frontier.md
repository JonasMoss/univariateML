# Unequal shapes, even samples and imbalanced counts

Run the [campaign](stress_frontier.py) after the [normal build](README.md#reproduce)
with mpmath available and the Lean modules built. From this directory use

```sh
nice -n 10 python3 stress_frontier.py --jobs 4 /tmp/u-produce
```

The script pins the seven request digests, requires canonical U1
round-trips and checks the proposed words against numerical solutions
at 100 and 180 decimal digits. Lean replay checks each proposal against
the original request. The optional `--producer-only` skips replay.

| Cohort | Finite pairs | Power overflow | Scale overflow | Scale to +0 |
|---|---:|---:|---:|---:|
| [Unequal shapes](stress_unequal.py) | 8 | 0 | 4 | 4 |
| [Even samples](stress_even.py) | 18 | 0 | 0 | 0 |
| [Imbalanced counts](stress_imbalance.py) | 6 | 2 | 0 | 0 |
| [Exact quantile splits](stress_split.py) | 8 | 0 | 0 | 0 |
| [Repeated middle observations](stress_repeated.py) | 8 | 0 | 0 | 0 |
| [Two enormous shapes](stress_huge.py) | 0 | 0 | 4 | 4 |
| [Unequal edges and large holds](stress_limits.py) | 32 | 0 | 14 | 14 |
| Total | 80 | 2 | 22 | 22 |

Lean accepted all 126 proposals. It rejected two displaced location
intervals, a missing log shift, a reversed scale limit and an adjacent
scale word.
Both numerical controls agreed on every
reported word and boundary.

A scale boundary also certifies the finite power. A power overflow
makes no scale claim. The [previous 252 requests](stress_extreme.md)
and the first 66 cases here gave byte-identical output with the revised producer.

## Both shapes vary

GB2 and F-Pareto use excesses 1, 2 and 8 in both orientations of
four pairs of holds. The comparable tiny shapes are 2⁻⁵⁰⁰ and
1.5 times that value. Their limiting location is an interior order
statistic. Select the empirical A/(A+B) quantile and weight deviations
below and above it by B and A respectively.

The second pair combines 2⁻¹⁰⁰⁰ with the largest binary64 value.
Here 2048 bits of exponential decay can leave only 24 bits relative
to the smaller shape. The verifier tightens its response enclosure at
2304 log 2 when possible, keeping the original cutoff for shorter tails.

The final pairs combine 2¹⁶ with 2⁵⁰⁰ and 2³² with the largest
binary64 value. Use the square root of the smaller shape as the
response and slope normalization. A relative power radius of 10⁻¹⁸
allows for the location uncertainty in the spread score. The proposed
interval must still fit inside a single rounding cell. The new unequal
tail fallback caps the smaller shape at 2³².

## Even samples

Use the four excesses 4, 1, 8, 2 or replace 8 by 16 to break reflection.
Both families use equal shapes 2⁻⁵, 2⁻⁸, 2⁻³² and 2⁻¹⁰⁰⁰, with
2⁻¹⁰⁰ also tested on the skew design. The two central log excesses
are distinct. When saturation cancels all constant terms, the ordinary
location score may be too small to separate from zero even with
thousands of significant digits.

The numerical control divides the corrections by the common exponential
at the middle half-gap. The [Lean test](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#small-unequal-shapes-and-the-median-gap)
bounds their ratios using rational arithmetic. It also permits reflected
pairs. As a negative control, the script moves one local interval in
the skew GB2 case at 2⁻³² by twice its width, keeping the saturated
witnesses and output words unchanged.

## Extreme counts

The U1 limit of 64 observations permits a maximum multiplicity of
62 with three distinct values. Put both singletons inside the input
order and vary the repeated level, with ordinary and adjacent words.
The eight cases span all five families with shapes from the smallest
positive subnormal to 2⁵⁰⁰. The existing profile, balanced and overflow
checks suffice. Each occurrence contributes separately.

## Exact splits and ties

Use GB2 and F-Pareto, with the latter shifted by −0.5. For the
three excesses 8, 1, 2, the two shapes are in the ratio 1 to 2 or
2 to 1. The smaller is 2⁻³² or 2⁻⁵⁰⁰. This puts the quantile exactly
in a gap after one or two observations. The normalized spread uses
the lower shape as the weight below the split and the upper shape above.

The repeated samples use equal shapes at the same two magnitudes.
Sorted excesses are 1, 2, 2, 2, 4, 16 or 1, 2, 2, 4, 4, 16.
The first has a tied median and an interior pivot response. The
second requires a gap certificate that counts both repeated endpoints.
The [ratio bound](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#small-unequal-shapes-and-the-median-gap)
handles both orientations of the exact split and the repeated gap.

## Two enormous shapes

On excesses 1, 2, 4 the smaller shape is 2⁵⁰⁰ and the larger is
2⁵⁰¹ or 2¹⁰⁰⁰. Test both orientations in both families.
The [producer](asymmetric_huge.hpp) shifts the location by the
response zero divided by the power. The checker restores the original
log scale and proves overflow or rounding to zero. All eight power
words are positive and finite. The negative controls replace the
log shift with zero or swap the claimed boundary in the first GB2 case.

## Unequal edges and large holds

The final 60 requests cross GB2 and shifted F-Pareto with four designs.
At `953c08e50` the producer proposed 16 records. In 32 cases the words
were correct but lacked witnesses. Eight fits hit the
iteration budget and four fits stopped at the argument guard.

* Eight samples have the median gap between 2 and 4. Repeat either
  edge twice and the other once. At equal shapes 2⁻³² the endpoint
  counts move the rounded scale away from the geometric midpoint.
  At 2⁻⁵⁰⁰ the scale rounds to the midpoint value. The
  [signed gap comparison](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#unequal-counts-at-a-gap)
  certifies both designs. One negative control shifts the local
  interval while keeping every saturation tag.
* Twelve samples use a shape of 2¹⁰⁰, 2⁵⁰⁰ or 2¹⁰⁰⁰ and the very
  next binary64 value in either order. The first four scales are
  finite. The other eight reach opposite boundaries on reversal.
  The previous checker already covered all twelve.
* Twenty samples use holds $2^e$ and $2^{e+1}$ in both orientations
  at exponents 33, 64, 128, 200 and 299. The restored scale overflows
  or rounds to zero. The [shifted Newton refinement](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#refinement-for-intermediate-shapes)
  produces a rectangle when the quadratic starting point is insufficient.
* Twenty more use $2^e$ and $2^e(1+2^{-r})$ with $(e,r)$ equal to
  (48,16), (64,24), (80,32), (100,40) or (120,52). All scales are finite.
  The `asymshift` record verifies both words. The negative control
  increments the scale word by one.

The last three designs use excesses 1, 2, 4. The shifted fallback
tries unequal shapes with smaller hold above 2³². The signed gap
test has a limited comparison window. These are finite regression
cohorts and do not imply universal coverage.
