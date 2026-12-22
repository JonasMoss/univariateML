# Unequal shapes, even samples and imbalanced counts

Run the [campaign](stress_frontier.py) after the [normal build](README.md#reproduce)
with mpmath available and the Lean modules built. From this directory use

```sh
nice -n 10 python3 stress_frontier.py --jobs 4 /tmp/u-produce
```

The script pins the three request digests, requires canonical U1
round-trips and checks the proposed words against numerical solutions
at 100 and 180 decimal digits. Lean replay checks each proposal against
the original request. The optional `--producer-only` skips replay.

| Cohort | Finite pairs | Power overflow | Scale overflow | Scale to +0 |
|---|---:|---:|---:|---:|
| [Unequal shapes](stress_unequal.py) | 8 | 0 | 4 | 4 |
| [Even samples](stress_even.py) | 18 | 0 | 0 | 0 |
| [Imbalanced counts](stress_imbalance.py) | 6 | 2 | 0 | 0 |
| Total | 32 | 2 | 4 | 4 |

Lean accepted all 42 proposals and rejected the displaced location
interval described below. Both numerical controls agreed on every
reported word and boundary.

A scale boundary also certifies the finite power. A power overflow
makes no scale claim. The [previous 252 requests](stress_extreme.md)
gave byte-identical output with the revised producer.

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

The evidence covers these finite cohorts. General samples may still
need other witnesses, especially at an exact unequal-shape quantile
split or with several equally close corrections on each side.
