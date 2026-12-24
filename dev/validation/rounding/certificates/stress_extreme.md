# Extreme held shapes on general samples

The [generator](stress_extreme.py) crosses the seven held-shape settings
of the [pair campaign](stress_shapes.md) with 12 shape magnitudes and
three designs. GB2 and F-Pareto vary both shapes together in one sweep
and only the upper shape with the lower fixed at one in the other. Burr and Pareto IV vary
the upper shape and inverse Burr the lower one.

Use powers of two with exponents −1074, −1000, −32, −8, −5, −4, 8,
32, 64, 80 and 500, then the largest finite binary64 value. With
$u=2^{-52}$, the designs before shifting are

* Ordinary — 1, 2, 4.
* Close — 1, 1 + u, 1, 1 + 4u, 1 + 2u.
* Wide — 2⁻⁵⁰⁰, 1, 1, 2⁵⁰⁰, 2⁴⁰⁰.

For the shifted families add a minimum equal to minus half the smallest
design value. Use the actual binary64 data and holds in both calculations.
The 252 LF-terminated requests have SHA-256
`35900e7a02d2f8522268d25bd9864fb4d8b6c47fb69098a06f2b649d30fb7818`.

## Reproduce

Follow the [build guide](README.md#reproduce) with mpmath available.
Run from this directory.

```sh
nice -n 10 python3 stress_extreme.py --jobs 3 /tmp/u-produce
```

The producer's optional `--audit-asymmetric` mode writes one diagnostic
per request to stderr. For a deferral after Newton converges it includes
the two candidate words. These are unverified. Standard output remains
the U1 record, with no candidate words on a deferral. The script checks
the canonical encoding, compares proposals and available candidates
with the numerical control, then submits every record to Lean. The
`--producer-only` option skips replay.

## Numerical control

For log excesses $z_i$ choose a pivot $z_0$ at the minimum when $A<B$,
maximum when $A>B$, and median otherwise. Put $y_i=(z_i-z_0)/R$ where
$R$ is the log range. Write $m=\min(A,B)$ and $s=\min(m,\sqrt m)$.
Center the standardized argument at the zero of the response,

$$
k(z_i-c)=\log(B/A)+w_i,\qquad
w_i=d\min(1,1/s)+hy_i/s,\qquad h=ksR.
$$

Evaluate the scaled response using

$$
r_i=\frac{\exp(w_i)-1}{s(\exp(w_i)/A+1/B)}.
$$

For positive $w_i$ divide through by $\exp(w_i)$ and use
`expm1` on the negative argument. Beyond $|w_i|=2000$ substitute
the limiting response. Even the largest shape ratio in the sweep
leaves relative corrections below $10^{-540}$. Solve $\sum r_i=0$ and
$h\sum y_i r_i=n$ with mpmath. This avoids subtracting terms as
large as the held shape near the balanced quadratic limit. Recompute
at 100 and 180 decimal digits and require agreement of the output
words and the classification of the largest absolute argument.
These are numerical checks. Only accepted Lean witnesses certify
rounding or overflow.

## Results

| Design | Requests | Finite pairs | Power overflow | Scale overflow | Scale to +0 | Deferred |
|---|---:|---:|---:|---:|---:|---:|
| Ordinary | 84 | 77 | 7 | 0 | 0 | 0 |
| Close | 84 | 70 | 14 | 0 | 0 | 0 |
| Wide | 84 | 47 | 7 | 24 | 6 | 0 |
| Total | 252 | 194 | 28 | 24 | 6 | 0 |

Lean accepted all 252 records. The 138 proposals from `195bd8076`
are byte-identical. The script now requires full coverage and rejection
of five altered records. These reverse the two saturation directions,
change a binary shift, move a balanced power by one word and swap a
scale limit. A power overflow makes no claim about scale. A scale
boundary includes the rounded finite power.

The [tail producer](asymmetric_tail.hpp) recovered 98 cases. It solves
for the intercept at an observed pivot and the power multiplied by
the smaller shape and log range. Beyond absolute argument 1600 the
numerical solver substitutes a limiting response. Lean checks a
one-sided enclosure there. At moderate arguments it checks a separate
binary shift for each response. Of these records 88 give finite pairs,
eight prove scale overflow and two prove rounding to +0.

The [equal-shape producer](asymmetric_balanced.hpp) recovered ten
iteration failures and six missing witnesses. It starts with a cubic
correction to the quadratic limit, tries several rectangle sizes and
uses a 200-place power grid. Lean computes the face exponentials
directly with rational bounds, retaining tiny deviations from one.
See the [proofs](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#extreme-held-shapes)
and [wire formats](FORMAT.md#pivoted-profiles-and-large-equal-shapes).
This finite campaign does not establish that every sample admits one
of these witnesses.

## Earlier results at `195bd8076`

| Design | Requests | Finite pairs | Power overflow | Scale overflow | Scale to +0 | Deferred |
|---|---:|---:|---:|---:|---:|---:|
| Ordinary | 84 | 37 | 7 | 0 | 0 | 40 |
| Close | 84 | 32 | 14 | 0 | 0 | 38 |
| Wide | 84 | 21 | 7 | 16 | 4 | 36 |
| Total | 252 | 90 | 28 | 16 | 4 | 114 |

Lean accepted all 138 proposed records and rejected the 114 deferrals.
All 123 baseline proposals were byte-identical after the change.
The 15 additional certificates at 2⁸⁰ cover ten finite pairs, four
scale overflows and one scale rounding to +0. The power overflow
records carry no scale claim. Each scale boundary
record certifies the finite power too. For the deferrals the numerical
control found 104 positive finite pairs, eight scale overflows and two
scales rounding to +0.

## What stopped the producer?

The baseline at `0866a53cd` proposed 123 records. Its initial intercept
guard stopped 55 requests at $|\log(B/A)|>46$. Fifteen of these have
one held shape equal to 2⁸⁰ and fitted residuals below 64. On general
samples the initial normalized slope is one and the normalized data
are in [−1,1]. Allowing intercept magnitude up to 63 keeps the first
step within the existing argument limit of 64. Later steps still check
every argument. For these newly permitted shape ratios, widen the
local probes from 10⁻⁵ to 10⁻³ times the relative power half-width
divided by the power, before grid padding. This allows for the larger
relative error of small exponentials on a fixed absolute grid. Lean
still checks both signs and the rounding cells.

| Last stage on deferral | Count | Interpretation |
|---|---:|---|
| Initial intercept | 40 | The normalized starting point is outside the permitted range. |
| Newton argument | 58 | An iterate crossed the residual limit. |
| Iteration limit | 10 | The 96-step budget expired for very large equal shapes. |
| Witness | 6 | Newton gave both expected words but the producer could not enclose them. |

The numerical fits for all 98 requests in the first two rows have
at least one absolute standardized argument above 64. A different
starting value alone would leave the profile verifier's exponential
range problem. The ten iteration failures have balanced shapes 2⁵⁰⁰
or the largest finite value. The six witness failures are GB2 and
F-Pareto on close data with equal shapes 2⁶⁴ and 2⁸⁰, and wide data
with equal shapes 2⁵⁰⁰. For the last two the power itself is smaller
than one unit on the 48-place absolute grid.

These stages record the first stopping condition. They do not assert
that a later stage would succeed. In particular, a matched numerical
word on a deferral is still uncertified.
