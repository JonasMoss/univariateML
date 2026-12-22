# Extreme held shapes in five joint fits

The [generator](stress_shapes.py) fixes two excesses at 1/2 and 2.
F-Pareto and Pareto IV use minimum 1, the other models use 0.
In the [asymmetric logistic parameterization](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md),
vary one held shape while keeping the other at 1.
Inverse Burr varies B, the others vary A. GB2 and F-Pareto also
get a second sweep with A and B equal.

Each sweep uses powers of two with exponents −1074, −1000, −64, −32,
−8, −5, −4, −3, −2, 2, 8, 16, 20, 24, 32, 40, 48, 56, 64, 80, 100,
128, 500 and 1000, followed by the largest finite binary64 number.
The 175 distinct LF-terminated requests have SHA-256
`ea3d1386ca13b4e99dddf3db9654a3fb9cc4fe4ee3ec4d9a83e64e8615c9d5ad`.
This is a targeted test of held parameters. It does not sample the
distribution of fit outcomes for general data.

## Reproduction

Follow the [build and replay guide](README.md#reproduce) and make
mpmath available to Python. From this directory run

```sh
nice -n 10 python3 stress_shapes.py --jobs 3 /tmp/u-produce
```

For a baseline comparison, run the same script with the producer from
`94660b9c7` and add `--baseline --producer-only`. The default checks
for regressions at every previously recovered shape. It also changes
one word at a time and corrupts the horizontal face bounds on three
GB2 certificates. For three scalar certificates it changes both words individually, each
of the three boxes, the scale exponent and the observation order. For the seven power overflows it changes the held shapes. All 37
alterations must fail replay.

## Results

| Family | Requests | Baseline proposals | Rectangles | Scalar pairs | Power overflow |
|---|---:|---:|---:|---:|---:|
| GB2 | 50 | 14 | 30 | 18 | 2 |
| F-Pareto | 50 | 14 | 30 | 18 | 2 |
| Burr | 25 | 2 | 13 | 11 | 1 |
| Pareto IV | 25 | 2 | 13 | 11 | 1 |
| Inverse Burr | 25 | 2 | 13 | 11 | 1 |
| **Total** | **175** | **34** | **99** | **69** | **7** |

At `f60a79e98` Lean accepted all 175 outcomes and rejected all 37
alterations. The 168 finite proposals were byte-identical to those
at `b93442683` and agreed with the numerical controls. Each certifies the global maximum and nearest-even rounding
of both public coefficients. The rectangle producer at `ee29312c5`
covered all sampled unequal shapes from 2⁻⁴ through 2⁶⁴ and all sampled
equal shapes from 2⁻⁵ through 2¹²⁸.
The [horizontal subdivision proof](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#splitting-the-horizontal-faces)
uses the existing wire format. The producer also starts large equal
shapes near the quadratic approximation and uses finer exponential
bounds for large arguments or small fitted powers.

## Independent numerical control

Write $h=k\log 2$ and $c=\log s$. At the two observations the
standardized arguments are $t_\pm=\pm h-kc$. The location and spread
scores force $\psi(t_\pm)=\pm1/h$. Inverting the response gives

$$
t_\pm=\log\frac{B\pm1/h}{A\mp1/h},\qquad
h=\operatorname{atanh}\frac1{Ah}+\operatorname{atanh}\frac1{Bh}.
$$

Above $L=\max(1/A,1/B)$ the right side decreases from infinity to
zero. At $2\max(L,\sqrt{1/A+1/B})$ each argument is at most 1/2,
so $\operatorname{atanh}(x)\le 2x$ gives an upper bracket.
The script bisects 240 times at 100 decimal digits and uses the endpoint
whose inverse response avoids subtracting nearly equal numbers. When the
shapes match, symmetry gives $c=0$. This comparison is numerical.
Only accepted Lean witnesses establish the two rounded words.

## Scalar fallback for the other 69 finite pairs

The [C++ fallback](asymmetric_pair.hpp) retains its compact certificate
for the exact excesses 1/2 then 2. The general form accepts distinct
positive excesses in either order. Setting $x=1/A$
and $y=1/B$ and taking hyperbolic tangents gives a bounded-function
equation

$$
(h^2+xy)\tanh h=h(x+y).
$$

C++ uses 200 bisections with limiting approximations for very large and
very small arguments. These approximations affect the proposal only.
The independent numerical control above uses the inverse function.
The [typed Lean checker](../../../lean/UnivariateML/Family/AsymmetricPair.lean)
checks the original observations, the scalar bracket, both inverse
transformations and the rounding cells. The [proof of the bracket](../../../lean/UnivariateML/Family/AsymmetricPairBracket.lean)
uses a monotone exponential comparison. See the
[derivation](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#scalar-bracket-for-reciprocal-excesses).

## Earlier solver limits at ee29312c5

Tracing the return paths in `asym::solve` found that all 76 deferrals stopped
before rectangle construction. No certificate was rejected for any
proposed fit.

* 40 unequal-shape requests exceeded the absolute initial intercept
  limit of 46. These used the two smallest or the six largest settings.
* 30 requests exceeded the Newton argument limit of 64. These used
  equal shapes at the two smallest settings, all seven configurations
  at exponents −64, −32 and −8, and unequal shapes at −5.
* Six equal-shape requests at the three largest settings also failed
  the solver. The fitted power is smaller than one unit of the finest
  absolute grid. The scalar certificate uses a finer grid for $h$.

For all seven requests at the minimum subnormal held shape,
$k>L/\log 2=2^{1074}/\log 2$. The rounded power overflows, outside
the finite-word contract. These seven are included in the counts above.
The [overflow theorem](../../../lean/UnivariateML/Family/AsymmetricPairOverflow.lean)
now verifies all seven. It also applies beyond two observations. A
`poweroverflow` result certifies existence and uniqueness and gives no
scale word. See the [proof outline](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#arbitrary-pairs-and-the-overflow-cut).

## General pair sweep

The [second generator](stress_pairs.py) selects six settings from each
of the seven sweeps. It uses held exponents −1074, −1000, −32, −5, 80
and the maximum finite shape. For each setting it varies the sample
across seven pairs, including both orders of (0.75, 5.25), adjacent
values at one, and the two extremes of positive binary64. It subtracts
the minimum from the actual binary64 observations in the reference
calculation. The 294 requests have SHA-256
`0dc4cbc05cc3078d6db9a0777de0f001a8e7c8ca87370bceafea0ea39ceb3041`.

```sh
nice -n 10 python3 stress_pairs.py --jobs 2 /tmp/u-produce
```

| Result | Count |
|---|---:|
| General scalar certificate | 192 |
| Rectangle certificate | 20 |
| Certified power overflow | 56 |
| Certified scale overflow with finite power | 18 |
| Certified scale rounding to +0 with finite power | 8 |

The 212 positive finite pairs and the 26 finite powers at the scale
boundaries match the independent scalar calculation. Seven power
overflows involve adjacent observations and a held shape of 2⁻¹⁰⁰⁰.
The [relative range test](../../../research/evaluations/2026-12-21-rounding-frontier/asymmetric.md#arbitrary-pairs-and-the-overflow-cut)
certifies these without requiring the minimum subnormal shape.

Six controls outside the table test a three-level overflow, equality
in the relative range test, a constant sample, an invalid excess,
a nonfinite input and an ordinary pair. The script also makes 93
alterations. It corrupts logs, words and observations for one general
certificate per family (30), tests four false overflow claims, widens
the seven adjacent pairs, swaps each scale outcome (26) and flips
each corresponding power word (26).

Lean accepted all 294 campaign outcomes and the five positive controls.
It rejected the nonfinite deferral and all 93 alterations. The original
175 cases also passed again, with all 37 alterations rejected. Together
these sweeps cover 469 requests with no deferrals. This is coverage of
the specified generators. Other samples can still exhaust the witness
precision or fall between the last finite cut and the sufficient
overflow bound.

## Repeated levels

Run the [two-level generator](stress_levels.py) in the same environment.

```sh
nice -n 10 python3 stress_levels.py /tmp/u-produce
```

Each of the five families uses lower and upper counts (1,2), (2,1),
(3,5), (1,63) and (63,1). The generator puts one upper observation
first, then the lower observations, then the remaining upper observations.
The five shape and excess settings include adjacent levels at one,
a held shape of 2⁻³², and a sample spanning the binary64 range.
The independent control bisects the difference of log odds at 110
decimal digits. It uses the actual binary64 observations and holds.

| Weighted result | Count |
|---|---:|
| Positive finite pair | 80 |
| Scale overflow and finite power | 24 |
| Scale rounding to +0 and finite power | 21 |

For one certificate per family and outcome the script reverses the
level words, flips the power word, changes one upper observation to
the lower level, inserts a third level, and flips the scale word or
swaps the boundary outcome. It rebinds modified requests so the
checker has to evaluate the new sample.

Lean accepted all 125 weighted certificates and rejected all 75
alterations. All returned words and scale classifications agreed with
the independent calculation. The original 469 cases and these 125
exercise the validation producer. The installed fitter is unchanged.
