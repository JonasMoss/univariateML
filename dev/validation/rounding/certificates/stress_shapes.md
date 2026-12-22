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
of the three boxes, the scale exponent and the observation order. All 30
alterations must fail replay.

## Results

| Family | Requests | Baseline proposals | Rectangles | Scalar pairs | Deferred |
|---|---:|---:|---:|---:|---:|
| GB2 | 50 | 14 | 30 | 18 | 2 |
| F-Pareto | 50 | 14 | 30 | 18 | 2 |
| Burr | 25 | 2 | 13 | 11 | 1 |
| Pareto IV | 25 | 2 | 13 | 11 | 1 |
| Inverse Burr | 25 | 2 | 13 | 11 | 1 |
| **Total** | **175** | **34** | **99** | **69** | **7** |

At `a8fae8dd9` all 168 finite proposals agreed with the numerical controls and passed
Lean replay. Each certifies the global maximum and nearest-even rounding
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

The [C++ fallback](asymmetric_pair.hpp) runs only when the rectangle
solver fails and the excesses are exactly 1/2 then 2. Setting $x=1/A$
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
The seven overflow cases still defer. The inequality above is a
mathematical explanation. The verifier issues no overflow certificate.
