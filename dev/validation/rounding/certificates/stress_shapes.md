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
GB2 certificates. All nine alterations must fail replay.

## Results

| Family | Requests | Baseline proposals | Lean-certified pairs | Deferred |
|---|---:|---:|---:|---:|
| GB2 | 50 | 14 | 30 | 20 |
| F-Pareto | 50 | 14 | 30 | 20 |
| Burr | 25 | 2 | 13 | 12 |
| Pareto IV | 25 | 2 | 13 | 12 |
| Inverse Burr | 25 | 2 | 13 | 12 |
| **Total** | **175** | **34** | **99** | **76** |

All 99 proposals agreed with the numerical controls and passed Lean
replay. Each certifies the global maximum and nearest-even rounding of
both public coefficients. All sampled unequal shapes from 2⁻⁴ through
2⁶⁴ passed, as did all sampled equal shapes from 2⁻⁵ through 2¹²⁸.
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

## What stopped the other 76 requests?

Tracing the return paths in `asym::solve` found that all 76 stopped
before rectangle construction. No certificate was rejected for any
proposed fit.

* 40 unequal-shape requests exceeded the absolute initial intercept
  limit of 46. These used the two smallest or the six largest settings.
* 30 requests exceeded the Newton argument limit of 64. These used
  equal shapes at the two smallest settings, all seven configurations
  at exponents −64, −32 and −8, and unequal shapes at −5.
* Six equal-shape requests at the three largest settings also failed
  the solver. The fitted power is smaller than one unit of the finest
  absolute grid. They would require a different power enclosure even
  with an accurate proposal.

For all seven requests at the minimum subnormal held shape,
$k>L/\log 2=2^{1074}/\log 2$. The rounded power overflows, outside
the finite-word contract. These seven are included in the counts above.
The other 69 controls gave finite words. A deferral alone makes no
claim about the likelihood or rounding.
