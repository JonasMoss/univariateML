# Exact closed-form binary64 fits

[Tracker #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Exact controls #91](https://github.com/JonasMoss/univariateML/issues/91) ·
[Contract](README.md) · [Implementation](exact.py) · [Witnesses](exact.jsonl)

This standard-library Python experiment computes the free coefficients
and checks their binary64 rounding. It also checks proposed words from
another solver. It leaves the package and native fitters unchanged.

From this directory, use the public parameter names in both dictionaries.

```python
from exact import verify, replay
from verifier import decode

r = verify([1., 2., 4.], "invgauss")
assert r["decision"] == "certified" and r["candidate_in_domain"]
fit = {k: decode(c["candidate"]) for k, c in r["coefficients"].items()}
replay(r)
assert verify([1., 2., 4.], "invgauss", candidate=fit)["decision"] == "certified"
assert verify([1, 2, 3], "binom", held={"size": 4},
              candidate={"prob": .5})["decision"] == "certified"
```

## Sixteen configurations

Let $m$ denote the arithmetic mean, $R=\sum_i 1/x_i$ and
$D(c)=\sum_i (x_i-c)^2/n$. All are exact. The existence arguments and
parameter domains are recorded in each family dossier. The table gives
the unique solution when it exists.

| Family | Holds | Free targets |
|---|---|---|
| exp | none | rate $1/m$ |
| invexp | none | scale $n/R$ |
| invgauss | none, mean or shape | mean $m$, shape $n/[R+(nm/c-2n)/c]$ at held or fitted mean c |
| norm | none, mean or sd | mean $m$, sd $\sqrt{D(c)}$ at held or fitted mean c |
| hnorm | none, mu or sigma | mu $\min x_i$, sigma $\sqrt{D(c)}$ at held or fitted endpoint c |
| rayleigh | none | sigma $\sqrt{D(0)/2}$ |
| pois | none | lambda $m$ |
| geom | none | prob $1/(1+m)$ |
| binom | integer size b | prob $m/b$ |
| nbinom | size r, fractional allowed | prob $r/(r+m)$ |

Only free targets are returned. For both binomial families size must be
held. Unsupported masks raise a configuration error. All-held likelihoods
and free-size searches are outside this verifier.

* [Reciprocal fits](exact_reciprocals.py) require positive data except
  that exp admits zeros. An all-zero exponential sample has unbounded
  likelihood. Inverse Gaussian shape uses the exact residual
  $\sum (x_i-c)^2/(c^2 x_i)$. If shape is free and this vanishes the
  likelihood is unbounded. If shape is held the mean remains identified.
  Balanced reciprocal summation reduces repeated work on large fractions.
  Numerator and denominator lengths can still grow with sample size.
* [Moments](exact_moments.py) use integer sums on a common dyadic grid.
  Squared distances use the exact fitted center before either coefficient
  is rounded. Zero residual with free normal or half-normal spread gives
  unbounded likelihood. A held half-normal endpoint above the minimum
  violates support. A zero in otherwise nonnegative Rayleigh data gives
  zero likelihood everywhere. The verifier reports the full tie in
  `detail`. The package rejects such observations.
* [Counts](exact_counts.py) preserve Python integers, including values
  above $2^{53}$. Integer-valued binary64 inputs are accepted as given.
  Counts are nonnegative, and binomial counts cannot exceed size.
  At size zero only zeros are compatible and all admissible probabilities
  tie. All-zero Poisson and geometric samples give 0 and 1 respectively.
  Positive binomial size admits both probability endpoints. Negative
  binomial and geometric probabilities exclude zero.

## Exact rounding

For a nonzero rational magnitude v, integer bit lengths and one comparison
give $e=\lfloor\log_2 v\rfloor$. For a square root replace e by
$\lfloor e/2\rfloor$. The spacing in this binade is
$h=2^{\max(e-52,-1074)}$. Compute the integer part k of the target
magnitude divided by h. For square roots this uses
$\operatorname{isqrt}(\lfloor v/h^2\rfloor)$. Compare $v/h$ to
$k+1/2$ or $v/h^2$ to $(k+1/2)^2$. At equality select the even integer.
The resulting significand is at most $2^{53}$, so conversion and scaling
are exact. Apply the sign last, preserving negative underflow. Exact zero
maps to +0. The rational overflow comparison precedes this calculation.

The separate [cell check](verifier.py) verifies each candidate against
both exact cuts including tie ownership. It operates directly on the
target or radicand. There is no arithmetic precision budget. This is
a written argument under exact integer arithmetic and IEEE binary64
semantics. It assumes sufficient time and memory and has no formal
implementation proof.

Inspect `outcome` first. Only a singleton has a rounding decision. The
joint decision gives overflow precedence over rejection. On overflow
the outermost finite word serves as a comparison witness when finding
the fit. It must never be used as the coefficient. Check
`candidate_in_domain` separately, since a strictly positive target
can round to zero. A likelihood tie has no proposed representative.

Binary64 inputs and candidates use 16 hexadecimal digits. Exact count
integers have a 0x prefix. Each target value stores the signed numerator
and positive denominator in hexadecimal to avoid decimal digit limits.
Replay recomputes the entire record from the inputs, holds and proposal.

## Evidence

Run from the repository root with Python 3.11 or later.

```sh
python3 -m unittest discover -s dev/validation/rounding -v
```

[Integration tests](test_exact.py) cover 256 ordinary fits across all
16 configurations, reversal, 608 adjacent incorrect proposals, 24 saved
records, exact ties, signed zero, overflow, and 1001-point reciprocal
replay. Tests also compare the integer rounding algorithm with independent
cell checks for 500 random rational inputs and their square roots.
[Count](test_exact_counts.py), [moment](test_exact_moments.py) and
[reciprocal](test_exact_reciprocals.py) checks exercise the underlying
formulas and boundary classifications separately.
