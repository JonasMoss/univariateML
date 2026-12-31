# Fixed beta transformations

[Native fits and Lean replay](native/betatransfer64.md) ·
[Tracker #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Verifier](transformed.py) · [Transforms](beta_transfers.py) ·
[Beta score and joint certificate](scores.md#beta) · [Replay records](beta_transfers.jsonl)

These 15 configurations keep the observation transformation fixed.
Supply the listed holds and optionally one beta shape. The columns a and
b name the coefficients of log t and log(1−t) in beta order. Pay attention
to their reversed public numbering for GB2 and F-Pareto.

| Family | Required holds | a | b | Transformation |
|---|---|---|---|---|
| betapr | scale B | shape1 | shape2 | $t=x/(B+x)$ |
| nsbeta | min L, max H | shape1 | shape2 | $t=(x-L)/(H-L)$ |
| genbeta | scale B, shape3 p | shape1 | shape2 | $t=(x/B)^p$ |
| gb2 | scale B, shape2 p | shape3 | shape1 | $t/(1-t)=(x/B)^p$ |
| fpareto | min L, scale B, shape2 p | shape3 | shape1 | $t/(1-t)=((x-L)/B)^p$ |

From this directory, with python-flint 0.9.0 installed,

```python
from transformed import verify, replay
from verifier import decode

h = {"min": -1., "scale": 2., "shape2": 1.5}
r = verify([1., 2., 4.], "fpareto", held=h)
assert r["decision"] == "certified" and r["candidate_in_domain"]
fit = {k:decode(c["candidate"]) for k,c in r["coefficients"].items()}
assert verify([1., 2., 4.], "fpareto", held=h, candidate=fit)["decision"] == "certified"
replay(r)
r = verify([2.], "gb2", held={"scale": 1., "shape2": 2., "shape3": 1.})
assert set(r["coefficients"]) == {"shape1"}
```

All inputs and held coefficients are finite binary64 words. Require positive
scales and shapes. The fitting interval is open, with positive observations
for beta prime and GB2, $L<x<H$ for nonstandard beta, $0<x<B$ for
generalized beta, and $L<x$ for F-Pareto. Contact with a fixed endpoint
is outside this verifier's fitting domain. Missing transform holds and
all-held calls are unsupported. This says nothing about uniqueness when
the transform itself is optimized.

## Reduction and arithmetic

Each transform is strictly increasing and its Jacobian is independent
of a and b. Consequently distinct original observations remain distinct
mathematically. With both shapes free the likelihood has a unique maximum
for nonconstant samples and is unbounded for constants. With either shape
held the strictly decreasing conditional score has a unique root even
for a single observation. The [shared solver](score_models.py) takes
$u=\operatorname{mean}\log t$ and $v=\operatorname{mean}\log(1-t)$
as outward Arb balls and applies the [relative Krawczyk test](beta_joint.py)
or compares the free shape directly with its rounding cuts.

* For nonstandard beta form the exact dyadic gaps $y=x-L$ and $z=H-x$.
  The statistics use $-\log1p(z/y)$ and $-\log1p(y/z)$. The full width
  can exceed the largest finite double.
* For generalized beta put $d=p\log(B/x)$. The terms are $-d$ and
  $\log(-\operatorname{expm1}(-d))$. For large d use
  $\log1p(-\exp(-d))$ for the second term.
* For the odds transforms use y equal to x or the exact excess $x-L$,
  and p equal to one for beta prime. Compute $d=p|\log(y/B)|$ using a
  nonnegative log1p increment from the rational gap. The two log terms
  are $-\log1p(\exp(-d))$ and that value minus d, swapped when $y<B$.
  Thus no transformed observation is rounded to binary64 before fitting.

For very small shapes the digamma pole gives a useful extra starting
point. With $U=-u,V=-v$, approximate $\psi(a)$ by $-1/a$ up to a
common constant. The resulting proposals are $1/(U+\sqrt{UV})$ and
$1/(V+\sqrt{UV})$. These affect speed and convergence only. All accepted
boxes still need strict inclusion.

## Two consequences for rounding

**An integer held beta shape excludes exact midpoint ties.** Every t is
algebraic because the observations and transform parameters are rational
and the powers are rational. Thus $\exp(-nU)=\prod_i t_i$ is algebraic
and strictly between zero and one. Hermite–Lindemann implies U is
transcendental. With $b=m$ a positive integer the free score equation is

$$
 U=\psi(a+m)-\psi(a)=\sum_{j=0}^{m-1}\frac{1}{a+j}.
$$

An algebraic a would make the right hand side algebraic. Thus a cannot
even be algebraic. Swap the roles for integer a. The implementation uses
the sum through held integer 16 and the digamma difference thereafter.
The proof applies to all positive integers and does not give a precision
bound.

**One shape can provably overflow before joint inclusion succeeds.**
Write $s=a+b$. Since $\psi'(z)>1/z$ and $\psi'(z)>1/z^2$ by the
trigamma series, $U>\log(s/a)$ and $V>1/b-1/s=a/(bs)$.
For $U<1/2$ we obtain $a/s>e^{-U}>1/2$ and $b/a<e^U-1<2U$.
Hence $b>1/(2V)$ and $a>1/(4UV)$. Swap the shapes for small V.
Comparing this lower bound to the overflow cut can decide the joint
out-of-range status while the other word remains inconclusive. A failed
inclusion alone supplies no such evidence.

The five transforms extend the [usual schedule](scores.md) to 6144 bits
by default. Some combinations of enormous scales and very small gaps
still require an explicit inconclusive outcome. Inspect both coefficient
records before using any result.

## Checks

Run from this directory with Python 3.11+, python-flint 0.9.0 and mpmath.

```sh
python3 check_beta_transfers.py
python3 check_scores.py
python3 check_transformed.py
python3 -m unittest check_beta_joint check_score_lgser check_score_zeta
```

[Independent checks](check_beta_transfers.py) form t directly at 224 to
1536 bits and compare both public cell cuts by the [inverse-digamma
reduction](scores.md#independent-evidence). All 120 ordinary, ten
constant conditional and six wide-range fits certified at 96 bits.
Five adjacent-input fits needed 384 bits. These 141 fits excluded
384 neighbouring proposals. The tests also compare equivalent models,
replay 20 records, and exercise overflow bounds in both orientations.

In particular, subtracting −1 from 1 and its binary64 successor rounds
both excesses to 2 under nearest-even. The F-Pareto check retains their
exact difference. In a separate GB2 case at maximum finite power the
fitted shapes are both subnormal. These are numerical checks of a Python
research implementation. There is no formal verification of the code
or native package integration.
