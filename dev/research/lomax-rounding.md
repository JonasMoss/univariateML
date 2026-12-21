# Global binary64 comparison for joint Lomax fits

The [Python pilot](../validation/rounding/lomax_joint.py) implements the
[finite comparison rule](../lean/UnivariateML/Family/LomaxEnumeration.lean)
for positive binary64 observations. It uses FLINT exact polynomials and
Arb enclosures. The implementation itself has no Lean proof.

## Reproduce the two crossings

In [the rounding directory](../validation/rounding/) with python-flint 0.9.0
and mpmath, run `python3 check_lomax.py`. To inspect the winners directly,

```python
from math import inf, nextafter
from transformed import verify

x = float.fromhex("0x1.8da039689719cp-87")
y = float.fromhex("0x1.5f8bb24cac458p+8")
for t in (x, nextafter(x, inf)):
    print(verify([t] + [1.]*10 + [100.]*10, "lomax")["detail"])
for t in (y, nextafter(y, inf)):
    print(verify([1., 100., t], "lomax")["detail"])
```

| Sample change | Mean log likelihood difference | Lower input | Next binary64 input |
| --- | --- | ---: | ---: |
| Vary x | Higher-rate peak minus lower-rate peak | +3.6221e−18 | −9.1116e−19 |
| Vary y | Finite peak minus optimized exponential | −4.2777e−17 | +1.1303e−17 |

The numbers summarize interval bounds at 96 bits. The first pair comes from
the [near-tie replay](evaluations/2026-11-25-ties-math-report.md#near-tie-replay-on-binary64-inputs).
The new calculation covers the whole rate domain. In the second pair a local
peak exists for both samples, but only the larger input has a finite MLE.

## Enumerating every candidate

Let r be lambda, m the sample mean, A = mean(log(1+rx)), and
U = mean(1/(1+rx)). At fixed r the unique maximizing kappa is 1/A.
The mean log likelihood gain over the exponential is
$F=\log(rm/A)-A$. It tends to zero at zero and to minus infinity at
infinity. Its log-rate derivative has the sign of $H=A+1-1/U$.

Following the [score derivation](evaluations/2026-11-25-lomax-uniq-math-report.md#score-and-a-cheap-uniqueness-condition),
form $D=\prod_j(1+rx_j)$ over distinct levels with integer counts $c_j$,
and $N=\sum_j c_j D/(1+rx_j)$. Here $U=N/(nD)$, so multiplying the
log-rate derivative of H by the positive $nDN^2$ gives

$$
P=(nD-N)N^2-n^2rD(ND'-N'D).
$$

1. Build P over the rationals from exact input ratios. Isolate all roots
   with FLINT, check multiplicities against the degree, and retain the
   ordered, disjoint positive real root enclosures. This includes any
   derivative zero where H does not change direction.
2. Between consecutive positive roots H is strictly monotone. Since
   H(0) = 0, the lowest nonzero coefficient of P determines the first
   sign up to and including the first positive root. For every subsequent
   root require a strict sign throughout its enclosure. Thus taking the
   lower endpoints as probes preserves all crossings. With no positive
   derivative roots H decreases throughout, since H tends to minus infinity.
3. Opposite signs isolate exactly one stationary rate. If the last sign
   is positive, also check a negative tail probe at or beyond 4096/min(x).
   Indeed $H\le\log(1+r\max x)-r\min x$, negative there even across the
   entire positive binary64 range. Refine by bisection, using geometric
   steps for wide brackets. Every accepted step requires a strict sign.
4. Evaluate F over each peak bracket and include zero for the exponential.
   A winner must strictly exceed all other candidates by interval comparison.
   If the exponential wins, report `unattained`. Otherwise check the two
   public rounding cells using the winning rate interval and its image
   under 1/A. Failure to separate candidates returns `inconclusive` after
   the precision budget. At 64 bits alone both x cases remain unresolved.

The [replay records](../validation/rounding/lomax.jsonl) store stationary
brackets in increasing rate order and peak gains relative to the exponential.
Each endpoint [m,e] denotes m times 2^e. The winner is a zero-based index
into the stationary list (including valleys), `exponential`, or null if
no strict comparison succeeded.

## Assumptions and checks

Under the [two-exponent case of real Schanuel](evaluations/2026-12-13-lomax-transcendence.md),
distinct stationary rates have distinct heights for these algebraic samples.
The [finite versus exponential exclusion](evaluations/2026-11-25-ties-math-report.md#unconditional-exclusion-of-a-finite-lomaxexponential-tie)
is unconditional. Schanuel would rule out an exact finite tie as a cause of
nonseparation. No reported decision relies on it. There is no guarantee
that a fixed precision budget suffices. Polynomial root isolation can be
expensive with many distinct observations.

The [check](../validation/rounding/check_lomax.py) uses 320-bit direct
likelihood derivatives to check bracket signs and refine peaks, then ranks
the gains and compares rounded fits. This cross-check uses the pilot's
brackets and relies on its polynomial argument for completeness.
Of 30 samples, 26 had finite winners and four selected the exponential.
All resolved at 96 bits. The check rejects 104 adjacent wrong proposals
and the losing local fits in the four two-peak examples. Additional cases
cover invalid inputs, zero initial curvature coefficient, rate overflow,
and replay of 12 records.
