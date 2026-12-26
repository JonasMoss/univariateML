# Paralogistic and inverse paralogistic with scale held

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Native pilot](paralogis_shape64.hpp) · [Driver](check_paralogis_shape64.cpp) ·
[Comparisons](check_paralogis_shape64.py)

The call `certified64::paralogis_shape::fit(xs, model, scale)` accepts
positive finite binary64 observations and a positive finite scale.
Choose `Model::Direct` or `Model::Inverse`. For both models the single
free coefficient is the shape. These checks depend on the [Arb
wrapper](arb64.md) and the argument below. Numerical Lean replay is
outside this pilot.

## Finding the global winner

The [real likelihood theory](../../../lean/UnivariateML/Family/Paralogistic.lean)
gives existence for every supported sample. The [competing peaks
example](../../../research/evaluations/2026-11-25-paralogis-math-report.md)
explains why a stationary point alone is insufficient.

Let $y$ be $\log(x/s)$ in the direct model and $\log(s/x)$ in the
inverse model, with $s$ the held scale. Form each ratio in Arb.
Use $t=|y|$, $P=\sum\max(y,0)$, $D=\sum\max(-y,0)$,
$h=\log(1+e^{-at})$ and $p=e^{-at}/(1+e^{-at})$. The log likelihood
up to a data constant and its derivatives are

$$
\begin{aligned}
 F(a)&=2n\log a-a^2P-aD-(a+1)\sum h,\\
 F'(a)&=2n/a-2aP-D-\sum h+(a+1)\sum tp,\\
 F''(a)&=-2n/a^2-2P+2\sum tp-(a+1)\sum t^2p(1-p).
\end{aligned}
$$

For $0<a\le 2^{-16}$ the score is strictly positive since $t<1500$
and $F'/n\ge 2/a-3000a-1500-\log 2$. For $y<0$ we have
$t>2^{-54}$, since the ratio of the larger to the smaller of two
distinct positive finite binary64 inputs is at least $1+2^{-53}$.
For $y\ge0$ the contribution
$ay-(a+1)\log(1+e^{ay})$ is at most $-a\log 2$. Thus for
$a\ge2^{80}$ the upper bound $F/n\le 2\log a-2^{-54}a$ decreases and
is already below $F(1)/n\ge-1500-2\log 2$. All maximizers are interior
to the covered range.

Split this range at powers of two. A panel with strictly signed score
or strictly positive second derivative contains no local maximum.
On a strictly concave panel compare the score at both endpoints. A
positive-to-negative crossing isolates one peak. Bisect remaining
ambiguous panels, deferring on exhaustion or ambiguous endpoint signs.
These tests apply also to shared endpoints because any maximum must
be stationary with nonpositive second derivative.

Each isolated peak is bracketed by exact rounding cuts using a binary
search on positive words. A strict score sign updates the bracket.
An ambiguous cut defers. Evaluate $F$ on the final real bracket of each
peak, and return a word only for a unique peak whose height strictly
exceeds all competitors. The work limits are 4096 observations, 2048
panels per pass and precision passes at 160 and 320 bits.

## Reproduction

With FLINT 3 development files and mpmath available, run here

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include check_paralogis_shape64.cpp \
  -lflint -lgmp -o /tmp/parshape
python3 check_paralogis_shape64.py /tmp/parshape
python3 check_paralogis_shape64.py /tmp/parshape --campaign
```

The optimized and UBSan builds (replace `-O2` by `-O1 -fsanitize=undefined
-fno-sanitize-recover=all`) matched 42 fixed requests including 24
certified shapes, 16 invalid requests and two sample-size deferrals.
All 120 seeded shapes certified. Independent 256-bit mpmath comparisons
check both cuts. For the two-point log samples near $(-.001,-.003)$
and $(-.001,-.005)$ and their inverse-model counterparts, the tests
also solve separately for peaks in $(2,4)$ and $(6500,10000)$. The high
shape wins for the first pair and the low shape for the second.
