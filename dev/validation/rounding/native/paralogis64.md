# Joint and held-shape paralogistic fits

[Issue 90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](paralogis64.hpp) · [Driver](check_paralogis64.cpp) ·
[Comparisons](check_paralogis64.py) · [Held scale](paralogis_shape64.md)

Use `certified64::paralogis::fit(xs, model)` for shape and scale in that
order, or `held_shape(xs, model, shape)` for scale alone. Both take
positive finite binary64 data, with at most 4096 observations for the
numerical search. Use `Model::Direct` or `Model::Inverse`. Let $d$ be
$1$ or $-1$ respectively and set $Y_i=d\log x_i$. Reflection avoids
rounding reciprocals. The numerical checks use [Arb](arb64.md).

## Joint fit

Constant data give an unbounded likelihood. Otherwise the profile attains
its maximum. The [spread argument](../../../research/evaluations/2026-12-16-paralogistic-clusters.md#scores-and-the-spread)
excludes any stationary point with nonnegative profile curvature when
the mean absolute deviation about the mean is at most 11 or the log
range is at most 60. Thus every stationary point is a strict maximum.
Two such points would force an intervening minimum. The pilot checks
either bound strictly with interval arithmetic before using a local root.
Outside both bounds the joint search defers, since real samples can have
[several winners](../../../research/evaluations/2026-12-16-paralogistic.md).

Let $c$ be a dyadic center and $y_i=Y_i-c$. Write $b$ for shape,
$u=b(c-d\log s)$ for the intercept and $z=u+by_i$. Up to a data constant
the log density is $2\log b+z-(1+b)h$ with $h=\log(1+e^z)$.
For $p=h'(z)$, $g=1-(1+b)p$ and $v=(1+b)p(1-p)$ the score and
negative Hessian contributions are

$$
\begin{pmatrix}g\\2/b+gy_i-h\end{pmatrix},\qquad
\begin{pmatrix}v&p+vy_i\\p+vy_i&2/b^2+2py_i+vy_i^2\end{pmatrix}.
$$

The [joint inclusion test](arb64.md#joint-inclusion) encloses a root
in these coordinates. Recover $s=\exp(d(c-u/b))$ from the full box.
Three initial shapes, 72 iterations each and 160, 320 and 640 bits
bound the search. No joint numerical proof is replayed in Lean.

## Fixed shape

The [intercept theorem](../../../lean/UnivariateML/Family/Paralogistic.lean)
gives a unique optimum for every positive sample. At each positive
scale cut the log-scale derivative has the sign of $-d\sum g$.
Bisect word indices, increasing precision up to 1280 bits on ambiguous
comparisons. For constant observations the scale is $x b^{d/b}$.
At $b=1/2$ and $b=1$ the pilot evaluates it exactly. In the direct
model with $b=1/2$, observations of two and six subnormal units give
midpoints that round in opposite directions.

## Reproduction

From this directory with FLINT 3, mpmath and the project headers available,
run the following commands. Repeat with `-O1 -fsanitize=undefined
-fno-sanitize-recover=all` in place of `-O2` for UBSan.

```sh
g++ -std=c++17 -O2 -Wall -Wextra -fno-fast-math -ffp-contract=off \
  -I../../../../univariateML-cpp/include check_paralogis64.cpp \
  -lflint -lgmp -o /tmp/para
python3 check_paralogis64.py /tmp/para
python3 check_paralogis64.py /tmp/para --campaign
```

The 90 fixed requests gave 47 certified fits, 28 invalid requests,
six deferrals, five overflows and four unbounded likelihoods. All 160
seeded fits certified. The independent checks use 320-bit mpmath
solutions for joint fits and cut comparisons for held shape.
