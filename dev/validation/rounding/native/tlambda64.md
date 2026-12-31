# Tukey lambda via exact cuts and support bounds

[Issue #90](https://github.com/JonasMoss/univariateML/issues/90) ·
[Header](tlambda64.hpp) · [Controls](check_tlambda64.py) ·
[Family dossier](../../../../univariateML-cpp/include/cppunivariate/distributions/tlambda/README.md#details)

The research call `tlambda::fit(xs, mu, sigma, lambda)` takes optional
binary64 holds. All seven nonempty free subsets have a route, each with
restrictions. The pilot uses Boost integers.
[Lean replay](../../../lean/UnivariateML/Family/TukeyCheck.lean) covers
finite outputs for the seven rows and constant-data collapse at
positive held shape.

| Free | Covered positive-likelihood cases |
| --- | --- |
| Location | Held shape 1/2, 1 or 2 |
| Scale | Held shape 1/2, 1 or 2 |
| Location and scale | Held shape 1 or 2, or shape 1/2 with reflection-symmetric data |
| Shape | The unit-shape uniform covers all observations |
| Location and shape | Some unit-shape uniform at the held scale covers all observations |
| Scale and shape | All distances to held location are equal and positive |
| All three | Two distinct observations with equal multiplicities |

Free words follow the order of the holds. A maximizing location interval
gives `Multiple` and its two rounded ends first, even if they coincide
after rounding. Check `in_domain` for positive scale and positive sample
likelihood at the rounded words, including both ends of any interval.
Results outside the output range give `OutOfRange`.

## A nonuniform member with rational scores

For shape $1/2$ put $t=(x-\mu)/(2\sigma)$. The quantile equation
$t=\sqrt u-\sqrt{1-u}$ gives standardized density
$(1-t^2)/(2\sqrt{2-t^2})$ on $|t|<1$. The negative log density
derivative with respect to $t$ is

$$
g(t)=\frac{t(3-t^2)}{(1-t^2)(2-t^2)}.
$$

It increases strictly since $g(t)=t/(1-t^2)+t/((1-t^2)(2-t^2))$.
The location score has sign $\sum g(t)$, and the scale score has sign
$\sum t g(t)-n$. Each comparison decreases through its unique zero
on the feasible interval, with the scale comparison requiring a nonzero
residual. The location interval must have positive width. Symmetry
forces the sample midrange for every feasible scale, so the joint
fit then uses the same scale comparison at the **real** midrange.
The search clears denominators and limits this case to 32 observations.

## Uniform and free-shape cases

Shapes 1 and 2 are uniforms of half-width $\sigma/\lambda$.
Minimize this width if free. Otherwise all covering locations win.
The family dossier shows that every shape below one has peak density
strictly below $1/(2\sigma)$. Thus when scale is held a covering
uniform with shape one wins over the entire fitted shape range.

With location held, shape can extend below $-1$. For any $\lambda<1$,
$D=Q'_\lambda$ increases strictly on the upper half of the unit interval.
At $u>1/2$, $Q_\lambda(u)/D(u)<u-1/2<1/2$ by integration, and
reflection gives the lower side. For a common positive distance $d$
this bounds every density strictly below $1/(2d)$, reached by the
uniform at scale $d$. Any match to the held location instead permits
collapse by choosing sufficiently negative shape.

For free location and free shape the fitted range is $[-1,1]$.
The dossier's distinct-pair theorem gives the unique uniform on the
sample range. Equal replication raises its likelihood to a positive
integer power, preserving the maximizer. An unequal split across two
levels permits scale collapse at shape $-1$ by centering on the majority.
A constant sample likewise gives divergence for free scale and location.

## What Lean checks

For the two uniform shapes, Lean checks the tight scale against all feasible
competitors, or identifies the full maximizing interval at held scale.
The interval endpoints are compared before rounding. For example, at
shape 1 with observation 1 and scale $2^{-1074}$, both ends round to 1
and the answer is still multiple. If shape is free and scale held,
the unit-shape comparison also covers shapes below −1 when location is held.

[TukeyHalf](../../../lean/UnivariateML/Family/TukeyHalf.lean) eliminates
the probability from the quantile equation and relates the resulting
log likelihood to the product on the closed quantile graph. A support
contact has zero likelihood. On the interior, use location or reciprocal
scale as the variable. Each standardized half-residual is affine in that
variable. The derivative of the log likelihood decreases strictly when
at least one affine slope is nonzero.

The driver proposes rational points inside the returned rounding cell
and the open support. Lean recomputes both score signs, proves existence
and uniqueness between the points, and checks that the entire interval
fits the signed nearest-even cell. Reciprocal-scale brackets are inverted
before testing the cell. For a joint fit, Lean verifies an involution
pairing the original observations about the exact center. This makes
the location score zero at that center for every feasible scale.
The scale proof uses the real center even if its word rounds elsewhere.

For free scale and shape at held location,
[`radius_lt`](../../../lean/UnivariateML/Family/AE10TukeyLambda.lean)
uses the mean value theorem twice. The first application expresses the
quantile as a derivative at an intermediate point times the distance from
the median probability. The second bounds that derivative by the one at
the observation. Reflection handles the lower half. The proof includes
the logarithmic quantile and treats zero-density endpoints separately.
`Radius.correct` checks every distance before comparing the two output
words. Equal multiplicities are unnecessary.

For an all-free fit, `Balanced.correct` verifies the pairing of the two
distinct values and compares the squared likelihood using the
[pair bound](../../../research/tukey-pair.md). It checks the rounded
midpoint, half-width and shape 1 independently.

Input conversion, the rounded support flag, overflow, invalid requests
and deferrals remain outside replay.

## Validation

The integer grid has unit $2^{-1075}$ for data, exact midranges,
uniform contacts and nearest-even midpoint tests including overflow.
Run from this directory with Boost headers, Python and Lean configured
as in the [audit instructions](../README.md)

```sh
g++ -std=c++17 -O2 -Wall -Wextra check_tlambda64.cpp -o /tmp/tl90
python3 check_tlambda64.py /tmp/tl90 --lean
python3 check_tlambda64.py /tmp/tl90 --lean --campaign
```

Optimized and UBSan builds matched 109 fixed checks and 320 seeded
requests. The campaign contained 256 unique fits and 64 location
intervals. Independent rational controls evaluate both cuts by
partial fractions and check the rounded support separately.

Lean accepted 79 fixed and 320 seeded outcomes, including 116 half-shape
fits, 277 uniform fits and six collapses. It rejected 200 fixed and 865
seeded mutations. These include changed output words, flipped zero signs,
missing interval ends, incorrect pairings, unequal counts and samples with
an added observation closer to the held location at unchanged maximum radius.
