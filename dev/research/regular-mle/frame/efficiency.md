# From root derivatives to reported efficiency

[RootPatch.efficient](../../../lean/Asymptotics/Intrinsic/Efficiency.lean)
uses the [parameter theorem](parameter.md) with the increment
$h=\hat\theta_n-\theta$. For $f(0)=p$ write

$$D_x u = \partial_h[2(\sqrt{f(h,x)}-\sqrt{p(x)})]_{h=0}u.$$

In addition to the patch, pointwise differentiability, rank, local VC,
normalization, IID data, consistency, likelihood comparison and measurability
hypotheses there, supply a matrix $I$ satisfying

$$\langle Iu,v\rangle=\int D_x u\,D_x v\,d\mu.$$

Then $I$ is positive definite and the reported error scaled by $\sqrt n$
converges in law to $N(0,I^{-1})$. No matrix inversion calculation is
required of the application. The parameter theorem factors the derivative
as $JB$ with $J$ isometric and $B$ invertible. Uniqueness of the derivative
and the integral formula for the inner product give $I=B^*B$.
The helper `efficient_of_factor` uses the existing Gaussian score projection
with ambient information equal to the identity. On every $Bv$ this projection
returns $v$, identifying the law of $B^{-1}Z$ for standard Gaussian $Z$.

[SquareModulus.efficient](../../../lean/Asymptotics/Intrinsic/Efficiency.lean)
takes the [two-point condition](square.md) and local chart membership
in place of the patch and VC inputs. The identification of the
information matrix is shared.

[Import check](CheckEfficiency.lean) and [axioms](efficiency-axioms.txt).

## GED location

[GedEfficiency.lean](GedEfficiency.lean) gives the same hypotheses and
conclusion as `GedSubunit.location_mle_limit`. Both width $w>0$ and shape
$1/2<a\le1$ are fixed. For an IID sample and a measurable sequence which
maximizes the ordinary likelihood with probability tending to one, the
location estimate is consistent and efficient, with scalar information

$$I=(a/w)^2\,\Gamma((2a-1)/a)/\Gamma(1/a).$$

The [translation estimate](power.md) controls every pair of nearby shifts.
At every observation away from the center the doubled-root derivative is
the score times the square root of the density. The original score second
moment gives the Gram identity and positivity gives rank. The two-point
condition supplies the empirical bound. Exact maximization implies
comparison because every density is positive.
Consistency still comes from `location_consistent`. No result here covers
a freely estimated shape or width, the critical half-power or attainment.

For reproduction with the Lean project and dependencies on `LEAN_PATH`,
run from `dev/research/regular-mle` with a fresh output directory.

```sh
out=$(mktemp -d)
mkdir -p "$out/frame"
export LEAN_PATH="$out:$LEAN_PATH" LEAN_NUM_THREADS=1
nice -n 10 lean -j1 -DElab.async=false -o "$out/frame/Power.olean" frame/Power.lean
nice -n 10 lean -j1 -DElab.async=false frame/GedEfficiency.lean
```

[GED axiom check](ged-efficiency-axioms.txt).

## Compression decision

The original location theorem alone occupied 120 code lines. The independent
root pilot originally used 166 and the envelope application used 36
including checks. The original generic efficiency module cost 85 including
its umbrella import. The [two-point comparison](square.md#compression-measurement)
gives 138 and 63 for the revised pilot and application.
This comparison motivated a [cluster-wide reduction](ged.md). The production
proof now uses the existing two-piece theorem for both location and scale.
The pilot imports only the scalar coordinates and moments from this cluster,
so its root argument remains independent of the production limit.
