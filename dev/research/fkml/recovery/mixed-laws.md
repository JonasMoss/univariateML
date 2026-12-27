# Ten mixed FKML limits from the last local build

This records the mathematical content of work on #114. The [handoff](README.md)
separates the published proofs from the earlier local checks. The module
and declaration names in this note are search terms for recovery.

## Common coordinates

Take $-1\le r<1/2<t<1$ and reflect the observations if needed so that
$t$ is on the left. Write $\mu_*$ for this oriented location. All held
parameters are fixed at truth. The endpoint coordinate is

$$
h=\frac{(\mu_*-\sigma/t)-(\hat\mu_*-\hat\sigma/\hat t)}{\sigma/t}.
$$

Thus $h$ is positive for an outward movement. Let $H=H_{1/t}$ denote the
maximizer of the one-sided fractional Poisson likelihood in these units.
The [score calculation](../../../lean/Asymptotics/Families/FKMLMixedScore.lean)
uses the vector

$$
S=(S_{\log\sigma}+S_{\mu}/t,\ S_t-S_{\mu}/t^2,\ S_r),
\qquad I=E[SS^\top],
$$

with $S_\mu$ in oriented scale units. The
[trial limit](../../../lean/Asymptotics/Families/FKMLMixedRecords.lean)
gives a Gaussian score independent of the limiting Poisson records.
Transferring this to the global fit is the additional step.

Use indices $0,1,2$ for these three scores. Let $G_j$ be centered normal
with variance $1/I_{jj}$, independent of $H$. Put $C=G_2$ if $r>-1$
and $C=\max(0,G_2)$ if $r=-1$. Clipping gives an atom of mass $1/2$
at zero only when the slow shape is free. Each row describes a separate
fit. A comma within a row indicates a joint limit.

| Free parameters | Scaled estimates | Limit |
|---|---|---|
| Location | $n^t h$ | $H$ |
| Scale | $n^t(\hat\sigma/\sigma-1)$ | $H$ |
| Fast shape | $n^t(\hat t-t)$ | $-tH$ |
| Slow shape | $\sqrt n(\hat r-r)$ | $C$ |
| Location, scale | $n^t h,\ \sqrt n\log(\hat\sigma/\sigma)$ | $H,\ G_0$ |
| Location, slow shape | $n^t h,\ \sqrt n(\hat r-r)$ | $H,\ C$ |
| Scale, slow shape | $n^t(\hat\sigma/\sigma-1),\ \sqrt n(\hat r-r)$ | $H,\ C$ |
| Both shapes | $n^t(\hat t-t),\ \sqrt n(\hat r-r)$ | $-tH,\ C$ |
| Location, fast shape | $n^t h,\ \sqrt n(\hat t-t)$ | $H,\ G_1$ |
| Scale, fast shape | $n^t h,\ \sqrt n(\hat t-t)$ | $H,\ G$ with $J$ from the scale row below |

If only location moves, $h=-t(\hat\mu_*-\mu_*)/\sigma$.
If location and scale are both held, $h=t/\hat t-1$. These identities
give the sign and multiplier in the fast-only and both-shapes rows.

## Fast shape with either location or scale

Fix the opposite shape $-1\le r<1/2$ and let $1/2<t<1$ be the fast shape.
Write $h$ for the outward displacement of the fast endpoint divided by
$\sigma/t$. For either choice of the fast end and either row below,
the recorded statement of `pivot_limit` in `FKMLPivotLimit` gives

$$
   \left(n^th,\sqrt n(\hat t-t)\right)
   \Rightarrow (H_{1/t},G),\qquad
   G\sim N(0,1/J),\quad G\perp H_{1/t}.
$$

This holds for every measurable fit that almost surely eventually maximizes
the likelihood globally. The corresponding `exists_pivot_limit` states
that a measurable strongly
consistent choice exists and attains the maximum almost surely at every
$n\ge3$. The theorem includes $r=-1$. Since $r$ stays fixed, its constraint
does not truncate the Gaussian.

For the table, reflect a fast right end to the left and write $\mu_*$ for
the oriented location, equal to $\mu$ for a fast left end and $-\mu$ for a
fast right end. In these coordinates $S_\mu$ is the score for location in
scale units, $S_\sigma$ the log-scale score and $S_t$ the ordinary fast-shape
score. The information (`FKMLPivotVariance`)
is $J=E[S^2]>0$ for the indicated tangent score $S$. The last column holds
jointly (`FKMLPivotLimit`) with the endpoint and shape law above.
In the notation of the first table the two information values are
$I_{11}$ and $I_{11}+2I_{01}/t+I_{00}/t^2$, respectively.

| Free parameters | Tangent score $S$ | Other root-$n$ error and limit |
|---|---|---|
| Location and fast shape | $S_t-S_\mu/t^2$ | $\sqrt n(\hat\mu_*-\mu_*)/\sigma\Rightarrow-G/t^2$ |
| Scale and fast shape | $S_t+S_\sigma/t$ | $\sqrt n(\hat\sigma/\sigma-1)\Rightarrow G/t$ |

In each fit the two parameter errors share a single Gaussian at the
root-$n$ scale. Their leading terms cancel in the endpoint. For example,
at $t=0.8$ a freely fitted location in the original scale units has
multiplier $-1.5625$ on the left and $+1.5625$ on the right. The relative
scale multiplier is $1.25$ on either side. The variance of $G$ depends on
which parameter is free.

To see the cancellation exactly, set $a=t+x$ and let $m$ denote the
candidate outward displacement. The coordinate maps (`FKMLPivotBasic`)
are
$$
  \frac{\mu_*'-\mu_*}{\sigma}=-\frac{m}{t}+\frac1a-\frac1t
  \quad\text{at fixed scale},\qquad
  \frac{\sigma'}{\sigma}=(1+m)\frac{a}{t}
  \quad\text{at fixed location}.
$$
For an observation with true normalized gap $g$, the new gap is
$(a/t)(g+m)$ or $(g+m)/(1+m)$ respectively. Both stay positive along a
shape change at fixed $m$ whenever $g+m>0$ and the chart remains local.

Use the reference fit (`FKMLPivotPeak`)
with $t$ fixed and let $b$ be its displacement. With arbitrarily high
probability $g_i+b\ge c g_i$ for all observations, for some $c>0$.
The clearance argument (`FKMLPivotWeakLimit`)
uses the nearest gap. When $b<0$, all changes in the reciprocal gaps have
the same sign. The nearest change is bounded by the sum, controlled by
the pole scores at truth and at the reference. Tightness of the scaled
minimum then gives the relative bound.

Near the fast end, first vary the shape (`FKMLPivotPath`)
at displacement $b$. Then move the endpoint at shape $a$. A
uniform curvature estimate (`FKMLPivotPenalty`)
retains a positive multiple of
$D_i=((m-b)/(g_i+|m|+|b|))^2$ for every positive competing gap.
The error bound (`FKMLPivotLeft`) has
integrable envelope $C_c p^{-t}$ multiplying $m^2+b^2+x^2$, where $p$
is the true probability measured from the fast end.
On the central interval the integrated tangent Hessian (`FKMLPivotInfo`)
tends to $-J$ as the interval expands. The nonlinear coordinate correction
multiplies a centered nuisance score (`FKMLPivotReference`).

Compare to the feasible trial (`FKMLPivotTrial`)
with endpoint $b$ and shape increment $Y/\sqrt n$, where
$Y=\sum_i S_i/(\sqrt n J)$. The
summed bound (`FKMLPivotSum`) controls
$(\sqrt n x-Y)^2+\sum_i D_i$. It forces $n^t(h-b)=o_P(1)$ and
$\sqrt n(\hat t-t)-Y=o_P(1)$ without assuming either fitted rate.

The [archived statement](sources/FKMLPivotLimit.lean.txt) uses a Boolean
`k` for the free nuisance coordinate. False selects location and true
selects scale. The direction `d` reflects the physical right endpoint
into the left-hand chart when true.

The four triples and the full four-parameter fit still require analytic
bounds in Lean. See the [proposed next comparison](next-comparison.md) for #114.

