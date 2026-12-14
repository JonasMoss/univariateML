# Two-piece normal fits at a half-normal law with moments held

[SNORM closure](shapes.md#snorm) · [Distribution](../../../univariateML-cpp/include/cppunivariate/distributions/snorm/README.md) · [Review](review.csv)

These written results cover the three omitted free-skew masks, in both
orientations. With **one moment held**, a finite skew and an exact
half-normal escape each win with positive limiting probability. With
**both moments held**, the true half-normal is the unique global winner
eventually almost surely. In the latter case the unrestricted positive
finite skew parameter has no MLE eventually.

## Identification with SGED at fixed power two

Write the iid observations as $X_i^{\rm orig}=e+sB X_i$ where $s=1$
for the right half and $s=-1$ for the left, $B>0$, and $X_i$ has
density $c\exp(-x^2)$ for $x\ge0$. Here $B$ is $\sqrt2$ times the
ordinary underlying Gaussian SD. Set
$$
 c=2/\sqrt\pi,\qquad H=1/\sqrt\pi,\qquad J=1/2,\qquad g=J-H^2.
$$
Thus $E X=H$ and $E X^2=J$. Any held mean or SD is set at its
true value $\mu_0=e+sBH$ or $\sigma_0=B\sqrt g$.

In these units let $d$ be the join and $a,b$ the left and right
kernel widths. The density and the public parameters are
$$
 f(x)=\frac{c}{a+b}\exp\left[-\frac{(d-x)_+^2}{a^2}
                             -\frac{(x-d)_+^2}{b^2}\right],
 \qquad \xi^{-2s}=a/b,
$$
$$
 m=\frac{\mu-e}{sB}=d+H(b-a),\qquad
 S^2=(\sigma/B)^2=g(b-a)^2+Jab.                              \tag{1}
$$
Indeed the component weights are proportional to their widths.
For a given positive ratio $a/b$, the SD fixes the common multiplier
uniquely and the mean fixes $d$. Equivalently, on the original axis
the left and right Gaussian SDs are proportional to $\xi^{-1},\xi$,
which gives exactly the SNORM dossier density after imposing (1).
Reflection exchanges the sides. This gives a bijection of ordinary
parameters with the fixed-power-two SGED chart and preserves both
moment constraints and likelihood comparisons.

Include $a=0$ or $b=0$, with $a+b>0$, giving zero density strictly
on the missing side and the peak at the join. The true chart is
$(d,a,b)=(0,0,1)$. All assertions concern exact global fits in this
closure. Finite attainment requires a winning fit with both widths
positive.

## One moment held

Let $E_i$ be successive arrivals of a unit-rate Poisson process.
For $A>0$ put
$$
 F(D,A)= D-A-\frac{\sum_{i\ge1}(D-E_i)_+^2}{c^2 A^2},
 \qquad D\in\mathbb R.
$$
For $A=0$ put $F(D,0)=D$ if $D\le E_1$ and $-\infty$ otherwise.
Write $(D_*,A_*)$ for the almost surely unique maximizer and $F_*$
for its value. Both $A_*=0$ and $A_*>0$ have positive probability.
For any measurable global selection, with $\ell$ total log likelihood,
jointly
$$
 \left(ncX_{(1)},nc\hat d,n\hat a,\sqrt n\,\hat\xi^{-s},
       \mathbf1_{\{\hat a=0\}},\ell_{\max}-\ell_{\rm true}\right)
 \ \Rightarrow\
 (E_1,D_*,A_*,\sqrt{A_*},\mathbf1_{\{A_*=0\}},F_*).
$$
The probability of ordinary attainment tends to $P(A_*>0)$. On the
winning half face, up to events of vanishing probability, the fitted
join is exactly the nearest sample extreme in the true orientation.
The remaining free moment has the following joint limit.

| Held | Statistic | Limit |
|---|---|---|
| Mean | $n(\hat\sigma-\sigma_0)/B$ | $J A_* /(2\sqrt g)-\sqrt g\,D_* /(cH)$ |
| SD | $n(\hat\mu-\mu_0)/(sB)$ | $D_* /c-HJ A_* /(2g)$ |

**Proof.** Use the [global consistency and contact argument](../evaluations/2026-12-13-half-consistency.md)
and the [two-piece half theorem](../evaluations/2026-12-13-twopiece-half.md),
equations (2), (3) and (5), for SGED rows 14/15 and 19/20. Power
is **held** at two. The surviving width is determined by the single
held moment, so the regular block is empty. With mean held,
$b=1+a-d/H$. With SD held, (1) solves smoothly for $b$ near truth
since the derivative in $b$ is $2g>0$. In both cases $d,a$ are
independent local coordinates, and a hard fit at contact can be
approached by moving $d$ slightly below the first observation and
taking positive $a\downarrow0$ in that chart. Thus the selected
closure value equals the ordinary supremum with probability tending
to one. The cited theorem controls all global choices including
exact face selection and excludes opposite-face wins and simultaneous
finite and half wins with probability tending to one. Its exceptional
free-power Laplace case does not apply. Finally, in the mean-held
chart differentiate $S$ using the displayed $b$, and in the SD-held
chart use $b'(0)=1-J/(2g)$ in $m$. This yields the two entries.

## Both moments held

There is only one free coordinate. The two-dimensional optimization
above would give the wrong feasible set. The SGED result for the
appropriate fixed-shape chart is
[HalfHeldScaleTransfer.translated_superunit_exact](../../lean/Asymptotics/Families/HalfHeldScaleTransfer.lean)
at power two. It gives exact recovery with probability tending to one.
Here is a direct proof that also gives eventual uniqueness almost surely.

Use $w=a/(a+b)\in[0,1]$. Equation (1) determines
$$
 a+b=\sqrt{\frac g{g(1-2w)^2+Jw(1-w)}},\qquad
 d=H(1-b+a).
$$
These continuous widths have sum bounded above and away from zero.
The inclusive likelihood is upper semicontinuous on the compact
interval, so a maximum exists. The true endpoint $w=0$ is approached
by ordinary parameters with converging likelihood almost surely for
every finite sample, since then $X_{(1)}>0$.

Almost surely every winning sequence has $w\to0$. Indeed along a
convergent subsequence, apply the upper semicontinuous Portmanteau
inequality to the empirical law times the point mass at the parameter.
The log density is jointly upper semicontinuous and bounded above by
the log peak bound. The strong law at truth and relative entropy
force equality of the limiting density to truth. Support excludes
the opposite half and all positive pairs of widths.

Locally use $a$ as parameter, so $b(0)=1$,
$b'(0)=1-J/(2g)$ and $d'(0)=HJ/(2g)$. For $0\le a\le b$ a
point on the narrow side can only reduce the likelihood relative
to extending the broad Gaussian across the join. Hence the mean log
likelihood is bounded above by
$$
 U_n(a)=\log c-\log(a+b)
        -\{\overline{X^2}-2d\bar X+d^2\}/b^2 ,
$$
with equality at zero. On a small fixed interval the derivative
converges uniformly almost surely by the two moment strong laws and
smoothness. Its limiting value at zero is
$$
 -(1+b'(0))+2H d'(0)+2J b'(0)
 =-1+\frac1{\pi-2}<0.
$$
Thus eventually every sufficiently small positive $a$ loses strictly,
even before accounting for the crossing penalty. Combined with
consistency, this proves the stated exact recovery and nonattainment
over finite skews. The fitted widths, join and both moments then
equal truth, the log gain is zero and $\hat\xi^{-s}=0$.
