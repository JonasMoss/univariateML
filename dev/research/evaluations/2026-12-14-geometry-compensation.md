# Variance compensation in folded normal and Bhattacharjee

14 December 2026 · Written proof · [Geometry programme](../geometry/README.md)

With unknown Gaussian scale, both families have the same local
Hellinger metric in coordinates based on the second and fourth moments.
The first two even moments can even match **between** the two models
on a common observation space. Then the sixth moment distinguishes
them. The resulting width scales are $n^{-1/4}$ with known Gaussian
scale, $n^{-1/8}$ with it free, and $n^{-1/12}$ for the comparison
of two different, matched models.

## Laws and coordinates

Use the following random variables, with $G$ standard normal independent
of $U$, and $\sigma>0$, $h\ge0$. Write $X=m+\sigma G+hU$.

| Model | Observation | $m$ | $h$ | $U$ |
|---|---|---|---|---|
| [Folded normal](../../../univariateML-cpp/include/cppunivariate/distributions/foldnorm/README.md) | $\lvert X\rvert$ | fixed zero | parent $\mu$ | fair sign |
| [Bhattacharjee](../../../univariateML-cpp/include/cppunivariate/distributions/bhatt/README.md) | $X$ | $\mu$ | half-width $a$ | uniform on $[-1,1]$ |

Indeed $|\sigma G+hU|$ for the fair sign has the law of $|\sigma G+h|$.
For any symmetric density, taking absolute values and independently
restoring a fair sign are inverse operations on the laws. Thus every
Hellinger distance and testing comparison for folded normal can use
the symmetric lift. At $h=0$ we obtain the half-normal and the normal
respectively. These are attained members. We do not consider the
uniform face at $\sigma=0$.

Put $v=E U^2$, $D=3v^2-E U^4$ and
$B=(E U^6-15v E U^4+30v^3)/D^{3/2}$. Then

| Model | $v$ | $D$ | $B$ |
|---|---:|---:|---:|
| Folded normal | 1 | 2 | $16/2^{3/2}$ |
| Bhattacharjee | $1/3$ | $2/15$ | $(16/63)(15/2)^{3/2}$ |

Write
$$
 s^2=\sigma^2+vh^2,\quad t=h/s,\quad z=Dt^4,\quad
 Y=(X-m)/s .
$$
Here $s$ is the SD before folding, hence the RMS after folding.
With probabilists' Hermite polynomials $H_j$,
$E H_2(Y)=0$, $E H_4(Y)=-z$ and $E H_6(Y)=Bz^{3/2}$
by the even cumulants. These identities are exact. All $H_j$
used for folded data are even.

## The two-point metric

In one family let both laws approach the same zero-width member,
with $s\to s_0>0$. For $H^2=1-\int\sqrt{pq}$,
$$
 8H^2(P,P')=(\Delta m/s_0)^2+2(\Delta\log s)^2+
             (\Delta z)^2/24+o(\|\Delta q\|^2),\qquad
 q=(m/s_0,\log s,z).                                          \tag{1}
$$
Drop the first term with fixed center. In particular at fixed
$m,s$ the squared distance to the zero-width law is asymptotic to
$D^2 t^8/192$. This remains the sharp equivalent after minimizing
over the center and scale of that law. Indeed any near-minimizer
must have its normal parameters converging to the same limit by
the triangle inequality and identifiability from normal quantiles,
using the lift if needed. Then (1) gives the lower bound.

If $\sigma$ is held, put $w=(h/\sigma)^2$. Since
$\log(s/\sigma)=\log(1+vw)/2$ and $z=Dw^2/(1+vw)^2$, (1) becomes
$$
 8H^2(P,P')=(\Delta m/\sigma)^2+\tfrac12v^2(\Delta w)^2+
                 o((\Delta m/\sigma)^2+(\Delta w)^2).           \tag{2}
$$
Thus the nuisance scale absorbs a second-order change exactly when
it is free. Small Hellinger balls of radius $r$ in a sufficiently
small coordinate half-box have covering numbers of order
$(r/\varepsilon)^p$ for $0<\varepsilon\le r$, by Euclidean grids
and volume. Here $p$ counts the free coordinates, including width.

**Proof.** The density $p_t$ of $Y$ is a mixture of Gaussian kernels
with means $tU$ and variance $1-vt^2$. For signed $t$ near zero,
the density after translation and scaling is smooth in $m,\log s,t$.
Every derivative of fixed order is bounded by a polynomial times the
density on a small parameter box, by the boundedness of $U$ and
differentiation inside the mixture. Hence the derivatives of its
square root are bounded by a polynomial times a common Gaussian
envelope and are continuous in $L^2$.

The coefficient of $t^j$ in $p_t/\phi$ at zero is $H_j$ times
the coefficient of $u^j$ in $E\exp(uU-vu^2/2)$. Indeed take the
moment generating function at argument $y$, divide by $e^{y^2/2}$
and use $E[H_j(G)e^{yG-y^2/2}]=y^j$. The differentiated density
is Gaussian times a polynomial, so these identities determine it.
All odd coefficients and the second vanish. Taking the square root
through order seven gives
$$
 \sqrt{p_t}=\sqrt{\phi}
 \left(1-\frac{z H_4}{48}+\frac{B z^{3/2} H_6}{1440}\right)
          +O_{L^2}(z^2).                                      \tag{3}
$$
This Taylor expansion is in the smooth variable $t$, and its
remainder after one $t$ derivative is $O_{L^2}(|t|^7)$. Dividing
that derivative by $4Dt^3$ for $t>0$ proves continuous extension
of the $z$ derivative to zero. The other derivatives are continuous
directly. Thus the root density is $C^1$ in $q$ up to the boundary.
In reference units its derivative columns are $\sqrt\phi/2$
times $(H_1,H_2,-H_4/24)$. Integrate the derivative along the
segment joining the two coordinates and use Hermite orthogonality.
This yields (1) even for arbitrarily short chords relative to
the distance to the normal member. $\square$

These two-point calculations complement the pointwise
[folded-normal estimator theorem](2026-12-05-asymp-rateup-report.md#folded-normal-at-the-half-normal-truth)
and [Bhattacharjee likelihood proof](2026-12-13-normal-convolutions.md).

## Comparing two mechanisms with equal variance and kurtosis

Use magnitudes in both models, subtracting the **known** center
before folding Bhattacharjee. Equivalently compare the two
zero-centered symmetric lifts. The original signed Bhattacharjee
sample and the original nonnegative folded-normal sample have
different supports. The following comparison requires the stated
common representation.

Let $P$ use a fair sign, $Q$ a uniform component. Take $z,z'\to0$
and $s'/s\to1$. With $B_P,B_Q$ as above, put
$e=B_Q(z')^{3/2}-B_P z^{3/2}$. Then
$$
 8H^2(P,Q)=2\log^2(s'/s)+(z'-z)^2/24+e^2/720
       +o\big(\log^2(s'/s)+(z'-z)^2+z^3\big).                 \tag{4}
$$
Indeed first change parameters within $Q$ using the segment
linearization from (1), in units $s$, then compare at common $s,z$
by (3). Replacing the sixth-degree difference by $e$ costs
$o(|z'-z|)$ in the root norm. Orthogonality gives (4).

At matched $s,z$ set $L=B_Q-B_P\ne0$. Then
$H^2\sim L^2 z^3/5760$, also after optimizing over the other
model's nearby scale and shape. Any improvement needs both coordinate
differences $O(z^{3/2})$ by (4), so $e=L z^{3/2}+o(z^{3/2})$.
Thus two families with identical first-order metric at the common
member separate along matched paths at $n z^3\asymp1$, or widths
of order $n^{-1/12}$ in units of $s$.

**A sharp test on matched paths.** Suppose $z=z_n\to0$ and
$\sqrt n\,z^{3/2}\to\lambda\in(0,\infty)$. The minimum sum of the
two simple testing errors tends to
$$
 2\Phi\left(-|L|\lambda/(2\sqrt{720})\right).
$$
This limit is attained without supplying $s$ or $z$. Use the sample
RMS $\hat s$, $\hat z=(-\overline{H_4(X/\hat s)})_+$ and choose the
model whose $B\hat z^{3/2}$ is closest to $\overline{H_6(X/\hat s)}$.
All these statistics use only magnitudes.

To see attainment, bounded standardized moments and the triangular
array CLT give
$\sqrt n(\overline{H_6(X/s)}-B z^{3/2})\Rightarrow N(0,720)$.
Replacing $s$ by $\hat s$ costs $o_P(1)$ on this scale since
$\hat s/s-1=O_P(n^{-1/2})$ and the empirical derivative in relative
scale tends to $-E[G H_6'(G)]=0$, with tight second derivatives.
Likewise $\hat z-z=O_P(n^{-1/2})$, so the change in $z^{3/2}$
is $o_P(n^{-1/2})$. This gives the two limiting errors.

For optimality write $T=\sqrt{dQ/dP}-1$ for one observation in units
of $s$. By (3), $T/z^{3/2}$ approximates $L H_6/1440$ in $L^2(P)$
with error tending to zero. Indeed multiply by $\sqrt{p_t}$ and
use Gaussian domination for the polynomial term. Thus
$n E_P T^2\to J/4$ with $J=L^2\lambda^2/720$ and the array satisfies
Lindeberg by the approximation and bounded polynomial moments.
Consequently $\max_i|T_i|\to0$ and $\sum_i T_i^2\to J/4$ in
probability, the latter by truncating at $\epsilon$, bounding the
variance by $\epsilon^2 n E_P T^2$ and then sending $\epsilon$ to zero.
Since $2E_P T=-E_P T^2$, Taylor expansion of $2\sum_i\log(1+T_i)$
and the CLT give $N(-J/2,J)$ under $P$. Integrate the bounded continuous
function $\min(1,\exp x)$ to obtain the optimal sum of errors.
If $nz^3\to0$ or $\infty$, the optimal sum tends to one or zero,
respectively, by multiplication of affinities.

## Uniform confidence sets within a specified family

Allow all $s>0$, all compatible centers and $0\le vt^2\le1/2$.
This explicit region keeps a positive Gaussian component. With
$\sigma$ free use the vector $A=(H_2,H_4)$ at candidate $Y=(X-m)/s$,
whose mean is $(0,-z)$. With $\sigma$ held use $A=H_2$ at
$(X-m)/\sigma$, whose mean is $vw$. In either case prepend $H_1$
with mean zero if the Bhattacharjee center is free. Denote the
candidate mean by $g$, covariance by $V$ and dimension by $p$.
Retain every candidate in the region satisfying
$$
 n(\overline A-g)^TV^{-1}(\overline A-g)\le C.                  \tag{5}
$$
For folded data use the observed nonnegative magnitudes. Candidate
moments follow by polynomial expansion using Gaussian moments and
the two bounded mixing distributions.

With $C=\chi^2_{p,1-\beta}$, the supremum over this whole region of
the absolute joint coverage error from $1-\beta$ tends to zero.
With $C=p/\beta$, coverage is at least $1-\beta$ for every $n$.
Indeed the standardized law depends only on a compact shape range
and has uniformly bounded moments of every fixed order. The
covariance is continuous and uniformly positive definite, since a
nonconstant polynomial cannot be constant under a positive density
on an interval. Apply the triangular array CLT to whitened summands
along any sequence for the first result and Markov's inequality
for the second.

**Resolution.** Write $x=h/s,\ j=4$ when scale is free and
$x=h/\sigma,\ j=2$ when held. With empty diameter set to zero, the
width-coordinate diameter divided by
$$
 W_n(x)=\min\{n^{-1/(2j)},n^{-1/2}/x^{j-1}\}
$$
is uniformly tight, using infinity for the second term at zero.
Indeed the residuals in (5) are uniformly $O(n^{-1/2})$ at accepted
points and uniformly $O_P(n^{-1/2})$ at truth. A free center is
therefore within that standardized order of the sample mean.
With free scale, the empirical RMS about the fitted or held center
equals $s$ up to that relative order. Recentering at the sample
mean if free and rescaling by the resulting empirical RMS changes
the fourth Hermite average by that order, by the polynomial identity
and the bounded empirical fourth moments in candidate units. Thus
$z$ differs by $O_P(n^{-1/2})$ between truth and all retained points.
With held scale the analogous second-moment comparison gives this
bound for $w$. Now $|x'^j-x^j|$ is comparable to
$x^{j-1}|x'-x|+|x'-x|^j$ on the nonnegative half-line. This gives
the claim, also for physical $h$ in units of the true reference
scale since scale fluctuations above are at most root-$n$ order.

Near zero this order cannot be improved uniformly at error
$\beta<1/2$. Hold center and $s$ fixed with free Gaussian scale,
or center and $\sigma$ fixed with held scale. Increase $x^j$ by
$\epsilon/\sqrt n$ for a small fixed $\epsilon>0$. The widths
separate by order $W_n(x)$ and (1) or (2) bounds product total
variation by $\sqrt{2n}H\le C'\epsilon$. Any honest set must then
include both widths under the first law with limiting lower probability
at least $1-2\beta-C'\epsilon>0$.

These are mathematical confidence constructions. They require exact
candidate moments and allow empty sets. No result here asserts
numerical calibration, MLE coverage or optimal confidence lengths.
Inference with unknown family label near the matched paths in (4)
requires separate treatment.
