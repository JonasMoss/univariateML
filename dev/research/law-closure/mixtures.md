# Weak closures for nine families, including normal mixtures

This is a written classification of probability laws on the original
observation space. Each rule applies to **every subset of held coefficients**
at admissible values, even for the twelve additional NIG fitting masks
outside the [base atlas](../existence-atlas/atlas.csv). See the
[global NIG results for these holds](extra-nig.md). A fully held model
is a singleton. Include the ordinary members in every list. Holds apply
throughout a sequence, so a coordinate that has to diverge cannot be held.

In the proofs pass to subsequences of shape coordinates on their extended
axes. For a standardized variable converging to a nonconstant limit, a
tight affine image requires bounded multipliers and translations. Indeed two
separated intervals retain positive mass, ruling out unbounded multipliers,
and tightness then bounds the translations. Subsequence limits have the
limiting affine law, possibly a point mass at multiplier zero. The argument
allows mixed discrete and continuous limits. Applied to every subsequence,
these tests are also necessary and sufficient for a sequence to converge
to a given law. Every subsequence must have a further subsequence giving
that law. All the scalings below are positive before taking the limit.

## What the pointwise map misses

Compare with [Level II](../asymptotics-coverage/global.csv). The column of
additional laws lists nonconstant truths without a dedicated row **in the
same fitting mask**. This comparison excludes fully held evaluations and
the twelve additional NIG masks. The proofs below give all point masses
separately, including continuous-family collapses outside Level II.

| Family | Additional nonconstant closure laws on inventoried masks |
|---|---|
| `fatigue` | All free admits every normal and every translated half-atom mixture in (1). Holding only $\mu$ still admits (1) at that threshold. |
| `bhatt` | None. At held $a=0$ the model is already Gaussian. |
| `emg` | Normal with $\mu$, $\sigma$ or both held. Translated exponential with $\mu$, $\lambda$ or both held. |
| `foldnorm` | None. Holding $\mu=0$ fixes the half-normal submodel. |
| `invgauss` | Lévy with both free or with shape held. |
| `pig` | Poisson–Lévy with both free or positive shape held. Zero shape held gives only the zero atom. |
| `nig` | Oriented positive-rate inverse Gaussian with $\mu$ held. The [joint Lean law](../../lean/Asymptotics/Families/NIGIGHeldGlobal.lean) includes the [refitted likelihood ratio](../evaluations/2026-12-13-nig-ig.md). |
| `gompertz` | None. |
| `sgomp` | None. Holding $\eta=0$ fixes the exponential submodel. |

The comparison concerns truth coverage. A law may lose every finite-sample
likelihood comparison and still occur here. In particular the Lévy mixture
is [strictly dominated at every positive count sample](../evaluations/2026-11-25-pig-math-report.md).
The [infinite-mean theorem](levy.md) gives estimator laws for the four
Lévy and Poisson–Lévy cases. The [held EMG analysis](held.md) covers
the six additional convolution cases.

## Birnbaum–Saunders

With $Z$ standard normal, put
$H(z)=(\sqrt{1+z^2/4}+z/2)^2$. The residual
$\sqrt{(X-\mu)/\beta}-\sqrt{\beta/(X-\mu)}=\alpha Z$ gives
$X=\mu+\beta H(\alpha Z)$. Three charts suffice.

* At finite positive limiting $\alpha$ the location and multiplier are
  $\mu,\beta$. Positive limiting scale gives an ordinary member.
* At $\alpha\to0$, $(H(\alpha Z)-1)/\alpha\to Z$ almost surely.
  The location and multiplier are $\mu+\beta,\alpha\beta$. A
  nonconstant limit requires $\beta\to\infty$ and $\mu\to-\infty$,
  hence all three free. To obtain $N(m,s^2)$ set
  $\beta=s/\alpha$ and $\mu=m-\beta$.
* At $\alpha\to\infty$, $H(\alpha Z)/\alpha^2\to(Z_+)^2$ almost
  surely, with $Z_+=\max(Z,0)$. The location and multiplier are
  $\mu,\alpha^2\beta$. For finite limiting location $m$ and positive
  limiting multiplier $h$ the law is
  $$
       \tfrac12\delta_m+\tfrac12\mathcal L(m+h\chi^2_1).      \tag{1}
  $$
  Both $\alpha,\beta$ must be available to vary, with $\mu$ either
  free or held at $m$. Set $\beta=h/\alpha^2$ and $\mu=m$.

For clarity, the complete sets of atom locations are as follows.

| Held | Atom locations |
|---|---|
| none, $\alpha$ alone, or $\beta$ alone | $\mathbb R$ |
| $\mu$ alone | $[\mu,\infty)$ |
| $\alpha,\mu$ | $\{\mu\}$ |
| $\beta,\mu$ | $\{\mu+\beta\}$ |
| $\alpha,\beta$ | none |

These follow by setting the chart multiplier to zero in the limit.
For example at held $\mu$, positive offsets follow by fixing $\beta$ at
the offset and sending $\alpha$ to zero. Vanishing $\beta$ at fixed
shape gives zero offset. At held $\beta$ alone translate the collapsing
small-shape law.

Under fixed truth (1) with threshold held at $m$,
the sample contains $m$ with probability $1-2^{-n}$. Every ordinary
likelihood is then zero using the dossier endpoint convention. A fit
including (1) would require a separate likelihood specification for
the mixed law. With all coordinates free, the unrestricted ordinary
likelihood [remains unbounded](../asymptotics-coverage/fatigue.md) at
every nonempty sample, including under the additional normal and mixed
truths.

## Two convolutions and the folded normal

Take independent $Z\sim N(0,1)$, $U\sim\mathrm{Unif}[-1,1]$ and
$E\sim\mathrm{Exp}(1)$ with unit rate. For the convolutions the closure
rule is to retain the finite location and allow each free nonnegative
multiplier to reach zero. Apply any holds literally.

* **Bhattacharjee** has $X=\mu+\sigma Z+aU$. At $a=0$ the normal
  is already a member. At $\sigma=0<a$ the law is uniform about $\mu$
  with half-width $a$. Both zero give $\delta_\mu$, available precisely
  with $\sigma$ free and $a$ free or held at zero.
* **Exponentially modified Gaussian** has
  $X=\mu+\sigma Z+\tau E$ with $\tau=1/\lambda$.
  At $\tau=0<\sigma$ it is normal. At $\sigma=0<\tau$ it is a
  translated exponential. Both zero give $\delta_\mu$ and require
  $\sigma,\lambda$ free. A held location on the exponential face fixes
  the support endpoint. On the normal face it fixes the mean.

To see necessity divide the noise by the larger multiplier and extract
a convergent pair of ratios. At least one ratio is one, giving a
nonconstant limit. The affine argument bounds both multipliers and
the location. All stated values are approached directly. The fourth
cumulant $-2a^4/15$ or third cumulant $2\tau^3$ identifies the second
multiplier, then variance and mean identify the rest.

For **folded normal** use $X=|\mu+\sigma Z|$ with $\mu\ge0$. Tightness
of the absolute value gives tightness of the unfolded normal. Hence
the only added limits have $\sigma\to0$, giving $\delta_m$ at any
allowed $m=\lim\mu\ge0$, and require $\sigma$ free. The half-normal
at $\mu=0$ is already included. The second moment and the fourth
moment minus three times the squared second moment ($-2\mu^4$)
identify the parameters.

## Inverse Gaussian and its Poisson mixture

Write $M>0$ for the mean parameter and $\lambda>0$ for shape.
For an inverse Gaussian $Y$ its negative log Laplace transform is
$$
 D(s)=\frac{2s}{1/M+\sqrt{M^{-2}+2s/\lambda}},\qquad s>0 .
$$
This follows by integrating the density using the Gaussian integral
$\int_0^\infty y^{-3/2}e^{-A/y-By}\,dy
=\sqrt{\pi/A}\,e^{-2\sqrt{AB}}$ for $A>0,B\ge0$.
For the count mixture $X\mid Y\sim\mathrm{Pois}(Y)$ the pgf at
$z\in[0,1)$ is $\exp[-D(1-z)]$. Shape zero in the count family
means $Y=0$ regardless of $M$.

Pass to extended limits of $M,\lambda$ and retain the held values.
The following table is exact by the continuity theorems for Laplace
transforms and pgfs. The last line has transform zero at every fixed
positive argument (pgf zero below one), impossible for a probability
law on the stated space.

| Limiting coordinates | Inverse Gaussian | Count mixture |
|---|---|---|
| Either zero, including opposite infinity | $\delta_0$ | $\delta_0$ |
| Both finite and positive | ordinary | ordinary |
| $M=m\in(0,\infty)$, $\lambda=\infty$ | $\delta_m$ | $\mathrm{Pois}(m)$ |
| $M=\infty$, $\lambda=h\in(0,\infty)$ | Lévy of shape $h$ | Poisson–Lévy of shape $h$ |
| Both infinite | no tight limit | no tight limit |

The Lévy law has $D(s)=\sqrt{2hs}$. Its density is $g_{h,0}$ below.
All limits are realized by direct substitution along sequences. In
particular a positive held shape allows infinite mean and the zero atom,
while a positive held mean allows the zero atom by vanishing shape.
A fixed shape of zero in the count family makes the nominal mean
unidentified. At positive finite $M$, $D'(0)=M$ and
$D''(0)=-M^3/\lambda$ distinguish all positive shapes and the
infinite-shape endpoint. Infinite mean is distinguished by the square
root at zero. These comparisons also apply through the pgf, and account
for all aliases at the zero atom.

## Normal inverse Gaussian on every held slice

Let $\gamma=\sqrt{\alpha^2-\beta^2}$, $\eta=\delta\gamma$. The
[two compact shape charts](../evaluations/2026-12-13-nig-global.md#two-shape-charts)
prove convergence of the standardized densities in $L^1$ up to every
edge. We use that result for the unrestricted family and impose the
coordinate equations separately, including holds on $\alpha$ or $\delta$.
For reference the chart tests are

* $\eta\le1$. The centre and multiplier are
  $c=\mu$, $s=\delta+|\beta|\delta^2$. Extract limits of
  $r=\beta\delta^2/s\in[-1,1]$ and $\eta$.
* $\eta\ge1$. The centre and multiplier are
  $c=\mu+\delta\beta/\gamma$ and $s^2=\delta\alpha^2/\gamma^3$.
  Extract limits of $k=1/\sqrt\eta$ and $w=\beta/\alpha$.
  With $d=\sqrt{1-w^2}$ the inverse equations are
  $$
   \delta=sd/k,\quad \alpha=1/(sd^2 k),\quad
   \beta=w/(sd^2 k),\quad \mu=c-sw/k .
  $$

In either chart tightness forces bounded $c,s$ and vanishing $s$ gives
only a point mass. For positive limiting $s$, the small-product chart
with $|r|<1$ yields finite coefficients (allowing equality on the
boundary), and $|r|=1$ gives one-sided laws. In the large-product chart
$k=0$ gives a normal for every limiting $w$. At $k>0$ one obtains an
ordinary member for $|w|<1$ and a one-sided law for $|w|=1$.
The [tail and support tests](../evaluations/2026-12-13-nig-global.md#identifying-the-law-and-imposing-the-holds)
identify the limiting law in each class.

**Finite coefficients.** Take $\delta>0$, finite $\mu$, and
$\alpha\ge|\beta|$ with all holds matched.

* At $\alpha=\beta=0$ one gets Cauchy with location $\mu$ and scale
  $\delta$. This requires $\alpha$ free and $\beta$ free or held at zero.
* At $\alpha=|\beta|>0$ one gets the corresponding skew-Cauchy side.
  At least one of $\alpha,\beta$ must be free. Approach from larger
  $\alpha$ if free, otherwise take $\beta$ toward the signed boundary
  from inside. A held nonzero $\beta$ fixes the sign and magnitude.

**One-sided laws.** These are $m+\epsilon Y$ with $\epsilon=\pm1$,
where $Y>0$ has density
$$
 g_{h,t}(y)=\sqrt{h/(2\pi y^3)}
       \exp\{\sqrt{2ht}-h/(2y)-ty\},\qquad h>0,\quad t\ge0 .
$$
Positive $t$ gives inverse Gaussian with shape $h$ and mean
$\sqrt{h/(2t)}$. Zero gives Lévy. Both require $\alpha,\beta,\delta$
free, with $\mu$ free or held at $m$. Indeed the one-sided chart
boundaries force $\alpha\to\infty$, $\alpha\delta^2\to h$,
$\alpha-|\beta|\to t$, $\operatorname{sign}\beta\to\epsilon$
and $\mu\to m$. Conversely set $\delta^2=h/\alpha$,
$\beta=\epsilon(\alpha-t_\alpha)$ for positive $t_\alpha\to t$,
and $\mu=m$.

**Normal laws.** For $N(m,s_0^2)$, $s_0>0$, necessarily
$k\to0$, $s\to s_0$, $c\to m$, forcing $\alpha$ free.
The remaining conditions are exact.

* If $\delta$ is free, the only further restriction occurs when both
  $\mu,\beta$ are held. Then $m=\mu+\beta s_0^2$, since bounded
  $\beta$ forces $w\to0$ and $c-\mu=\beta s^2d^2$.
  For sufficiency choose fixed finite $\mu,\beta$ satisfying this
  equation and all holds. Let $\gamma\to\infty$,
  $\alpha=\sqrt{\gamma^2+\beta^2}$ and $\delta=s_0^2\gamma$.
* If $\delta$ is held, **both $\mu$ and $\beta$ must be free**.
  Indeed $d=\delta k/s\to0$ forces $|w|\to1$ and both coefficients
  diverge in magnitude. Conversely set $s=s_0$, $c=m$,
  $d=\delta k/s_0$, $w=\sqrt{1-d^2}$ for small $k\downarrow0$ and
  use the inverse equations. This gives every such normal despite the
  fixed physical scale.

**Atoms.** The law $\delta_x$ is accessible precisely when both tests hold.

1. At least one of $\alpha,\delta$ is free.
2. The location is free or held at $x$, or both $\alpha,\beta$ are free.

For necessity the small-product chart with $s\to0$ forces
$\delta\to0$, $\mu\to x$. In the large-product chart $s\to0$ forces
$\alpha\to\infty$, and bounded tilt gives $c-\mu=\beta s^2d^2\to0$.
For sufficiency at matching location let $\delta\to0$ with finite
admissible shapes if possible. Otherwise keep $\delta$ fixed and let
$\alpha\to\infty$ at finite tilt. For a prescribed mismatch $x-\mu$
choose a fixed admissible $\delta$ and $w\in(-1,1)$ with
$\delta w/\sqrt{1-w^2}=x-\mu$. Set $\beta=w\alpha$ and
$\alpha\to\infty$. The mean is exactly $x$ and the variance vanishes.

## Two Gompertz families

For **Gompertz**, $X=\log(1+cE)/b$ with $c=b/a$ by inversion of
the cumulative hazard. If $c$ tends to a finite nonnegative value,
standardize by $1/a$. The shape $\log(1+cE)/c$ converges to a
nonconstant variable, using $E$ at zero. Thus positive finite
limiting $a$ gives an ordinary member or, at $c=0$, an exponential
of that rate. The latter requires $b$ free. Diverging $a$ gives the
zero atom. At $c\to\infty$ write
$$
 X=(\log c)/b+\log(E+1/c)/b .
$$
The random term before division tends to $\log E$. Tightness forces
$b\to\infty$ and bounded $(\log c)/b$, so only atoms remain.
With both free every $x>0$ is possible by $a=b e^{-bx}$ as
$b\to\infty$. Holding $a$ instead yields only zero as an atom by
the same large-$b$ limit. With $b$ held only zero is possible via
$a\to\infty$. The finite hazard $a e^{bx}$ identifies both
coefficients including $b=0$.

For **shifted Gompertz**, $bX$ has cdf
$(1-e^{-y})\exp(-\eta e^{-y})$ for $y\ge0$. A finite limit of
$\eta$ gives a nonconstant standardized law, including the exponential
at $\eta=0$. Positive finite limiting $b$ preserves these members,
and $b\to\infty$ gives zero. When $\eta\to\infty$,
$bX-\log\eta$ tends to standard Gumbel by the cdf. Tightness again
forces $b\to\infty$ and bounded $(\log\eta)/b$. With both free
every positive atom location $x$ is achieved by $\eta=e^{bx}$,
and zero by fixed $\eta$. With $\eta$ held only the zero atom is
possible. With $b$ held no collapse is possible. The survival tail
$(1+\eta)e^{-bx}(1+o(1))$ identifies the two coefficients.

Thus the exponential law is shared by both Gompertz families and the
zero-threshold exponential face of the modified Gaussian. Normal laws
recur in the two convolutions, fatigue and NIG. At matching orientation
and threshold, the one-sided NIG limits coincide with the inverse
Gaussian and its Lévy boundary. These identifications concern laws
only. Fitting the surrounding families can give different estimator
limits at the same law.
