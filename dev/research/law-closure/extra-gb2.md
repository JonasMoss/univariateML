# Pointwise fits for the 18 additional GB2 and Feller–Pareto slices

[Slice index](slices.csv) · [Which laws occur](gb2.md) · [Held-scale boundary fits](extra-gb2-scale.md)

These are written results for exact likelihood maximization. With the
threshold held, subtract it and work on log excesses. This identifies
all the additional Feller–Pareto problems with GB2 problems. For positive
finite truth **all 18 have the regular global MLE law**. With shape2
held and scale free, the only additional nonconstant limits are the two
transformed gamma orientations, subject to the shape holds. At each such
truth, the exact fit selects the face with limiting probability one half.

## Mask list

Write $q,a,p,b$ for `shape1`, `shape2`, `shape3`, `scale` respectively.
Put $t=1/a$, $m=\log b$ and $Y=\log(X-\mu)$, with $\mu=0$ for GB2
and the held `min` for Feller–Pareto. In the table the shared mask is
the full GB2 hold and the part of the Feller–Pareto hold **in addition
to** `min`. The last two lines occur only in the Feller–Pareto additions.
All masks admit ordinary truth.

| Shared mask | Free coefficients in index order | Other nonconstant truths on the $Y$ axis |
|---|---|---|
| `scale` | $q,a,p$ | normal, asymmetric Laplace with knot $m$, right exponential starting at $e\ge m$, left exponential ending at $e\le m$ |
| `shape2` | $b,q,p$ | log gamma and reflected log gamma |
| `scale+shape1` | $a,p$ | left exponential ending at $m$ |
| `scale+shape3` | $q,a$ | right exponential starting at $m$ |
| `shape1+shape2` | $b,p$ | reflected log gamma with held $q$ |
| `shape2+shape3` | $b,q$ | log gamma with held $p$ |
| `scale+shape1+shape3` | $a$ | none |
| `shape1+shape2+shape3` | $b$ | none |
| `scale+shape1+shape2` (Feller–Pareto only) | $p$ | none |
| `scale+shape2+shape3` (Feller–Pareto only) | $q$ | none |

This follows from the [finite-threshold classification](gb2.md#finite-threshold-limits).
The [held-scale proof](extra-gb2-scale.md) treats the first, third and
fourth rows at their nonordinary truths. Weak point collapses are outside
the density model.

## Compactness and confinement

**Restriction lemma.** Take any subset of the coordinates of GB2 at a
fixed threshold and hold the remaining coordinates fixed. For iid data
from any nonconstant law in its weak closure, almost surely for every
$n\ge2$ the ordinary likelihood supremum equals a measurable maximum
over the nonconstant closure with full one-sided density at movable
contacts. Every sequence within $o_P(n)$ total log loss of this optimum
converges in probability to the true law in the following compactified
coordinates, allowing all representations of that law.

For independent unit-rate gamma variables,
$Y=m+t(\log G_p-\log G'_q)$. Set
$$
 D=\sqrt{\psi_1(p)+\psi_1(q)},\quad
 l=m+t(\psi(p)-\psi(q)),\quad s=tD,\quad
 w=\sqrt{\psi_1(p)}/D .
$$
Take the closure of the **restricted** image $(l,s,p,q,w)$ inside
$\mathbb R\times(0,\infty)\times[0,\infty]^2\times[0,1]$.
Here $l,s$ are log-excess mean and standard deviation. By the
[standardized representation](gb2.md#reduction-to-three-scales) the
law varies weakly continuously, even at the two ends of either shape.
Compact sets of $l,s$ therefore confine all remaining coordinates to
a compact chart. Any distinct representation of the same limiting law
gives the same density with the inclusive convention.

The [log-concave density bounds and joint upper semicontinuity](../evaluations/2026-12-13-gb2-consistency.md#density-control-including-moving-contact)
apply to this closed subset. In particular average log likelihood is
bounded above by
$$
 \log(C/s)-c\,\frac{1}{ns}\sum_i |Y_i-l|
$$
for absolute $C,c>0$. For a nonconstant sample, the mean absolute
deviation over all centers has a positive lower bound. The displayed
bound therefore tends to minus infinity as $s$ tends to zero or
infinity, and then excludes unbounded $|l|$ for bounded positive
scales. Compare with one ordinary fit. Upper semicontinuity gives a
maximum in the chart.

To see equality with the ordinary supremum, approximate any positive
closure value by ordinary points in the restricted image. In the interior
of a limit support the density convergence is locally uniform by the same
log-concavity argument. For an observation at a moving endpoint first
move that endpoint slightly outward, preserving all other limiting law
parameters. For free scale this is unrestricted. For held scale a right
exponential with $e>m$ allows $e$ to decrease toward $m$, and a left
exponential with $e<m$ allows the reverse. The only leftover contact
is an observation exactly at the held $m$, a null event under every
law considered. This proves the equality on a common full-probability
sample set. There the optimum value is measurable by countable dense
ordinary trials, and the graph of maximizers is Borel with nonempty
compact sections, giving measurable selection. Use arbitrary fallback
elsewhere.

Every possible log-excess truth has a finite first absolute moment and
integrable log density at truth by its explicit tails. Almost surely two
fixed separated intervals have empirical masses eventually bounded below
by positive constants. The displayed bound and the strong law for $|Y|$
and true log density then confine competitive fits to a common compact
set eventually for $o(n)$ log loss. At any convergent subsequence apply
upper semicontinuous Portmanteau to the empirical law times the point
mass at the converging chart point. Log density is bounded above on
the compact parameter set. Its limiting population value must reach
the true one, so relative entropy forces the same law. This proves
convergence to the set of true representations. For $o_P(n)$ loss,
pass to further subsequences with almost sure normalized loss tending
to zero. The same conclusion holds for a restricted comparison
containing truth, for instance maximization solely over the true face.

**Consequences for coordinates.** In the following limits use the face's
own coordinates when the winner lies exactly on it. The support, tail
orders and presence of a kink distinguish the types. In particular
an ordinary law has two finite nonzero exponential tail rates and
a smooth log density. The rates and the intervening sigmoid in its
log-density derivative identify the ordinary parameters.

* At right exponential truth $e+\operatorname{Exp}(R_0)$, $q\to0$,
  $s\to1/R_0$, $l\to e+1/R_0$ and $w\to0$. Hence on ordinary fits
  $t\to0$, $R=q/t\to R_0$, $t/p\to0$ and
  $m+t\log(1+p)\to e$. Indeed $t\sqrt{\psi_1(p)}\to0$ and
  $|\psi(p)-\log(1+p)|\le C(1+1/p)$.
  For asymmetric Laplace competitors at knot $m$ the left rate $L$
  tends to infinity and the right rate $R$ tends to $R_0$, with
  $m\to e$ from $l=m-1/L+1/R$. In particular at held scale such a
  competing face is possible only at $e=m$. For left exponential
  truth apply the same statements to $-Y$ with $p,q$ interchanged
  and $m$ negated.
* At asymmetric Laplace truth both shapes tend to zero, both weights
  survive, and the rates $p/t,q/t$ and knot $m$ tend to their true
  values. This follows from $t/p\sim sw$,
  $t/q\sim s\sqrt{1-w^2}$ and $l=m-t/p+t/q+o(1)$.
* At normal truth with held scale both shapes diverge. The mode
  $m+t\log(p/q)$ tends to the true mean and $t\sqrt{1/p+1/q}$
  tends to the true standard deviation by the digamma and trigamma
  expansions. In particular $t\to\infty$ and $p/q\to1$.
* At log gamma truth $\eta_0+t\log G_{p_0}$ with $t$ held,
  $q\to\infty$, $p\to p_0$ and $m-t\log q\to\eta_0$.
  In fact $s^2\to t^2\psi_1(p_0)$ and trigamma is strictly decreasing.
  The superexponential right tail distinguishes this orientation.
  For the reflected law use the same interchange as above.

## All ordinary truths

Use the [global restriction theorem](../asymptotics-coverage/gb2.md#a-global-restriction-theorem)
for every free block in the table. For clarity, in internal order
$(a,p,q,b)$ let $I$ be the one-observation score covariance
[given there](../asymptotics-coverage/gb2.md#application-to-both-families).
Let $A$ have the standard basis vectors of the indicated free block as
columns in reporting order. With probability tending to one the maximum
is uniquely attained in the ordinary family, and every measurable exact
choice and every $o_P(1)$ total log loss ordinary fit satisfies
$$
 \sqrt n(\hat u-u_0)\Rightarrow N(0,(A^\top I A)^{-1}).
$$
Indeed the likelihood gap on the positive orthant excludes all distant competitors
on every slice through truth. The compact local Hessian bound then gives
strict concavity and the usual score expansion on the free block. This
uses the fixed-threshold transformation, whose Jacobian cancels in all
likelihood differences. No asymptotic restriction of the *unconstrained
estimator* is needed.

## Transformed gamma truth with power held

This one theorem covers all nonordinary free-scale cases in the table.
Orient toward the log gamma truth. For the reflected truth replace
$(Y,m,p,q)$ by $(-Y,-m,q,p)$, write $\sigma=-1$, and otherwise take
$\sigma=1$. In these oriented coordinates $b=\exp(\sigma m)$ and
$t=1/a$ is held. The positive transformed observation $\exp(aY)$
has a beta-prime distribution of shapes $p,q$ and scale $\exp(am)$.
The surviving $p$ is free or held at $p_0$. The diverging $q$ must be
free.

Use $\lambda=am-\log q$ and $r=1/q$, with $r=0$ on the gamma face.
At truth $\exp(aY)=e^{\lambda_0}T$ with $T\sim\operatorname{Gamma}(p_0,1)$.
Write $v=(\lambda,p)$, omitting $p$ if held. Form the score and
information below at $p=p_0$. When $p$ is held remove the middle score
and its row and column from the information matrix.
$$
 S=\begin{pmatrix}T-p\\ \log T-\psi(p)\\
 T^2/2-pT+p(p-1)/2\end{pmatrix},\qquad
 I=\begin{pmatrix}
 p & 1 & p\\
 1 & \psi_1(p) & 1/2\\
 p & 1/2 & p(p+3)/2
 \end{pmatrix}.
$$
Let $Z\sim N(0,I)$ and define
$$
 W=Z_r-I_{rv}I_{vv}^{-1}Z_v,\qquad
 J=I_{rr}-I_{rv}I_{vv}^{-1}I_{vr},\qquad
 H_r=W_+/J,\qquad H_v=I_{vv}^{-1}(Z_v-I_{vr}H_r).
$$
Then $J=p(p+1)/2$ with $p$ held. With $p$ free subtract
$1/(4(\psi_1(p)-1/p))$ from this number. Both are strictly positive.

**Global law.** For the exact closed fit, with $L_G$ the best log
likelihood on the gamma face and $L_*$ the global value, jointly
$$
 \left(\sqrt n(\hat v-v_0),\sqrt n\hat r,
 \mathbf1_{\{\text{gamma face wins}\}},2(L_*-L_G)\right)
 \Rightarrow
 \left(H_v,H_r,\mathbf1_{\{W<0\}},W_+^2/J\right).
$$
Use arbitrary fallback coordinates on unrelated faces whose selection
probability tends to zero. The maximizing law is unique with probability
tending to one. The finite fit and gamma face each win with limiting
probability one half. On finite selection the joint conditional limit
includes
$$
 \left(\hat q/\sqrt n,\hat b\,n^{-\sigma/(2a)}\right)
 \Rightarrow
 \left(1/H_r,\exp(\sigma\lambda_0/a)H_r^{-\sigma/a}\right)
 \quad\text{given } W>0.
$$
On face selection the fitted log multiplier of $G_p^t$ in oriented
excess is $\hat\lambda/a$. For the original excess it is
$\sigma\hat\lambda/a$, with exponent $\sigma/a$.

**Proof.** In this case both the free and held shape versions use
the same half-space argument. We verify the derivative bounds for
the additional free coordinate. Put $z=\exp(aY-\lambda)$. The log
density of oriented $Y$ is
$$
 \log a+p\log z-V_{p,r}(z)-\log K(p,r),\qquad
 V_{p,r}(z)=(1+pr)\int_0^z\frac{dx}{1+rx},\qquad
 K(p,r)=\int_0^\infty z^{p-1}e^{-V_{p,r}(z)}\,dz .
$$
This follows directly from the beta-prime density at $r>0$ and
gives the gamma kernel at zero. On a compact interval
$0<p_-\le p\le p_+$, $0\le r\le r_*$, the first two derivatives of
$V$ in $p,r,\log z$ are bounded by $C(1+z^3)$ by differentiation
of the integral. Since $e^{-V}\le(1+r_*z)^{-1/r_*}$, taking
$1/r_*>p_++10$ dominates the integrands of $K$ and both derivative
orders by
$$
 C(z^{p_--1}+z^{p_+-1})(1+|\log z|^2)(1+z^6)(1+r_*z)^{-1/r_*}.
$$
This is integrable. The same bound after change of variable with
$\lambda$ in a fixed compact neighborhood justifies differentiating
normalization in all coordinates (use $z$ comparable to $\exp(aY)$).
The log Hessian has an integrable envelope at truth by gamma moments.
Thus the expected log Hessian is the negative score covariance, with
right derivatives at $r=0$.

At zero $\partial_r V=pz-z^2/2$. Differentiating gives the displayed
scores. Taking moments using $E T^x=\Gamma(p+x)/\Gamma(p)$ and its
first two derivatives gives $I$. No nonzero linear combination of the
retained functions can vanish on $(0,\infty)$, by the separate log,
linear and quadratic terms. Thus $I$ and its Schur complement are
positive definite.

The confinement lemma puts both the full and face fits in any small
fixed half-ball around truth with probability tending to one. The
uniform Hessian law of large numbers there follows from continuity and
the common integrable bound by a finite cover with small mean oscillation.
For a sufficiently small ball the negative average Hessian is uniformly
positive definite with probability tending to one. Strict concavity gives
uniqueness and comparison with truth against the $O_P(\sqrt n)$ score
gives root-$n$ localization. Taylor expansion on bounded rescaled sets
and the score CLT reduce optimization to
$h^\top Z-h^\top I h/2$ on $h_r\ge0$, whose unique solution and gain
over $h_r=0$ give the stated limits. For the exact decision the restricted
score equation gives normalized inward score
$$
 n^{-1/2}\sum_i (S_{r,i}-I_{rv}I_{vv}^{-1}S_{v,i})+o_P(1)
$$
at the best face fit. Strict concavity selects that fit precisely when
this is nonpositive on the localization event. Its limiting value $W$
is centered normal of variance $J$, so ties vanish and the sign
converges jointly. Finally substitute $am=\lambda+\log q$ to recover
the original scale. This establishes the two orientations under all
listed holds.
