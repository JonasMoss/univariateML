# Global GED and SGED fits at uniform truth

Written proof, 13 December 2026. This completes the global argmax step
in four rows of the [rate report](2026-12-06-asymp-rate2-report.md).
The [Lean proofs of 17 December](../asymptotics-coverage/written.md#uniform-ged-and-fixed-skew-sged)
give the joint estimator, selection and gain laws for the first three
rows on any bounded nondegenerate interval. For the last row, the [held-mean Lean theorem](../../lean/Asymptotics/Families/SgedMeanIid.lean)
covers (4)–(6) in the skew fraction coordinate and gives vanishing
probability of exact uniform selection. Strict bounds on the probability
of zero limiting temperature and the finer half-family decisions below
remain written for that row. For the first three rows the positive
probability of a uniform limit remains written and the Lean reports
omit some auxiliary endpoint coordinates in (4).

| Family | Held | Uniform atlas limit | Result here |
|---|---|---|---|
| GED | none | 2 | global law including exact uniform selection |
| SGED | $\xi$ | 10 | same, for every fixed $0<\xi<\infty$ |
| SGED | mean and $\xi$ | 17 | same, with the reported mean constraint |
| SGED | mean | 1 | global law including the limiting skew fraction |

The first three rows all admit a hard
uniform winner with strictly positive limiting probability. The last
line has a different interpretation. The scaled reciprocal shape can
converge to zero even though a finite-shape half-GED strictly beats the
uniform for almost every sample. The last section treats exact face
selection in this case separately.

## Estimator and coordinates

Take iid uniform data on $[a,b]$, $B=b-a>0$, and transform once to
$X_i\in[0,1]$ by the true endpoints. The true reported mean and SD in
original units are $\mu_0=(a+b)/2$ and $\sigma_0=B/\sqrt{12}$.
All holds are at truth, with the fixed skew an arbitrary positive
constant since the uniform law does not identify it.

Use the global maximum in the closure for
[GED](../../../univariateML-cpp/include/cppunivariate/distributions/ged/README.md)
or [SGED](../../../univariateML-cpp/include/cppunivariate/distributions/sged/README.md),
with fitted shape $1\le\nu\le\infty$. Include uniform intervals
with their endpoints allowed, and for free skew include translated
half-GEDs with the join allowed. This convention gives the limiting
supremum at contact. A result for the closed maximum need not mean
attainment with finite interior parameters. We make no statement
about a numerical solver.

Write $W$ for total kernel width, $c$ for the join, $w_L=w=1/(1+\xi^2)$
and $w_R=1-w$ for the two width fractions, with $w=1/2$ for GED.
The physical kernel endpoints are $c-wW$ and $c+(1-w)W$. Write them
as $-d_L/n$ and $1+d_R/n$. Introduce
$$
 r=1/\nu,\quad t=nr,\quad p_j=w_jt,\qquad
 H(r)=\frac{\Gamma(1+2r)}{\Gamma(1+r)},\quad
 G(r)=\frac{\Gamma(1+2r)}{\Gamma(1+r)^2},\quad
 K(r)=H(r)^{1/r},\quad K(0)=k=e^{-\gamma},
$$
where $\gamma$ is Euler's constant. At the same join, replacing $W$ by $\lambda=H(r)W$ gives the alternative
endpoints
$$
 -z_L/n=c-w\lambda,\qquad
 1+z_R/n=c+(1-w)\lambda,\qquad
 \lambda=1+(z_L+z_R)/n.                                      \tag{1}
$$
Their midpoint is exactly the reported mean, by integration of
the two kernels (the mean is $c+(1-2w)H(r)W/2$). Thus **holding the
mean means $z_L=z_R$**, also at a half-family endpoint. In these
coordinates $d_j=z_j+nw_j\lambda(1/H(r)-1)$.

For edge $j=L,R$ write $Y_{ji,n}$ for the increasing order statistics
of $nX_i$ or $n(1-X_i)$ respectively. At $t>0$ the log likelihood
relative to the true uniform is
$$
 L_n=-n\log\lambda+n\log G(t/n)-K(t/n)\sum_j S_{jn},\qquad
 S_{jn}=\sum_{i=1}^n
 \left[1-\frac{t(Y_{ji,n}+z_j)}{n p_j\lambda}\right]_+^{n/t}.
                                                               \tag{2}
$$
For $p_j=0$ impose $Y_{j1,n}+z_j\ge0$ and put $S_{jn}=0$.
For $t=0$ impose both constraints and use $-n\log\lambda$.
Indeed the normalized distance from the join on side $j$ is the
positive part in (2) times $H(r)$, and the density normalizer is
$W\Gamma(1+r)$. The positive parts handle changes of side exactly.
Compare [the original endpoint chart](../../lean/Asymptotics/Families/Rate2EndpointCriterion.lean)
and [the mean constraint](../../lean/Asymptotics/Families/Rate2MeanConstraint.lean).

## Limit law

Independently on each side take the successive arrivals
$E_{j1},E_{j2},\ldots$ of a unit-rate Poisson process on the positive
half-line. Write $E_j=E_{j1}$, $m=\min(E_L,E_R)$. Define
$$
 f_j(z,p)=
 \begin{cases}
 -z-k\sum_{i\ge1}\exp(-(E_{ji}+z)/p),&p>0,\\
 -z,&p=0,\ z\ge-E_j,\\
 -\infty,&p=0,\ z<-E_j .
 \end{cases}                                                  \tag{3}
$$
Maximize $F=\sum_j f_j(z_j,p_j)$ over real $z_j$, $p_j\ge0$.
Impose $z_L=z_R$ if the mean is held, and $(p_L,p_R)=(w,1-w)t$
for some $t\ge0$ if the ratio is fixed. Denote the almost surely
unique maximizer by $(Z_L,Z_R,P_L,P_R)$, set $T=P_L+P_R$, and
write $F_*$ for its value. The hard competitor has value $F_0=E_L+E_R$
for a free mean and $F_0=2m$ for a held mean.

**Theorem.** For any measurable choice of global closed maximizer,
jointly with the first arrivals $Y_{j1,n}\Rightarrow E_j$ and the
centered best hard log likelihood $L_{n,0}\Rightarrow F_0$, we have
$$
 (\widehat z_j,\widehat p_j,\widehat d_j)_{j=L,R},\quad
 n/\widehat\nu,\quad L_n(\widehat\theta)-L_{n,0}
 \quad\Longrightarrow\quad
 (Z_j,P_j,Z_j+\gamma P_j)_{j=L,R},\quad T,\quad F_*-F_0 .
                                                               \tag{4}
$$
In particular the reported coefficients satisfy
$$
 \frac nB(\widehat\mu-\mu_0,\widehat\sigma-\sigma_0)
 \quad\Longrightarrow\quad
 \left(\frac{Z_R-Z_L}{2},\frac{Z_L+Z_R}{\sqrt{12}}\right).
                                                               \tag{5}
$$
With fixed ratio the exact uniform selection indicator converges
jointly to $\mathbf 1_{\{T=0\}}$. The probability of a tie between
uniform and finite shape goes to zero. The limiting hard probability
is strictly between zero and one.

With only the mean held, the fitted left fraction has the joint limit
$$
 W_*=
 \begin{cases}
 P_L/T,&T>0,\\
 0,&T=0,\ E_L<E_R,\\
 1,&T=0,\ E_R<E_L .
 \end{cases}                                                  \tag{6}
$$
This gives the extended skew limit $\sqrt{(1-W_*)/W_*}$, using
infinity at zero. Here too $0<\Pr(T=0)<1$. In (6) the fitted skew
at a sample uniform tie can be assigned any convention.

### Free mean and fixed skew

One can compute the law by a **scalar** optimization. For $p>0$ put
$A_j(p)=\sum_i\exp(-E_{ji}/p)$. The unique optimal $z$ is
$p\log(k A_j(p)/p)$ by strict concavity in $z$. At zero it is $-E_j$.
The optimized value is
$$
 g_j(0)=E_j,\qquad g_j(p)=p(\gamma-1+\log p-\log A_j(p)).
                                                               \tag{7}
$$
Maximize $g_L(wt)+g_R((1-w)t)$ for $t\ge0$. The hard selection event
is precisely that no positive $t$ improves on $E_L+E_R$, up to a null
set. For example only $t\ge1$ need be tested, since
$g_j(p)-E_j\le p(\gamma-1+\log p)$. Selection, $T$, and the gain
over the hard candidate depend only on the arrival gaps following
the first arrivals. They are independent of $(E_L,E_R)$.
Thus conditional on a hard win the two endpoint errors still come
from independent unit exponentials. No such independence is assumed
in the held-mean experiment.

## Proof

### 1. Global existence and localization

For a nonconstant sample the closed maximum exists. At fixed $n$,
on any upper level at least as good as the hard fit, $W$ stays bounded
above by the normalizer. If $W$ tends to zero, one observation has
distance from $c$ at least half the sample range. Its penalty is at
least that distance divided by $W$ once this exceeds one, because
$\nu\ge1$. The likelihood therefore tends to minus infinity.
The same argument bounds $c$ for bounded widths. Uniform or
half-family infeasibility counts as minus infinity. The criterion is
upper semicontinuous on the resulting compact region in $(c,W,r,w)$.
At $r\to0$ a strict support violation makes the penalty diverge,
and otherwise discarding nonnegative penalties gives the upper bound.
The corresponding argument applies at a vanishing width fraction.
On the uniform face retain only the best enclosing interval. It has
$z_j=-Y_{j1,n}$ for free mean and $z_j=-m_n$ for held mean, where
$m_n=\min_jY_{j1,n}$. This also proves the hard value assertion.
Measurable selections can for example be made separately on the
uniform face, each half-family face and the interior, exhausting each
by compact boxes. On finite-shape boxes continuity holds on the closed
feasible graph of the stratum. The measurable maximum theorem there,
followed by the first box attaining the overall supremum, suffices.

The [uniform localization theorem](../../lean/Asymptotics/Families/Twopiece3SgedUniformTight.lean)
`competitive_coordinates_tight` gives $O_p(1)$ bounds on $d_L,d_R,t$
simultaneously for **all** finite shapes $\nu\ge1$, open ratios and
positive widths achieving $L_n\ge0$. It applies to GED by symmetry.
For competitive half-family candidates we can use approximation
because the best enclosing hard interval has strictly positive relative log
likelihood almost surely. At fixed $n,t>0$ approximate a half-family
candidate by open ratios in (1), increasing both $z_j$ by $\epsilon$
and taking the vanishing fraction $o(\epsilon)$. The hard side then
contributes zero for sufficiently small $\epsilon$, including at
contact. The other terms converge, preserving strict positivity and
any strict violation of a proposed coordinate bound. The hard fit
itself is tight by the sample extremes. Since $H(r)=1-\gamma r+O(r^2)$,
the bounds imply tightness of the $z_j$ as well. This uses a global
competitive-set bound, without assuming a local optimizer is global.

### 2. Coupling and objective comparison

Use the exponential spacing representation of the ordered uniform
sample. For its $n+1$ spacings take the first $\lfloor(n+1)/2\rfloor$
independent exponential increments from the left process, then the
remaining number of increments from the right process in reverse
order, starting that process at its first increment before reversal.
Divide by the total sum. This has the required law by the constant
density of normalized exponential spacings on the simplex. If needed,
randomly permute the observations to obtain the unordered iid sample.
The total divided by $n$ tends to one almost surely. For fixed $i$,
$Y_{ji,n}\to E_{ji}$, and almost surely eventually
$Y_{ji,n}\ge i/4$ for every sufficiently large $i\le n$ on both
sides. Indeed apply the strong law to prefix sums up to half the
sample and monotonicity beyond that half (the midpoint depth divided
by $n$ tends to $1/2$). This coupling is an alternative to
[the joint path law](../../lean/Asymptotics/Families/Rate2FullEdgePath.lean)
and [the power approximation](../../lean/Asymptotics/Families/Rate2EdgePowerApprox.lean).

Work pathwise along any bounded convergent sequence of coordinates.
For $p_j$ tending to a positive value, (2) tends termwise to the
exponential sum in (3), and the tails are summably bounded since
$[1-u]_+^{n/t}\le e^{-nu/t}$. This proves compact uniform convergence
away from zero by the sequential criterion. Also $n\log G(t/n)=O(t^2/n)$.
For $p_j\to0$ and $z_j<-E_j$ in the limit, a positive $p_j$ leads to a
diverging first penalty by Bernoulli's inequality, with lower bound
$1+\epsilon/(p_j\lambda)$ for a fixed positive violation $\epsilon$.
Otherwise that candidate is infeasible. For $z_j\ge-E_j$ discard
the penalty. Thus the limiting upper bound is always (3).

Conversely every feasible point has a sequence attaining (3).
Keep its positive temperatures and set its zero temperatures exactly
to zero. Increase both $z_j$ by the largest positive sample violation
on the hard sides, or zero if none. This increment vanishes. It
preserves the mean constraint, and the positive terms converge as
before. If both temperatures are zero this is a uniform candidate.
This argument avoids pointwise evaluation of a positive power at a
limiting contact.

### 3. Existence and uniqueness of the limiting maximizer

The upper bound (7) applies also to constrained fits. As $p\downarrow0$
the first arrival dominates $A_j(p)$, giving continuity of $g_j$ at
zero. As $p\to\infty$, $A_j(p)/p\to1$ by comparison with geometric
sums using $E_{ji}/i\to1$. Thus $g_j(p)/p\to\gamma-1<0$.
Temperatures on a competitive level are bounded. Each $z_j$ is
bounded there as well, by $-z_j$ in one direction and the first
exponential penalty or hard constraint in the other. Upper
semicontinuity gives existence.

Here is one uniqueness argument covering all the constraints. Vary
the second and third arrivals on each side, holding the first and
fourth and all further arrivals fixed. Conditionally these four
coordinates have a density on the two ordered triangles. The global
maximum value is nondecreasing in each coordinate. Its partial
derivatives exist and are finite almost everywhere by one-variable
monotone differentiation and Fubini. The value is measurable, e.g.
by rational approximation within each stratum with strict slack
at hard inequalities, then passage to contact. At such a point each
maximizer has the same derivatives in these coordinates as the value
because its fixed-parameter objective touches the value from below on both
sides, with unchanged feasibility. The two derivatives on side $j$
are zero if $p_j=0$ and otherwise equal
$$
 \frac{k}{p_j}e^{-(E_{ji}+z_j)/p_j},\qquad i=2,3.
$$
Their ratio identifies every positive $p_j$, then either derivative
identifies $z_j$. Any remaining hard displacement is forced by the
mean constraint or maximized at its smallest feasible value. This
proves uniqueness, including the hard comparison. For fixed ratio
and free mean see also
[`fixedRatioGlobal_unique`](../../lean/Asymptotics/Families/Twopiece4TwoEdgeProfile.lean).

### 4. Transfer to the fitted parameters

On the coupling, any bounded subsequence of maximizing coordinates
has only the unique limit from step 3 as a possible accumulation
point. Indeed compare to a recovery sequence for that optimum in
step 2 and apply the upper bound at any convergent subsequence.
The values converge too. For each deterministic compact box, the
event of a maximizer inside it differing from this limit by more
than $\epsilon$ thus has probability tending to zero. Step 1 lets
the boxes increase, giving convergence in probability on the coupling
and hence (4) in law. This works simultaneously for competing global
selections. All subsequent pathwise statements about bounded
subsequences transfer the same way.

For the SD, the [moment identities](../../lean/Asymptotics/Families/Twopiece3SgedUniformChart.lean)
give the variance in normalized units as
$$
 W^2\left\{J(r)w(1-w)+\big[J(r)-H(r)^2/4\big] (1-2w)^2\right\},\qquad
 J(r)=\frac{\Gamma(1+3r)}{3\Gamma(1+r)}.
$$
The braces are $(1-2\gamma r)/12+O(r^2)$ uniformly in $w\in[0,1]$.
Consequently the normalized SD equals $\lambda/\sqrt{12}+O_p(n^{-2})$.
Equation (1) now gives (5).

### 5. Selection of the uniform face

With free mean a competitive finite fit has $t\ge1$ by
[`competitive_temperature_gap`](../../lean/Asymptotics/Families/Rate2EndpointCriterion.lean),
using the sample extrema. For held mean, write $z_L=z_R=z$ and
$h=z+m_n$. Consider a sequence of competitive positive $t\to0$ on
bounded boxes. If $h<0$, the excess over the hard value is at most
$$
 2|h|/\lambda+O(t^2/n)-K(t/n)(1+|h|/(t\lambda))
$$
by the first arrival on the closer side and Bernoulli's inequality.
This is negative eventually. For $h\ge0$, the loss in $-n\log\lambda$
relative to the hard candidate is at least $2h/\lambda$. Therefore
$$
 h=O(t^2/n),\qquad \sum_j S_{jn}=O(t^2/n).                    \tag{8}
$$
With fixed ratio the first mark on the closer side has power tending
to one, contradicting (8). Hence a bounded sequence of maximizers
approaching $T=0$ has to select the hard fit eventually. This proves
the exact indicator and vanishing tie assertions for fixed skew.

For the free-skew held-mean problem a finite-shape half-GED strictly
beats the uniform almost surely for each $n\ge2$. Suppose the left
minimum depth is strictly smaller. Set $w=0$ and $z=-m_n$. The left
side is feasible and every right base in (2) is strictly below one.
For fixed sample and $t\downarrow0$ their powers decay exponentially
in $1/t$, whereas $n\log G(t/n)\sim\zeta(2)t^2/n>0$. The other case
follows by reflection. Even the open family can approximate this
strict improvement by step 1. Now (8) implies that the closer-side
fraction must tend to zero whenever $T=0$, since any subsequence on
which it is bounded below makes the first power tend to one. This
proves (6).

### 6. Both limiting alternatives have positive probability

For a positive-temperature win use the given ratio (or $w=1/2$
when free), $z_L=z_R=-2$ and $t\ge2/\min(w,1-w)$. The
first penalties together are at most $2ke<4$. With positive
probability both first arrivals are arbitrarily close to zero
and all further penalties together are arbitrarily small. Indeed
impose a large empty interval after each first arrival and then
use the exponentially small expected tail. This beats both hard
values.

For a hard limit choose $1<b_0<e^{1-\gamma}$ and require
$E_{ji}-E_j\le b_0(i-1)$ for every $i$ on both sides. This event has
positive probability independently of the first arrivals. For each
edge the centered partial sums of increments minus $b_0$ have
negative drift and finite supremum almost surely. Force enough
initial increments below $b_0/2$, then bound the independent future
supremum by the resulting cushion. On this event
$e^{E_j/p} A_j(p)\ge(1-e^{-b_0/p})^{-1}\ge p/b_0$.
Thus $F\le E_L+E_R-c_0t$ with $c_0=1-\gamma-\log b_0>0$.
This suffices for free mean. For held mean choose $0<\tau<ke/2$
and require also $|E_L-E_R|<c_0\tau$. This rules out $t\ge\tau$.
For $0<t<\tau$ a gain requires $z=-m-u$ with $u>0$ and incurs
penalty at least $ke^{u/t}>2u$ (or infeasibility). The value at
$z\ge-m$ is strictly worse for positive $t$. This proves the
assertions, including for free skew.

## Refinement for held mean and free skew

The [partial Lean results](../asymptotics-coverage/written.md#free-skew-sged-at-uniform-truth)
cover the adjusted chart, deterministic comparisons and the derivative
of the opposite power sum under stated conditions.

Here is a separate distinction between a half-GED selected **exactly**
and an interior optimum converging to that face. In this section
write $Z=Z_L=Z_R$. A left hard side means $w=0$, i.e. a right
translated half-GED. Right hard means the reflection. The following
rules give the joint limiting face indicators in addition to (4)–(6).

* If both $P_j>0$, the winner is interior.
* If $T=0$, the side with smaller $E_j$ is exactly hard in the sample,
  with probability tending to one on that event in the coupling.
  In fact $(\log n)n/\widehat\nu\to |E_L-E_R|$ there.
* Suppose $P_L=0$, $P_R=Q>0$. If $Z=-E_L$, the left side is exactly
  hard. If $Z>-E_L$, put
  $$
   s_i=(E_{Ri}+Z)/Q,\qquad
   V=\frac{\sum_i s_i^2 e^{-s_i}}{\sum_i e^{-s_i}}.
  $$
  The left side is exactly hard for $V<\zeta(2)$, and the winner
  is interior for $V>\zeta(2)$. Equality has probability zero.
  Reflect the rule when the right side is hard.

To prove these assertions write $p=p_L$, $q=p_R$ and suppose
$p\to0$ on a convergent maximizing subsequence. For $q>0$ let
$D_n(z,p,q)$ be (2) omitting the left penalty and any left constraint,
with $t=p+q$. First consider $q\to Q>0$. In a neighborhood of the
limit its $z$ derivative converges to that of
$$
 D(z,q)=-2z-k\sum_i e^{-(E_{Ri}+z)/q}.
$$
Its $p$ derivative is $O(1/n)$ and, at the limiting coordinates,
$$
 n\partial_p D_n\ \longrightarrow 2\zeta(2)Q-\tfrac32\zeta(2)k\sum_i e^{-s_i}
                 +\tfrac k2\sum_i s_i^2 e^{-s_i}.               \tag{9}
$$
Indeed $\log G(r)=\zeta(2)r^2+O(r^3)$ and
$\log K(r)=-\gamma+3\zeta(2)r/2+O(r^2)$, with analytic remainders.
At fixed $q,z$ the log derivative of a positive right power with
base $1-u$, $u=t(Y_{Ri,n}+z)/(nq\lambda)$, is
$$
 \frac n{t^2}\left[-\log(1-u)-\frac{u}{1-u}\right].
$$
For fixed $i$ multiplying by $n$ gives $-s_i^2/2$ in the limit.
For $0\le u<1$ the absolute bracket is at most $u^2/(1-u)$.
After multiplying by the power, the $n$-scaled derivative is bounded
by a polynomial of degree two in $Y_{Ri,n}$ times a decaying
exponential, uniformly near the limit. The $z$ derivative has the
same bound by direct differentiation, and powers with nonpositive
base have zero derivative eventually. Only bounded marks can give
$u<0$, where the expansions are uniform. The coupling therefore
justifies (9) and the derivative convergence along all such sequences.

At a binding left constraint $Z=-E_L$, $D_z(Z,Q)\le0$ and
$D_q(Z,Q)=0$. Almost surely $D_z(Z,Q)<0$. At a slack constraint
$D_z=D_q=0$, so $k\sum_i e^{-s_i}=2Q$ and (9) becomes
$Q(V-\zeta(2))$. The exceptional equalities are null for the
following reason. In the binding case condition on $E_L$ and all
right arrivals except the second and third. The two equations
$k\sum_i e^{-s_i}=2Q$, $\sum_i s_i e^{-s_i}=0$, now with $Z=-E_L$,
have full derivative rank in the two varied arrivals. In the slack
case add $\sum_i(s_i^2-\zeta(2))e^{-s_i}=0$ and vary the second,
third and fourth right arrivals. Again the derivative matrix is
invertible since up to nonzero row and column factors it evaluates
polynomials of successive degrees zero through two at distinct
$s_i$. The series and their first derivatives converge locally
uniformly for $Q>0$. By the implicit function theorem the exceptional
arrival vectors lie in countably many smooth images of sets of
dimension one (parameter $Q$) or two (parameters $Z,Q$) respectively,
of Lebesgue measure zero in dimension two or three. The countable
cover follows from second countability. The conditional arrival laws
have densities.

When binding, a maximizing subsequence with $p>0$ must have
$S_{Ln}\to0$ by the value comparison already proved. Its first
mark then forces $h_L=z+Y_{L1,n}>0$ and $h_L/p\to\infty$.
Indeed bounded $h_L/p$ above keeps the first power bounded away
from zero. Replacing $(z,p)$ by $(-Y_{L1,n},0)$ at fixed $q$ gains
at least a positive constant times $h_L$ in $D_n$ from decreasing
$z$, at a cost $O(p/n)$ from $p$. This contradicts optimality.
When slack and (9) is negative, simply setting $p=0$ strictly
improves any nearby positive $p$ at fixed $z,q$. When positive,
increasing $p$ slightly improves an exact half fit because strict
slack keeps every left base nonpositive for sufficiently small
positive $p$ at fixed sample size. This proves the
one-soft-side rule.

Finally let $T=0$, say $E_L<E_R$. By (8), $z\to-E_L$ and $w\to0$.
For $p$ ranging from zero to its fitted value at fixed fitted $q$,
$t/q\to1$ uniformly. All right depths plus $z$ are bounded below
by some $\delta>0$. The same derivative estimates now give
$\partial_z D_n\to-2$ and $\partial_p D_n=O(1/n)$ because factors
polynomial in $1/q$ are absorbed by $\exp(-\delta/(4q))$, using
$(1-u)^{n/t-1}\le\exp(-(Y_{Ri,n}+z)/(2q\lambda))$ for $0\le u<1$.
These bounds also hold down to $z=-m_n$. The binding argument
therefore forces $p=0$ and $z=-m_n$ exactly.

At this half fit the excess over hard is
$n\log G(q/n)-K(q/n)\sum_i\exp(-B_{i,n}/q)$, with
$$
 B_{i,n}=-n\log\left[1-\frac{Y_{Ri,n}-m_n}{n(1-2m_n/n)}\right]_+,
$$
interpreting a zero base as infinite $B_{i,n}$. Here
$B_{1,n}\to\Delta=E_R-E_L>0$. The sum is between
$e^{-B_{1,n}/q}$ and a bounded multiple thereof for $q\to0$,
by the linear depth bound and bounded $B_{1,n}$. Competitiveness
excludes $q\ge(1+\epsilon)\Delta/\log n$ eventually, since the
first penalty would dominate $O(q^2/n)$. Testing
$q=(1-\epsilon/2)\Delta/\log n$ gives excess asymptotic to
$\zeta(2)q^2/n$, excluding optimal $q\le(1-\epsilon)\Delta/\log n$
for each $0<\epsilon<1$. This proves the stated finer rate.
