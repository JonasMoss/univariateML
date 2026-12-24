# One-sided regularity on Hellinger balls

See [upper square roots](upper-roots.md) for an equivalent analytic test with a different complexity option and sharp conversion constants.

A paper theorem for ordinary likelihood at one fixed truth. This extends
the [one-sided chart argument](one-sided.md) using the notation of the
[intrinsic theory](../intrinsic.md). It does not require a parameterization.
The weighted bound, threshold examples and proof below have not been
formalized in Lean. No priority claim is intended.

## Setup

Let $X_1,\ldots,X_n$ be IID from $P=p\,d\mu$. The model contains truth
and consists of specified finite nonnegative density versions of integral
one. On $S=\{p>0\}$ define $\ell_n(Q)=\sum_i\log(q(X_i)/p(X_i))$
with $\log0=-\infty$. Use outer bounds for suprema and a measurable
fit and fitted chord. For the empirical arguments assume the indicated
suprema on single and paired samples are measurable after completion,
for example by joint Borel versions with a standard Borel index and data,
or countable pointwise approximation of each indexed class. No parameter chart or continuity of the index is needed. Simultaneous bounds use one common full set at
each radius. Separate almost-sure identities do not suffice for a
data-dependent trial.

Use $L^2(\mu)$ for root geometry, with norm $\|\cdot\|$. Fix a
finite-dimensional linear space $T$ supported on $S$ and perpendicular
to $\sqrt p$. Write
$$
 d_Q=2(\sqrt q-\sqrt p),\quad H(P,Q)=\|d_Q\|/2,\quad
 B_r=\{Q:H(P,Q)\le r\},\quad v_Q=\Pi_T d_Q,\quad R_Q=d_Q-v_Q.
$$
On $S$ put $s_u=u/\sqrt p$ for $u\in T$, $D_Q=R_Q/\sqrt p$ and
$a_Q=d_Q/\sqrt p=s_{v_Q}+D_Q$. Set quotients to zero elsewhere.
Fix common representatives by choosing one orthonormal basis of $T$.
Define the normal energy
$$
 A_Q=\tfrac14\|R_Q\|^2=\tfrac14 P D_Q^2+Q(S^c)
     =H^2(P,Q)-\tfrac14\|v_Q\|^2.
$$
Here $Pg=\int g\,dP$. In particular $Pa_Q=-H^2(P,Q)$.

## The check

For some fixed $0\le\alpha<1$ and all sufficiently small $r$, require
a measurable $W_r\ge0$ satisfying
$$
 \boxed{\begin{aligned}
 PW_r^2&=o(r^2),\\
 D_Q&\le W_r\quad(Q\in B_r),\\
 P(-W_r-D_Q)_+&\le \alpha A_Q+o(r^2)\quad(Q\in B_r).
 \end{aligned}} \tag{U+H}
$$
The last error is uniform over the ball. At $\alpha=0$ this is the direct
intrinsic version of (U+). The weighted version allows a fixed fraction
of the normal energy to cover the cost of filling a dip. Even a model
with $\sup_{B_r}Q(S^c)$ of order $r^2$ can qualify. There is no assumption
that all nearby chords lie asymptotically in $T$.

Require finite VC-subgraph dimension for the actual square roots restricted
to $S$ on one fixed ball. An alternative is the filled process bound (2)
below. This is a theorem about likelihood versions with intrinsic geometry.
Changing values on candidate-specific null sets may change (U+H).

## Conclusion

Let $\mathbb G_n=\sqrt n(P_n-P)$ and define $Z_n\in T$ by
$\langle Z_n,u\rangle=\mathbb G_n s_u$. Then $Z_n\Rightarrow Z$,
standard Gaussian on $T$. For each fixed $M$, uniformly on $B_{M/\sqrt n}$,
$$
 \boxed{\ell_n(Q)\le
 \langle Z_n,\sqrt n v_Q\rangle-\tfrac12 n\|v_Q\|^2
 -(1-\alpha)n A_Q+o_P(1).} \tag{1}
$$
Every Hellinger-consistent fit beating truth up to $o_P(1)$ total loss
satisfies $\sqrt n H(P,\widehat Q_n)=O_P(1)$. Capture with probability
tending to one in one sufficiently small fixed ball suffices.

For the linear case require **reach**. For each $u$ in a countable
dense subset of $T$ there are deterministic model trials $Q_{n,u}$ with
$\sqrt n d_{Q_{n,u}}\to u$ in $L^2(\mu)$ along the full sequence of
sample sizes. Include zero, reached by truth. Require a captured fit within
$o_P(1)$ of the ordinary supremum in total log likelihood. It suffices to
beat each of the listed trials up to $o_P(1)$ separately. Then
$$
 \sqrt n d_{\widehat Q_n}=Z_n+o_P(1),\qquad
 2\ell_n(\widehat Q_n)=4nH^2(P,\widehat Q_n)+o_P(1)
 =\|Z_n\|^2+o_P(1).
$$
Here $T$ describes the reachable regular directions. It need not span
all strong rescaled chord limits, as some can carry mass off $S$.
The gain limit is $\chi^2_{\dim T}$. Moreover
$n\widehat Q_n(S^c)=o_P(1)$ even though the corresponding uniform
small-leakage condition was never imposed. No existence, uniqueness,
global consistency or label recovery is implicit.

**Cone version.** Replace $T$ in the reach requirement by a closed
convex cone $C\subseteq T$ containing zero. Assume in addition
$\sup_{0<H(P,Q)\le r}\operatorname{dist}(v_Q,C)/H(P,Q)\to0$.
Replace $Z_n$ in the fitted chord and gain conclusions by $\Pi_C Z_n$.
Only the score process itself remains standard Gaussian on $T$.

## Proof

### Filling and complexity

Write $T_{Q,r}=\max(D_Q,-W_r)$ and $e_{Q,r}=P(T_{Q,r}-D_Q)$.
Thus $|T_{Q,r}|\le W_r$. The needed complexity statement is
$$
 \sup_n E^*\sup_{B_r}|\mathbb G_nT_{Q,r}|=o(r). \tag{2}
$$
To deduce it from VC take $F=(\sum_j s_{e_j}^2)^{1/2}$ for the chosen
orthonormal basis. Then $PF^2=\dim T$, $|s_{v_Q}|\le2rF$, and
$J_r=2rF+W_r$ has norm $O(r)$ in $L^2(P)$. Floor $a_Q$ at $-J_r$.
The floored class is VC-subgraph with uniform dimension by a fixed
pointwise monotone transformation at each radius. Its envelope is $J_r$.
Subtract $s_{v_Q}$, then floor at $-W_r$. This gives exactly $T_{Q,r}$,
since $-J_r-s_{v_Q}\le-W_r$. The last floor is a contraction. Combining
the VC covering inequality with a finite-dimensional net for the score
gives covering numbers bounded by $(K/t)^V$ at scale
$t\|J_r\|_{L^2(M)}$, $0<t<1$, for every empirical law $M$ on the common
full set. A zero norm gives the zero class. Symmetrization and the
[conditional entropy integral](submodel.md#3-why-the-application-checks-suffice)
from zero up to empirical radius $\|W_r\|_{L^2(P_n)}$ bound the left
side of (2) by a constant times
$\sqrt{\|J_r\|_{L^2(P)}\|W_r\|_{L^2(P)}}=o(r)$.

### Rate

The filled ratio increment $b_{Q,r}=s_{v_Q}+T_{Q,r}$ dominates $a_Q$.
Its mean is $-H^2(P,Q)+e_{Q,r}$. Hence on $r/2<H(P,Q)\le r$,
$$
 \ell_n(Q)\le\sum_i b_{Q,r}(X_i)
 \le 2\sqrt n r\|Z_n\|+
 \sqrt n\sup_{B_r}|\mathbb G_nT_{Q,r}|
 -(1-\alpha)nr^2/4+n\,o(r^2).
$$
This uses $A_Q\le H^2(P,Q)$ and $2\log(1+a/2)\le a$. Choose the capture
radius sufficiently small that the last term is at most
$(1-\alpha)nr^2/8$ up to twice that radius. By (2) and
$E\|Z_n\|^2=\dim T$, the chance that the stochastic terms exceed
$(1-\alpha)nr^2/16$ is $O(1/(\sqrt n r))$. Sum for
$r=2^{j+1}M/\sqrt n$ through the first shell covering the capture ball.
The probability is $O(1/M)$. Comparison to truth gives the rate.

### Sharp upper curvature

Set $r=M/\sqrt n$. By (2), uniformly on the ball,
$$
 \sum_i b_{Q,r}(X_i)\le
 \langle Z_n,\sqrt n v_Q\rangle-n\|v_Q\|^2/4
 -(1-\alpha)n A_Q+o_P(1).
$$
Also $\sum_i W_r(X_i)^2=o_P(1)$ by Markov, and
$\max_i F(X_i)/\sqrt n=o_P(1)$ by the square-integrable tail bound.
The score Gram matrix LLN and Cauchy–Schwarz then give uniformly
$\sum_i b_{Q,r}(X_i)^2=n\|v_Q\|^2+o_P(1)$ and
$\max_i|b_{Q,r}(X_i)|=o_P(1)$. Expand $2\log(1+b/2)=b-b^2/4+O(|b|^3)$
at the filled ratios, using monotonicity to dominate the true gain.
This proves (1), including trials that vanish at a sample point.

### Matching lower trials and selection

For each reaching sequence, $\sqrt n a_{Q_{n,u}}\to s_u$ in $L^2(P)$
and $nH^2(P,Q_{n,u})\to\|u\|^2/4$. Thus the centered sum of the
difference from $s_u/\sqrt n$ is $o_P(1)$, as is the sum of squared
differences by Markov. The maximum individual increment tends to zero
in probability by the score tail bound. The exact mean identity, score
LLN and log expansion give
$$
 \ell_n(Q_{n,u})=\langle Z_n,u\rangle-\|u\|^2/2+o_P(1).
$$
This argument uses full-chord reach. Projected reach alone does not
control the mean.

Put $z_n=\Pi_C Z_n$, taking $C=T$ in the linear case, and
$F_n(w)=\langle Z_n,w\rangle-\|w\|^2/2$. A finite dense mesh on a
sufficiently large bounded part of $C$ approximates $F_n(z_n)$ uniformly
when $\|Z_n\|$ is bounded, by local Lipschitz continuity. Comparison to
the mesh gives $\ell_n(\widehat Q_n)\ge F_n(z_n)-o_P(1)$.
By the rate and cone condition $w_n=\sqrt n v_{\widehat Q_n}$ is tight
and $w_n-\Pi_C w_n=o_P(1)$. For $w\in C$ the projection inequality gives
$F_n(w)\le F_n(z_n)-\|w-z_n\|^2/2$. Applying (1) yields
$$
 \tfrac12\|\Pi_C w_n-z_n\|^2+(1-\alpha)nA_{\widehat Q_n}=o_P(1).
$$
Thus the full normal component vanishes at root-$n$ scale. Use
$F_n(z_n)=\|z_n\|^2/2$ and $4H^2=\|v_Q\|^2+4A_Q$ for the gain.

**Reach is necessary for this chord limit.** For any $u\in C$ every open
ball about $u$ has positive probability under $\Pi_C Z$ by continuity
of projection and full Gaussian support. Weak convergence and the open-set
bound force the scaled model to meet this ball for every sufficiently
large $n$. Diagonalize over shrinking balls. This gives full-sequence
reach, without requiring measurable selection of the deterministic trials.

## How to verify the intrinsic assumptions

* The old [two-sided condition (U-S)](../intrinsic.md#three-conditions)
  gives (U+H) with $\alpha=0$ by taking the common absolute envelope.
  It additionally restricts leakage, which the new theorem treats
  through the mean and reach.
* The [chart test (U+)](one-sided.md) supplies the intrinsic condition
  on a captured patch. Use $T=\{\sqrt p\,h^\top s:h\in\mathbb R^k\}$.
  The individual $L^2(P)$ remainder bound in its proof and full rank give
  $H(P,Q_h)\ge c\|h\|$ near zero. Hence on the restricted patch
  $B_r$ uses $\|h\|\le r/c$. Projecting the chart error changes the
  observed remainder by a tangent score with coefficients uniformly
  $o(r)$. Enlarge the chart envelope at $r/c$ by $o(r)F$ to absorb it.
  This also bounds the new filling cost by the old one. Good-ray leakage
  gives full-chord reach. If distant labels contribute other nearby laws,
  verify them too or localize the actual fit to the patch before restricting
  the comparison. Parameter recovery remains a separate question.
* In particular the [deep narrow moving hole](one-sided.md#1-a-strict-gain-over-the-radial-test)
  passes with $\alpha=0$. It fails (U-S) even after projection because
  $H(P,Q_t)\asymp |t|$, the projected score is uniformly $O(|t|)$
  and the drop at $U=t$ is of constant order. The squared common envelope
  on the ball is at least a constant times $r$.
* For common support the weighted allowance does not enlarge the
  unweighted class. Indeed the filling variable $D^-_{Q,r}=(-W_r-D_Q)_+$
  is at most $2+2rF$. On $2rF\le\delta$ one has
  $(D^-_{Q,r})^2\le(2+\delta)D^-_{Q,r}$. On the complement its squared
  expectation is $o(r^2)$ by the $F^2$ tail. Since $D_Q=T_{Q,r}-D^-_{Q,r}$,
  Cauchy–Schwarz and $P D_Q^2\le4r^2$ give
  $P D_Q^2\le(2+\delta)e_{Q,r}+o(r^2)$ uniformly. If
  $\sup_{B_r}Q(S^c)=o(r^2)$, substitute $e_{Q,r}\le\alpha P D_Q^2/4+o(r^2)$
  and absorb for small fixed $\delta$. Thus $e_{Q,r}=o(r^2)$.
  The weighted extension earns its extra scope on changing supports.

## Attempts to break the result

### Projected reach fails

Take a fair sign $Y$ at truth and one unobserved atom $*$. Use the true
sign law plus unit mass at $*$ as dominating measure. Let
$q_t=(1-\kappa t^2)(1+tY)$ on the signs and $q_t(*)=\kappa t^2$ on a
small closed interval about zero, with $\kappa>0$. Use $T=\mathrm{span}(Y)$
with zero at the atom. Then $v_t=(t+O(t^2))Y$, $H\asymp|t|$ and
$D_t=O(t^2)$ on $S$. Even $\alpha=0$ works and every projected direction
is reachable. But the atom in the scaled chord has size
$2\sqrt{n\kappa}|t|$. No nonzero pure tangent direction is reachable.
The strictly concave sign likelihood plus $n\log(1-\kappa t^2)$ has
$\sqrt n\hat t=Z_n/(1+2\kappa)+o_P(1)$ in scalar score coordinates.
Twice the gain tends to $\chi^2_1/(1+2\kappa)$. Adding the clean sign
family $1+tY$ restores full reach and the ordinary limit while retaining
order-$r^2$ worst-case leakage. The clean member dominates each
contaminated trial on every true sample.

### A sharp threshold for spending normal energy

Again take a fair sign $Y$, now with independent uniform $U$ on $[0,1]$
and an extra unobserved atom $*$. Use truth plus unit mass at $*$ as
reference. The model includes the clean family $1+tY$ with no atom,
$|t|\le .01$, so full reach holds for $T=\mathrm{span}(Y)$. Add a second
branch indexed by $t$ and a free start point $z$ of an open interval
$J$ of length $w_t$ in $[0,1]$. For $t\ne0$ put
$$
 c=1/8,\quad w_t=t^2\sqrt{\log(1/|t|)},\quad b_t=ct^2/w_t,
 \qquad 0<\lambda\le2,
$$
$$
 q_{t,z}=(1+tY)\frac{1-\lambda ct^2}{1-ct^2}
             (1-b_t\mathbf1_J(U))\quad\text{on }S,
 \qquad q_{t,z}(*)=\lambda ct^2 .
$$
At zero use truth. The deleted fraction integrates to $ct^2$.
Both branches are normalized. The observed roots are VC-subgraph
by the interval form with two sign levels inside and outside.
On true samples the likelihood is upper semicontinuous on the compact
index set $0\le z\le1-w_t$ (take $w_0=0$), because a hit in the open
interval gives a drop. Maxima exist and admit measurable choices by
compact-section selection. All asymptotics below are under the true law.

**Energy accounting.** On the added branch, uniformly in the interval,
$v_Q=(t+O(t^2))Y$ by expansion and integration. On $S$ the projected
residual is $O(t^2)$ off $J$ and $-b_t(1+o(1))+O(t^2)$ on $J$.
Thus $P D_Q^2=O(t^4+b_t^2w_t)=o(t^2)$,
$A_Q=\lambda ct^2+o(t^2)$ and $H\asymp |t|$. The latter equivalence
extends over the fitted interval by the sign marginal and compactness.
A common $W_r=Cr^2$ covers all positive errors with
$e_{Q,r}=ct^2+o(t^2)$ for $r\asymp|t|$, and
$e_{Q,r}\le ct^2+o(r^2)$ uniformly on $B_r$.
The clean branch costs zero. Thus (U+H) holds at $\alpha=1/\lambda$
if that coefficient is allowed. No smaller coefficient works. To see this
take $t$ a small fixed multiple of $r$ and average over starts uniform
on $[0,1-w_t]$. The average of $P(W_r\mathbf1_J)$ is at most
$w_t PW_r/(1-w_t)=o(t^2)$ for every admissible envelope. Some interval
therefore retains the full first-order filling cost.

**Empty intervals.** With probability tending to one there is an empty
open interval of length $\log n/(2n)$. Pack disjoint intervals of that
length. Their expected empty count is asymptotic to $2\sqrt n/\log n$
and the variance is no greater than the mean by nonpositive pairwise
covariances. This one event gives a free placement for every
$|t|\le M/\sqrt n$ simultaneously for each fixed $M$, since then
$w_t=O_M(\sqrt{\log n}/n)$. Write $Z_n=n^{-1/2}\sum_iY_i$ below.

* **$\lambda=2$.** Half of the normal energy suffices. No added trial
  beats its clean counterpart. This family passes the weighted theorem
  and fails the unweighted test.
* **$\lambda=1$.** An added trial with an empty interval ties its clean
  counterpart. At the exact clean maximizer (the clipped sample mean),
  choose an empty placement when possible, otherwise choose the clean fit.
  This is an exact measurable MLE, for example by using the first largest
  data gap. With probability tending to one it selects the added branch.
  Its scaled chord at $*$ has magnitude $2\sqrt c\,|Z_n|+o_P(1)$.
  The clean choice has zero there. The likelihood gains are identical,
  but the full chord conclusion and Hellinger gain identity fail for the
  added choice. Thus allowing $\alpha=1$ already breaks the joint result.
* **$0<\lambda<1$.** The added branch can beat the clean one. Its
  maximized gain over starts on bounded root-$n$ intervals is, with high
  probability, $uZ_n-[1-2(1-\lambda)c]u^2/2+o(1)$ uniformly for
  $t=u/\sqrt n$. This follows by expanding the deterministic multiplier
  and placing an empty interval. The global optimum is tight on this
  scale because $\log(1+tY)\le tY-0.49t^2$ on this domain and the log multiplier
  is at most $0.13t^2$. Thus all maximizing choices are consistent, and
  twice the gain tends to $\chi^2_1/[1-2(1-\lambda)c]$. Any proposed
  allowance above one admits such an example by taking $\lambda$ close
  enough to one.

The threshold concerns this **uniform sufficient condition** and the
joint guarantee for every competitive fit. The condition is not claimed
necessary for each model. The [common-support stress tests](one-sided.md#stress-tests-with-an-ordinary-global-maximizer)
still rule out replacing the energy allowance by an unrestricted
$O(r^2)$ budget, however small its constant.

## Scope

The cone result and weighted test here are written mathematics. The older
two-sided theory gives a stronger uniform likelihood expansion under
stronger conditions. The one-sided bound deliberately allows individual
trials to fall far below the quadratic approximation. The proof uses
ordinary likelihood over the specified model throughout.
