# Ordinary maximum likelihood at a fixed truth

Two theorems and one application recipe. The first controls **all competitors** in the original fitted model. The second identifies the local maximizer to first order. The raw-kernel corollary below supplies the local assumptions and, with the first theorem, gives an attained ordinary MLE. These are written proofs. See the [Lean record](lean-plan.md) for the checked components.

**Interior conclusion in one line.** Under the global test and the full-rank open-chart recipe below, with probability tending to one the ordinary likelihood has a maximizer. Every measurable maximizing choice in the recovered coordinates satisfies jointly
$$
 \left(\sqrt n(\widehat\theta_n-\theta_0),\quad
  2\log\frac{L_n(\widehat\theta_n)}{L_n(\theta_0)}\right)
 \ \Rightarrow\ (I^{-1/2}Z,\|Z\|^2),\qquad Z\sim N_d(0,\mathrm{Id}_d).
$$
Here $\mathrm{Id}_d$ denotes the identity and $I$ is per-observation Fisher information. The same limit holds with a vanishing **total** log likelihood gap. The identity of the Gaussian in both coordinates matters.

## Common setup

Fix one fitted model $\mathcal Q$ with the actual parameter domain, holds and constraints. Let $X_i$ be iid from a fixed $P\in\mathcal Q$ on a standard Borel space with a common sigma-finite dominating measure $\mu$. Use specified measurable nonnegative density versions $q$, finite simultaneously off one common $\mu$-null set. Identical law labels must agree there for a law-indexed likelihood. All pointwise identities and envelope bounds use common versions. Use measurable majorants or outer probabilities for suprema. Require measurable fitted choices and reported statistics for distributional conclusions.

Write $p$ for truth, $S=\{p>0\}$, $P_n$ for the empirical measure and $\mathbb G_n=\sqrt n(P_n-P)$. On $S$ define
$$
 g_Q=\log(q/p),\qquad \ell_n(Q)=nP_n g_Q,\qquad
 L_n(Q)=\prod_{i=1}^n q(X_i),\qquad \log 0=-\infty .
$$
Write $H(P,Q)=\|\sqrt q-\sqrt p\|_2$ in $L^2(\mu)$ and $B_r=\{Q\in\mathcal Q:H(P,Q)\le r\}$. All limits are pointwise in $P$. On exceptional events of probability tending to zero a fit or statistic may be defined arbitrarily. None of the sets used to prove localization changes the optimization domain.

## Theorem 1. Global separation and attainment

Assume the following two conditions.

1. **Upper deviations.** For some finite deterministic $b_Q\ge0$, the functions
   $f_Q=\max(g_Q,-2-b_Q)/(1+b_Q)$ are integrable and
   $e_n=\sup_Q(P_n-P)f_Q\to0$ almost surely.
2. **Penalty.** For one $\delta>0$ and every $Q$ with $b_Q>0$,
   $P(g_Q\le-b_Q)\ge\delta$.

Then almost surely, eventually,
$$
 0\le\sup_{Q\in\mathcal Q}\{n^{-1}\ell_n(Q)+H^2(P,Q)\}\le3e_n .
$$
In particular the supremum is finite, and for each fixed $\rho>0$ all trials outside $B_\rho$ lose at least $n\rho^2/2$ eventually. Every fit with $\ell_n(\widehat Q_n)\ge-o_P(n)$ is Hellinger consistent. An almost sure $o(n)$ loss gives strong consistency.

A two-sided uniform law suffices. Only the upper deviations enter the proof, and truth gives $e_n\ge0$. Convergence in probability instead gives the corresponding probability statements.

**Attainment clause.** Suppose some $B_\rho$ is covered by the image of a compact metric parameter set $K$ of genuine trials in $\mathcal Q$, and sample likelihood on $K$ is upper semicontinuous almost surely for each $n$. Then almost surely eventually an ordinary global maximum exists. If the sample likelihood is jointly Borel on sample space times $K$, a measurable maximizer on $K$ gives a global maximizing choice with probability tending to one. For measurable fitted laws also require the map from $K$ to laws to be Borel. No compactness of the entire model or uniqueness is assumed.

**Proof.** For $t\in[-\infty,\infty)$,
$\max(t,-2)\le2(e^{t/2}-1)$. The right side at $g_Q$ has mean $-H^2(P,Q)$, including when $Q(S^c)>0$. Lowering the clipping floor from $-2$ to $-2-b_Q$ saves at least $(b_Q-2)_+$ on the penalty event. Hence
$$
 P_n g_Q+H^2(P,Q)\le(1+b_Q)e_n-\delta(b_Q-2)_+\le3e_n
$$
once $e_n\le\delta$. Truth gives the lower bound. Outside the patch the separation is strict relative to truth. The patch contains truth and attains its maximum by compactness. For measurability, project the Borel graphs of closed rational superlevels with compact sections to obtain the maximum value, then use compact-section measurable selection on its equality graph. $\square$

**Practical global test.** The [two-window proof](windows.md#one-strong-theorem) supplies the uniform law if $(g_Q)_+\le(1+b_Q)B$ simultaneously for a nonnegative $B$ with $PB<\infty$, and either

* observations are countable, or
* observations are real, $P|\log p|<\infty$, and all density superlevels $\{q>t\}$ are unions of at most a fixed number of intervals.

Indeed truncate the common envelope and approximate $\log p$ by a finite-valued simple function in $L^1(P)$. Clipping is contractive. Within each bin integrate the uniform empirical CDF bound over bounded levels, then remove both approximations by the strong law. On countable support truncate to finite sets. For a common integrable bound on positive log ratios use $b_Q=0$. For large finite peaks $M_Q=\sup q$, a bound $q\le C M_Q^{-\eta}$ on either of two fixed windows of positive $P$-mass with $p\ge c>0$ gives $b_Q=[\eta\log M_Q-\log(C/c)]_+$, with $C,c,\eta>0$ fixed. Bounded peaks use zero. Then $B=C'+\log^-p$ works for a sufficiently large constant. Only the upper deviation bound uses the superlevel assumption.

## Theorem 2. Local likelihood and the fitted law

Work in $L^2(\mu)$ with doubled chords $d_Q=2(\sqrt q-\sqrt p)$. Fix a finite-dimensional linear space $T$ supported on $S$ and orthogonal to $\sqrt p$. Let $\Pi$ project orthogonally onto $T$. Set
$$
 v_Q=\Pi d_Q,\quad R_Q=d_Q-v_Q,\quad
 s_u=u/\sqrt p\ (u\in T),\quad D_Q=R_Q/\sqrt p
$$
on $S$, with quotients zero elsewhere. Use representatives from one fixed orthonormal basis. Define $Z_n\in T$ by $\langle Z_n,u\rangle=\mathbb G_n s_u$. Then $Z_n\Rightarrow Z$, a standard Gaussian on $T$, by the finite-dimensional CLT.

Assume as $r\downarrow0$ the following two local bounds.

* **Uniform remainder (U-S).** There are measurable $F_r\ge\sup_{B_r}|D_Q|$ with $\|F_r\|_{P,2}=o(r)$, and $\sup_{B_r}Q(S^c)=o(r^2)$. A single $L^2(\mu)$ envelope of norm $o(r)$ for $|R_Q|$ on $B_r$ suffices.
* **Empirical remainder (E).** $\sup_{n\ge1}E^*\sup_{B_r}|\mathbb G_n D_Q|=o(r)$.

Then for every fixed finite $M$,
$$
 \sup_{B_{M/\sqrt n}}
 \left|\ell_n(Q)-\langle Z_n,\sqrt n\,v_Q\rangle+
 \tfrac12 n\|d_Q\|_2^2\right|=o_P(1).
$$
Any Hellinger-consistent fitted law beating truth up to $o_P(1)$ in total log likelihood satisfies $\sqrt n H(P,\widehat Q_n)=O_P(1)$.

For the **maximizer and gain**, add the following conditions.

* **Directions.** For a closed convex cone $C\subseteq T$ containing zero,
  $$
  \sup_{0<H(P,Q)\le r}
  \frac{\operatorname{dist}(v_Q,C)}{H(P,Q)}\to0,\qquad
  \forall u\in C\ \exists Q_n\in\mathcal Q:\ \sqrt n\,d_{Q_n}\to u .
  $$
  Empty suprema are zero. At an interior point take $C=T$, so only the second test remains.
* **Estimator.** $\widehat Q_n\in\mathcal Q$ is Hellinger consistent. For some nonnegative $\epsilon_n=o_P(1)$, with probability tending to one,
  $$
  \ell_n(\widehat Q_n)\ge\sup_{Q\in\mathcal Q}\ell_n(Q)-\epsilon_n .
  $$
  An ordinary MLE uses $\epsilon_n=0$. Theorem 1 supplies consistency for this comparison. An independent consistency proof is equally sufficient.

Then, writing $\Pi_C$ for metric projection,
$$
 \boxed{\quad \sqrt n\,d_{\widehat Q_n}=\Pi_C Z_n+o_P(1),\qquad
 2\ell_n(\widehat Q_n)=4nH^2(P,\widehat Q_n)+o_P(1)
 =\|\Pi_C Z_n\|^2+o_P(1).\quad}
$$
For the proof it even suffices to beat truth and each fixed deterministic reaching sequence up to $o_P(1)$, separately for each direction. A finite mesh at each fixed accuracy makes these comparisons simultaneous. This weaker hypothesis gives the same limit for the fit, without certifying global optimality.

The first error is in $L^2(\mu)$. In particular $C=T$ gives a Gaussian fitted chord and a $\chi^2_{\dim T}$ gain limit. An active half-space gives a projected Gaussian. Exact boundary selection requires a separate argument.

**Proof.** Put $a_Q=d_Q/\sqrt p$ on $S$, zero elsewhere. Then $Pa_Q=-H^2$ and $a_Q=s_{v_Q}+D_Q$. If $A$ is the Euclidean length of the basis score vector, $PA^2=\dim T$. On the scaled ball $\sum_i F_{M/\sqrt n}(X_i)^2=o_P(1)$ by expectation, and $\max_i A(X_i)/\sqrt n=o_P(1)$ by square integrability. Hence $\max_i\sup|a_Q(X_i)|=o_P(1)$. By (E),
$$
 \sum_i a_Q(X_i)=\langle Z_n,\sqrt n v_Q\rangle-nH^2+o_P(1).
$$
The score covariance law of large numbers and Cauchy–Schwarz give $\sum_i a_Q(X_i)^2=n\|v_Q\|^2+o_P(1)=4nH^2+o_P(1)$ uniformly. The last equality uses $\|R_Q\|^2\le PF_{M/\sqrt n}^2+4Q(S^c)$. Taylor expansion of $2\log(1+a_Q/2)$ subtracts one quarter of this sum with uniform $o_P(1)$ error.

For the rate, (E) and $E\|Z_n\|^2=\dim T$ give $E^*\sup_{B_r}|\mathbb G_n a_Q|=O(r)$. On $t\le H\le2t$, $\ell_n\le\sqrt n\,\mathbb G_n a_Q-nt^2$. For $nt^2\ge2$, Markov bounds the probability of any gain at least $-1$ there by $O(1/(\sqrt n t))$. Sum over $t=2^j M/\sqrt n$ up to a small fixed radius and use consistency beyond it.

On tight scaled balls replace $\sqrt n d_Q$ by $w=\sqrt n v_Q$ at uniform $o(1)$ cost. The fitted $w$ is $o_P(1)$ from $C$. On $\|Z_n\|\le K$, approximate the maximum of $\langle Z_n,w\rangle-\|w\|^2/2$ over $C$ using a finite mesh of $C\cap\{\|w\|\le2K\}$ and the corresponding reaching sequences. The comparison gives the optimum up to $o_P(1)$ by shrinking the mesh and increasing $K$. Projection bounds the squared distance of a feasible point to the optimizer by twice its objective gap. Apply this after projecting the fitted $w$ onto $C$. The optimum equals $\|\Pi_C Z_n\|^2/2$ by optimization along the winning ray. $\square$

## Corollary. What a family proof needs

**Interior recipe.** Find one compact patch that captures competitive fits. On it check a full-rank first-order approximation of the raw root with the single oscillation bound below. No separate empirical process, chart inverse or normalization calculation is required. See [stress tests](ordinary-stress.md) for the limits of this simplification.

Take a closed ball $K=\{|h|\le r_0\}\subset\mathbb R^d$, centered at truth in coordinates $\theta=\theta_0+h$. All points of $K$ index genuine trials. Use the common setup above.

1. **Capture.** With probability tending to one, every trial outside the image $Q(K)$ has $\ell_n(Q)<-1$. For the reported-coordinate conclusion either work with representatives in $K$ or require the chosen labels to belong to $K$ with probability tending to one. For arbitrary labels one can impose capture on labels outside $K$ directly. A sufficient law-level check is Theorem 1 and $B_\rho\subset Q(K)$ for **one** $\rho>0$. Under Theorem 1 this is equivalent to capture, as shown in the [patch argument](ordinary-stress.md#1-what-really-disappears).
2. **Patch.** Take jointly Borel raw kernels $w_h\ge0$ in $L^2(\mu)$ with positive norms and $\sqrt{q_h}=w_h/\|w_h\|_2$, $Q_0=P$. For attainment require upper semicontinuous sections in $h$ off one common null set. Omit this requirement for a given measurable vanishing-gap fit if no existence conclusion is needed. Require $Q_h\ne P$ for $h\in K\setminus\{0\}$. Only identification of truth within this patch is needed.
3. **First order.** Choose a linear $B:\mathbb R^d\to L^2(\mu)$ with fixed basis representatives. Require
   $$
   A=\frac{2}{\|w_0\|_2}(1-\sqrt p\otimes\sqrt p)B,\qquad
   I=A^*A>0
   $$
   in the positive definite sense. Put $F_h=w_h-w_0-Bh$. For some $\alpha>0$ and finite $\eta(r)\to0$ require, for $0<r\le r_0$, $|c|\le r$ and $0<t\le r$,
   $$
   \boxed{\quad
   \left\|\sup_{|h|\le r,\ |h-c|\le t}|F_h-F_c|\right\|_2
   \le r\,\eta(r)(t/r)^\alpha .\quad} \tag{O}
   $$
   Measurable simultaneous majorants suffice. The choice $c=0,t=r$ already gives differentiability at truth. For scalar charts there is a particularly short check below.

**Result.** With probability tending to one the ordinary maximum exists. For every measurable maximizing choice, or any measurable fit with vanishing total gap as in Theorem 2, the fitted law satisfies its Gaussian and gain conclusions with $T=\operatorname{ran}A$. In recovered coordinates,
$$
 \sqrt n\,\widehat h_n=I^{-1}A^* Z_n+o_P(1).
$$
Thus the joint limit at the top follows. With upper semicontinuity and almost sure eventual capture, attainment holds almost surely eventually. Neither finite-sample uniqueness nor a certificate for an algorithm follows.

**Constraints.** Intersect the ball with a closed feasible set containing zero and require the kernel assumptions on the ambient ball, with normalized trial identities required only on feasible points. Keep capture and identification on the feasible patch. For a closed convex cone $K_0$ require $\operatorname{dist}(h,K_0)=o(|h|)$ as feasible $h\to0$ and, for each $k\in K_0$, feasible $h_n$ with $\sqrt n h_n\to k$. Then replace $Z_n$ by $\Pi_{AK_0}Z_n$ in the coordinate formula and take $C=AK_0$ in Theorem 2. Both tests are automatic on an open chart with $K_0=\mathbb R^d$.

### Proof

**Capture and consistency.** At $r=r_0$, (O) implies norm continuity on the patch and gives an $L^2(\mu)$ envelope for all $w_h$ by adding $w_0$ and the finite linear part. The normalizing norms are bounded away from zero by compactness. For attainment the upper semicontinuity of nonnegative kernels passes to their normalized sample product. Joint measurability gives a measurable patch maximizer as in Theorem 1. On the capture event it is global since truth has gain zero. All global near-maximizers then have patch representatives with probability tending to one.

On the patch put $a_h=2(\sqrt{q_h/p}-1)$ on $S$, zero elsewhere. They obey a uniform strong law directly from (O). On every cell of radius $t$ about $c$ in the patch, the increments $w_h-w_c$ have a common envelope of norm at most
$$
 r_0\eta(r_0)(t/r_0)^\alpha+t\left\|\left(\sum_j|Be_j|^2\right)^{1/2}\right\|_2=o(1)
$$
as $t\downarrow0$, with $e_j$ the coordinate basis. The reverse triangle inequality and positive lower norm bound give the same order for changes in reciprocal norms. Multiplying by the global kernel envelope and dividing by $\sqrt p$ on $S$ therefore gives cell envelopes for $a_h-a_c$ with $L^2(P)$ norms tending uniformly to zero. For each radius in a sequence decreasing to zero, take a finite net and apply the strong law to its centers and individual cell envelopes. The limiting supremum error is at most twice the largest envelope mean at that radius. Send the radius to zero. Thus uniformly
$$
 n^{-1}\ell_n(Q_h)\le P_n a_h=-H^2(P,Q_h)+o(1)
 \quad\text{almost surely}.
$$
Compactness and identification separate every patch annulus from truth. All competitive patch coordinates therefore converge to zero in probability. This argument also works with a general compact patch having the same continuity and envelope properties away from a smaller ball where (O) holds.

**Local proof.** Apply Theorem 2 to the fixed model $Q(K)$, with the feasible intersection understood. This is legitimate even if the original model has other nearby laws. On capture, a global near-maximizer is also a patch near-maximizer. For a measurable choice of representatives one may select from the compact fibers of the continuous map into Hellinger space, using an arbitrary fallback outside the image. The law conclusion needs no label consistency outside the patch.

Normalization is smooth away from zero. Thus $d_{Q_h}=Ah+o(|h|)$, with $A$ as displayed. Two-sided nonnegativity of the ambient roots forces the derivative to vanish off $S$ by taking difference quotients of both signs. Its range is perpendicular to $\sqrt p$ by normalization. Full rank gives $H(P,Q_h)\asymp |h|$ near zero. Separation of the patch annuli transfers this bound to all local representatives. The directions in Theorem 2 now follow by the first-order approximation, using $h_n=k/\sqrt n$ in the interior. Once the fitted chord is tight on the scaled ball, applying $I^{-1}A^*$ yields the coordinate formula.

**Why (O) gives the empirical bound.** Apply (O) to $F_h/\sqrt p$ on $S$, zero elsewhere, which contracts the norm from $L^2(\mu)$ to $L^2(P)$. Put $a=r\eta(r)$. At level $j\ge1$ cover the parameter ball by balls of radius $r4^{-j/\alpha}$ with centers in the ball. The log count is $O_{d,\alpha}(1+j)$. Center values plus cell envelopes give upper brackets with gaps of norm at most $2a4^{-j}$. Start from the central envelope, then intersect successive upper bounds by taking minima. Each update is nonpositive with norm bounded by the preceding gap and the log number of possible updates is $O_{d,\alpha}((1+j)^2)$ by counting histories.

For $N$ nonpositive functions of $L^2(P)$ norm at most $b>0$, the expected positive part of their maximum centered process is at most $b\log(1+eN)$. Indeed $e^y\le1+y+y^2$ for $y\le0$ yields $E\exp(\mathbb G_n f/b)\le e$ by independence, then use Jensen. Thus the total expected cost of the updates is $O_{d,\alpha}(a)$ by summing $(1+j)^2 4^{-j}$. The initial envelope costs at most $a$ by variance. Stop at $4^j\ge\sqrt n$ so the last upper gap costs at most $2a$ from its population mean. Repeat for the negative class. Zero widths use the common bounds directly. This proves the raw empirical bound uniformly in $n$ by the [nested bracket argument](strict.md#nested-upper-brackets).

**Transfer.** For $c_h=1/\|w_h\|_2$ the normalized error is exactly
$$
 d_{Q_h}-Ah=2c_h F_h+2(c_h-c_0)Bh+
 2(c_h-c_0-Dc_0[h])w_0 .
$$
The bounded scalar multiplier preserves the raw envelope and empirical bounds. The remaining coefficients are uniformly $o(r)$ against finitely many fixed square-integrable functions. Subtracting the tangent projection of the error costs only finitely many more such coefficients. Since $(1-\Pi)Ah=0$, this gives the full residual envelope and (E) on Hellinger balls by the local radius comparison. Apply Theorem 2. $\square$

### How to verify (O)

The previous two bounds, central width $a(r)=o(r)$ and cell width $Lt$, imply (O) with $\alpha=1/2$ since $\min(2a(r),Lt)\le\sqrt{2a(r)Lt}$. Conversely (O) allows sublinear powers of cell width. It requires no pairwise Lipschitz assumption. For the previous bounds use either route below.

* **Pointwise Lipschitz.** If $|w_h-w_k|\le B_*(x)|h-k|$ simultaneously with $B_*\in L^2(\mu)$ and $w_h$ has pointwise derivative $B$ at zero almost everywhere, dominated convergence gives the central bound. Adding the length of the derivative vector to $B_*$ gives the cell bound.
* **Short selectors.** Here assume ordinary $L^2$ differentiability at truth with derivative $B$ and local $L^2$ Lipschitz continuity. On every clipped cell suppose a countable list determines the absolute increment supremum almost everywhere, and every finite sublist can be visited within the cell in parameter length at most $Ct$, uniformly. With $M$ a Lipschitz constant for $F$, the increments have norm at most $b\le Mt$ and total path length at most $MCt$. Telescoping squares and Cauchy–Schwarz bound the integrated squared maximum by $b^2+2bMCt$. Pass to increasing finite lists. At the center use $b=\sup_{|h|\le r}\|F_h\|_2=o(r)$. For a scalar interval, sort a dense list and take $C=2$. For definable selectors use [bounded variation](thin-boxes.md#how-tame-geometry-supplies-length). The [energy criterion](strict.md#1-what-energy-detects) supplies differentiability and Lipschitz continuity in many families.

## Where to stop

| Evidence available | Conclusion justified |
|---|---|
| Theorem 1 without a compact patch | Global separation and consistency of competitive fits |
| Add the compact patch and sample upper semicontinuity | Eventual attainment, possibly with ties |
| (U-S) and (E) | Uniform local expansion |
| Add consistency and a vanishing loss relative to truth | Root-$n$ rate |
| Add attainable directions and vanishing gap to the supremum | Projected fitted law and likelihood gain |
| Add recovered full-rank interior coordinates | Inverse-information normal limit |

The [ledger](coverage.csv) distinguishes 366 interior candidates, 12 mixed interior/bound rows, 9 bound-only rows, 3 integer-cell rows and 32 unbounded rows. A row is a setting to check. In particular, global comparison is impossible for the 32 unbounded rows. A stationary point alone does not certify the gap. A law represented in a compact patch need not force the software's chosen label into that patch. These distinctions determine which conclusions can be claimed for an ordinary fit.

[Intrinsic proof and extensions](intrinsic.md) · [Global tests](windows.md) · [Chart recovery](recovery.md) · [Rank guards](rank.md) · [Raw routes](raw.md)
