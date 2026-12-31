# Pointwise asymptotic theorems

Fixed truth, independent observations, any finite parameter dimension. Each statement
says what is a written proof and what is checked in Lean. Only the pointwise fixed-truth
law is claimed. See [the map of implications](#6-how-the-theorems-fit-together) for the choice
of theorem, [one-sided bounds](one-sided.md) for changing supports and downward excursions,
and [counterexamples](counterexamples.md) for the role of each assumption.

## 1. Setup

Fix one fitted model $\mathcal Q$ with the actual parameter domain, holds and constraints. Let $X_i$ be iid from a fixed $P\in\mathcal Q$ on a standard Borel space with a common sigma-finite dominating measure $\mu$. Use specified measurable nonnegative density versions $q$, finite simultaneously off one common $\mu$-null set. Identical law labels must agree there for a law-indexed likelihood. All pointwise identities and envelope bounds use common versions. Use measurable majorants or outer probabilities for suprema. Require measurable fitted choices and reported statistics for distributional conclusions.

Write $p$ for truth, $S=\{p>0\}$, $P_n$ for the empirical measure and $\mathbb G_n=\sqrt n(P_n-P)$. On $S$ define
$$
 g_Q=\log(q/p),\qquad \ell_n(Q)=nP_n g_Q,\qquad
 L_n(Q)=\prod_{i=1}^n q(X_i),\qquad \log 0=-\infty .
$$
Write $H(P,Q)=\|\sqrt q-\sqrt p\|_2$ in $L^2(\mu)$ and $B_r=\{Q\in\mathcal Q:H(P,Q)\le r\}$. All limits are pointwise in $P$. On exceptional events of probability tending to zero a fit or statistic may be defined arbitrarily. None of the sets used to prove localization changes the optimization domain.

Every theorem uses $L^2(\mu)$ and the doubled chord $d_Q=2(\sqrt q-\sqrt p)$, so
$\|d_Q\|_2=2H(P,Q)$. Normalization gives the exact identity
$$
 P\bigl[2(\sqrt{q/p}-1)\bigr]=\langle d_Q,\sqrt p\rangle=-H^2(P,Q).
$$

**An entropy lemma.** This single bound is used throughout. Let $\mathcal F$ be a class
containing zero with $|f|\le F\le J$ for every $f\in\mathcal F$, $PJ^2<\infty$, and
$$
 N\bigl(t\|J\|_{M,2},\mathcal F,L^2(M)\bigr)\le (K/t)^k,\qquad 0<t<1,
$$
for every empirical law $M$ on one common full set. Assume the paired suprema are measurable
as below. Then $\sup_nE^*\sup_{\mathcal F}|\mathbb G_nf|\le C\sqrt{\|F\|_{P,2}\|J\|_{P,2}}$,
where $C$ depends only on $K,k$.

**Proof.** Rademacher chaining from zero, conditional on the sample, integrates the entropy
only up to the empirical radius $\|F\|_{P_n,2}\le\|J\|_{P_n,2}$. It gives
$$
 C\int_0^{\|F\|_{P_n,2}}\sqrt{\log(K\|J\|_{P_n,2}/t)}\,dt
 \le C'\sqrt{\|F\|_{P_n,2}\|J\|_{P_n,2}},
$$
with zero at zero diameter, since $\sqrt{\log(K/x)}\le C/\sqrt x$ on $(0,1]$. Symmetrization
and Cauchy–Schwarz finish the proof. The covering hypothesis holds for a VC-subgraph class with
envelope $J$, and for a VC class minus a finite-dimensional linear class, by multiplying a VC net
and a Euclidean net. This avoids closure of VC classes under subtraction. $\square$

The inputs are the VC covering and symmetrization inequalities (van der Vaart and Wellner,
*Weak Convergence and Empirical Processes*, 1996, Theorems 2.6.7 and 2.3.1) and the sub-Gaussian
entropy integral for Rademacher sums.

## 2. Two-sided theorem on Hellinger balls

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

### Weaker comparisons and further conclusions

* **Local comparison.** It suffices that the consistent fit is within $o_P(1)$ of the supremum of
  the total log likelihood over one fixed Hellinger neighborhood.
* **General cones.** If $C$ is closed but not convex, the scaled chord and doubled gain converge
  jointly in distribution to $(\Pi_CZ,\|\Pi_CZ\|^2)$. The projection is unique for almost every
  Gaussian input. If $C$ is the set of strong limits of $a_jd_{Q_j}$, $a_j\to\infty$, $Q_j\to P$,
  the first direction condition is automatic under (U-S) by compactness in $T$.
  The second condition is still needed. A continuous arc of laws from truth with convergent normalized
  chords supplies it by the intermediate value theorem on chord length.
* **Functionals.** For $C=T$ and $F(Q)-F(P)=\langle b,v_Q\rangle+o(H(P,Q))$, $b\in T$, the
  root-$n$ limit is $N(0,\|b\|^2)$.
* **Local alternatives.** Under iid alternatives with $\sqrt n\,d_{Q_n}\to u\in T$ the fitted chord
  has limit $Z+u$ relative to truth and $Z$ relative to $Q_n$. For a convex cone the first limit is
  $\Pi_C(Z+u)$. Subtract $u$ for the second.

**Proof.** For nonconvex $C$, every subsequential joint limit of the tight pair $(Z_n,\sqrt n\,v_{\widehat Q_n})$ has a second component that maximizes the limiting quadratic, by continuity of distance to $C$. The finite convex function $z\mapsto\sup_{w\in C}(\langle z,w\rangle-\|w\|^2/2)$ is differentiable Lebesgue-a.e., and all maximizers are subgradients. This proves almost sure uniqueness and the joint limit. For local alternatives the product mass outside $S^n$ is $o(1)$ by (U-S). The local expansion gives the log likelihood ratio limit $\langle Z,u\rangle-\|u\|^2/2$, whose exponential has mean one. Le Cam's first and third lemmas give contiguity and the tilt. $\square$

### Complexity supplies the empirical bound

Assume the actual square-root densities in one fixed Hellinger neighborhood are VC-subgraph. On an ordered observation space, a bound $D$ on the length of every strictly alternating sequence of pairwise density comparisons gives VC-subgraph dimension at most $D$. A shattered list cannot repeat an observation, since nested thresholds preclude one labelling. Sort the observations and realize alternating labels and their complements. The two resulting densities beat each other strictly in alternation, since one root is above and the other at or below each threshold. Ties elsewhere do not matter.

Two useful certificates follow.

* If each strict comparison $\{x:q(x)>q'(x)\}$ is a union of at most $K$ intervals, then $D=2K$ works. On a list of length $2K+1$, the first winner would need $K+1$ different intervals.
* On the real line, suppose each unequal pair admits an interval containing all strict comparisons and a continuous function on it that is positive wherever the first wins and negative wherever the second wins. If this function has at most $K$ zeros in the interval, then $D=K+1$ works by the intermediate value theorem in the gaps between successive observations. An open common support is allowed. A log-density difference can serve as the function on that support.

The [Lean comparison results](envelopes.md#comparisons-and-vc-dimension) include both implications. A bound on modes of each density alone does not give this comparison bound.

For the VC route assume that on each sufficiently small ball and for each positive sample size the absolute paired supremum
$$
 \sup_{Q\in B_r}\left|\sum_{i=1}^n (D_Q(X_i)-D_Q(X_i'))\right|
$$
has an integrable version for independent iid samples. This specifies the measurability needed in symmetrization. It suffices that on each ball a countable subclass approximates every residual pointwise by sequences outside one common null set. The paired supremum then agrees almost surely with a countable supremum, and the common square-integrable envelope gives integrability. VC dimension by itself only controls finite traces. The direct outer bound below can be used independently of this paired-sample assumption.

**Proof of (E).** Put $a_Q=d_Q/\sqrt p$ on $S$, $F_r=\sup_{B_r}|D_Q|$ and $J_r=F_r+2rA$, with $A$ the length of the vector of basis scores. Then $\|J_r\|_{P,2}=O(r)$. The functions $a_Q$ and $s_{v_Q}$ both have envelope $J_r$. The first class is VC-subgraph by a positive pointwise rescaling and translation on $S$. The second is finite dimensional. The entropy lemma bounds the left side of (E) by $C\sqrt{\|F_r\|_{P,2}\|J_r\|_{P,2}}=o(r)$. $\square$

**Lean.** The theorem and its VC form are checked for a linear tangent space and scaled-chord convergence, under the $L^2(\mu)$ envelope version of (U-S): `gaussian_limit` ([Gaussian](../../lean/Asymptotics/Intrinsic/Gaussian.lean)), `gaussian_of_empirical` ([Empirical](../../lean/Asymptotics/Intrinsic/Empirical.lean)), `gaussian_of_vc` ([VC](../../lean/Asymptotics/Intrinsic/VC.lean)), `gaussian_of_vc_dense` ([Separable](../../lean/Asymptotics/Intrinsic/Separable.lean)) and `gaussian_of_crossing` ([Crossing](../../lean/Asymptotics/Intrinsic/Crossing.lean)). The weaker support condition in (U-S), cones, gains, functionals and local alternatives are written proofs.

### Direct tests on laws

**A general envelope test.** If $|R_Q|/H(P,Q)$ is dominated locally by an $L^2(\mu)$ function and tends pointwise to zero as $Q\to P$ outside a common null set, dominated convergence gives (U-H). On a finite alphabet with full support ordinary norm tangency suffices by summing over the finitely many observations.

**An ordered version on the line.** Put $a_r=\sup_{B_r}\|R_Q\|_2$. Suppose a collection of trials $Q_x\in B_r$ indexed in observation order realizes at least half the pointwise residual envelope at $x$. Assume its image has a countable subcollection giving the same pointwise supremum over the image almost everywhere (for instance by separability and continuity of evaluation there). Let $V_r$ bound $\sum_i H(Q_{x_i},Q_{x_{i-1}})$ for every increasing finite list. Then
$$
 \left\|\sup_{B_r}|R_Q|\right\|_2^2\le 4(a_r^2+4a_r V_r).
$$
Indeed order any finite portion of the subcollection by its indices. The maximum squared residual is bounded by the first square plus the sum of absolute successive differences of squares. Each difference integrates to at most $2a_r\|R_Q-R_{Q'}\|_2\le4a_r H(Q,Q')$ by contraction. Pass to the countable supremum. Thus ordinary tangency $a_r=o(r)$ and $V_r=O(r)$ suffice. The earlier definable selector proof is a way of controlling such lengths on covering sets. A Hellinger ball need not itself be definable.

**A useful geometric shortcut.** Suppose the set of square roots contains the normalized positive line segment from $\sqrt p$ to each sufficiently close $\sqrt q$. The derivative at the starting end of this arc in doubled chord units is
$$
 d_Q+H^2(P,Q)\sqrt p .
$$
It belongs to the strong tangent cone by construction. If this cone spans a finite space $T$ supported on $S$, then $R_Q=-H^2(P,Q)\sqrt p$ in $L^2$. Require these equalities simultaneously for the chosen versions, for example by continuous versions on a common full-support domain. Then (U-H) holds with envelope norm at most $r^2$, and the roots locally lie in a finite linear space, giving VC. The arc condition gives (G) even for a direction obtained only as a limit of arcs. Indeed for $a_j d_{Q_j}\to u\ne0$ the normalized arc derivatives tend in direction to $u$. For each fixed arc its scaled chords at lengths $\|u\|/\sqrt n$ approach that direction times $\|u\|$ as $n\to\infty$. A slow diagonal choice suffices. This covers the full finite alphabet at positive truth and convex cones of nonnegative roots in a fixed finite space after normalization. Curved families generally need another test.

## 3. A recipe for raw kernels

**Interior recipe.** Find one compact patch that captures competitive fits. On it check a full-rank first-order approximation of the raw root with the single oscillation bound below. No separate empirical process, chart inverse or normalization calculation is required. See [stress tests](counterexamples.md) for the limits of this simplification.

Take a closed ball $K=\{|h|\le r_0\}\subset\mathbb R^d$, centered at truth in coordinates $\theta=\theta_0+h$. All points of $K$ index genuine trials. Use the common setup above.

1. **Capture.** With probability tending to one, every trial outside the image $Q(K)$ has $\ell_n(Q)<-1$. For the reported-coordinate conclusion either work with representatives in $K$ or require the chosen labels to belong to $K$ with probability tending to one. For arbitrary labels one can impose capture on labels outside $K$ directly. A sufficient law-level check is Theorem 1 and $B_\rho\subset Q(K)$ for **one** $\rho>0$. Under Theorem 1 this is equivalent to capture, as shown in the [patch argument](counterexamples.md#a-missing-branch).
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

For $N$ nonpositive functions of $L^2(P)$ norm at most $b>0$, the expected positive part of their maximum centered process is at most $b\log(1+eN)$. Indeed $e^y\le1+y+y^2$ for $y\le0$ yields $E\exp(\mathbb G_n f/b)\le e$ by independence, then use Jensen. Thus the total expected cost of the updates is $O_{d,\alpha}(a)$ by summing $(1+j)^2 4^{-j}$. The initial envelope costs at most $a$ by variance. Stop at $4^j\ge\sqrt n$ so the last upper gap costs at most $2a$ from its population mean. Repeat for the negative class. Zero widths use the common bounds directly. This proves the raw empirical bound uniformly in $n$ by the [nested bracket argument](envelopes.md#nested-upper-brackets).

**Transfer.** For $c_h=1/\|w_h\|_2$ the normalized error is exactly
$$
 d_{Q_h}-Ah=2c_h F_h+2(c_h-c_0)Bh+
 2(c_h-c_0-Dc_0[h])w_0 .
$$
The bounded scalar multiplier preserves the raw envelope and empirical bounds. The remaining coefficients are uniformly $o(r)$ against finitely many fixed square-integrable functions. Subtracting the tangent projection of the error costs only finitely many more such coefficients. Since $(1-\Pi)Ah=0$, this gives the full residual envelope and (E) on Hellinger balls by the local radius comparison. Apply Theorem 2. $\square$

### How to verify (O)

The previous two bounds, central width $a(r)=o(r)$ and cell width $Lt$, imply (O) with $\alpha=1/2$ since $\min(2a(r),Lt)\le\sqrt{2a(r)Lt}$. Conversely (O) allows sublinear powers of cell width. It requires no pairwise Lipschitz assumption. For the previous bounds use either route below.

* **Pointwise Lipschitz.** If $|w_h-w_k|\le B_*(x)|h-k|$ simultaneously with $B_*\in L^2(\mu)$ and $w_h$ has pointwise derivative $B$ at zero almost everywhere, dominated convergence gives the central bound. Adding the length of the derivative vector to $B_*$ gives the cell bound.
* **Short selectors.** Here assume ordinary $L^2$ differentiability at truth with derivative $B$ and local $L^2$ Lipschitz continuity. On every clipped cell suppose a countable list determines the absolute increment supremum almost everywhere, and every finite sublist can be visited within the cell in parameter length at most $Ct$, uniformly. With $M$ a Lipschitz constant for $F$, the increments have norm at most $b\le Mt$ and total path length at most $MCt$. Telescoping squares and Cauchy–Schwarz bound the integrated squared maximum by $b^2+2bMCt$. Pass to increasing finite lists. At the center use $b=\sup_{|h|\le r}\|F_h\|_2=o(r)$. For a scalar interval, sort a dense list and take $C=2$. For definable selectors use [bounded variation](envelopes.md#tame-geometry-supplies-length). The [energy criterion](envelopes.md#strict-differentiability) supplies differentiability and Lipschitz continuity in many families.

**Lean.** Oscillation control of raw kernels is checked through the Gaussian limit by `RawKernelCover.gaussian` ([RawKernel](../../lean/Asymptotics/Intrinsic/RawKernel.lean)) and `gaussian_of_oscillation` ([CellSelector](../../lean/Asymptotics/Intrinsic/CellSelector.lean)). They take cells of width $L\delta$, not the fractional form (O). Capture, attainment and constraints are written.

## 4. An observation-dependent radius

A common argument covers the square modulus (SM) and the [quantile theorem](quantiles.md).
For a finite-dimensional chart with density $q_h$ at increment $h$, $p=q_0$ and
$c_h=2(\sqrt{q_h}-\sqrt p)$, the condition is
$$
 \boxed{|c_h(x)-c_k(x)|^2
 \le B(x)^2(\|h\|+\|k\|)\|h-k\|,\qquad B\in L^2(\mu).} \tag{SM}
$$
Use one $\mu$-full set for **all** pairs. There is no VC, definability or Hessian assumption.
A mesh of size $r\epsilon^2$ on a ball of radius $r$ controls the roots to order $r\epsilon$.

### Statement

Use a local domain $C\cap\{\|h\|\le b\}$ where $C$ is a closed convex
cone spanning the free Euclidean coordinates. Write $Q_h=q_h\,d\mu$,
$P=Q_0$, $S=\{p>0\}$, and on $S$ put
$$
 a_h=2(\sqrt{q_h/p}-1),\qquad \ell_h=\log(q_h/p),\qquad
 L_n(h)=\sum_{i=1}^n\ell_h(X_i).
$$
Use $\log 0=-\infty$, $\log^+0=0$, jointly Borel finite density versions
on standard Borel data and completed probabilities or outer bounds.
Suppose the fit is measurable, consistent for zero in probability,
feasible with probability tending to one and compares to all local
trials up to $o_P(1)$ total loss. A consistent ordinary near-maximizer
has this comparison.

Choose measurable $G_r\subseteq S$ increasing as $r\downarrow0$,
with $P(G_r^c)=o(r^2)$. A radius $R(x)$ gives $G_r=\{R\ge r\}$ on
$S$. For all sufficiently small $r$ assume the following.

1. **At truth.** Almost surely $a_h=h^\top s+o_x(\|h\|)$ on the
   cone, with measurable $s$ and finite $I=Pss^\top\succ0$.
2. **On $G_r$.** For $\|h\|,\|k\|\le r$ in the cone,
   $|a_h-a_k|^2\le r W^2\|h-k\|$ with $PW^2<\infty$.
3. **On $S\setminus G_r$.** For the same trials,
   $\ell_h^+\le r^2 D$ with $PD<\infty$.
   Use nonnegative $W,D$ and common full sets in both bounds.
   Downward jumps to zero density are allowed here.
4. **Comparison paths.** For each nonzero $v$ in a countable dense
   subset of $C$ there are deterministic feasible $h_t=tv+o(t)$
   with $Q_{h_t}(G_{Mt}^c)=o(t^2)$ as $t\downarrow0$ for some
   $M>\|v\|$. This includes mass outside $S$. The other nearby
   competitors need no upper bound on their omitted mass.

Write $Z_n=n^{-1/2}\sum_i s(X_i)$ and let $V(z)$ maximize
$v^\top z-v^\top I v/2$ on $C$. Put $H(P,Q)=\|\sqrt p-\sqrt q\|_2$.
Then $Ps=0$, $Z_n\Rightarrow N(0,I)$ and
$$
\begin{aligned}
 \sqrt n\,\hat h &= V(Z_n)+o_P(1),\\
 \sqrt n\, c_{\hat h} &= \sqrt p\,s^\top V(Z_n)+o_P(1)
       \quad\text{in }L^2(\mu),\\
 2 L_n(\hat h) &= 4nH^2(P,Q_{\hat h})+o_P(1)
              =V(Z_n)^\top I V(Z_n)+o_P(1).
\end{aligned}
$$
Extend the displayed score times root by zero off $S$.
For an open chart $V(z)=I^{-1}z$.

**Two direct checks.** Under (SM) take $G_r=S$,
$W=\sqrt2 B/\sqrt p$ and $D=0$. At a two-sided differentiability
point off support the nonnegative root has a minimum at zero, so its
derivative vanishes. Domination by $B^2$ then gives $Q_h(S^c)=o(\|h\|^2)$.
On a cone check this separately, for instance by a nonnegative ambient
extension, or use the comparison paths directly. In the
[log-radius lemma](quantiles.md), the gradient bound $1/R$ gives
$|\ell_h|\le1$ on $G_r$. Hence one can use $W=\sqrt{2e}/R$ by the
mean value theorem and $D=K/R^2$ on the omitted set. The old uniform
trial mass bound gives the comparison paths. The present version only
needs a derivative at truth and allows a separate $W$ unrelated to $R$.

### Proof of the radius theorem

**Truncation and drift.** Put $b_h=\mathbf1_{G_r}a_h$ at radius $r$
and $e_h=b_h-h^\top s$. Uniformly over the cone ball,
$$
 P\sup_h |e_h|^2=o(r^2),\qquad P b_h^2=h^\top I h+o(r^2).
$$
Indeed $G_r$ eventually contains almost every observation, the first
supremum divided by $r^2$ tends to zero pointwise and is dominated by
$(W+\|s\|)^2$. Continuity on the safe set gives countable suprema.
The second estimate follows by Cauchy–Schwarz. Normalization gives the
exact identity
$$
 P b_h=-\tfrac14 P b_h^2+P(G_r^c)-Q_h(G_r^c).                 \tag{1}
$$
Use $r=Mt$ on each comparison path and divide by $t$. This gives
$v^\top Ps=0$, hence $Ps=0$ by density and span. A path works for
every larger fixed $M'$ too. On $G_{Mt}\setminus G_{M't}$,
$q_{h_t}/p\le 2+C_M t^2 W^2$, whose integral there is $o(t^2)$.
Smaller radii only decrease omitted mass. In particular one may
check $G_{t\|v\|}$ for exact rays $h_t=tv$.

**Centered sums.** With $P_n$ the empirical law, uniformly in $n$,
$$
 E\sup_h |\sqrt n(P_n-P)e_h|=o(r).                          \tag{2}
$$
Symmetrize and condition on the observations. For signed sums divided
by $\sqrt n$, an increment has sub-Gaussian scale bounded by
$\sqrt{r\|h-k\|}\big\|W+\sqrt2\,\|s\|\big\|_{P_n,2}$, by the cosh bound.
Use nets of mesh $r4^{-j}$ in the cone ball. Links between nearest
centers at levels $j-1$ and $j$ have length at most $5r4^{-j}$ and
log count $O(1+j)$. The expected maxima on levels above $J$ sum to
at most $C r\sum_{j>J}2^{-j}\sqrt{1+j}$ after Jensen. For fixed $J$
the finite net maximum is $o(r)$ by the first estimate in the proof.
Let $J$ increase. Sample path continuity justifies the limiting nets.
This is the only empirical complexity argument.

**Rate.** On $r/2<\|h\|\le r$,
$$
 L_n(h)\le nP_n b_h + nr^2 P_n(D;G_r^c)
$$
by $\log z\le2(\sqrt z-1)$. For all $r\le b$ the last average is at
most $P_n(D;G_b^c)$, arbitrarily small with high probability for
small fixed $b$. By (1) the drift $nP b_h$ is at most $-c n r^2$
for a fixed $c>0$, even after discarding the nonpositive trial mass
term. The expected supremum of the centered sum is $O(\sqrt n\,r)$
by (2) and the score variance. On dyadic shells from $b$ down to
$M/\sqrt n$, Markov's inequality gives summed probability $O(1/M)$
of losing half the drift. Consistency and comparison to zero now give
$\sqrt n\,\hat h=O_P(1)$.

**Local comparison.** Take $r=M/\sqrt n$ with $M$ fixed. With
probability tending to one every observation is in $G_r$ and
$r\max_i W(X_i)=o_P(1)$ by square integrability. Thus the log
expansion $2\log(1+b_h/2)=b_h-b_h^2/4+O(|b_h|^3)$ applies uniformly.
By the first estimate, Markov and the LLN for $ss^\top$,
$nP_n b_h^2=nh^\top I h+o_P(1)$ uniformly. The summed cubic error
is $o_P(1)$. Combining (1) and (2), for $u=\sqrt n\,h$,
$$
 L_n(h)=u^\top Z_n-\tfrac12 u^\top Iu-nQ_h(G_r^c)+o_P(1).   \tag{3}
$$
The missing mass is a penalty. On any fixed finite net of comparison
directions in a smaller ball it tends to zero along the prescribed
paths with $t=n^{-1/2}$. The CLT gives tight $Z_n$, hence tight $V(Z_n)$.
Restrict to the event that the optimizer lies in the smaller ball
and the fit in the radius $M$ ball. Its probability can be made
arbitrarily high. On bounded score sets the quadratic is uniformly
Lipschitz there. Refine the finite net after taking the probability
limit. Comparison in (3) forces both the quadratic loss and
$nQ_{\hat h}(G_r^c)$ to be negligible on these events. The former
bounds $\lambda_{\min}(I)\|\sqrt n\,\hat h-V(Z_n)\|^2/2$ from below.
Scaling along the optimizer ray gives $V^\top Z_n=V^\top IV$.

On $G_r$ the first estimate gives the scaled chord expansion, uniformly.
On the complement the squared scaled chord norm is bounded by
$4n(P(G_r^c)+Q_{\hat h}(G_r^c))$, and the omitted score energy tends
to zero. Let $M$ grow to conclude. This proves the expansion at the
**fit** even if the whole chart fails quadratic mean differentiability.

#### Two optional relaxations on paper

* In condition 2 any fixed $0<\alpha\le1$ works with
  $|a_h-a_k|\le W r^{1-\alpha}\|h-k\|^\alpha$. Use mesh
  $r2^{-j/\alpha}$ in (2). The score increments obey the same
  bound with $2^{1-\alpha}\|s\|$ in place of $W$. The log count
  is still linear in $j$ with a constant depending on $\alpha$.
  The half power is convenient at moving features.
* Instead of condition 3, an upper envelope $A_r\ge0$ for all
  $\mathbf1_{S\setminus G_r}\ell_h^+$, supported on $S\setminus G_r$
  with $P A_r^2=O(r^2)$, suffices. Then $P A_r=o(r^2)$ by
  Cauchy–Schwarz. In the rate proof the chance that $P_n A_r$
  exceeds any fixed small multiple of $r^2$ is $O(1/(nr^2))$ on
  all sufficiently small shells by Chebyshev. These probabilities
  sum to $O(1/M^2)$. On the root-$n$ window there are no omitted
  observations with high probability, exactly as before.

**Lean.** The open-chart (SM) case is checked by `SquareModulus.parameterLimit`, `SquareModulus.gaussian` ([SquareModulus](../../lean/Asymptotics/Intrinsic/SquareModulus.lean)) and `SquareModulus.efficient` ([Efficiency](../../lean/Asymptotics/Intrinsic/Efficiency.lean)). These use the same coordinate conclusions as [Section 5](#5-charts-and-reported-parameters), with (SM) in place of the patch envelope and VC. The cone, gain and observation-dependent radius are written proofs.

## 5. Charts and reported parameters

These theorems start from pointwise derivatives at fixed observations and return the law or the reported coordinates.

### Fitted law from pointwise derivatives

Fix a family $Q$ of specified measurable, nonnegative densities of integral one
relative to $\mu$. Observe IID data from $p\,d\mu$. Write
$c(q)=2(\sqrt q-\sqrt p)$ and $H(p,q)=\|c(q)\|_2/2$.
Use the Borel structure on $L^2(\mu)$ and assume it is second countable.

* Take a finite-dimensional real normed space $E$ of dimension $d$,
  and a chart $f$ with $f(0)=p$. For almost every $x$, the real function
  $h\mapsto c(f(h))(x)$ is Fréchet differentiable at zero. Write $D_x$ for
  this derivative. Check **rank** by showing that for every $v\in E$,
  if $D_x v=0$ for $\mu$-almost every $x$, then $v=0$.
* On some closed ball of positive radius about zero, all chart values belong to
  $Q$ and almost every density section is continuous on the ball. For a single
  integrable $W$ and each $h$ in the ball,
  $c(f(h))(x)^2\le W(x)\|h\|^2$ almost everywhere.
  Every arbitrarily small chart ball maps onto a set containing a Hellinger
  neighborhood of $p$ in $Q$. This coverage uses actual density versions.
* On some Hellinger neighborhood the square roots have finite VC subgraph dimension.
* The fitted densities are Hellinger consistent and their scaled chords are
  a.e. measurable. For every $\epsilon>0$, with probability tending to one the
  fit belongs to $Q$, truth and fit are positive on the sample, and the fit is
  within $\epsilon$ of the supremum of the **total** log likelihood over
  sample-positive trials. This includes an exact MLE whenever these events hold.
  The Lean probability bounds use outer measure for exceptional sets.

Then $h\mapsto c(f(h))$ is Fréchet differentiable at zero in $L^2(\mu)$.
Its derivative is $Av=[x\mapsto D_xv]$. There are an invertible linear $B:E\to\mathbb R^d$ and a linear
isometry $J:\mathbb R^d\to L^2(\mu)$ with $A=JB$ such that

$$\sqrt n\,c(\widehat q_n)\Rightarrow JZ,\qquad Z\sim N(0,I_d).$$

The covariance is the orthogonal projection onto $\operatorname{ran} A$.
Changing the orthonormal basis leaves the Gaussian law unchanged. The formal
conclusion gives the factorization and convergence. It concerns the fitted
law. A reported parameter can require an additional choice of local branch.

#### How the derivative is constructed

Fix $v$ and choose a positive sequence $t_j\to0$ with $t_jv$ inside the ball.
The functions $c(f(t_jv))(x)/t_j$ are measurable and converge almost everywhere
to $D_xv$. Their squares are bounded by $W(x)\|v\|^2$ simultaneously for all
$j$ off a countable union of null sets. The same bound passes to the limit.
Thus each $D_xv$ defines an $L^2$ class without assuming measurability of
$x\mapsto D_x$ or a common null set for all increments. This is
`direction_memLp`. The argument works in arbitrary normed real domains.

Pointwise linearity gives linearity of these classes. Finite dimension gives
continuity in `assemble_derivative`. This construction and the original
chart hypotheses yield `PointwiseChart.firstChart` even when rank fails.
The existing `FirstChart.dqm` then gives the full Fréchet expansion, including
sequences whose directions vary. Rank enters when applying the Gaussian
theorem. In coordinates the rank test amounts to linear independence of the
scalar partial derivatives modulo almost everywhere equality. Computing a
Gram matrix is optional.

#### Why the score is centered and supported on truth

1. Choose an orthonormal basis of the range of $A$. This constructs $J$ and
   $B$. The chart applied to $B^{-1}v/\sqrt n$ gives reach at every large
   sample size by dominated differentiation.
2. On $\{p=0\}$ every scaled chord is nonnegative. This property is closed
   in $L^2$ by a subsequence converging almost everywhere. Apply it to
   $Jv$ and $J(-v)$ to get zero there. Moving supports are allowed.
3. Choose measurable representatives of $Je_i$ and put
   $s_i=Je_i/\sqrt p$ on $\{p>0\}$, zero elsewhere. Thus
   $Jv=\sqrt p\langle s,v\rangle$. Isometry gives
   $E_p[ss^\top]=I_d$, including square integrability. Every chord has
   nonpositive inner product with $\sqrt p$ by normalization. Both signs
   of the tangent give equality, so $E_p s=0$.
4. Check the new representative against $D_x$ on a finite basis of $E$.
   A single full-measure set then works for every direction. This allows
   reuse of FirstChart.gaussian without strengthening pointwise regularity.

Injectivity is a chart condition. For example a regular Bernoulli interval
can also be written $1/2+h^3$ with derivative zero at the truth.
The intrinsic law still has a regular chart in the probability coordinate.

### Reported parameters

Use the [same normalized density versions and IID setup](#fitted-law-from-pointwise-derivatives).
Let $E$ be a finite-dimensional real normed space of dimension $d$ with
its Borel structure. Let $m_n$ be the reported increment from the true
parameter. Write $p=f_0$, $c(h)=2(\sqrt{f_h}-\sqrt p)$ and take the
following hypotheses.

* **Local patch.** On a closed ball about zero of positive radius all
  $f_h$ belong to the model $Q$. For almost every observation the density
  section is continuous on the ball. For one integrable $W$, each $h$ in
  the ball satisfies $c(h)(x)^2\le W(x)\|h\|^2$ almost everywhere.
* **First order and rank.** Almost every $c(\cdot)(x)$ is Fréchet
  differentiable at zero. If $D_xv=0$ almost everywhere then $v=0$,
  where $D_x$ denotes this derivative.
* **Complexity.** The square roots on some positive-radius parameter ball
  have finite VC subgraph dimension. The two balls can differ.
* **Fit.** Each $m_n$ is a.e. measurable and $m_n\to0$ in probability.
  For every $a>0$, with probability tending to one, $f_{m_n}\in Q$,
  truth and fit are positive at the sample, and the fit loses at most $a$
  in total log likelihood against every sample-positive trial in $Q$.
  Exceptional events use the outer probability convention.

Then `RootPatch.parameterLimit` supplies a linear equivalence
$B:E\to\mathbb R^d$ and an isometry $J:\mathbb R^d\to L^2(\mu)$ such that

$$
Dc(0)=JB,\qquad \sqrt n\,m_n\Rightarrow B^{-1}Z,\qquad Z\sim N(0,I_d).
$$

In Euclidean coordinates the information form is
$\langle Dc(0)u,Dc(0)v\rangle=\langle Bu,Bv\rangle$, so the covariance
is $(B^* B)^{-1}$. The formal conclusion is the displayed factorization
and convergence. There is no parameter dimension cutoff beyond finiteness.

#### Why a local patch is enough

1. The pointwise construction and dominated differentiation use no cover.
   The proof now exposes `RootPatch.linearize` and `FirstChart.dqm_of_patch`.
   Full rank gives a lower bound for the derivative. Subtracting the little-o
   remainder gives $\|h\|\le C H(p,f_h)$ on a sufficiently small ball.
2. Use the image of a smaller ball as the comparison model. Its Hellinger
   cover follows from that bound, and its VC condition follows by restriction.
   Global comparison against this image still holds on the event that the
   fitted increment belongs to the ball. The probability lost is at most the
   sum of the probabilities of failed global comparison and leaving the ball.
3. Dominated convergence gives continuity of the chord into $L^2$ on the
   original ball. The proof uses a simultaneous envelope obtained by a
   countable dense set and section continuity. Extend the chord by zero
   outside the ball using the truth as fallback. This measurable extension
   agrees locally with the original chord. It is used only in the proof.
   The estimator and the likelihood optimization are unchanged.
4. Apply the intrinsic law theorem to the extension. Composing with
   $B^{-1}J^*$ gives derivative identity at zero. The existing
   `undoChart` argument returns to the reported increment.

This result needs parameter consistency. When only consistency of the
fitted laws is known, keep [the recovery argument](identification.md).
An exact MLE is included when the comparison events hold. Attainment,
uniqueness, gain limits and constrained boundary limits are separate.

### Efficiency

[RootPatch.efficient](../../lean/Asymptotics/Intrinsic/Efficiency.lean)
uses the parameter theorem with the increment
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

### Pointwise tangency on laws

Work with actual measurable nonnegative probability density versions $q\in\mathcal Q$ relative to $\mu$, with truth $p\in\mathcal Q$. Write
$$
d_q=2(\sqrt q-\sqrt p),\quad H(p,q)=\|d_q\|_2/2,\quad B_r=\{q:H(p,q)\le r\}.
$$
Fix a finite-dimensional subspace $T\subset L^2(\mu)$ supported on $\{p>0\}$ and orthogonal to $\sqrt p$. Let $v_q=\Pi_T d_q$ using fixed basis versions and set $R_q=d_q-v_q$. Assume the following.

1. **Domination.** For some $W\in L^1(\mu)$, for every sufficiently small $r>0$ and every $q\in B_r$,
   $(\sqrt q-\sqrt p)^2\le W r^2$ almost everywhere. The exceptional set may depend on $q$.
2. **Pointwise tangency.** Outside a common null set, $\sup_{q\in B_r}|R_q(x)|/r\to0$.
3. **Separability.** Each sufficiently small ball admits a countable set of trials whose residuals approximate every residual by a sequence pointwise off a common null set for that ball. Sequences may depend on the trial but must work simultaneously over observations. Continuity in a separable metric chart suffices.
4. **Complexity.** The square-root densities on one fixed ball are VC-subgraph. For example, bounded pairwise crossings suffice on the line. This is one sufficient choice.
5. **Reachability.** For each $u\in T$, the distance from $u$ to $\{\sqrt n\,d_q:q\in\mathcal Q\}$ tends to zero.

For iid observations from $p$, suppose the fitted law $\widehat q_n$ is Hellinger-consistent, has measurable scaled chord, and maximizes the ordinary total log likelihood up to $o_P(1)$. More precisely, for each $\delta>0$ the fit belongs to the model, has positive likelihood and is within $\delta$ of every positive-likelihood competitor with probability tending to one. Use outer probabilities for failures. Then
$$
2\sqrt n\,(\sqrt{\widehat q_n}-\sqrt p)\ \Rightarrow\ N_T(0,I_T).
$$
The limit is a standard Gaussian on $T$, embedded in $L^2(\mu)$. Existence, consistency and the likelihood comparison are separate obligations. The Lean statement supplies an isometry $J$ into $T$, centered isotropic score coordinates $s$, and coefficients $a_q$ with $Ja_q=v_q$ represented by $\sqrt p\langle s,a_q\rangle$. In the displayed formulation take an orthonormal basis of $T$ and divide its elements by $\sqrt p$ on the truth support, using zero elsewhere. Lean also asks for the usual Borel and second-countability instances of the ambient Hilbert space.

#### Why it works

The projection has norm at most $2r$ on $B_r$, so for each trial
$$
R_q(x)^2\le 8[W(x)+p(x)\|s(x)\|^2]r^2
$$
almost everywhere. Take the supremum of the squared residuals divided by $r^2$ over the countable set. This is measurable. Its bound holds simultaneously over the countable set, and separability makes it the full supremum almost everywhere. Along any sequence of radii tending to zero the supremum tends to zero almost everywhere by pointwise tangency. Dominated convergence proves (U-H). The same sequences restricted to $\{p>0\}$ approximate $R_q/\sqrt p$ under the true law. The existing VC theorem therefore gives the empirical control and the Gaussian limit. This argument uses neither strict differentiability of a chart nor two-trial Lipschitz bounds.

### A common carrier

Write $q=p e^{u_q}$ locally. The identity
$$
q-p-pu_q=(\sqrt q-\sqrt p)^2+
 2p(e^{u_q/2}-1-u_q/2)
$$
has two nonnegative terms. The [gap bound](envelopes.md) $q-p-pu_q\le Wr^2$ on $B_r$ gives condition 1 immediately. For condition 2 it suffices, simultaneously at almost every $x$, that the ratio identity hold locally,
$$
\sup_{q\in B_r}|u_q(x)|=O_x(r),\qquad
\sup_{q\in B_r}|\sqrt{p(x)}u_q(x)-v_q(x)|=o_x(r).
$$
On $\{p>0\}$ the second estimate implies the first because $|v_q(x)|\le 2r\sqrt{p(x)}\|s(x)\|$. On a common zero set take $u_q=0$. The exponential Taylor error is then $O_x(r^2)$. These are the inputs of the checked theorem **from_log_gap**. The square-root route itself does not require a common carrier. For example, at a point where $p=0$ the root bound can still hold for nonzero $q$.

#### A regular chart from the log gap

[FirstChart](../../lean/Asymptotics/Intrinsic/FirstChart.lean), [ChartGaussian](../../lean/Asymptotics/Intrinsic/ChartGaussian.lean) and [ChartLimit](../../lean/Asymptotics/Intrinsic/ChartLimit.lean) formalize the following version. Let $p=f_0$ and use an open finite-dimensional chart with pointwise log derivative $A_x$ at zero and the gap bound $f_h-p-pu_h\le W\|h\|^2$. Require actual versions on a common carrier with the pointwise expansion valid off one common null set. Set $Lh=\sqrt p\,A_xh$, and assume $I=L^*L$ is positive definite. Require that every sufficiently Hellinger-close trial admits a representation with $h$ tending uniformly to zero as the ball shrinks. This last condition prevents remote branches from escaping the local analysis.

**Lean inputs.** In logChartLimit the chart maps a closed ball of positive radius into the model of measurable, nonnegative, normalized densities. The coverage equality is equality of the specified density functions. Off one null set require $u_x(0)=0$, continuity on the ball, $f_h(x)=p(x)\exp u_x(h)$ there and a derivative at zero $A_xh=\langle s(x),Bh\rangle$. The gap bound may hold almost everywhere separately for each trial, with one integrable $W$. Supply an invertible linear $B$ and a measurable centered square-integrable $s$ with second moment the identity under the truth. This factors the information as $B^*B$. Lean takes centering and the factorization as inputs.

By the identity, $|d_{f_h}|^2\le4W\|h\|^2$ almost everywhere for each $h$. Taking directional limits first on a countable dense set gives $\|L_x\|^2\le4W(x)$ almost everywhere. Along every sequence $h\to0$, dominated convergence gives $d_{f_h}=Lh+o_{L^2}(\|h\|)$. Normalization gives $\langle\sqrt p,Lh\rangle=0$ by differentiating the squared norm. Full rank gives $H(p,f_h)\asymp\|h\|$ locally. In $T=\operatorname{ran}L$, projection therefore gives $v_{f_h}=Lh+o_{L^2}(\|h\|)$. Because $T$ is finite dimensional the latter error is also $o_x(\|h\|)$ using its fixed basis versions. The same $W$ up to a constant and the pointwise log derivative now give conditions 1 and 2. The rays $h=b/\sqrt n$ reach $Lb$. Continuous sections and continuous projected coordinates on a separable chart give condition 3. Verify complexity separately.

**Statistical inputs and conclusion.** For IID data require finite VC-subgraph dimension of the square roots on one Hellinger ball. The reported increments $m_n$ converge in probability to zero. Both $m_n$ and the scaled chord are a.e. measurable, with the Borel and second countability hypotheses in the theorem. For every fixed positive tolerance, with probability tending to one the fitted density belongs to the model, both it and the truth are positive on the sample, and its total log likelihood is within tolerance of every sample-positive trial. Exact maximizers qualify on events with these properties. The theorem gives
$$
\sqrt n\,m_n\Rightarrow B^{-1}Z,\qquad Z\sim N(0,1_d).
$$
The proof first embeds $v$ as $Jv=\sqrt p\,\langle s,v\rangle$. The intrinsic theorem FirstChart.gaussian needs only law consistency and gives $JZ$ for the scaled doubled chord. For reported increments, continuity at zero already gives law consistency. Composing the chord with $B^{-1}J^*$ gives a map $g$ with derivative the identity. Locally $\|h-g(h)\|=o(\|g(h)\|)$, so tightness of $\sqrt n\,g(m_n)$ makes the scaled difference negligible. This last step is undoChart.

**Interpretation on paper.** For a consistent reported fit on that branch, applying $(L^*L)^{-1}L^*$ gives the usual covariance $I^{-1}$. Restricting to a fixed linear slice with inclusion $C$ gives $(C^*IC)^{-1}$. Neither the 353 population rows nor the marginal Jensen argument verify these extra requirements automatically.

## 6. How the theorems fit together

| Result | Asks for | Gives | Relation |
|---|---|---|---|
| [Two-sided](#2-two-sided-theorem-on-hellinger-balls) | (U-S), (E), directions, consistent near-maximizer | Uniform two-sided expansion, chord, gain | Implied for the fitted chord and gain by the one-sided theorem when complexity comes from VC. Its uniform lower expansion is not. |
| [Raw kernels](#3-a-recipe-for-raw-kernels) | One oscillation bound (O), rank, capture | Existence, consistency, chord, gain, coordinates | Verifies the two-sided theorem |
| [Observation-dependent radius](#4-an-observation-dependent-radius) | Half-power modulus on safe sets, small omitted mass, comparison paths | Coordinates, chord at the fit, gain, cones | Not comparable. It needs neither DQM of the whole chart nor VC, but two-trial bounds on safe sets. |
| [Pointwise charts](#5-charts-and-reported-parameters) | Pointwise derivative, radial envelope, VC, rank | Chord or reported coordinates | Verifies the two-sided theorem on a local image |
| [One-sided](one-sided.md) | An upper root of small excess mass, reach | Upper expansion, chord, gain | Weaker geometry than (U-S). Allows deep downward excursions and mass off support. |
| [Normalized upper bound](one-sided.md#a-shortcut-for-normalized-likelihoods) | $q_h\le(1+o(\lvert h\rvert^2))p_h$ for a regular $p_h$ | Coordinates and gain only | Outside the strict one-sided theorem |
| [Upper process and fixed rays](one-sided.md#random-trials-above-fixed-trials-exactly) | Upper fluctuation bounds, separate expansions on dense rays | Coordinates and gain | Weakest process assumption. Keeps pointwise differentiability. |

Consistency is an assumption in all of them except the raw-kernel recipe, which derives it from capture. [Consistency](consistency.md) proves it from clipped log ratios.
