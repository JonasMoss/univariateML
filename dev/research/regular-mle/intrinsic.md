# Maximum likelihood on Hellinger balls

See [one-sided Hellinger regularity](frame/intrinsic-plus.md) for a weaker alternative when the goal is the fitted chord and gain.

Fixed truth, iid observations. This is a law-space version of [Sections 4 and 5](theory.md), with a weaker envelope requirement on unobserved support. See the [Lean status](lean-plan.md#intrinsic-gaussian-limit) for the checked linear-space result and the remaining assumptions. No priority claim. The [global consistency results](windows.md) supply one input. Local coverage of the whole fitted model is a separate question.

## The objects

Fix a dominated family of laws containing $P$, with actual finite density versions relative to $\mu$. Write $p$ for truth, $q$ for a trial density, $S=\{p>0\}$ and
$$
 d_Q=2(\sqrt q-\sqrt p),\qquad
 H(P,Q)=\|d_Q\|_2/2,\qquad
 B_r=\{Q:H(P,Q)\le r\}.
$$
Norms here are in $L^2(\mu)$ unless indicated. Let $T$ be a finite-dimensional linear subspace supported on $S$ and perpendicular to $\sqrt p$. Write $\Pi$ for orthogonal projection onto $T$ and set
$$
 v_Q=\Pi d_Q,\quad R_Q=d_Q-v_Q,\quad
 s_u=u/\sqrt p\ \text{on }S,\quad
 D_Q=R_Q/\sqrt p\ \text{on }S.
$$
Extend quotients by zero. Use consistent representatives from a fixed basis of $T$. Assume measurability or use outer bounds and measurable fits. All pointwise assertions about a family of versions hold outside **one common null set**. A likelihood evaluated at data cannot be recovered from arbitrary equivalence classes modulo separate null sets.

There is a natural choice of $T$. Take the span of all strong limits of $a_j d_{Q_j}$ for $a_j\to\infty$, $Q_j\to P$. Check finite dimension and support. Orthogonality follows from $\langle d_Q,\sqrt p\rangle=-H^2(P,Q)$. The conditions below also work with a larger finite space. Merely listing existing limits can miss escaping directions.

## Three conditions

**Envelope.** The direct translation is
$$
 \tag{U-H}
 \left\|\sup_{Q\in B_r}|(1-\Pi)d_Q|\right\|_2=o(r).
$$
In fact throughout it suffices to require
$$
 \tag{U-S}
 \left\|\sup_{Q\in B_r}|D_Q|\right\|_{P,2}=o(r),
 \qquad \sup_{Q\in B_r}Q(S^c)=o(r^2).
$$
The first condition in (U-S) is the observed part of (U-H). Off $S$ the squared residual integrates to $4Q(S^c)$ for each law. Either version implies $\sup_{B_r}\|R_Q\|_2=o(r)$. The reverse implication generally fails.

The [short selector theorem](thin-boxes.md) gives an equivalence between (U-H) and the individual normal energy bound under a short traversal hypothesis. The chart route can postpone projection until after the envelope estimate.

**Complexity.** Assume the actual square-root densities in one fixed Hellinger neighborhood are VC-subgraph. On an ordered observation space, a bound $D$ on the length of every strictly alternating sequence of pairwise density comparisons gives VC-subgraph dimension at most $D$. A shattered list cannot repeat an observation, since nested thresholds preclude one labelling. Sort the observations and realize alternating labels and their complements. The two resulting densities beat each other strictly in alternation, since one root is above and the other at or below each threshold. Ties elsewhere do not matter.

Two useful certificates follow.

* If each strict comparison $\{x:q(x)>q'(x)\}$ is a union of at most $K$ intervals, then $D=2K$ works. On a list of length $2K+1$, the first winner would need $K+1$ different intervals.
* On the real line, suppose each unequal pair admits an interval containing all strict comparisons and a continuous function on it that is positive wherever the first wins and negative wherever the second wins. If this function has at most $K$ zeros in the interval, then $D=K+1$ works by the intermediate value theorem in the gaps between successive observations. An open common support is allowed. A log-density difference can serve as the function on that support.

The [Lean comparison results](lean-plan.md#ordered-comparisons) include both implications. A bound on modes of each density alone does not give this comparison bound.

For the VC route assume that on each sufficiently small ball and for each positive sample size the absolute paired supremum
$$
 \sup_{Q\in B_r}\left|\sum_{i=1}^n (D_Q(X_i)-D_Q(X_i'))\right|
$$
has an integrable version for independent iid samples. This specifies the measurability needed in symmetrization. It suffices that on each ball a countable subclass approximates every residual pointwise by sequences outside one common null set. The paired supremum then agrees almost surely with a countable supremum, and the common square-integrable envelope gives integrability. VC dimension by itself only controls finite traces. The direct outer bound below can be used independently of this paired-sample assumption.

More generally one can replace VC and the paired-sample assumption by the single bound
$$
 \tag{E}
 \sup_n E^*\sup_{Q\in B_r}|\mathbb G_n D_Q|=o(r),
 \qquad \mathbb G_n=\sqrt n(P_n-P).
$$

**Attainable directions.** Let $C\subset T$ be a closed cone containing zero. Require
$$
 \tag{G}
 \begin{aligned}
 &\sup_{0<H(P,Q)\le r}\frac{\operatorname{dist}(v_Q,C)}{H(P,Q)}\to0,\\
 &\text{for each }u\in C\text{ there exist }Q_n\text{ with }\sqrt n\,d_{Q_n}\to u.
 \end{aligned}
$$
Empty suprema here are zero. If $C$ is the set of strong tangent limits above, the first line is automatic under (U-S) by subsequence compactness of $v_Q/H(P,Q)$ in $T$. The second asks that directions can be reached at every statistical scale. If each direction is approached along a continuous arc of laws starting at truth with convergent normalized chords, use the intermediate value theorem on chord length. When $C=T$ the first line is vacuous.

## Results in order of dependence

Define the random element $Z_n\in T$ by $\langle Z_n,u\rangle=\mathbb G_n s_u$. Because $Ps_u=0$ and $Ps_us_v=\langle u,v\rangle$, it converges to standard Gaussian $Z$ on $T$. Let $\ell_n(Q)$ be total log likelihood relative to $P$.

**1. Local expansion and rate.** Under (U-S) and complexity, for every fixed $M$,
$$
 \tag{L}
 \sup_{B_{M/\sqrt n}}
 \left|\ell_n(Q)-\langle Z_n,\sqrt n\,v_Q\rangle
                       +2nH^2(P,Q)\right|=o_P(1).
$$
Any Hellinger-consistent fit with $\ell_n(\widehat Q_n)\ge-o_P(1)$ has $\sqrt n H(P,\widehat Q_n)=O_P(1)$. Neither conclusion needs (G).

**2. Selection.** Add (G) and suppose the consistent fit is within $o_P(1)$ of the supremum in total log likelihood over a fixed Hellinger neighborhood containing the fit with probability tending to one. A global near-maximizer suffices. For convex $C$,
$$
 \tag{P}
 \sqrt n\,d_{\widehat Q_n}=\Pi_C Z_n+o_P(1),\qquad
 2\ell_n(\widehat Q_n)=4nH^2(P,\widehat Q_n)+o_P(1)
 =\|\Pi_C Z_n\|^2+o_P(1).
$$
The first error is in $L^2(\mu)$. For a general closed cone take joint convergence in distribution to $(\Pi_C Z,\|\Pi_C Z\|^2)$ for the scaled chord and doubled gain. Projection is unique for Gaussian-almost every input.

**3. Linear tangent space.** For $C=T$ both scalar statistics converge to $\chi^2_{\dim T}$. A real functional with expansion $F(Q)-F(P)=\langle b,v_Q\rangle+o(H(P,Q))$ has root-$n$ limit $N(0,\|b\|^2)$ for $b\in T$. Under iid local alternatives $\sqrt n\,d_{Q_n}\to u\in T$, the fitted chord relative to truth has limit $Z+u$ and relative to $Q_n$ has limit $Z$. For a convex cone replace the former limit by $\Pi_C(Z+u)$ and subtract $u$ for the latter.

## Proof

The [Lean VC specialization](lean-plan.md#vc-subgraphs-on-one-hellinger-ball) proves the implication to (E) for the aligned finite-dimensional model under (U-H). It uses a discrete chaining bound in place of the entropy integral below. The weaker (U-S) version here remains a written proof.

**Complexity implies (E).** Put $g_Q=d_Q/\sqrt p$ on $S$, zero elsewhere. Then $g_Q=s_{v_Q}+D_Q$. Write $A$ for the Euclidean length of the vector of scores of an orthonormal basis, so $PA^2=\dim T$. Set $F_r=\sup_{B_r}|D_Q|$ and $J_r=F_r+2rA$. Both $g_Q$ and $s_{v_Q}$ have envelope $J_r$, of norm $O(r)$. The first class is VC-subgraph by pointwise positive rescaling and translation on $S$, the second is finite dimensional. Cover them separately in $L^2(\nu)$ for any empirical probability $\nu$. The differences have covering numbers at radius $\epsilon\|J_r\|_{\nu,2}$ at most $(K/\epsilon)^k$ for fixed constants (enlarge constants for internal nets). We do not need closure of VC classes under subtraction.

Conditional Rademacher chaining from zero thus bounds the expected normalized signed supremum by
$$
 C\int_0^{\|F_r\|_{P_n,2}}
 \sqrt{\log(K\|J_r\|_{P_n,2}/t)}\,dt
 \ \le C'\sqrt{\|F_r\|_{P_n,2}\|J_r\|_{P_n,2}} .
$$
Use the zero convention for zero diameter. The last inequality uses $\sqrt{\log(K/x)}\le C/\sqrt{x}$ on $(0,1]$. Symmetrization and Cauchy–Schwarz give (E), uniformly in $n$. See the [empirical process references](references.md). Consequently $E^*\sup_{B_r}|\mathbb G_n g_Q|=O(r)$.

**Drift and localization.** The useful exact identity is
$$
 Pg_Q=2\int\sqrt{pq}\,d\mu-2=-H^2(P,Q).
$$
Since $2\log(1+g/2)\le g$, on $a\le H(P,Q)\le2a$ the gain is at most $\sqrt n\,\mathbb G_n g_Q-na^2$. For $na^2\ge2$, Markov bounds the probability that some gain reaches $-1$ by $C/(\sqrt n a)$. Sum over $a=2^jK/\sqrt n$ to a sufficiently small fixed radius, using consistency outside. The bound is $O(1/K)+o(1)$.

**Expansion.** Uniformly on $B_{M/\sqrt n}$,
$$
 \sum_i g_Q(X_i)=\langle Z_n,\sqrt n\,v_Q\rangle-nH^2(P,Q)+o_P(1)
$$
by (E). The expectation of $\sum_i F_{M/\sqrt n}(X_i)^2$ tends to zero. The finite-dimensional law of large numbers for score products and Cauchy–Schwarz give $\sum_i g_Q(X_i)^2=n\|v_Q\|^2+o_P(1)=4nH^2+o_P(1)$ uniformly by orthogonality. Also $\max_i A(X_i)/\sqrt n=o_P(1)$ by square integrability. Thus $\max_i\sup_Q|g_Q(X_i)|=o_P(1)$ on this ball. Taylor expansion of $2\log(1+g/2)$ through $-g^2/4$ has total error bounded by a constant times the maximum times the quadratic sum with high probability. This proves (L).

**Selection.** On tight scaled balls replace $\sqrt n d_Q$ by $\sqrt n v_Q$ at cost $o(1)$ in norm. The objective is uniformly $\langle Z_n,w\rangle-\|w\|^2/2+o_P(1)$ at $w=\sqrt n v_Q$. By (G) the tight fitted $w$ is $o_P(1)$ from $C$. For the lower comparison use a finite $\epsilon$-net in $C\cap\{\|w\|\le2K\}$ and the finitely many approximating sequences from (G). On $\|Z_n\|\le K$ this ball contains every optimum. The approximation costs $O_K(\epsilon)+o_P(1)$. Send $\epsilon$ down and $K$ up. Therefore the fitted value differs from the cone optimum by $o_P(1)$. For convex $C$ the projection inequality bounds the squared distance to the optimum by twice the objective gap after moving to $C$. Along any maximizing ray $\langle Z_n,w\rangle=\|w\|^2$, including the zero case.

For nonconvex $C$, every subsequential joint limit of the tight pair $(Z_n,w)$ has its second component maximizing the limiting quadratic by continuity of distance to $C$. The finite convex function $z\mapsto\sup_{w\in C}(\langle z,w\rangle-\|w\|^2/2)$ is differentiable Lebesgue-a.e., and all maximizers are subgradients. This proves uniqueness a.s. and the claimed joint limit. For local alternatives the product mass outside $S^n$ is $o(1)$ by (U-S). Equation (L) gives a limiting log likelihood ratio $\langle Z,u\rangle-\|u\|^2/2$ with exponential of mean one. Le Cam's first and third lemmas give contiguity and the stated tilt.

## Checking the assumptions without choosing coordinates

The [projected graph criterion](strict.md#2-intrinsic-geometry) separates pairwise secant control from local filling and statistical reachability. See the [Lean proof and hypotheses](lean-plan.md#projected-graphs-and-reachability).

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

**Reusing the old checks.** A locally regular chart with injective square-root derivative and the old (U) verifies (U-H) on its image. Indeed the lower singular value bounds the displacement by a constant times $H$ close to truth. Projection removes the derivative and the projected remainder has envelope bounded by a fixed basis length times its supremal norm. For (E) use the old centered remainder bound and subtract its finite-dimensional projection, again $o(r)$. The same argument works for a finite union of such images covering a Hellinger neighborhood, using the span of their derivative spaces and a finite sum of envelopes. Feasible tangent directions from all images must be included. No choice among equivalent reported parameter values is needed. The coverage premise is essential. The [written recovery audit](recovery.md) treats the 390 viable rows, including label symmetry and discrete recovery.

## Independent stress tests

**Geometry and VC without (U-S).** On $(0,1)$ let truth be uniform and $f$ equal $+1$ on the left half and $-1$ on the right. Include all densities
$$
 q=1+t f+\mathbf1_I-|I|,\qquad 0<|t|\le1/8,\quad |I|=|t|^6
$$
for intervals $I$ inside the left half. These positive densities have uniformly bounded pairwise crossings. In norm $d_Q=tf+O(t^2)$ uniformly, since the square-root effect of the spike is $O(|t|^3)$. The tangent cone is the full line and (G) holds. Yet the pointwise residual envelope stays bounded below on the left half. At $t=1/\sqrt n$ place the interval around an observed left-half point, possible with probability tending to one. The correction outside the interval costs $O(nt^6)$ and the gain inside is at least $\log 2-o(1)$ over the smooth background. The projected linear and drift terms differ from the background's by $o_P(1)$ uniformly at that scale. Thus (L) fails.

**(U-H) and consistency without complexity.** Use the same background but include
$$
 q=1+t f+|t|^{3/2}(\mathbf1_E-|E|),
 \qquad 0<|t|\le1/8,
$$
where $E$ is any union of at most $\lfloor |t|^{-2}\rfloor$ intervals in $(0,1)$ of total length at most $1/4$. Uniformly pointwise $d_Q=tf+O(|t|^{3/2})$. Thus $H\asymp |t|$ near zero, also bounded away from zero for $|t|$ bounded below since $|q-1|\ge |t|-|t|^{3/2}$. We have (U-H) and (G) for the full line. The log likelihood ratios satisfy a uniform strong law. Near zero their sup norm tends to zero, and away from zero the number of constant pieces and their heights are bounded, so use the empirical cdf law. Hence global near-maximizers are Hellinger consistent by the Hellinger drift bound. But at $t=1/\sqrt n$ one can cover every observation with $E$. The log gain over the background is at least $c n^{1/4}$ while the background gain is tight. Even the Wilks conclusion fails. Open intervals with rational endpoints and a countable dense set of scales including these scales suffice.

**Both analytic conditions without reachability.** Take the fair coin and alternatives with first-cell probabilities $1/2\pm 2^{-j}$, $j\ge2$. The full tangent line occurs along subsequences. Finite support gives (U-H) and VC. The unit tangent coordinate of the scaled chord is $\pm 2\sqrt n\,2^{-j}+O(\sqrt n\,2^{-2j})$. Along $n=4^k$ its nonzero finite limit points are precisely the signed powers of two. The second line of (G) fails. By localization, (L), and comparison with each fixed grid point, the limit is projection of a standard normal onto this closed grid including zero. Ties have probability zero. This is not a Gaussian. A tangent cone defined through subsequences alone would give the wrong answer.

**Support.** At a point mass on a two-point space, adding probability $a/n$ to the absent point costs asymptotic log likelihood $-a$ on true samples. Its scaled doubled chord tends to a vector of length $2\sqrt a$ supported on the absent point. There is no corresponding Gaussian score under truth. This explains the support condition even on finite spaces.
