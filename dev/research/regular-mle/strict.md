# Strict differentiability, secants and local oscillations

The [energy equivalence](lean-plan.md#strict-differentiability-and-energy) and [scalar path argument](lean-plan.md#scalar-paths-and-the-empirical-contraction) have Lean proofs. The [projected graph theorem](lean-plan.md#projected-graphs-and-reachability) is also checked, including statistical reachability. The [multidimensional oscillation bound](lean-plan.md#multidimensional-oscillation) is checked through the Gaussian limit for projected residuals and [raw kernels](#normalization-and-projection-by-cancellation). Write $w$ for a root or raw kernel in $L^2(\mu)$, with actual versions on a common observation space. In law space use the [doubled chords](intrinsic.md). Constants can change under this factor of two. Work with finite parameter dimension, sigma-finite measure, and measurable suprema or measurable majorants throughout.

## 1. What energy detects

Write $B_r$ for the closed parameter ball centered at zero. For a linear map $A$ define
$$
 e(r)=\sup_{h\ne k\in B_r}
 \frac{\|w_h-w_k-A(h-k)\|_2}{|h-k|}.
$$
Strict differentiability means $e(r)\to0$. Assume joint measurability, $w_0\in L^2$, ordinary section differentiability for almost every observation at **each** parameter, and absolute continuity on each parameter segment for almost every observation. Write $G_h(x)$ for the gradient, zero where missing, $G_0\in L^2$, $Av=G_0\cdot v$, $J(h)=\int|G_h|^2$. Assume nearby roots are in $L^2$, which also follows from a local energy bound by integration on segments.

**Equivalence.** With $m(r)=\sup_{h\in B_r}\|G_h-G_0\|_{L^2(\mu;\mathbb R^d)}$, for balls inside the chart,
$$
 e(r)\le m(r)\le\sqrt d\, e(2r).
$$
Indeed integrate the gradient difference along the segment and apply Jensen and Fubini as in the [segment proof](rays.md#one-segment-test-for-the-entire-regular-ledger). Conversely fix $h\in B_r$. Take scalar difference quotients from $h$ in each coordinate, with step tending to zero inside $B_{2r}$. Fatou bounds each integrated squared coordinate error by $e(2r)^2$. Sum. This direction does not require DQM at nearby trials.

Consequently strict differentiability is equivalent to strong gradient continuity at the truth. If also $G_h(x)\to G_0(x)$ almost everywhere on $\{G_0\ne0\}$, both are equivalent to
$$
 \limsup_{h\to0}J(h)\le J(0).
$$
Necessity follows from norm continuity and sufficiency from the positive-part identity in the segment proof. Without pointwise convergence one can instead check the same upper bound and $\liminf_{h\to0}\int G_h\cdot G_0\ge J(0)$, by expanding the square. All these tests use ordinary limits over trials.

**Stress test.** Energy alone misses changes of orientation. In [the folded kernel](theory.md#3-an-energy-criterion) the $v$ derivative is $-1$ at $(u,u^2)$ for $u\ne0$, versus $+1$ at zero. Thus $e(2|(u,u^2)|)\ge2$ by the single-coordinate Fatou argument, despite continuous energy and a uniform quadratic remainder. This is a raw kernel example.

For a full-rank normalized example on $(0,1)$ put $a(x)=2x-1$, $\phi(z)=(1-z^2)_+^2$ and
$$
 w_t=1+ta+t^2\phi((x-t)/t^4)\quad(t>0),\qquad w_t=1+ta\quad(t\le0),
 \qquad q_t=w_t/\|w_t\|_2.
$$
For small $t$ the positive bump has norm $O(t^4)$ and integral $O(t^6)$. The normalizer is $1+O(t^2)$ with derivative $O(t)$ by substitution. Thus $q'_0=a$, the pointwise remainder is uniformly $O(t^2)$, and (U) holds. With $z=(x-t)/t^4$ the bump derivative is $2t\phi-t^{-2}\phi'-4tz\phi'$. Its norm tends to $\|\phi'\|_{L^2(-1,1)}>0$ while its support shrinks. Normalization preserves this discrepancy. The derivatives are bounded in norm, so the chart is Lipschitz, yet strict differentiability fails. Even the **law-space** secant condition below fails for the natural tangent line. The derivative's component perpendicular to $a$ stays bounded away from zero since the concentrating derivative pairs with $a$ by $o(1)$. Sufficiently short secants approximate these derivatives at each positive trial.

For the [422 guarded rows](rays.md#audit-by-proof-route), the stronger segment hypotheses already used there therefore give strict differentiability. Smooth normalization at nonzero norm and $C^1$ coordinate maps preserve it by composing the two-point estimates. Mere differentiability of a coordinate change at zero only transfers the ordinary expansion. No rank or global coverage claim follows from this count.

## 2. Intrinsic geometry

Fix $T$ finite dimensional with orthogonal projection $\Pi$. Use $d_Q=2(\sqrt q-\sqrt p)$, $v_Q=\Pi d_Q$, $R_Q=d_Q-v_Q$. In this section $B_r$ denotes the Hellinger ball around $P$ within the fitted laws. Define
$$
 \alpha(r)=\sup_{Q\ne Q'\in B_r}
 \frac{\|R_Q-R_{Q'}\|_2}{\|d_Q-d_{Q'}\|_2}.
$$
Take empty suprema as zero. The following two properties are equivalent.

1. $\alpha(r)\to0$.
2. Locally the chords form a graph $v+b(v)$ over a subset of $T$ containing zero, $b(0)=0$, $b(v)\perp T$, and the Lipschitz constant of $b$ on shrinking projected neighborhoods tends to zero.

Indeed Pythagoras gives $\|v_Q-v_{Q'}\|\ge\sqrt{1-\alpha(r)^2}\|d_Q-d_{Q'}\|$. Projection is injective for small $r$ and the graph slope is at most $\alpha(r)/\sqrt{1-\alpha(r)^2}$. Fix one such ball before shrinking. Taking one endpoint at truth shows that small projected radii within that graph imply small chord radii. The converse follows by contraction of projection.

**When does an open chart exist?** Exactly when the projected image of this local graph contains a neighborhood of zero in $T$. Then $v\mapsto v+b(v)$ is a strictly differentiable chart with derivative inclusion. In the opposite direction suppose a strictly differentiable chart of doubled chords has derivative $A$ onto $T$ with least singular value $s>0$, and its sufficiently small parameter neighborhoods cover Hellinger neighborhoods. Within $B_r$ in parameter space, chord distances are at least $(s-e(r))|h-k|$, and normal differences at most $e(r)|h-k|$. This proves the secant condition. To realize a small $v$, solve
$$
 h=A^{-1}\big[v-\Pi(d(h)-Ah)\big].
$$
This is a contraction on the closed parameter ball for $e(r)<s$ and $\|v\|\le(s-e(r))r$. Hence every sufficiently small projected vector occurs. In particular the reachability part of (G) follows by taking $v=u/\sqrt n$. A constrained subset still needs its own reachability check.

**Failure of the converse without filling.** Restrict the fair coin chart to probabilities $1/2$ and $1/2\pm2^{-j}$, $j\ge2$. Strict secant control descends from the smooth ambient chart and the tangent cone is the full line. A countable projection contains no interval. The [scale obstruction](intrinsic.md#independent-stress-tests) also prevents (G). Even (G) plus secant control does not give an open chart. Replace $2^{-j}$ by $1/j$ for $j\ge3$. For any nonzero target scalar $c$, choosing $j$ nearest $\sqrt n/|c|$ gives scaled probability displacement tending to $c$ with the appropriate sign. The projected set remains countable.

## 3. One oscillation bound gives both uniformities

The useful assumption for the empirical process is a bound **on every small cell**. It can replace a separate VC verification. Here $B_r$ is again a parameter ball. For a real residual class $F_h$, $F_0=0$, define for $c\in B_r$, $0<\delta\le 2r$
$$
 W(c,\delta)=\sup_{h\in B_r,\ |h-c|\le\delta}|F_h-F_c|.
$$
Use common versions, measurable envelopes and pointwise separability, for instance parameter continuity off a common null set. Suppose under the sampling law $P$
$$
 \|W(0,r)\|_{P,2}\le a,\qquad
 \|W(c,\delta)\|_{P,2}\le L\delta.
$$
Then with $b=\min(a,Lr)$ and $\mathbb G_n=\sqrt n(P_n-P)$,
$$
 \boxed{\quad\sup_{n\ge1} E\sup_{h\in B_r}|\mathbb G_n F_h|
 \ \le C_d\sqrt{b Lr}.\quad}
$$
Thus $L=O(1)$ and $a=o(r)$ suffice. With $L=o(1)$ the second bound alone gives $o(r)$. The same argument works on a subset containing zero in a finite-dimensional ball. Bounds for the full root remainder transfer to the observed quotient by division by $\sqrt p$ on its positive support. Off-support mass still needs control, which the full root envelope supplies.

### Nested upper brackets

Here is the [Lean proof](lean-plan.md#multidimensional-oscillation). More generally index square-integrable functions $f_i$ by points $z_i$ in a finite-dimensional ball of radius $R$, allowing repeated points. Assume a common envelope of norm at most $b$ and, on each ball of radius $0<\delta\le R$, a common approximation $m$ with $|f_i-m|\le W$ and $\|W\|_2\le L\delta$. Both $m,W$ are square-integrable. Each domination holds simultaneously almost everywhere. The conclusion uses an integrable majorant, so no measurability of the supremum is needed. For the centered-ball assumptions above, a cell centered outside the index set can use any representative in it and twice its radius, costing a factor two in $L$.

Choose $D>0$ with $D\ge b$ and $D^2\ge bLR$. Put $a=2D$. Iterating a finite radius-$1/16$ cover of the unit ball gives covers at radii $R/16^k$ with log cardinality at most $c2^k$ for a space-dependent $c$. Assign each index to a covering ball. Use $m+W$ or the global envelope as an upper bracket, choosing the better norm bound for the gap to $f_i$. This gives
$$
 \|u_k(i)-f_i\|_2\le 2\min(b,LR/16^k)\le a/4^k.
$$

Start with the global envelope $U_0$ and set $U_{k+1}(i)=\min(U_k(i),u_{k+1}(i))$. The new gap still satisfies the level bound. **Every update is nonpositive** and its absolute value is bounded by the previous gap. The log number of possible histories through level $k$ is at most $2c2^k$ by summation, so the log number of updates is at most $6c2^k$ by counting pairs of successive histories.

For $g\le0$ with $\|g\|_2\le t$, $t>0$, the inequality $e^y\le1+y+y^2$ for $y\le0$ gives
$$
 P\exp(g/(t\sqrt n))\le \exp(Pg/(t\sqrt n)+1/n).
$$
Centering and independence give $E\exp(\mathbb G_n g/t)\le e$. For at most $e^s$ such functions, $s\ge0$, a nonnegative majorant of all their centered processes is
$$
 t\left(s+\sum_g \exp(\mathbb G_n g/t-s-1)\right).
$$
Indeed $v\le e^{v-1}$. Its expectation is at most $t(s+2)$. Thus the total expected cost of the updates is bounded by
$$
 \sum_{k\ge0} (a/4^k)(6c2^k+2)\le a(12c+4).
$$
The starting cost is at most $a$ by the variance bound. Stop at deterministic depth $4^k\ge\sqrt n$. Since $P_n(f_i-U_k(i))\le0$ simultaneously, only the population gap remains, at most $\sqrt n\,a/4^k\le a$ after scaling. This proves the one-sided bound $a(12c+6)$. Adding the majorants for both signs gives $(48c+24)D$. Take $D=\sqrt{bLR}$ when $0<b\le LR$. For $b=0$ use the vanishing common envelope directly.

### Alternative proof by stopping

If $b=0$ the common centered envelope vanishes almost surely. Otherwise set $D=\sqrt{b Lr}$. Partition $[-r,r]^d$ by nested dyadic cubes with deterministic tie breaking and intersect with the index set. Choose a representative in each nonempty cell, zero at level zero. Write $f_j$ for its function along a branch. Let $W_j$ be the oscillation of the cell, the supremum of absolute pairwise differences there. The cell diameter is at most $\min(2r,2\sqrt d\,r2^{-j})$ after intersection with the ball. Thus
$$
 \|W_j\|_2\le C_d\min(b,Lr2^{-j})\le D_j=C_dD2^{-j/2}.
$$
For the first bound use twice the global envelope and twice the oscillation about the representative. There are at most $2^{dj}$ histories at level $j$.

For fixed $n$ set $K_j=\sqrt n D_j/\sqrt{j+1}$. At each observation separately stop a branch at the first level $j$ where $W_j>K_j$. Telescope $F_h$ using increments $(f_j-f_{j-1})$ times the indicator of **no stop through level $j$**. On stopping at $j\ge1$ the missing part is $F_h-f_{j-1}$, bounded in absolute value by
$$
 Y_j=W_{j-1}\mathbf1_{\{\text{first stop at }j\}}.
$$
For a stop at zero bound by $Y_0=W_0\mathbf1_{W_0>K_0}$. Without stopping the error tends to zero since $K_j\to0$.

The level-zero error costs at most $2\sqrt n PY_0\le2D_0$. At level $j\ge1$ each retained increment and each $Y_j$ is bounded by $K_{j-1}$ with second moment at most $D_{j-1}^2$. For $N$ functions bounded by $K$ with second moment at most $V^2$, Bernstein's inequality, a union bound and integration yield
$$
 E\max |\mathbb G_n f|\le C\left(V\sqrt{\log(2N)}+K\log(2N)/\sqrt n\right).
$$
Indeed use the Bernstein tail at $\log(2N)+t$ with threshold $C(V\sqrt{\log(2N)+t}+K(\log(2N)+t)/\sqrt n)$ and integrate the resulting $e^{-t}$ tail. Hence either centered maximum costs $C_d D_{j-1}\sqrt{j+1}$. For the unsigned stopping error use $\sqrt n(P_n+P)Y_j\le |\mathbb G_n Y_j|+2\sqrt n PY_j$. By Cauchy–Schwarz and Markov,
$$
 \sqrt n PY_j\le\sqrt n D_{j-1}D_j/K_j=D_{j-1}\sqrt{j+1}.
$$
Sum the geometric series with weights $\sqrt{j+1}$. Equivalently truncate at level $m$ first. The additional error if still active is at most $2\sqrt n K_m$, which vanishes for each fixed $n$. This proves the uniform bound without interchanging an infinite chain and a supremum.

### Supplying the cell bound

Apply the [path inequality](thin-boxes.md#1-the-intrinsic-equivalence) to $F_h-F_c$. Suppose $F$ is $L^2$ Lipschitz with constant $M$ and on **every** clipped cell a countable envelope-determining list can be traversed on finite prefixes with parameter length at most $C\delta$. Then
$$
 \|W(c,\delta)\|_2^2\le (M\delta)^2+2M\delta\,MC\delta.
$$
This gives $L=\sqrt{1+2C}\,M$. A selector only for balls centered at truth does not directly supply this hypothesis. For a continuous definable residual on the observation line, choose a maximizing parameter for the absolute increment on the compact clipped ball. Uniform finiteness applies with $c,r,\delta$ as extra parameters. Its coordinates vary within $\delta$ of the center, so the [ordered selector argument](thin-boxes.md#how-tame-geometry-supplies-length) gives $C=4dK$. On exceptional observations choose the center when no maximum exists. Treat a nondefinable normalizer after the raw calculation.

* **Strict route.** Take $F_h=w_h-w_0-Ah$, $M=e(r)$. This gives (U) and the empirical remainder bound from the same cell argument.
* **Ordinary route.** DQM and local Lipschitz continuity give $M=O(1)$. On the central ball replace $M r$ in the individual norm bound by $a_0=\sup\|F_h\|_2=o(r)$. The path inequality gives $a\le\sqrt{a_0^2+2a_0 MCr}=o(r)$. The finite-sample proof still applies. Thus removing the VC check does not require strict differentiability.
* **One parameter.** On an interval with a.e. continuous sections, sort any finite list. Its length is at most $2\delta$. No observation order, definability or VC assumption is needed. This applies to a scalar chart even on a multivariate observation space.
* **Smooth envelope.** If the derivative difference has a common $L^2$ envelope of norm $o(1)$, the mean value inequality directly supplies $L=o(1)$. This includes the marginal and exponential routes after their existing reductions.
* **Intrinsic route.** On the projected graph the residual Lipschitz constant tends to zero. If the cell traversal property holds in those coordinates with the required actual versions, apply the same proof there. Definability of an integral projection is unnecessary when using the original chart.

For normalization $q_h=c(h)w_h$, the residual equals $c(h)F_h+(c(h)-c(0))Ah+(c(h)-c(0)-Dc(0)h)w_0$. A bounded scalar multiplier factors out of the empirical supremum bound. The last two terms have coefficients $o(r)$ against finitely many fixed square-integrable functions. Smooth restrictions work by the same finite-dimensional argument. For the intrinsic residual subtract the tangent projection of the chart error, again a finite sum with uniformly $o(r)$ coefficients when chart displacement is $O(r)$ and $A$ takes values in $T$. Finally adding back the linear part gives the $O(r)$ full-process bound. These are the inputs to [likelihood localization](theory.md#5-likelihood-localization-and-selection). Consistency, reachability and the estimator comparison remain separate.

### A fixed Lipschitz envelope also handles moving kinks

The [Lean proof](lean-plan.md#two-routes-to-raw-oscillation) needs only a pointwise Lipschitz envelope in $L^2$ and derivative zero for the remainder at truth almost everywhere. Two written tests illustrate the boundary.

* **Laplace location.** Set $w_h(x)=e^{-|x-h|/2}$. For $|h|,|k|\le a$ the reverse triangle inequality and the scalar mean value theorem on the two absolute distances give
  $|w_h-w_k|\le \tfrac12 e^{a/2}e^{-|x|/2}|h-k|$.
  The linear term has slope bounded by the same envelope. Doubling it suffices for the remainder. Its derivative at truth vanishes for every $x\ne0$, even though many observations encounter a kink somewhere in the patch.
* **Moving power edge.** For $w_h(x)=(x-h)_+^\gamma$ near the edge and $1/2<\gamma<1$, a common finite pointwise Lipschitz constant fails at every $x$ in the interior of the displacement interval. Compare $h=x$ with $k=x-t$ to obtain $t^{\gamma-1}$. Subtracting a finite linear slope cannot fix this divergence. Yet the squared derivative is locally integrable since $2\gamma-2>-1$. This explains why the selector proof still matters, for example at a moving beta endpoint with shape strictly between two and three and a smooth positive remaining factor.

### Normalization and projection by cancellation

The [Lean transfer](lean-plan.md#raw-kernels) gives a shorter argument for the projected graph setting. Let $D\subset L^2(\mu)$ be a fixed finite-dimensional space with linear evaluations $e_x$ giving the chosen versions, and assume $x\mapsto\|e_x\|$ belongs to $L^2(\mu)$. Include the baseline, raw derivative range and tangent frame in $D$. For example one can evaluate in a fixed orthonormal basis of actual versions. The squared evaluation norm is then the sum of the squared basis functions.

Write the raw root as $w_y=b+Jy+F_y$ with $b\ne0$, $b,Jy\in D$ and $\|F_y\|_2=o(\|y\|)$. The usual normalizer is harmless since
$$
 \|w_y\|_2\ge\|b\|_2-(\|J\|+1)\|y\|\ge\|b\|_2/2
$$
locally. More generally suppose each law at Hellinger distance at most $r$ has
$\sqrt q=c_q(F_y+e_\cdot w)$ with $\|y\|\le Mr$, $|2c_q|\le M$ and $w\in D$. Write $\sqrt p=e_\cdot b_0$ and the projected chord as $e_\cdot j_q$. Then its normal remainder is exactly
$$
 N_q=2c_qF_y+e_\cdot u_q,\qquad u_q=2c_q w-2b_0-j_q.
$$
Flat secants give $\|N_q\|_2=o(r)$ uniformly. Hence
$$
 \|u_q\|\le\|N_q\|_2+M\|F_y\|_2=o(r).
$$
This controls the **sum** of all normalization and projection corrections. It requires no expansions of their coefficients.

For the empirical bound use coordinates $(y,2rc_q,u_q)$ with the maximum norm. Write $B$ for a common raw envelope of norm at most $tr$ and $W$ for a raw cell width of norm at most $L\delta$. In a nonempty cell of radius $\delta\le Mr$, the scalar center divided by $r$ has magnitude at most $2M$. Approximate by that scalar times the raw cell approximation plus the evaluation of the correction center. A valid width is
$$
 2M W+(\delta/r)B+\delta\|e_\cdot\|.
$$
Its norm is at most $(2ML+1+\|\|e_\cdot\|\|_2)\delta$ for $t\le1$. The global envelope $MB+(1+M)tr\|e_\cdot\|$ is arbitrarily small relative to $r$ by shrinking the patch. Thus [nested upper brackets](#nested-upper-brackets) apply in the enlarged fixed dimension. Either [raw constructor](lean-plan.md#two-routes-to-raw-oscillation) suffices. No definability of the integral coefficients enters.

## 4. A scalar shortcut and a sharp obstruction

**One parameter has a shorter proof.** For a path $F_t$, $|t|\le r$, $F_0=0$, let $a=\sup_t\|F_t\|_2$ and let $V$ be total variation in $L^2$ over this interval. If the sections are continuous off a common null set, then
$$
 \left\|\sup_t|F_t|\right\|_2^2\le a^2+2aV,\qquad
 E\sup_t|\mathbb G_n F_t|^2\le a^2+2aV
$$
when the norm uses the sampling law. The first inequality also holds with a reference measure. For the second, $f\mapsto\mathbb G_n f$ is a linear contraction from $L^2(P)$ to $L^2(P^n)$ by independence and centering. Apply the very same telescope of squares to the **random functions** on the sample space. Pass from finite sorted lists to a countable dense set and then use continuity, including continuity of means by domination from the first bound. For a root residual first divide on observed support, a contraction into $L^2(P)$. Thus $a=o(r)$ and $V=O(r)$ give both bounds. This even permits non-Lipschitz paths. The contraction trick requires a common short traversal of the whole index set. A selector maximizing at a single observation need not maximize a sample sum.

**Strictness and VC together still do not imply (U) or (E).** Use the [logarithmic bump on the square](counterexamples.md#3-two-more-failed-weakenings). The chart is $C^1$ into $L^2$ near zero, hence strict, and definability gives VC-subgraph. Its normalized roots are $q_h=(1+h^Tx+b_h)/N_h$ with $N_h=1+O(|h|^2)$ and $P b_h=O(|h|^4)$. The envelope already fails there. For the empirical bound take $r=n^{-1/2}$. With probability tending to $1-\exp(-\pi/4)>0$ at least one uniform observation $X_i$ lies in $0<|X_i|\le r$. Take $h=X_i$. Positivity gives
$$
 \mathbb G_n b_h\ge n^{-1/2}-C\sqrt n\,r^4.
$$
Centering removes the constant normalizer term. Uniformly on the ball the linear correction $(N_h^{-1}-1)h^T\mathbb G_n X$ is $O_P(r^3)$. Thus the empirical chart remainder exceeds $r/2$ on events with probability bounded away from zero. Projection onto the linear tangent changes it by $O_P(r^2)$ at most, by the uniform individual $L^2$ remainder bound and finite dimension. Since Hellinger distances are $O(r)$ this disproves (E) as well. The binary-digit encoding in that example preserves VC by pullback and gives the same failure with a scalar observation. It loses ordered tameness. The [spurious maximum](counterexamples.md#1-a-consistent-strict-local-maximum-can-have-the-wrong-limit) additionally shows that strict differentiability, even with tameness, cannot replace the estimator comparison.

## 5. Formalization decision

Keep the existing intrinsic theorem and the VC route. The scalar path inequality now lifts through the centered iid contraction in Lean. For several parameters the checked finite-sample cell bound can serve both smooth and tame charts. Use the checked two-point estimates as a sufficient geometric interface. Making it mandatory would lose the normalized spike example above. Count a route as compressed when the application can discharge both (U) and (E) from one check, with the same domain and estimator qualifications. The ambient trace theorem still addresses weaker gradient hypotheses.
