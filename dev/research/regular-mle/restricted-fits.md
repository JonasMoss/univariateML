# Restricting the fit when likelihood is unbounded

For 32 [ledger rows](coverage.csv) the ordinary likelihood is unbounded although the local experiment is regular.
The restrictions here define a **different estimator** with the same local limit. All results are written
arguments, pointwise in the truth, for independent real observations. Nothing here is checked in Lean, is used by a
package fitter, or establishes consistency of an unrestricted maximizer.

| Question | Answer |
|---|---|
| Which finite set of CDF values controls Hellinger distance? | [Section 1](#1-finite-cdf-coordinates), an exact criterion |
| Does a shrinking empirical CDF band keep the local limit? | [Section 2](#2-an-empirical-cdf-band), yes at a fixed truth |
| Does the band give a finite likelihood? | [Section 3](#3-the-band-can-still-admit-an-infinite-likelihood), often not at moderate samples |
| Which spacing floors preserve the experiment? | [Section 4](#4-spacing-floors-and-a-pilot-cap), sharp rates, and boundedness in 31 of 32 rows |
| Is there an attained fit in every row? | [Section 5](#5-an-attained-fit), yes in 32 of 32 |

## 1. Finite CDF coordinates

Let $P$ belong to a dominated set $\mathcal Q$ of laws on the line. Put $s=\sqrt p$, $h_Q=\sqrt q-s$, $H_Q=\|h_Q\|_2$, and $S=\{p>0\}$. Thus $h_Q$ is half the doubled chord. For bounded $f$ write $\Delta_f(Q)=Qf-Pf$. The identity behind all the tests is
$$
 \Delta_f(Q)=2\langle fs,h_Q\rangle+\int f h_Q^2\,d\mu.
 \tag{1}
$$
The last term is bounded by $\|f\|_\infty H_Q^2$. We use cuts $f_t=1_{(-\infty,t]}$ at continuity points of $P$, from any fixed countable dense subset of those points.

### An exact intrinsic criterion

**Theorem.** There is a finite list of cuts and a finite constant $C$ with
$$
 H_Q\le C\max_j|\Delta_{f_{t_j}}(Q)|\qquad(Q\in\mathcal Q)
 \tag{2}
$$
if and only if both conditions hold.

* Whenever $Q_n\Rightarrow P$ within the model, $H_{Q_n}\to0$.
* There is no sequence with $0<H_{Q_n}\to0$ for which
  $1_S h_{Q_n}/H_{Q_n}\rightharpoonup0$ weakly in $L^2(\mu)$.

The second condition alone is equivalent to (2) on some Hellinger neighborhood. It concerns the part visible under $P$. No labels, chart, dimension or compactness of normalized chords are assumed.

**Proof.** The span of $f_t s$ is dense in $L^2(S,\mu)$. Indeed a vector orthogonal to it gives a finite signed measure with density $gs$ whose CDF vanishes on a dense set, hence everywhere by right continuity. Thus $gs=0$ almost everywhere. The visible normalized chords have norm at most one. Consequently convergence of their inner products with all the cut vectors to zero is equivalent to weak convergence to zero by approximation. By (1) this is exactly vanishing of each normalized cut discrepancy on a shrinking sequence.

If no finite local bound holds, use the first $n$ cuts and choose $0<H_{Q_n}\le1/n$ with each discrepancy smaller than $H_{Q_n}/n$. This gives the forbidden sequence. Conversely such a sequence defeats every fixed finite local bound, even using arbitrary bounded functions. For the global assertion (2) forces the first condition by weak convergence at the selected continuity points. If both conditions hold, any failure of (2) gives a sequence matching the first $n$ cuts to within $H_{Q_n}/n\le\sqrt2/n$. It converges weakly to $P$ by monotonicity and the CDF criterion, then in Hellinger distance, contradicting the second condition. Finally each cut discrepancy is bounded by total variation and hence by $H_Q$. ∎

**Bounded observables.** The same proof works for a countable sequence of bounded functions whose products with $s$ span a dense subspace on $S$, provided convergence of the test integrals is equivalent to weak convergence at $P$ for the global result. One may instead take that convergence as the definition of the observation topology. For local results only density matters. Arbitrary discontinuous observables need not respect weak convergence.

**Application to this catalogue.** The [existing topology theorem](../law-closure/topology.md#a-criterion-for-the-whole-catalogue) supplies the first condition for every ordinary continuous truth in the respective continuous family and for the fixed count lattice. For the second it suffices that for some finite-dimensional $T\subset L^2(S,\mu)$
$$
 \|(I-\Pi_T)h_Q\|=o(H_Q).
 \tag{3}
$$
Indeed the projected unit chords approach norm one, while weak convergence to zero would force all their finitely many coordinates to vanish. Both (U-H) and (U-S) imply (3). Thus **once intrinsic tangency on the entire local model is established, the global cut inequality needs no separate parameter recovery proof**. Checking tangency only on a selected patch leaves a genuine gap.

### Exactly d local cuts and statistical reachability

Let $d=\dim T>0$ in (3). Choose $d$ cuts such that
$A:T\to\mathbb R^d$, $Au=(\langle f_{t_j}s,u\rangle)_j$ is invertible, by the span argument. Write $D(Q)$ for their discrepancies, $d_Q=2h_Q$, $v_Q=\Pi_T d_Q$. Then
$$
 D(Q)=A v_Q+o(H_Q),\qquad
 d_Q=A^{-1}D(Q)+o(H_Q).
 \tag{4}
$$
The inverse has values in $T$. This gives the local anchored bound with $d$ cuts by absorption. It also recovers the first-order chord from observable probabilities. If every direction in $T$ is statistically reachable then fewer than $d$ scalar bounded tests cannot give a linear lower bound locally. Otherwise a nonzero kernel direction of their first-order map could be reached at scale $1/\sqrt n$, contradicting (1) and the bound.

**Reachability test.** Restrict $Q$ to a fixed sufficiently small Hellinger ball on which the local lower bound holds. For any $u\in T$ there exist $Q_n$ with $\sqrt n\,d_{Q_n}\to u$ if and only if
$$
 \operatorname{dist}\big(Au,\sqrt n\,D(\mathcal Q\cap B_\rho)\big)\to0 .
$$
One direction follows from (4). In the other choose approximations within $1/n$ of the infimum. The local lower bound forces $H_{Q_n}=O(n^{-1/2})$, so the scaled error in (4) vanishes. Thus a whole neighborhood in the cut image suffices. For a cone use only its targets and retain the outer approximation requirement in (G). An unrestricted cut image could include spurious matches from distant laws.

**Pairwise version.** Under flat secants relative to $T$, (4) improves to
$$
 d_Q-d_R=A^{-1}(D(Q)-D(R))+o(H(Q,R))
$$
uniformly as both endpoints approach $P$. The quadratic difference in (1) is bounded for cuts by $(H_Q+H_R)H(Q,R)$ by factoring. Apply the same linear map and bound the normal part by flat secants. Conversely this displayed reconstruction forces flat secants by projecting off $T$. It implies local injectivity on laws and a pairwise Lipschitz inverse. The anchored version alone gives neither.

### When the cuts prove chart coverage

Suppose an open $d$-parameter patch $P_h$ through $P$ is Hellinger continuous near zero, with injective doubled-root derivative $J$ at zero. Set $T=\operatorname{range}J$. Two-sided differentiability forces $T$ to vanish off $S$. Choose cuts as above using this candidate $T$, without assuming (3) for other trials.

**Sufficient test.** If the $d$ cuts jointly distinguish laws on some Hellinger neighborhood of $P$ in the whole model, every sufficiently small patch around zero covers a Hellinger neighborhood.

**Proof.** Write $g(h)=(AJ)^{-1}D(P_h)=h+o(|h|)$. On any sufficiently small closed ball of radius $r$ its error is at most $r/2$, and all patch laws there are in the injectivity neighborhood. For $|z|\le r/2$ the continuous self-map $h\mapsto z+h-g(h)$ has a fixed point by Brouwer. Thus the patch cut image contains a neighborhood. Every sufficiently Hellinger-close trial has such a cut vector, so joint injectivity identifies it with a patch law. The derivative lower bound on the patch gives $|h|\le C H_Q$ for the representative. ∎

**Equivalence for strict charts.** With strict differentiability of the patch, coverage implies flat secants by the [graph argument](envelopes.md#projected-graphs), hence joint injectivity of these same cuts by the pairwise version. Thus local injectivity of a rank-matched cut vector is an exact coverage test in this setting. For a constrained patch the image may have holes. In that case add local inclusion in the feasible cut image. Adding arbitrarily many extra coordinates to obtain injectivity also loses the open-image argument.

A simple sufficient certificate for injectivity uses crossings. On a common interval of positive continuous densities, $d$ interior cuts with equal CDFs give zero integral of the difference on each of $d+1$ bins. If a distinct pair has at most $d$ zeros in the interval, every bin must contain an interior zero, impossible. Check common support and nonempty bins. For beta, the log ratio is $a+b\log x+c\log(1-x)$, whose derivative has at most one zero unless constant. Gamma gives $a+b\log x+cx$ and normal gives a quadratic. Any two interior cuts distinguish each of these full two-parameter families globally. The same zero counts for nonzero score combinations times the density give rank of these cuts. A fixed strictly increasing location-scale CDF also gives immediate inversion from two distinct interior cuts by applying the base quantile. Holds can use the larger identifiable family and its continuous inverse.

### Limits of the criterion

1. **Full-rank patch and Hellinger recovery alone do not globalize the bound.** On $[0,1]$ take uniform $P$, a small linear density patch $1+t(2x-1)$, and remote trials $1+a\sin(2\pi n x)$ for fixed $0<a<1$. The latter converge weakly to $P$ with positive constant Hellinger distance by periodicity. They miss every small Hellinger ball. No finite list of continuity cuts controls them. In fact their differences integrate to zero asymptotically against every fixed bounded observable by the Riemann–Lebesgue lemma.
2. **A one-sided nonzero root derivative can be invisible.** On two cells take $P=(1,0)$ and $Q_t=(1-t^2,t^2)$ for $t\downarrow0$. The root derivative is $(0,1)$, $H\sim t$ and all bounded discrepancies are $O(t^2)$. This explains the support restriction. Even with full support take densities $1+n^{-1}\sin(2\pi n x)$ at the uniform truth. Here $H\asymp1/n$, yet every fixed cut discrepancy is $O(n^{-2})$. Weak convergence upgrades to Hellinger convergence within this model, while the second condition fails.
3. **Anchored control misses a competing sheet.** On three cells take $p=(1,1,1)/3$, $u=(1,-1,0)$ and $v=(0,1,-1)$. Include both $p+tu$ and $p+tu+t^2v$ for small signed $t$. The first cut after cell one reads $t$ on both, and $H\asymp|t|$. Both have the same tangent, (3) holds, and all tangent directions are reachable. Nevertheless the straight patch misses the curved one. Secants at equal $t$ tend in direction to a multiple of $v$ in root coordinates, outside the tangent line. Two cuts distinguish every law but cannot force coverage by this one-dimensional patch.
4. **Even a pairwise Lipschitz inverse need not give flat secants.** Keep only $p+tu+t^2\sin(1/t)v$, extended at zero. Its first cut is still $t$. The curve is Lipschitz since the oscillatory coefficient has bounded derivative. Roots stay away from zero, so the same holds in Hellinger distance. Derivatives along $t=1/(2\pi n)$ have a nonvanishing transverse component. Arbitrarily short secants approximate them. The first-order [pairwise reconstruction](#exactly-d-local-cuts-and-statistical-reachability) is stronger than a bound by a constant.
5. **Filling is independent.** A coin restricted to success probabilities $1/2$ and $1/2\pm 2^{-j}$, $j\ge2$, has one perfectly identifying cut with a Lipschitz inverse. Scaled displacements cannot converge to a fixed nonzero target along all $n$ (compare $4^k$ and $2\cdot4^k$). See the [scale obstruction](counterexamples.md#geometry-and-vc-without-an-envelope).
6. **No global cut count from tangent dimension.** Start with the same one-dimensional uniform patch as in example 1. Add $N$ fixed remote densities each equal to one except on its own disjoint interval, where it is $1+a$ on the left half and $1-a$ on the right. Each discrepancy is zero unless a cut lies in that interval's interior. All finite remote trials are separated from truth, yet at least $N$ cuts are needed. This lower bound is for half-lines, not arbitrary bounded tests.

None of these tests determines the actual density versions used in a likelihood. Common-version and empirical assumptions remain necessary in the statistical argument.

## 2. An empirical CDF band

Write $K(Q,R)=\|F_Q-F_R\|_\infty$ and $K_n(Q)=\|F_Q-\mathbb F_n\|_\infty$ for distance to the empirical CDF. Let $P\in\mathcal Q$ be the truth. Assume that within the fitted model weak convergence to $P$ implies Hellinger convergence to $P$. This is available for the ordinary truths in the [catalogue topology theorem](../law-closure/topology.md). It implies
$$
 \forall \rho>0\ \exists \eta>0:\quad K(P,Q)<\eta\ \Longrightarrow\ H(P,Q)<\rho
$$
by contradiction on sequences.

### A pilot without knowing the cuts

Under the [finite-cut theorem](#an-exact-intrinsic-criterion) one has $H(P,Q)\le C K(P,Q)$ for all fitted laws. Any $\delta_n$-approximate minimum of $K_n$ in the model then satisfies
$$
 H(P,\widetilde Q_n)\le C(2K_n(P)+\delta_n).
$$
Indeed compare with truth and use the triangle inequality. For deterministic $\delta_n>0$, the Dvoretzky–Kiefer–Wolfowitz inequality with Massart's constant gives
$$
 \Pr\{H(P,\widetilde Q_n)>C(2t+\delta_n)\}\le 2e^{-2nt^2}\qquad(t>0).
$$
In particular $\delta_n=1/n$ yields a root-$n$ Hellinger pilot. It requires neither estimated tangent coordinates nor knowledge of the truth-specific constant or cuts. This bound alone gives no efficiency statement.

### Likelihood in a shrinking band

Take deterministic $\tau_n\to0$ with $\sqrt n\,\tau_n\to\infty$, for instance
$\tau_n=\sqrt{\log(n+1)/n}$. Use
$$
 \mathcal A_n=\{Q\in\mathcal Q:K_n(Q)\le\tau_n\}.
$$
The empirical CDF and the trial CDF suffice to define the set. For the example choice truth is excluded with probability at most $2/(n+1)^2$. For every fixed $M,\rho>0$,
$$
 \Pr^*\{\text{either inclusion fails in }
 B_{M/\sqrt n}(P)\subset\mathcal A_n\subset B_\rho(P)\}\longrightarrow0 .
 \tag{5}
$$
Balls are relative to the fitted model. For the first inclusion use $K_n(Q)\le K_n(P)+H(P,Q)$ and $K_n(P)=O_P(n^{-1/2})$. For the second use $K(P,Q)\le K_n(P)+\tau_n$ and the implication above. Thus only the qualitative topology assumption is needed for (5). With finite diagnostics one also has the explicit outer radius $C(K_n(P)+\tau_n)$.

**Theorem.** Assume (5), common likelihood versions and the two conclusions of the existing [intrinsic expansion and peeling proof](theorems.md#2-two-sided-theorem-on-hellinger-balls) below, with $\ell_n$ total gain over truth.

* On every fixed $B_{M/\sqrt n}$ the gain has a uniform quadratic expansion with tight score and $o_P(1)$ error.
* For a sufficiently small fixed $\rho>0$,
  $$
  \lim_{M\to\infty}\limsup_n
  \Pr^*\{\exists Q\in B_\rho,\ \sqrt n H(P,Q)>M,\ \ell_n(Q)\ge-1\}=0 .
  $$

Then with probability tending to one the band and $B_\rho$ have **identical sets of trials with gain at least $-1$**. In particular they have equal finite suprema and identical argmax sets, possibly empty. Every measurable fit attaining the band supremum up to $o_P(1)$ in total log likelihood satisfies the fixed-neighborhood comparison with that accuracy and is Hellinger consistent. Under the [reachability and selection assumptions](theorems.md#2-two-sided-theorem-on-hellinger-balls) it therefore inherits the same projected limit and likelihood gain. In a full linear tangent space the scaled doubled chord has standard tangent Gaussian limit and twice the gain tends to $\chi^2_d$.

**Proof.** On (5) and the complement of the displayed shell event all trials in the fixed neighborhood with gain at least $-1$ belong to the inner ball, hence the band. The reverse inclusion for these trials follows from the outer containment. Truth has gain zero, and the expansion bounds the inner supremum in probability for fixed $M$. First take $n$ large at fixed $M$, then send $M$ to infinity. A near-maximizer beats $-1$ with high probability, so the comparison follows. This same argument makes it root-$n$ tight. No uniform expansion over the entire growing scaled band was used. ∎

This argument also works for an open band, or for other random feasible sets satisfying (5). On a small compact feasible patch with continuous sample likelihood and local coverage, the fixed closed ball may be chosen compact in the chart and its maximum is attained. The equality of high-gain sets transfers attainment with high probability. For exact fitting one must check the chart topology, versions and measurable selection.

### A measurable approximate construction

Suppose the family has a countable Hellinger-dense list with measurable finite density versions. This holds for dominated models with a sigma-finite Borel reference on the line, by separability of the square-root space. Enumerate it once, independently of the truth. CDF distances are measurable by using rational cuts and right continuity. For the pilot use the first list entry within $1/n$ of the infimum. The list infimum equals the full one since $K\le H$.

For likelihood, retain list entries in the band, take the first within $1/n$ of the supremum of their total log likelihood when finite, and fall back to a fixed entry otherwise. Under the theorem this is a measurable asymptotic near-maximizer of the full band. Here are details to avoid assuming continuity of sample evaluation in Hellinger distance.

Use the intrinsic expansion, in doubled-chord notation,
$$
 \ell_n(Q)=\langle Z_n,\sqrt n\,\Pi d_Q\rangle
 -\tfrac12\|\sqrt n\,d_Q\|^2+o_P(1)
$$
uniformly on each fixed scaled ball. For **every** trial in $B_{M/\sqrt n}$ there is a list entry within Hellinger distance $1/n$. All these entries lie in $B_{(M+1)/\sqrt n}$ and hence simultaneously in the band with high probability. Their scaled chords differ from the originals by at most $2/\sqrt n$. On that enlarged ball the quadratic is Lipschitz with constant at most $\|Z_n\|+2(M+1)$. The uniform absolute difference in gains between such pairs is therefore bounded by
$$
 2(\|Z_n\|+2(M+1))/\sqrt n + 2\sup_{B_{(M+1)/\sqrt n}}|\text{expansion error}|=o_P(1).
$$
This comparison also approximates truth, so the list supremum is bounded below by $-o_P(1)$ and is finite with high probability by the [band theorem](#likelihood-in-a-shrinking-band). All competitive band trials are in the smaller ball except on an event with arbitrarily small limiting probability as $M$ grows. Taking suprema and then taking $M$ large proves the assertion. This uses the simultaneous expansion for the actual versions. Hellinger density alone would not control evaluation of likelihoods on a sample.

### Limits of the band

* **Too narrow.** A fixed multiple of $1/\sqrt n$ can exclude truth with nonvanishing probability, already at a fair coin by the CLT. One cannot use (5) in general at that bandwidth. This does not imply every such constraint changes every estimator.
* **Weak escape.** The oscillating sine sequence in [example 1](#limits-of-the-criterion) has $K\to0$ and fixed positive Hellinger distance. On $K_n(P)<\tau_n$ some of these remote trials always enter. The outer inclusion needs justification.
* **Unbounded likelihood.** In nonstandard beta with upper endpoint and upper shape fixed, fit the lower endpoint and lower shape. At an ordinary truth with lower shape greater than two, the left edge is regular. Unrestricted likelihood diverges by taking a shape below one and moving the left edge up to the sample minimum. The [beta closure](../law-closure/beta.md#beta-and-nonstandard-beta) and [local calculation](applications.md#b-bounded-power-edges) give the separation and local inputs on this guarded slice. The shrinking band asymptotically retains the regular optimum and excludes the distant spike. This changes the estimator. The unrestricted supremum is still infinite.
* **Scope.** The 32 local-only rows are natural targets under the ledger's guards and local assumptions. A band does not repair failure of local regularity, rank loss, incompatible holds or likelihood versions. There is no claim of a numerical optimizer, finite-sample feasibility for every sample or uniformity over truths.

## 3. The band can still admit an infinite likelihood

The fixed-truth theorem survives. On finite samples the estimator needs a failure rule, and the theorem is not uniform even over ordinary regular truths.

### A diagnostic in a regular slice

Use [nonstandard beta](../../../univariateML-cpp/include/cppunivariate/distributions/nsbeta/README.md) with upper endpoint 1 and upper shape 1 held. Fit lower endpoint $l<1$ and lower shape $a>0$. This is the max+shape2 hold, lower-edge exponent above two in the [regular pool](coverage.csv). In the interior
$$
 F_{l,a}(x)=((x-l)/(1-l))^a,\qquad
 f_{l,a}(x)=a(x-l)^{a-1}/(1-l)^a .
$$
Let $x_1=m<x_2<\cdots<x_n<1$ be sorted. Write $1/n<\tau<1-1/n$ and $y_i=(x_i-m)/(1-m)$. Define
$$
 A=\max_{i\ge2}\frac{\log\min(1,(i-1)/n+\tau)}{\log y_i},\quad
 B=\min\left(1,\min_{i\ge2}\frac{\log\max(0,i/n-\tau)}{\log y_i}\right)
$$
where a zero inside the second log gives ratio $+\infty$.

**If $A<B$, the KS-restricted likelihood is unbounded. If $A>B$, it is bounded on positive-likelihood interior trials.** Thus this diagnoses unboundedness almost surely under an ordinary continuous sampling density. At numerical ties return unresolved. The test concerns a path with $l<m$ throughout and does not require evaluating the density at the endpoint.

For a continuous CDF the KS condition is exactly
$i/n-\tau\le F(x_i)\le(i-1)/n+\tau$ for all $i$, by checking both sides of each empirical jump. Choose $A<a<B$. At contact $l=m$ the inequalities are strict, including at the minimum. They persist as $l\uparrow m$, while the density of the minimum diverges and all other factors tend to finite positive values.

Conversely if $a\ge1$ the density is nondecreasing and $f(x_i)\le1/(1-x_i)$. If $a<1$ it is decreasing and $f(x_i)\le1/(x_i-l)$. Unbounded products thus require a subsequence with $l\uparrow m$ in the sense of approach from below and $a\to a_*\in[0,1]$. At $x_2$ the KS upper bound excludes $a_*=0$. The remaining inequalities imply $A\le a_*\le B$. A tie $A=B$ requires one $y_i$ to equal a fixed interior value or two distinct order statistics to satisfy a fixed power relation after rescaling. Equalities at the same index cannot bind both sides since $2\tau>1/n$. Each exceptional event has probability zero under the joint order-statistic density.

**Positive probability at every such sample size.** Fix $m$ inside $(0,1)$ and arrange $y_i^{1/2}=(i-1/2)/n$ for $i\ge2$. The strict inequalities at contact persist on an open set of samples with positive probability under every Beta$(a_0,1)$, $a_0>2$. Thus shrinking the band at the proposed rate cannot guarantee finite likelihood on every sample.

### How often

With $\tau_n=\sqrt{\log(n+1)/n}$, true $l=0$ and upper shape one, the following are percentages of samples with a strict witness. Each cell uses 100,000 independent samples. A zero is a Monte Carlo count. The largest possible Monte Carlo standard error per cell is 0.159 percentage points.

| True lower shape | 10 | 25 | 50 | 100 | 200 | 500 |
|---|---:|---:|---:|---:|---:|---:|
| 2.1 | 98.203 | 92.308 | 71.471 | 22.182 | 0.365 | 0 |
| 3 | 96.057 | 76.988 | 33.407 | 1.840 | 0 | 0 |
| 5 | 91.632 | 55.431 | 11.297 | 0.114 | 0 | 0 |

At shape three and size 50, 33,384 of 100,000 samples admitted the spike **and** truth. Only 51 excluded truth. A high-coverage confidence set can be a poor finite-sample filter for this pathology. The script compares strict and weak thresholds using a $10^{-10}$ tolerance. Both counts agreed throughout. The separate check compares against the original CDF inequalities on a grid and evaluates increasing log likelihood at two positive endpoint gaps.

For reproducibility run the following here with Python and NumPy (tested with NumPy 2.3.5).

    OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 cdf_stress.py
    OPENBLAS_NUM_THREADS=1 OMP_NUM_THREADS=1 nice -n 10 python3 check_cdf_stress.py

### Failure approaching a boundary

Free the upper shape too, keeping the upper endpoint fixed. Take truth Beta$(3,b_n)$ on $(0,1)$ with $b_n=1/n$. Every truth has a regular moving lower edge. **The band-restricted supremum is infinite with probability tending to one** along this sequence.

For fixed $a>0$ the total variation between Beta$(a,b)$ and Beta$(1,b)$ is $O_a(b)$ as $b\downarrow0$. Under Beta$(1,b)$,
$$
 E|X^{a-1}-1|\le b\int_0^1 |x^{a-1}-1|/(1-x)\,dx=O_a(b).
$$
Normalize the tilt $X^{a-1}$ to obtain the claim. Write $m$ for the sample minimum and $U$ for the true CDF. Then $U(m)=O_P(1/n)$ by the uniform minimum law. Conditioning Beta$(1,b_n)$ on $X>m$ costs exactly its removed mass in total variation, at most $U(m)+O(b_n)$. The resulting law is precisely Beta$(1,b_n)$ rescaled to $(m,1)$. On this interval switch the lower shape to $1/2$, again at cost $O(b_n)$. The trial at contact is therefore within $O_P(1/n)$ of truth in total variation. Its empirical KS distance is $O_P(n^{-1/2})$ so it is strictly feasible with probability tending to one for **any** band with $\sqrt n\,\tau_n\to\infty$. Approach contact from below for the divergence. The same construction works when the upper shape is held separately at each $n$, but the free-upper-shape example already uses one fixed fitted model.

This is a failure of uniformity. The fixed-truth theorem uses a neighborhood whose size may deteriorate with $b$. The example also rules out fixing uniformity merely by choosing a slower divergence of $\sqrt n\,\tau_n$.

### A second failure with no drifting truth

Consider a standard normal truth and a model containing $(1-w)P+wN(m,\sigma^2)$ with arbitrary $0<w<1$. Whenever truth is strictly inside the band, take $w$ smaller than its slack, $m=X_1$ and $\sigma\downarrow0$. Every such trial lies in the band by the total variation bound $w$. The first factor diverges while all others are bounded below by the positive background. Thus failure has probability tending to one at this fixed truth. Here the **local** likelihood theorem fails. Sending $w$ to zero puts unbounded paths arbitrarily close even in Hellinger distance. A topology theorem alone cannot control sample likelihood.

The opposite failure is an empty band. For a normal location model of known unit variance, samples confined to an interval of length $d$ require that interval to have fitted mass at least $1-2\tau_n$. This is impossible for $d/\sqrt{2\pi}<1-2\tau_n$, an event of positive probability for sufficiently small $d$ when $\tau_n<1/2$.

### Two end spacings as additional constraints

For continuous observations impose, in addition to the KS band,
$$
 F_Q(X_{(1)})\ge e_n,\qquad 1-F_Q(X_{(n)})\ge e_n,\qquad
 e_n>0,\quad n e_n\to0 .
$$
One choice is $e_n=n^{-2}$ for $n\ge2$. At truth the probability of violating either inequality is at most $2ne_n$. This retains the ordinary likelihood objective. It is different from maximizing a product of spacings.

**Preservation theorem.** Assume continuous $P$ and the [visible finite-dimensional approximation](#an-exact-intrinsic-criterion) (3) throughout the fitted Hellinger neighborhood. Every fixed $B_{M/\sqrt n}(P)$ satisfies both extra constraints simultaneously with probability tending to one. Thus the original band theorem, including equality of high-gain sets, still applies under its other hypotheses.

For fixed $c>0$ choose a lower tail $E_n=(-\infty,t_n]$ with $P(E_n)=c/n$ for all large $n$. Write $h_Q=\sqrt q-\sqrt p$. For an orthonormal basis $u_j$ of the approximating space supported on $S=\{p>0\}$,
$$
 \sup_{H_Q\le M/\sqrt n}\|1_{E_n}h_Q\|_2
 \le (M/\sqrt n)\left(\sum_j\int_{E_n} u_j^2\,d\mu\right)^{1/2}+o(n^{-1/2})
 =o(n^{-1/2}).
$$
Each basis-square measure is absolutely continuous with respect to $P$. By the reverse triangle inequality for restricted roots, $Q(E_n)=c/n+o(1/n)$ uniformly on the ball. With probability at least $1-c$ no observation lies in $E_n$. On that event $F_Q(X_{(1)})\ge Q(E_n)>e_n$ for every such $Q$ eventually. Repeat with an upper tail, then send $c$ to zero. No estimator independence is needed.

**Power slice.** For distinct data and $n\ge2$ the two constraints bound the likelihood on the [slice above](#a-diagnostic-in-a-regular-slice). Any divergent sequence must have $l\to m$ and $a<1$. The minimum constraint forces $a\to0$, so $F_Q(x_n)\to1$, violating the other constraint. This proves boundedness. It does not exclude a finite limiting optimum as $l\to-\infty$.

For an attained version on this particular slice add $1-l\le n(1-m)$. It eventually retains any fixed small patch around the ordinary truth with probability tending to one, since $m$ tends to the true lower endpoint. For fixed data it bounds $l$ below. The upper-tail constraint bounds $a$ away from zero since $(x_n-l)/(1-l)$ is bounded below by $(x_n-m)/(1-m)>0$. The minimum constraint now bounds $l$ away from $m$ and $a$ above since $(m-l)/(1-l)\le1-1/n$. The feasible set is closed within the resulting compact rectangle, and the likelihood is continuous there. Hence a maximum exists whenever feasible. Empty sets still require a declared fallback. This extra bound is specific to the model.

**Limits of this repair.** End spacings cannot prevent a narrow interior mixture spike. If truth passes both constraints and the KS band strictly, a sufficiently small mixture weight preserves all three strict inequalities uniformly in the spike width. The two-tail argument does not assert boundedness for every moving-support family.

### A general finite ceiling

With a fixed strictly positive finite reference density $g$, one can also require $q(X_i)\le e^n g(X_i)$ for every observation. This trivially bounds the sample likelihood by a finite number. At a truth with $P\log^+(p/g)<\infty$, the chance that any $\log(p/g)(X_i)>n/2$ tends to zero by $nP(Y>n/2)\to0$ for integrable nonnegative $Y$. The simultaneous maximum-increment bound in the [intrinsic expansion proof](theorems.md#2-two-sided-theorem-on-hellinger-balls) makes $q/p$ uniformly close to one at the observations on fixed scaled balls. Therefore this ceiling also preserves the inner inclusion. It is an existence safeguard, not a guarantee of attainment, robustness, good numerical conditioning or good behavior at moderate sample sizes. A large cap can still reward severe spikes.

### Relation to likelihood methods

A sample-dependent admissible set gives a constrained likelihood estimator. The rule can distinguish proportional likelihoods. For $N(\mu,1)$ at $n=10$ consider the ten standard normal mid-quantiles and a symmetric set of ten distinct points in $[-0.005,0.005]$. Both have mean zero, hence proportional likelihoods as functions of $\mu$. The former admits $\mu=0$ with KS distance $0.05$. The latter gives an empty band since $0.01/\sqrt{2\pi}<1-2\sqrt{\log(11)/10}$. Thus, with a failure flag, the procedure departs from the likelihood principle. It does not generally equal the unrestricted MLE. Data-driven restrictions against singularities are established, for example the covariance constraints of [Rocci, Gattone and Di Mari](https://arxiv.org/abs/1609.03317). For unknown origins and unbounded likelihood, [Cheng and Amin (1983)](https://academic.oup.com/jrsssb/article/45/3/394/7027676) study estimation by spacings, changing the objective. The present proposal uses a KS restriction and optionally guards two end spacings while preserving the log likelihood on feasible trials. A targeted search did not settle priority for this combination or the preservation result.

## 4. Spacing floors and a pilot cap

The first three subsections concern continuous laws. The [pilot cap](#a-general-repair-using-the-pilot-twice) also works with atoms.

### Sharp floors for the entire local experiment

For ordered data $x_1<\cdots<x_n$ write $D(Q)$ for the successive differences in
$$
 0,F_Q(x_1),\ldots,F_Q(x_n),1.
$$
Require both ends to be at least $b_n$ and all interior differences at least $e_n$, with nonnegative floors. Use the [intrinsic conventions](theorems.md), including common versions and measurable majorants.

**Theorem.** Under (U-S), for any fixed $M>0$, the probability that **every** $Q\in B_{M/\sqrt n}(P)$ passes tends to
$$
 \exp(-2\beta-\lambda),\qquad nb_n\to\beta,\quad n^2e_n\to\lambda
$$
with infinite limits allowed. Adding the KS band $K_n(Q)\le\tau_n=\sqrt{\log(n+1)/n}$ gives the same limit by $K(P,Q)\le H(P,Q)$ and DKW. Thus preservation with probability tending to one holds exactly for $b_n=o(n^{-1})$ and $e_n=o(n^{-2})$. For example take $n^{-2}$ and $n^{-3}$ respectively. Using $n^{-2}$ everywhere excludes truth with limiting probability $1-e^{-1}$.

**Interval lemma.** Under (U-H), uniformly over the ball and every closed interval $I$ containing at least one observation with $P(I)>0$ (rays included),
$$
 \left|\sqrt{Q(I)/P(I)}-1\right|=o_P(1).
$$
Under (U-S) the downward error alone is $o_P(1)$.

**Proof.** For an orthonormal tangent basis $u_j$ put $A=\sum_j u_j^2/p$ on $S=\{p>0\}$ and zero elsewhere. Then $PA=\dim T$. The projected doubled root has norm at most $2M/\sqrt n$. By Cauchy–Schwarz and the squared residual envelope, simultaneously on the ball
$$
 (\sqrt q-\sqrt p)^2d\mu\le (2M^2/n)A\,dP+dR_n,\qquad R_n(\mathbb R)=o(1/n).
$$
For (U-S) restrict the left side to $S$. For fixed $0<\eta<1$, split at $A=n\eta^2/(4M^2)$. Integrability bounds the display by $\eta^2dP/2+d\xi_n$ with $\xi_n(\mathbb R)=o(1/n)$. By the reverse triangle inequality on $I$, any violation by more than $\eta$ requires
$\xi_n(I)>\eta^2 P(I)/2$. For the downward error use $Q(I)\ge Q(I\cap S)$.

Enlarge each offending interval slightly to an open interval with rational or infinite endpoints retaining the strict inequality, by continuity from above. The union of all such open intervals has $P$-mass at most $4\xi_n(\mathbb R)/\eta^2$. Indeed in any finite collection discard redundant intervals preserving the union. Multiplicity is at most two since among three sharing a point the leftmost and rightmost together cover the third (or one contains the others). Sum the strict inequalities and take a countable increasing limit of finite unions. The probability any observation hits this deterministic set is $o(1)$ by a union bound. This proves the lemma even for intervals chosen after seeing the data.

**Proof of theorem.** At truth the probability integral transform gives uniform order statistics, including for flat portions of the CDF. The spacings are uniform on the simplex, so translating by the floors gives exact success probability
$$
 [1-2b_n-(n-1)e_n]_+^n .
$$
This bounds whole-ball success from above. By the lemma a lower bound is the same expression with both floors divided by $(1-\eta)^2$, minus $o(1)$. Take limits then send $\eta$ to zero. Necessity without assuming rate limits follows directly from the upper bound. The CDF theorem therefore transfers under its remaining assumptions, including the comparison of high likelihood sets.

**Why the envelope matters.** On $[0,1]$ take uniform truth and $1+t(2x-1)$ for small positive $t$, also allowing deletion of any interval of length $t^3$ followed by renormalization. Taylor expansion of the undeleted root gives doubled tangent $2x-1$. Deletion costs $O(t^{3/2})$ in root norm and renormalization costs $O(t^3)$, uniformly. Hence $H\asymp t$ and individual normal errors are $o(H)$. With $t=c/\sqrt n$ for sufficiently small fixed $c$, all variants lie in the ball. The simplex formula gives probability tending to one of an interior gap shorter than $t^3$. Delete an interval covering it. Every positive interior floor fails for some local trial. Ordinary norm tangency alone cannot give the lemma.

### A finite-sample bound for 31 of the 32 rows

**Theorem.** Fix distinct data, $n\ge20$, and impose the KS band above and two positive end floors $b$. For the following rows the likelihood is bounded above whenever feasible. No interior floor is needed. Holds have their ordinary admissible values. The regularity conditions in the ledger describe truths. Trial shapes can enter the singular regimes.

| Family | Rows | Bounded | Main argument |
|---|---:|---:|---|
| fpareto, pareto3, pareto4 | 13 + 2 + 5 | 20 | Log distance from the lower edge |
| nsbeta | 7 | 7 | Log odds between both edges |
| genbeta | 4 | 3 | Fixed shape1 or shape3 |
| fatigue | 1 | 1 | Normal transform and a median cut |

**Common lemma.** Write $z_i=T(x_i)$ for a smooth increasing transformation with positive derivative taking the fitted law to a smooth log-concave density $g$ on an interval, CDF $G$, survival $\bar G$. The end floors place all data inside the support. Put $L=\log(1/b)$ and $\Delta=1-2/n-2\tau_n>0$. The inequalities
$i/n-\tau_n\le G(z_i)\le(i-1)/n+\tau_n$
give $G(z_{n-1})-G(z_2)\ge\Delta$. Then
$$
 g(z_i)\le\frac{2L}{z_n-z_1},\qquad
 z_n-z_1\le (1+2L/\Delta)(z_{n-1}-z_2).
$$
Indeed $\log G$ and $\log\bar G$ are concave. The ratio $G(z)/g(z)$ is increasing by integrating $g(z-v)/g(z)$ over $v>0$ using log concavity, and the survival ratio is decreasing by reflection. For $z_i$ in the right half, the tangent to $\log G$ at $z_i$ evaluated at $z_1$ gives $g(z_i)(z_i-z_1)/G(z_i)\le L$. Use survival in the left half. For the second bound, the central increment of $\log G$ is at least $\Delta$, so its secant slope on the left outer gap is at least $\Delta/(z_{n-1}-z_2)$. Its increment there is at most $L$. Reflect for the right gap.

Consequently bounded distortion $\sup T'/\inf T'$ on the data range bounds every $g(z_i)T'(x_i)$ by $2L$ times that distortion divided by the sample range. All bounds may depend on the data and $n$. For the first three groups positive floors on **all** spacings alone also suffice for $n\ge4$ in the covered masks, taking $\Delta=(n-3)e$ for interior floor $e$.

* **GB2 group.** For $T(x)=\log(x-l)$ the transformed law is affine logit beta, with log density before affine change $az-(a+c)\log(1+e^z)+\mathrm{const}$ for positive shapes. If $l\uparrow x_1$, the transformed span diverges while the central span stays bounded, impossible. Away from contact the distortion $(x_n-l)/(x_1-l)$ is bounded.
* **nsbeta.** Use $T(x)=\log((x-l)/(u-x))$, again logit beta. Both terms contribute nonnegative increments. The central span stays bounded and either edge contact makes the full span diverge. Away from both contacts the two summands of $T'=1/(x-l)+1/(u-x)$ each have bounded distortion, hence so does their sum.
* **genbeta.** Write $X=sV^{1/p}$ with $V\sim\mathrm{Beta}(a,c)$, in order $(a,c,p,s)$ for shape1, shape2, shape3, scale. If $c\ge1$, $\log X$ has concave log density $apz+(c-1)\log(1-\exp(p(z-\log s)))+\mathrm{const}$. For $c<1$ use $T(x)=\mathrm{logit}((x/s)^p)$, again logit beta. With $h=\log(s/x)$,
  $$
  \frac1{xh}\le T'(x)=\frac{p}{x(1-e^{-ph})}\le\frac{p+1/h}{x}.
  $$
  Away from $s=x_n$ distortion is at most $(x_n/x_1)\log(s/x_1)/\log(s/x_n)$ by concavity of $1-e^{-v}$. Along contact with bounded $p$, the upper derivative bound keeps the central span bounded while integrating the lower bound forces the full span to diverge. Thus any unbounded sequence needs a subsequence with $s\to x_n$ and $p\to\infty$. Fixed $a>0$ excludes this too. The increasing tilt $(1-v)^{c-1}$ relative to Beta$(a,1)$ gives $F(x_1)\le(x_1/s)^{pa}\to0$, contradicting the floor.
* **fatigue.** The standard normal transform is $T(x)=A\sqrt{x-l}-B/\sqrt{x-l}$ with $A,B>0$. Away from contact distortion is at most $((x_n-l)/(x_1-l))^{3/2}$. If $l\uparrow x_1$, all $z_i$ stay bounded by the end floors. The difference $z_n-z_2$ bounds $A$, then bounded $z_1$ forces $B\to0$. Thus $\liminf z_2\ge0$, impossible since $F(x_2)\le1/n+\tau_n<1/2$.

### Almost perfect spacings and infinite supremum

**Counterexample inside the ledger.** For fully free genbeta take $x_i=i/n$, fix $n\ge20$ and let
$$
 p\to\infty,\qquad a=1/p,\qquad c=n/p,\qquad s=\exp(1/p^2).
$$
On $(0,s)$ the density is
$$
 f_p(x)=\frac{p}{s\,\mathrm B(1/p,n/p)}
 \left(1-(x/s)^p\right)^{n/p-1}.
$$
The prefactor tends to $n/(n+1)$ by $t\Gamma(t)\to1$. At every $x_i<1$ the remaining factor tends to one. At $1$ it is asymptotic to $p$ since $1-e^{-1/p}\sim1/p$ and $(\log p)/p\to0$. Hence the product diverges.

Yet $F_p(x_i)\to i/(n+1)$ **even at the maximum**. For $p>n$ the integrated excess of the factor over one up to $1$ is between zero and
$$
 \int_0^1\frac{(x/s)^p}{1-(x/s)^p}\,dx
 \le -\frac1p\log(1-s^{-p})=O((\log p)/p),
$$
using $dx=x\,d((x/s)^p)/(p(x/s)^p)$ and $x\le1$. Thus $K_n\to1/(n+1)<\tau_n$ and every spacing tends to $1/(n+1)$. **Any spacing acceptance set containing a neighborhood of the equal vector admits this escape.** This includes arbitrarily tight fixed tolerances at each sample size.

For nearby ordered data replace $s$ by $x_n\exp(1/p^2)$ and work in units of $x_n$. The limiting CDF values become $nx_i/((n+1)x_n)$ and likelihood acquires the fixed factor $x_n^{-n}$. Strict slack persists on an open set of samples of positive probability under a regular truth with scale above one and shape2 above two. The probability can vanish with $n$, consistent with pointwise localization. The limiting law has an atom at the maximum, approached by concentrating mass just beyond it.

The [numerical check](check_spacings.py) keeps the leading power in log coordinates when the incomplete beta argument underflows. For $n=20$ the target spacing is $1/21$.

| Power | Largest absolute spacing error | Density at maximum | Total log likelihood |
|---:|---:|---:|---:|
| 100 | 0.02859 | 38.17 | 2.772 |
| 10,000 | 0.0008691 | 9,350.45 | 8.216 |
| 10,000,000 | 0.000001535 | 9,523,502.99 | 15.142 |

**Small family-specific repair.** Add $p\le n$ to the KS and end constraints. The [finite-sample bound](#a-finite-sample-bound-for-31-of-the-32-rows) now covers the last row as well. At ordinary regular truths the [chart recovery argument](identification.md) places representatives of the whole shrinking ball in a fixed bounded power neighborhood eventually. This restriction therefore preserves the same local laws.

### A general repair using the pilot twice

Assume (U-S) with common versions and a measurable fitted pilot $\widetilde Q_n$ with $\sqrt n H(P,\widetilde Q_n)=O_P(1)$. For example use the [minimum KS pilot](#a-pilot-without-knowing-the-cuts) under the finite-cut bound. Fix any $C>1$, say two. Optimize total likelihood subject to
$$
 K_n(Q)\le\max(\tau_n,K_n(\widetilde Q_n)),\qquad
 q(X_i)\le C\widetilde q_n(X_i)\quad(1\le i\le n).
$$

**Theorem.** The pilot is feasible and the product is bounded by $C^n\prod_i\widetilde q_n(X_i)$ on every sample with finite density versions. With probability tending to one the KS radius equals $\tau_n$, the pilot has positive sample likelihood, and every trial in any fixed root-$n$ ball passes. Under the remaining CDF likelihood theorem assumptions this retains the same high likelihood sets with probability tending to one, hence the same local comparison and limit results. No spacing floors are needed.

**Proof.** For a fixed ball radius $M/\sqrt n$, the [interval lemma's envelope](#sharp-floors-for-the-entire-local-experiment) on $S$ gives pointwise
$$
 \sup_Q|\sqrt{q/p}-1|^2\le (2M^2/n) A + E_n,\qquad PE_n=o(1/n)
$$
with the supremum over that ball and a common measurable majorant. Now $nP(A>\epsilon n)\to0$ by integrability. A union bound and Markov's inequality give
$$
 \max_{i\le n}\sup_Q|\sqrt{q(X_i)/p(X_i)}-1|=o_P(1).
$$
Enlarge the fixed radius to capture the pilot with arbitrarily high probability using tightness. On the event of errors at most $\eta<1$, the pilot is positive on the sample and every ratio to it is bounded by $((1+\eta)/(1-\eta))^2$. Choose $\eta$ small enough for $C$. The KS conclusion follows by DKW and $K\le H$. Finally the original band localizes all trials within one log unit of truth to a tight root-$n$ ball under the stated likelihood assumptions. The cap retains that entire set with probability tending to one. This proof uses the same data twice and needs no independence between pilot and sample.

**Implementation boundary.** If pilot likelihood is zero the product bound forces all feasible products to be zero. Return the pilot in that case. For the countable construction in the CDF note take the pilot from the same list and use the first feasible entry within $1/n$ of the finite log supremum over the list when positive. The enlarged-ball approximation proof there applies unchanged. This gives a measurable asymptotic comparison with the full constrained problem. Existence of an exact optimizer, uniqueness, numerical conditioning and uniform guarantees over changing truths remain separate questions. The cap depends on common density versions and is invariant under a common change of dominating measure with positive finite conversion factors at the observations.

**Which one to use.** Use the two end floors for a simple CDF-only bound on the 31 rows. For a single rule across models with a root-$n$ pilot, use the pilot cap. Interior floors have a sharp local theory, but they add no rows to this boundedness result.

## 5. An attained fit

### Three ways the pilot rule can fail

**Every good KS pilot can discard an observation.** In the [nsbeta power slice](#a-diagnostic-in-a-regular-slice), fit $l<1,a>0$ with $F(x)=((x-l)/(1-l))^a$ on $(l,1)$. Take $n=1000$, $x_1=-11$, $x_i=(i/n)^{1/3}$ for $2\le i<n$, and $x_n=(1-1/(2n))^{1/3}$. The trial $(0,3)$ has empirical KS distance $1/n$ by the jump inequalities. Thus every pilot within $1/n$ of the model infimum has $K_n\le .002$.

For $l\le-10$ put $d=1-l\ge11$. The two observations $x_{125}=.5$ and $x_{512}=.8$ require $F(.5)\le .126$ and $F(.8)\ge .510$. Yet
$$
 \frac{\log F(.5)}{\log F(.8)}
 =\frac{-\log(1-.5/d)}{-\log(1-.2/d)}
 \le\frac{.5}{.2(1-.5/11)}<2.62,
$$
using $u\le-\log(1-u)\le u/(1-u)$. This forces $F(.5)\ge .510^{2.62}>.17$. Every such pilot therefore has $l>-10$ and gives the minimum density zero. Any finite multiplicative cap then forces **every feasible product to zero**. The strict contradiction persists under small perturbations, by the same ratio bound with the two perturbed distances and a slightly enlarged KS tolerance. This event has positive probability at the ordinary regular truth $(-12,3)$. No claim about its frequency is needed.

**Even positive near-optimal pilots can have arbitrarily high likelihood on one sample.** In the [genbeta escape](#almost-perfect-spacings-and-infinite-supremum), $K_n\to1/(n+1)<1/n$ and the product tends to infinity. Hence the entire tail qualifies for the original $1/n$ tolerance. Each pilot passes its own cap. There is no finite bound uniform over these pilot choices. Even an arbitrarily small positive tolerance can fail on a fixed design. Use $x_i=(2i-1)/(2n-1)$ and replace $n/p$ in shape2 by $(2n-1)/p$. The same integral estimate gives $F(x_i)\to(i-1/2)/n$, attaining in the limit the universal KS lower bound $1/(2n)$ for continuous laws. The density at the maximum still diverges. This concerns approximate minimization and does not assert that exact pilots diverge.

**A positive bounded likelihood need not attain its supremum.** In Bernoulli$(p)$ with $0<p<1$, observe all successes, an event of positive probability at every interior truth. Take $\tilde p=1-1/(2n)$ for $n\ge2$. This is a positive $1/n$-approximate KS pilot since $K_n(p)=1-p$. Every $p\ge\tilde p$ in the model passes the adaptive KS band and factor-two cap. The supremum of $p^n$ is one and is missing. Even the KS infimum is missing. Adding the boundary would change the fitted model.

**Minimal repair for the first failure.** On a fixed countable Hellinger-dense list restrict the pilot search to entries of positive sample product, then take the first within $1/n$ of this restricted infimum. Under common density versions, almost surely at each fixed truth there are such entries arbitrarily close to truth. Indeed choose a deterministic subsequence with summable squared Hellinger errors. Its roots converge pointwise almost everywhere by integration of the sum, hence at all finitely many observations almost surely. Thus $K_n(\widetilde Q)\le K_n(P)+1/n$ almost surely. The finite-cut bound still gives a root-$n$ pilot. This alone leaves both other failures open.

### One exact construction

Work in a continuous interval-support family. Let $C_1\subset C_2\subset\cdots$ be predetermined compact metric patches of fitted laws covering the model, with continuous CDF evaluation in the patch variable and continuous positive finite density evaluation whenever $0<F_Q(x)<1$. Use jointly Borel versions and compatible patch topologies, for example the KS metric or compact parameter boxes with continuous evaluations. Require that a whole model Hellinger neighborhood of the fixed truth has representatives in one patch. This last condition is needed only for local preservation.

For data $x$ write
$$
 m_x(Q)=\min\{F_Q(x_{(1)}),1-F_Q(x_{(n)})\},\qquad
 A_j(x)=\{Q\in C_j:m_x(Q)\ge 1/(4j^2)\}.
$$

1. Choose the first $J\ge n$ with $A_J(x)$ nonempty.
2. On $A_J$ minimize $K_n$. Denote the minimum by $k$ and a minimizing pilot by $\widetilde Q$.
3. On $A_J$ maximize the ordinary product subject to
   $$
   K_n(Q)\le\max\{\tau_n,k\},\qquad \tau_n=\sqrt{\log(n+1)/n}.
   $$
   Optionally include $q(x_i)\le 2\widetilde q(x_i)$ for every observation.

**Attainment theorem.** For every sample simultaneously interior to the support of some trial, $J$ is finite, both extrema are attained, and the final maximum is positive and finite. The pilot and a maximizer admit measurable selections. Without the optional cap the final feasible set is independent of pilot tie breaking. If no trial covers the data strictly, report this failure separately. For iid samples from a continuous interval model with the stated interior property at truth this exception is null.

**Proof.** A covering trial belongs to some patch and has $m_x>0$, hence ultimately qualifies. Each $A_j$ is closed in its compact patch. For continuous trial CDFs the KS objective is the maximum of $i/n-F_Q(x_{(i)})$ and $F_Q(x_{(i)})-(i-1)/n$ over $i$, also with ties. Thus it is continuous. On $A_J$ every sample evaluation is positive, finite and continuous. All extra inequalities are closed there and the pilot is feasible. Compactness proves both claims. For measurability each fixed-patch feasibility graph is Borel with compact sections. The compact-section projection and selection theorem (Arsenin–Kunugui) gives measurable nonemptiness and selections. Intersecting first with closed rational objective sublevels or superlevels gives Borel optimal values on nonempty sections, then apply selection to the equality graphs. Split by the countably many possible $J$. For the cap use the already selected Borel pilot.

**Local preservation theorem.** Assume the [finite-cut bound](#an-exact-intrinsic-criterion), the [two-end preservation lemma](#two-end-spacings-as-additional-constraints), and the expansion and peeling hypotheses of the CDF theorem. For the optional cap also assume (U-S). At each such truth, with probability tending to one,

* $J=n$ and the KS threshold is exactly $\tau_n$,
* the feasible set contains the entire $B_{M/\sqrt n}(P)$ for any preassigned fixed $M$,
* the final fit and the original KS band have identical sets of trials with total log gain at least $-1$, hence identical nonempty argmax sets and equal suprema.

Every measurable exact selection inherits the intrinsic limit under the original reachability assumptions. The conclusion includes attainment with high probability for the **original band** under these conditions.

**Proof.** Truth belongs to $C_n$ eventually and fails the two floors with probability at most $2n/(4n^2)$. On success $J=n$ and $k\le K_n(P)$. By DKW this is $O_P(n^{-1/2})$ and the finite-cut bound gives $H(P,\widetilde Q)\le 2C K_n(P)$ on success. Patch coverage, the two-end lemma and $K_n(Q)\le K_n(P)+H(P,Q)$ give the whole-ball assertion. For the optional cap apply the [sample ratio proof](#a-general-repair-using-the-pilot-twice) to this pilot. The original KS band has all its high-gain trials in a tight root-$n$ ball by localization and peeling. Choose $M$ large then let $n$ grow. The final set is contained in that band with high probability and retains all those trials. Truth has gain zero, so the attained maximum is in the common set.

**Omitting the cap.** To omit the cap one can skip choosing a pilot entirely. Only $k$ occurs, and it needs computing only if $A_J$ misses the nominal band. If the nominal band misses, step 3 maximizes likelihood among the KS minimizers. This fallback is directly observable. Without the cap even the root-$n$ pilot rate is unnecessary for the likelihood conclusion. Qualitative weak-to-Hellinger recovery suffices for the outer inclusion, alongside the stated patch, end and local likelihood conditions.

### The 32 rows

Use [the same row partition](#a-finite-sample-bound-for-31-of-the-32-rows). At index $j$ intersect the ordinary fitted domain and holds with $[-j,j]$ on locations and endpoints and $[1/j,j]$ on positive shapes and scales. For nsbeta additionally require upper minus lower endpoint at least $1/j$. Bounds on held coordinates may simply delay the first nonempty patch. The boxes use the reported units. Their finite-sample answers can depend on units and parameterization.

| Fitted family | Rows | Sample interior for a trial |
|---|---:|---|
| fpareto, pareto3, pareto4 | 20 | Minimum above location |
| nsbeta | 7 | Both extremes strictly between endpoints |
| genbeta | 4 | Positive minimum and maximum below scale |
| fatigue | 1 | Minimum above location |

These boxes are compact, since all positive parameters and the nsbeta width are separated from zero. The logit beta and normal representations in the spacing proof give continuous positive interior densities and continuous CDFs. For clarity, one can couple the draws using a common uniform variate. Beta quantiles vary continuously at interior probabilities by strict increase and continuity of the beta CDF in its positive shapes. Transforming those draws, or a common standard normal in fatigue, gives almost sure convergence as coordinates converge. The resulting laws have continuous CDFs, hence uniform CDF convergence even at moving endpoints. The [ordinary recovery audit](identification.md) places representatives of an entire Hellinger neighborhood in a bounded local patch away from parameter degeneracies at each guarded truth. Choose a box containing that patch. For an iid sample from such a truth the truth itself covers all observations strictly almost surely.

Thus all **32/32** have an attained positive restricted fit almost surely at each sample size, with the local comparison under the assumptions of the [construction](#one-exact-construction). The checks count masks and test numerical examples. The compactness and recovery arguments are mathematical. In particular this count does not promote any unrestricted row. At genbeta shape2 equal to one the power ridge can give multiple representatives. Neither the theorem nor the box rule selects unique coordinates there.

**Scope.** A model admitting suitable compact patches in law space can use those directly. For example in a locally compact second-countable metric law space take a countable cover by relatively compact open sets and successive finite unions of their closures. Under weak-to-Hellinger recovery one may use KS topology when density evaluation is continuous on the interior there. The union construction contains a neighborhood of every point. If the model is missing such compact neighborhoods, the positivity-only repair and the measurable approximate construction remain available under their respective assumptions. A proof of mathematical attainment supplies no finite search budget or numerical stopping certificate.
