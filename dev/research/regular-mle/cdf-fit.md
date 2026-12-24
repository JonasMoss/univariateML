# An empirical CDF restriction for local likelihood

[Finite diagnostics](diagnostics.md) · [Intrinsic likelihood theorem](intrinsic.md) · [Geometry audit](recovery.md) · [Spacing bounds and pilot cap](spacings.md) · [Pilot failures and exact attainment](pilot.md)

Written theorem and proposal for a **different estimator** when unrestricted likelihood is unbounded. This does not establish existence or consistency of an unrestricted MLE. No production fitter is changed. The statements are pointwise in the truth, for iid real observations, including discrete laws.

Write $K(Q,R)=\|F_Q-F_R\|_\infty$ and $K_n(Q)=\|F_Q-\mathbb F_n\|_\infty$ for distance to the empirical CDF. Let $P\in\mathcal Q$ be the truth. Assume that within the fitted model weak convergence to $P$ implies Hellinger convergence to $P$. This is available for the ordinary truths in the [catalogue topology theorem](../law-closure/topology.md). It implies
$$
 \forall \rho>0\ \exists \eta>0:\quad K(P,Q)<\eta\ \Longrightarrow\ H(P,Q)<\rho
$$
by contradiction on sequences.

## 1. A pilot without knowing the cuts

Under the [finite-cut theorem](diagnostics.md#1-an-exact-intrinsic-criterion) one has $H(P,Q)\le C K(P,Q)$ for all fitted laws. Any $\delta_n$-approximate minimum of $K_n$ in the model then satisfies
$$
 H(P,\widetilde Q_n)\le C(2K_n(P)+\delta_n).
$$
Indeed compare with truth and use the triangle inequality. For deterministic $\delta_n>0$, the Dvoretzky–Kiefer–Wolfowitz inequality with Massart's constant gives
$$
 \Pr\{H(P,\widetilde Q_n)>C(2t+\delta_n)\}\le 2e^{-2nt^2}\qquad(t>0).
$$
In particular $\delta_n=1/n$ yields a root-$n$ Hellinger pilot. It requires neither estimated tangent coordinates nor knowledge of the truth-specific constant or cuts. This bound alone gives no efficiency statement.

## 2. Likelihood in a shrinking band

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

**Theorem.** Assume (5), common likelihood versions and the two conclusions of the existing [intrinsic expansion and peeling proof](intrinsic.md#proof) below, with $\ell_n$ total gain over truth.

* On every fixed $B_{M/\sqrt n}$ the gain has a uniform quadratic expansion with tight score and $o_P(1)$ error.
* For a sufficiently small fixed $\rho>0$,
  $$
  \lim_{M\to\infty}\limsup_n
  \Pr^*\{\exists Q\in B_\rho,\ \sqrt n H(P,Q)>M,\ \ell_n(Q)\ge-1\}=0 .
  $$

Then with probability tending to one the band and $B_\rho$ have **identical sets of trials with gain at least $-1$**. In particular they have equal finite suprema and identical argmax sets, possibly empty. Every measurable fit attaining the band supremum up to $o_P(1)$ in total log likelihood satisfies the fixed-neighborhood comparison with that accuracy and is Hellinger consistent. Under the [reachability and selection assumptions](intrinsic.md#results-in-order-of-dependence) it therefore inherits the same projected limit and likelihood gain. In a full linear tangent space the scaled doubled chord has standard tangent Gaussian limit and twice the gain tends to $\chi^2_d$.

**Proof.** On (5) and the complement of the displayed shell event all trials in the fixed neighborhood with gain at least $-1$ belong to the inner ball, hence the band. The reverse inclusion for these trials follows from the outer containment. Truth has gain zero, and the expansion bounds the inner supremum in probability for fixed $M$. First take $n$ large at fixed $M$, then send $M$ to infinity. A near-maximizer beats $-1$ with high probability, so the comparison follows. This same argument makes it root-$n$ tight. No uniform expansion over the entire growing scaled band was used. ∎

This argument also works for an open band, or for other random feasible sets satisfying (5). On a small compact feasible patch with continuous sample likelihood and local coverage, the fixed closed ball may be chosen compact in the chart and its maximum is attained. The equality of high-gain sets transfers attainment with high probability. For exact fitting one must check the chart topology, versions and measurable selection.

## 3. A measurable approximate construction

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
This comparison also approximates truth, so the list supremum is bounded below by $-o_P(1)$ and is finite with high probability by Section 2. All competitive band trials are in the smaller ball except on an event with arbitrarily small limiting probability as $M$ grows. Taking suprema and then taking $M$ large proves the assertion. This uses the simultaneous expansion for the actual versions. Hellinger density alone would not control evaluation of likelihoods on a sample.

## 4. Stress tests

See the [moving-beta counterexample and end-spacing repair](cdf-stress.md). At size 50 and Beta$(3,1)$ truth, the proposed band still allowed infinite likelihood in 33,407 of 100,000 simulated samples on the specified slice. A drifting regular truth can make the failure probability tend to one.

* **Too narrow.** A fixed multiple of $1/\sqrt n$ can exclude truth with nonvanishing probability, already at a fair coin by the CLT. One cannot use (5) in general at that bandwidth. This does not imply every such constraint changes every estimator.
* **Weak escape.** The oscillating sine sequence in [example 1](diagnostics.md#4-attempts-to-break-it) has $K\to0$ and fixed positive Hellinger distance. On $K_n(P)<\tau_n$ some of these remote trials always enter. The outer inclusion needs justification.
* **Unbounded likelihood.** In nonstandard beta with upper endpoint and upper shape fixed, fit the lower endpoint and lower shape. At an ordinary truth with lower shape greater than two, the left edge is regular. Unrestricted likelihood diverges by taking a shape below one and moving the left edge up to the sample minimum. The [beta closure](../law-closure/beta.md#beta-and-nonstandard-beta) and [local calculation](applications.md#b-bounded-power-edges) give the separation and local inputs on this guarded slice. The shrinking band asymptotically retains the regular optimum and excludes the distant spike. This changes the estimator. The unrestricted supremum is still infinite.
* **Scope.** The 32 local-only rows are natural targets under the audit's guards and local assumptions. A band does not repair failure of local regularity, rank loss, incompatible holds or likelihood versions. There is no claim of a numerical optimizer, finite-sample feasibility for every sample or uniformity over truths.
