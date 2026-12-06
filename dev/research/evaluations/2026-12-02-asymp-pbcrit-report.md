# Power-beta endpoint: regular and critical Gaussian limits in Lean

TASK-645 · 2026-12-02 · branch codex/asymp-pbcrit

**Both targets are proved, with no outstanding hypotheses or sorry lemmas.**
The new module is [PowerBetaGaussian.lean](../../lean/Asymptotics/Endpoint/PowerBetaGaussian.lean).
It reuses the exact model and finite-sample global root from
[PowerBeta.lean](../../lean/Asymptotics/Endpoint/PowerBeta.lean).
The results concern the ideal restricted global MLE, not numerical fitter
accuracy. Neither consistency nor rate localization is an assumption.

## 1. Main statements (copied)

The rates and two theorem statements in namespace Asymptotics.Endpoint
are as follows. The second argument of gaussianReal is its variance.

~~~lean
@[expose] noncomputable def regularRate (n : ℕ) : ℝ := Real.sqrt n
@[expose] noncomputable def criticalRate (n : ℕ) : ℝ := Real.sqrt ((n : ℝ) * Real.log n)

theorem powerBeta_regular_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω)) :
    TendstoInDistribution (fun n ω ↦ regularRate n * (B.estimate n ω - 1))
      atTop id (fun _ ↦ P) (gaussianReal 0 (Real.toNNReal ((α-2)/α)))

theorem powerBeta_critical_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (powerBetaLaw 2)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood 2 (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω)) :
    TendstoInDistribution (fun n ω ↦ criticalRate n * (B.estimate n ω - 1))
      atTop id (fun _ ↦ P) (gaussianReal 0 1)
~~~

Thus $\sqrt n(\hat b-1)\Rightarrow N(0,(\alpha-2)/\alpha)$ for
$\alpha>2$, and $\sqrt{n\log n}(\hat b-1)\Rightarrow N(0,1)$ at
$\alpha=2$.

## 2. Common crossing and drift argument

Write $D=1-X$, with density $\alpha d^{\alpha-1}$ on $(0,1)$.
The decreasing score at a feasible endpoint is
$$
G(b)=(\alpha-1)\sum_i\frac{X_i}{b-X_i}-n,
\qquad \ell'(b)=G(b)/b.
$$
This is the sign-reversed positive-multiplied score in the reciprocal
chart of [smith-write §5](2026-12-02-smith-write-report.md#5-simulation-with-analytically-global-profiles).
In the actual upper-endpoint chart the truth score is
$S(d)=(\alpha-1)/d-\alpha$.

The existing endpoint_root_tail and likelihood_max_iff show that
$r_n(\hat b-1)>v$ is exactly the union of infeasibility of $1+v/r_n$
and strictly positive $G(1+v/r_n)$, for every positive rate $r_n$.
The new gaussian_limit_of_crossings lifts this to convergence in
distribution using Threshold.distribution_of_tails.
The gaussian_crossing_of_score theorem uses the null boundary of
each open Gaussian upper tail and a measure sandwich.

Feasibility is checked, not assumed: clearance_failure_bound proves
$P(\exists i:D_i<t)\le nt^\alpha$, for $0<t\le1$.
Taking $t=(|v|+1)/r_n$ gives $O(n^{1-\alpha/2})$ in the regular
case and $O(1/\log n)$ at the critical edge.
The resulting vanishing infeasibility probabilities are proved
in regular_feasibility and critical_feasibility.

The exact shift identity (endpointScore_shift) is
$$
G(1+h)-G(1)=-h(\alpha-1)\sum_i\frac{X_i}{D_i(D_i+h)}.
$$
If $|h|\le\delta D_i$ for all observations, $0\le\delta\le1/2$,
the relative error of this empirical derivative compared with the
unshifted derivative is at most $2\delta$.
The scalar and sample versions are shifted_derivative_error and
shifted_derivative_sum_error. In particular no third inverse
moment is required at $\alpha>2$.

The local_drift_of_derivative_lln theorem is common to both regimes:
if the unshifted derivative divided by $r_n^2$ tends in probability
to $I>0$, feasibility at the enlarged fixed inward shift
$-K/r_n$, $K=(|v|+1)/\delta$, controls every denominator. Then
$$
v+\frac{G(1+v/r_n)-G(1)}{I r_n}\xrightarrow{P}0.
$$
Both analytic premises are proved for both rates. Slutsky plus the
score CLT gives convergence of the crossing probability, hence of
the global MLE. No process argmax convergence is required.

## 3. Regular regime

The law identity is powerBeta_distance_law; the density is already
established by scaledDistanceLaw_density. The new
gaussian_inverse_moment theorem gives
$$
ED^{-k}=\frac{\alpha}{\alpha-k}\quad(k<\alpha),
$$
and gaussian_inverse_integrable proves actual integrability.
The checked distanceScore_mean and distanceScore_second give
$$
ES=0,\quad
ES^2=(\alpha-1)^2\frac{\alpha}{\alpha-2}
-2\alpha(\alpha-1)\frac{\alpha}{\alpha-1}+\alpha^2
=\frac{\alpha}{\alpha-2}=I.
$$
The same constant occurs in the unshifted negative derivative:
$$
(\alpha-1)E[X/D^2]
=(\alpha-1)(ED^{-2}-ED^{-1})=I.
$$
The regular_derivative_moment and regular_derivative_lln theorems
prove the identity, integrability and empirical LLN.
The centered score CLT is an application of Mathlib's scalar iid CLT
(regular_truth_score_clt). Scaling gives regular_truth_endpoint_clt,
$G(1)/(I\sqrt n)\Rightarrow N(0,1/I)$.

The common drift lemma and exact shift identity imply
$G(1+v/\sqrt n)/\sqrt n\Rightarrow N(-Iv,I)$.
The crossing limit is the upper tail of $N(0,1/I)$ at $v$.
The regular_local_drift and regular_crossing_limit theorems prove
these steps. The variance $(\alpha-2)/\alpha$ is the inverse
endpoint information, in agreement with smith-write §5.

## 4. Critical regime

The edge coefficient for the distance density $2d$ is $c=2$.
For $n\ge2$, the cutoff in criticalCutoff is
$$
M_n=\frac1{\sqrt{n\sqrt{\log n}}}
=\frac{(\log n)^{1/4}}{\sqrt{n\log n}}.
$$
It is defined to be one for smaller $n$. With $r_n=\sqrt{n\log n}$,
the three limits
$$
nM_n^2\to0,\qquad M_n^{-1}/r_n\to0,\qquad
-2\log M_n/\log n\to1
$$
are checked by criticalCutoff_rare, criticalCutoff_normalized_bound
and criticalCutoff_log_ratio. This is the cutoff used in
[smith-write §1.2](2026-12-02-smith-write-report.md#12-critical-edge-alpha2);
an unadjusted $n^{-1/2}$ cutoff would not have vanishing probability
of dropping any observations.

For $T_M(d)=d^{-1}1_{d>M}$, critical_truncated_moments proves
$$
ET_M=2(1-M),\quad ET_M^2=-2\log M,\quad ET_M^4=M^{-2}-1.
$$
The second and fourth moments follow by integrating $2/d$ and
$2/d^3$ respectively over $(M,1]$.

The row variable $Y_n=(T_{M_n}-ET_{M_n})/\sqrt{\log n}$ is
square integrable, exactly centered and has second moment tending
to one (criticalRow_memLp, criticalRow_mean, criticalRow_second_limit).
The uniform maximum of $|Y_n|/\sqrt n$ tends to zero
(criticalRow_normalized_bound). The new bounded_row_scalar_clt
uses Uniform.tendsto_charFun_row_pow from the supplied row-iid
Lindeberg module, checking Lindeberg for each scalar projection
by eventual emptiness of the large-term set. This yields
critical_truncated_clt. The excluded observation probability is
$O(nM_n^2)$, and deterministic centering difference after scaling
is $2nM_n/r_n\to0$. The critical_cutoff_failure,
critical_centering_error and critical_truth_score_clt theorems
remove the cutoff to obtain $G(1)/r_n\Rightarrow N(0,1)$.

For the derivative, the untruncated inverse-square moment is infinite.
The bounded variable $H_M=T_M^2-T_M$ has mean
$-2\log M-2(1-M)$ (truncatedDerivative_mean) and the bound
$$
\operatorname{Var}(H_M)\le2(M^{-2}-1)+2(-2\log M)
$$
(truncatedDerivative_variance_bound). After normalizing the
sum by $r_n^2$, its expectation tends to one and the summed
variance divided by $r_n^4$ tends to zero
(critical_derivative_variance_scale; leading order
$(\log n)^{-3/2}$).
Chebyshev gives critical_truncated_derivative_lln. The same
vanishing cutoff-drop event gives critical_derivative_lln:
$$
\frac1{n\log n}\sum_i\frac{X_i}{D_i^2}\xrightarrow{P}1.
$$
Thus critical_local_drift gives
$G(1+v/r_n)/r_n\Rightarrow N(-v,1)$, and critical_crossing_limit
gives the tail of $N(0,1)$ at $v$.
The normalized score variance and positive drift coefficient are
both $c/2=1$, so the inverse information is $2/c=1$, verifying the
constant in smith-write §5 directly in the endpoint chart.

## 5. Open items and validation

No open target, sorry, admit, added axiom or native_decide remains.
Temporary Lean #print axioms commands gave:

~~~text
'Asymptotics.Endpoint.powerBeta_regular_mle_limit' depends on axioms: [propext, Classical.choice, Quot.sound]
'Asymptotics.Endpoint.powerBeta_critical_mle_limit' depends on axioms: [propext, Classical.choice, Quot.sound]
~~~

These are Lean's standard axioms; neither theorem has sorryAx in
its transitive dependencies. Temporary inspection commands were removed.

All Lean invocations used the required CPU wrapper, nice -n 10,
and LEAN_NUM_THREADS=1, from dev/lean/, one process at a time.
There is one new module: PowerBetaGaussian.lean.

| Check | Result | Wall time | Peak RSS |
|---|---|---:|---:|
| PowerBetaGaussian.lean, final timed standalone check (including axiom inspection) | Passed, no warnings | 7.37 s | 1,881,776 KB |
| PowerBetaGaussian.lean, slowest observed successful iterative check | Passed (during development) | 10.83 s | 1,879,340 KB |
| PowerBetaGaussian.lean, largest observed iterative RSS | Passed | 8.75 s | 1,891,988 KB |
| Final lake build Asymptotics, with temporary public import | Passed (8466 jobs) | 17.61 s | 1,696,376 KB |

The first standalone check found that the inherited PowerBeta.olean
was not yet built in this worktree (1.82 s, 829,732 KB); the initial
aggregate build supplied that prerequisite but failed because the
new module was not yet compiled (20.54 s, 1,922,040 KB).
The final aggregate build compiled the new module (Lake reported
9.3 s for PowerBetaGaussian) and completed successfully. Peak recorded RSS across invocations was 1,922,040 KB
during that prerequisite build. The aggregate build enabled additional style linters; its warnings
include whitespace and long-line diagnostics for the new module, as
well as existing-module warnings. There were no proof errors or
sorry warnings.

The temporary import was removed after the final build.
The requested git diff --exit-code dev/lean/Asymptotics.lean
returned zero. No existing file is changed, no git write or commit
was made, and no board edit was made.
