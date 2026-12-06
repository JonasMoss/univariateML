# Power-beta endpoint: Poisson argmax limit in Lean

TASK-644 · 2026-12-02 · branch codex/asymp-powerbeta

**Result: the fractional-regime milestone is complete.** All three
formerly unfinished lemmas are now proved, the unconditional
power-beta MLE limit is assembled, and the reflected Poisson argmax
identification is also checked. In particular the result holds for
every $1<\alpha<2$, not only $\alpha=1.5$.

Source: [PowerBeta.lean](../../lean/Asymptotics/Endpoint/PowerBeta.lean).
All Lean additions are confined to the new Asymptotics/Endpoint/
directory. No existing source is changed. The original partial report
is superseded by this report.

## 1. Exact model and theorem

At truth $b_0=1$ the observation is $X=1-D$, where
$D=\exp(-T)$ for $T$ exponential with rate $\alpha$. The strict
lower tail $P(D<s)=s^\alpha$ holds for $0<s\le1$. The
scaledDistanceLaw_density theorem now also identifies the mapped law
with the explicit Lebesgue density: the law of $RD$ has density

$$
\frac{\alpha y^{\alpha-1}}{R^\alpha}\,1_{(0,R]}(y).
$$

The choice of closed right endpoint has no effect on this continuous
law.

The main theorem is **powerBeta_mle_limit**. In the notation of
Asymptotics.Basic.Model, it takes an IIDSample of powerBetaLaw $\alpha$,
with probability measure $P$, and an EstimatorSequence $B$ satisfying
the exact global MLE property almost surely for each positive sample
size. Under $1<\alpha<2$, it proves

$$
n^{1/\alpha}(\hat b_n-1)\ \Rightarrow\ U
$$

where $U$ is the measurable function poissonRoot $\alpha$ on the
explicit canonical probability space poissonLaw $\alpha$.

The finite-data likelihood is zero outside the feasible domain
$b>\max_i x_i$ (for positive data) and at contact. On the feasible
domain it is the exponential of the log likelihood below, up to the
positive constant $\alpha^n$. The theorem does not rely on a local
root hypothesis, a separate consistency assumption, or a rate
localization hypothesis. Its estimator hypothesis specifies an exact
global maximizer.

**Argmax identification is proved**, not just left as a heuristic
interpretation. Theorems poissonLog_argmax_ae and
poissonLikelihood_argmax_ae show that $U$ is the unique feasible
maximizer of the limiting real log criterion and the unique global
maximizer of its nonnegative exponentiated version, including
infeasible shifts. poissonLikelihood_limit_ae proves pointwise
convergence of the exponentiated Poisson windows even at and beyond
contact. Thus $U$ is the reflected upper-endpoint argmax of
[smith-write §1.1](2026-12-02-smith-write-report.md#11-poisson-experiment-1alpha2).

## 2. Finite-sample global theorem

The feasible log likelihood, omitting the constant $n\log\alpha$,
and its positive-multiplied derivative are

$$
\ell(b)=(\alpha-1)\sum_i\log(b-x_i)-\alpha n\log b,
\qquad
G(b)=(\alpha-1)\sum_i\frac{x_i}{b-x_i}-n.
$$

Thus $\ell'(b)=G(b)/b$ and $G$ is strictly decreasing for
$b>\max_i x_i$. This is the sign-reversed reciprocal-chart score from
smith-write §5. Writing $M=\max_i x_i$, an explicit bracket is

$$
a=M+\frac{(\alpha-1)M}{2n},\qquad
c=M+2(\alpha-1)M.
$$

The term at a maximal observation alone gives the lower bracket
positive score; every positive-data score term is at most
$1/[2(\alpha-1)]$ at the upper bracket. The intermediate value
theorem gives existence, strict monotonicity gives uniqueness, and
the derivative signs give strict maximality.

Checked finite-sample results:

- endpointScore_strictAnti, logLik_deriv, exists_endpoint_root,
  root_strict_max, likelihood_max_iff: unique global maximizer for
  every positive nonempty sample and all $\alpha>1$.
- fit_root, measurable_fit: canonical finite-data selector measurable
  by its upper-tail events.
- powerBetaLaw_support, sample_fit_max_ae: almost-sure sample
  positivity and global uniqueness under the model.
- scaled_score_identity: exact local shift algebra for
  $r=n^{1/\alpha}$ and $Y_i=r(1-X_i)$.

In particular the equivalent score in the local coordinate is

$$
G_n(v)=(\alpha-1)\sum_i(Y_i+v)^{-1}
       -\frac{\alpha n}{r+v}
$$

on the feasible side for positive $r+v$. The function
sampleLocalScore uses this exact finite-sample drift.
sampleLocal_crossing_eq proves that the original endpoint crossing
is equivalently the local score crossing or infeasibility.

## 3. Milestone 1: finite rare-cell counts

**rare_box_counts_limit is proved without gaps.** Its statement
is for any iid real sample and finitely many disjoint measurable
triangular cells $B_{nj}$ with $nP(X\in B_{nj})\to m_j$.
For every fixed vector of nonnegative integer counts $k_j$, the
probability of their simultaneous occurrence converges to

$$
\prod_j e^{-m_j}\frac{m_j^{k_j}}{k_j!}.
$$

The new proof is not merely a pgf asymptotic.

- histogram_card_mul counts assignments of observations to finite
  label fibers. A bijection from the observations to labeled slots
  $\coprod_j\operatorname{Fin}(k_j)$ is equivalent to a label
  assignment together with a bijection within each fiber. Counting
  yields the factorial identity.
- categorical_mass expresses the exact simultaneous iid count
  probability as a disjoint union over label assignments.
  Independence gives the product for each assignment, and the
  factorial identity counts them. The complement cell ensures the
  labels cover the whole observation space.
- rare_box_mass_limit supplies the analytic coefficient asymptotic
  already proved in the first round. Combining it with the exact
  categorical mass proves rare_box_counts_limit.
- power_tail_integral, distanceLaw_tail and scaled_cell_mass
  give the power-tail calculus. scaledDistance_window_mass extends
  the exact mass calculation to windows whose left endpoint is zero.

No assumption of independence of finite-sample multinomial counts is
made; independence appears only in the Poisson limit.

## 4. The canonical Poisson experiment and its score

The canonical space is

    PoissonSpace = ℕ → ℕ × (ℕ → ℝ)

For integer box $j$, let $m_j=(j+1)^\alpha-j^\alpha$.
The box law is a Poisson count of mean $m_j$ times an independent
countable product of rate-one exponential marks; all box
coordinates have the independent product law. If the count is
$N_j$, use locations

$$
Y_{ji}=(j^\alpha+m_j e^{-T_{ji}})^{1/\alpha},
\qquad 0\le i<N_j.
$$

Theorems poissonLaw_probability, independent_boxes,
poisson_mark_law and poisson_count_law check these probability laws.
poisson_location_support proves simultaneously that every location
is strictly inside its box. poisson_location_tail proves the exact
conditional location CDF. boxLocationLaw_cdf and
scaledDistance_box_law identify each mark distribution with the
appropriately normalized iid scaled-distance restriction.

For reflected upper shift $v=-u$, feasibility means
$Y_{ji}+v>0$ for every used mark. At integer cutoff $M$ define

$$
L_M(v)=(\alpha-1)\sum_{j<M}\sum_{i<N_j}\log(1+v/Y_{ji})
       -\alpha vM^{\alpha-1},
$$

$$
S_M(v)=(\alpha-1)\sum_{j<M}\sum_{i<N_j}(Y_{ji}+v)^{-1}
       -\alpha M^{\alpha-1}.
$$

These are poissonLog and poissonScore. poissonLog_deriv proves
$L_M'=S_M$ on the feasible side.

### Almost-sure score construction and root (milestone 2a)

**poisson_path_limit is proved** in its scoped root form:

- poissonScoreLimit is the limsup of the dyadic scores, defined on
  every path; almost surely this is the actual finite limit at
  every real shift (the real inverse off feasibility is just a total
  definition, not a likelihood interpretation).
- Almost surely the score is strictly decreasing on the feasible
  side, and its unique feasible zero is poissonRoot.
- The root is measurable, selected as the supremum of rational
  strict lower cuts using an extended-real sentinel only for the
  selector on potentially bad paths.

Supporting proofs:

1. poisson_count_moments derives the first two Poisson moments
   directly by factorial-series shifts, including rate zero.
2. boxMass_upper and summable_boxMass_inverse_square establish
   $\sum_{j\ge1}m_j/j^2<\infty$. Theorem
   poisson_ae_inverse_square_counts establishes the random
   weighted-count counterpart almost surely from its finite
   expectation.
3. centeredCountTail_moments checks the mean and variance of the
   centered integer-box count proxy
   $\sum_{M\le j<R}(N_j-m_j)/j$ using box independence.
   centeredCountTail_variance_le bounds its variance by
   $(R^\alpha-M^\alpha)/M^2$. The dyadic annulus first absolute
   moments are summable geometrically; centeredCountTail_dyadic_ae
   and centeredCountTail_dyadic_limit prove a.s. convergence.
4. compensatorStep_error bounds the deterministic box compensator
   approximation error by $m_j/j^2$, using exact power integrals.
   score_zero_error_summable controls the mark-to-integer inverse
   approximation by the same weighted counts.
   poissonScore_zero_limit proves the actual compensated score
   convergence at zero.
5. scoreShift_uniform controls the per-box shifted-minus-zero
   inverse sums uniformly on bounded shift sets, by the summable
   tail bound $2K N_j/j^2$ for shifts of magnitude at most $K$.
   poissonScore_path_convergence gives convergence for all shifts
   and continuity on bounded feasible subsets.
6. score_limit_diff_lower and score_limit_strictAnti pass
   single/finite-point positive differences to the limit.
   poisson_inverse_sum_diverges uses the diverging deterministic
   compensator to prove that the uncentered inverse sum tends to
   infinity. score_limit_brackets uses a nearest retained point to
   get a positive score just above contact and the diverging inverse
   sum to get a negative score at a sufficiently large positive
   shift. The intermediate value theorem supplies the root.
7. measurable_poissonScoreLimit, measurableSet_poissonFeasible,
   measurable_poissonRoot and poissonRoot_eq prove measurability
   and correctness of the rational selector.

The fixed-threshold no-atom statement is also discharged:
poisson_score_level_no_atom proves, for every fixed $v,t$,

$$
P\{v\text{ feasible and }S(v)=t\}=0.
$$

The proof uses infinitePi_resample and infinitePi_null_of_sections
to condition on all other box/mark data, including the count in a
nonempty box. Replacing the first mark changes the finite-window
score by exactly its single reciprocal contribution. Its
contribution is injective in the exponential mark. If two replacements
have the same finite limit, they must therefore coincide. Each
section is at most a singleton of a continuous exponential law.
A countable union over nonempty boxes covers the feasible level event.
poisson_score_no_atom is the zero-level special case.

### Argmax identification

poissonScore_uniform_path proves uniform convergence of the
dyadic scores on bounded shift sets. For a feasible interval the
scores are continuous, and the finite-window fundamental theorem of
calculus gives

$$
L_M(v)=\int_0^v S_M(x)\,dx.
$$

poissonLogLimit defines $L(v)=\int_0^v S(x)\,dx$;
poissonLog_argmax_ae proves convergence to this expression at every
feasible $v$ and strict maximality at the zero $U$. Strictness follows
by integrating the strictly positive or strictly negative score
on the segment from another feasible point to the root.

poissonLikelihoodLimit is $\exp L(v)$ on feasibility and zero
otherwise. poissonLikelihood_argmax_ae establishes the unique
global maximum over the whole real line, and
poissonLikelihood_limit_ae proves pointwise convergence of the
corresponding exponentiated windows everywhere. Infeasibility is
eventually detected by a retained point. This is exactly the
reflection of the smith-write lower-endpoint experiment.

No claim is made of finite real-log convergence across contact;
nor is uniform convergence of exponentiated sample likelihoods
across contact required by the result.

## 5. Milestone 2b: finite-window crossing probabilities and tail control

**powerBeta_crossing_prob_limit is proved**, now stated for the
canonical poissonScoreLimit with no external score-limit or
zero-atom hypotheses.

### Exact marked finite windows

The theorem poisson_mark_counts proves Poisson splitting for a
random Poisson number of iid marks by conditioning on the count and
using categorical_mass. The Poisson mass cancels the factorial
coefficient, yielding the product Poisson masses for an arbitrary
finite measurable partition.

poissonCellCounts_mass applies the splitting theorem in the
independent boxes. window_count_mass_limit identifies the limiting
iid sample count masses with these actual canonical counts, using
scaledDistance_box_law for exact equality of each scaled cell mass.

window_count_event_limit strengthens singleton count-mass
convergence to every fixed event of the refined count vector. This
uses the discrete topology on a finite product of natural numbers:
singletons form a pi-system giving weak convergence, and every set
is clopen. sampleWindowSum_of_label and poissonWindowSum_of_label
turn a finite-valued marked sum into the same linear function of
the count vector.

bounded_window_sum_limit proves convergence of strict threshold
probabilities of bounded nonnegative mark sums when the limiting
sum has no atom at the threshold. The proof quantizes the mark
function from below and above by finite labels, applies the count
event limit at each refinement, and squeezes. On each Poisson path
the finite marked sums converge pointwise as the label mesh shrinks.
This avoids a general point-process topology.

The singular inverse at contact is handled without invoking a
uniform approximation to the singular function. For positive
threshold $H$ and cap $C>H$, use

$$
f_{C,v}(y)=
\begin{cases}
C & y+v\le 1/C,\\
(y+v)^{-1} & y+v>1/C.
\end{cases}
$$

cappedInverse_crossing checks the exact equivalence: for finitely
many marks, infeasibility or an inverse sum above $H$ holds iff the
capped sum is above $H$. If any mark is capped its contribution
is already bigger than $H$; otherwise all denominators are
positive and the sums agree. poissonWindow_capped_no_atom checks
that the capped sum has no atom at positive $H<C$ by the same
one-mark conditioning argument. Therefore
fixed_window_crossing_limit proves the actual fixed-window
crossing probabilities for threshold $t$ whenever
$\alpha M^{\alpha-1}+t>0$.

### True iid sample tail estimates

The density and tail calculus now discharge the random-moment
obligations on the sample side, not just the deterministic
integrals.

For $r=n^{1/\alpha}$ and $0<M\le r$,
scaledDistance_tail_moment, scaledDistance_tail_first and
scaledDistance_tail_second prove exact inverse moments and the
second-moment bound. In particular

$$
n E[Y^{-1}1_{Y>M}]
=\frac{\alpha}{\alpha-1}(r^{\alpha-1}-M^{\alpha-1}),
$$

$$
n E[Y^{-2}1_{Y>M}]
\le \frac{\alpha}{2-\alpha}M^{\alpha-2}.
$$

sampleTailInverse_moments checks the exact sum expectation and
variance bound using iid independence, and
sampleTailInverse_chebyshev gives the centered tail deviation bound.

For $M\ge2|v|$ the shift error satisfies

$$
|(y+v)^{-1}-y^{-1}|\le2|v|y^{-2},\qquad y>M.
$$

shifted_inverse_error, sampleTailShiftError_moment and
sampleTailShiftError_markov prove its integrated sum bound and
Markov probability bound. sampleRaw_cut_error combines the
centered inverse tail and absolute shift correction by exact
algebra. sampleLocalRaw_drift_limit proves that the extra
finite-sample drift correction tends to zero, using
$n/r^2=r^{\alpha-2}\to0$.

sampleCutError_prob_bound proves the explicit uniform eventual
bound for the cutoff error of the finite-sample local score. With
$c=\varepsilon/[4(\alpha-1)]$, the bound for a discrepancy at least
$\varepsilon$ is

$$
\frac{\alpha M^{\alpha-2}}{(2-\alpha)c^2}
+\frac{2|v|\alpha M^{\alpha-2}}{(2-\alpha)c}.
$$

cutErrorBound_dyadic_limit proves this bound tends to zero.

### Passing to the infinite crossing

poissonCutCrossing_limit proves convergence of the dyadic
Poisson-cutoff crossing probabilities, using almost-sure score
convergence and the absence of feasible level atoms.
poissonThresholdCrossing_zero_continuous proves continuity of the
full Poisson crossing probability at threshold zero.

sampleCrossing_squeeze compares the full sample crossing with
the two fixed-window tests at thresholds $\pm\varepsilon$.
For $M\ge|v|$, infeasibility is entirely inside the finite window
on the full-measure positive-distance sample set. Apart from the
cutoff-error event, the threshold-$+\varepsilon$ test implies the
full crossing, which in turn implies the threshold-$-\varepsilon$
test. This gives the upper and lower bounds with the explicit
error probability.

The final powerBeta_crossing_prob_limit first chooses the
threshold small, then the dyadic cutoff large, then $n$ large.
All three limits and the probability squeeze are formalized.
The result is the strict upper-tail probability of the canonical
Poisson root via poisson_root_tail; there is no separately assumed
tightness or compact argmax theorem.

## 6. Milestone 3: unconditional MLE theorem and remaining scope

powerBeta_mle_limit applies the fully proved
powerBeta_crossing_prob_limit and poisson_path_limit to
powerBeta_mle_limit_of_crossings. The latter uses the finite
global maximizer/root identity and Threshold.distribution_of_tails
to turn crossing probabilities into weak convergence.
No unproved moment, remainder, limit-existence, no-atom,
finite-box, feasibility or cutoff hypotheses remain.

Together with poissonLikelihood_argmax_ae and
poissonLikelihood_limit_ae, this proves the non-Gaussian
Poisson-experiment argmax milestone in the exact upper-endpoint
coordinate. The adjective non-Gaussian describes the limiting
experiment/argmax route; a separate characterization proving that
the scalar argmax law cannot coincide with a Gaussian distribution
is not asserted.

**Open scope:** the secondary regular regime $\alpha>2$,
critical regime $\alpha=2$, and a packaged scale-equivariance
statement for general $b_0$ were not attempted. General point-process
weak convergence, a general compact argmax theorem, and uniform
sample log-likelihood convergence across support contact are not
claimed or needed. The theorem concerns an exact ideal global
maximizer at fixed correct truth, not the numerical C++/R fitters.
There are no remaining named sorry declarations.

## 7. Checks and provenance

All Lean checks were from dev/lean/, with the specified CPU-slot
runner, nice level, and LEAN_NUM_THREADS=1, one process at a time.
Every direct module check was timed with /usr/bin/time -f
'%e s %M KB'.

| Check | Wall seconds | Peak RSS (KB) | Result |
|---|---:|---:|---|
| Final direct Asymptotics/Endpoint/PowerBeta.lean | 7.51 | 2,102,056 | exit 0, no diagnostics |
| Axiom audit direct module check | 7.21 | 2,101,688 | exit 0 |
| Slowest observed direct iterative check | 8.24 | 2,096,912 | intermediate failed check, subsequently fixed |
| Largest observed direct-check RSS | 6.22 | 2,105,016 | intermediate failed check, subsequently fixed |
| Final lake build Asymptotics | 11.34 | 1,923,316 | exit 0; 8458 jobs |

One new module was checked. Lake reported 8.3 s for building it.
The build reports style lint diagnostics in the new module and
replayed warnings from existing modules, but no new sorry warnings
or errors. The quoted aggregate build RSS is the runner's measured
peak, not a claim about concurrent child RSS.

A temporary Lean print-axioms audit checked the transitive
dependencies of rare_box_counts_limit, poisson_path_limit,
powerBeta_crossing_prob_limit, powerBeta_mle_limit,
poissonLikelihood_argmax_ae, and poissonLikelihood_limit_ae.
Every one depended only on the standard Lean axioms propext,
Classical.choice and Quot.sound. No sorryAx. The print commands
were removed.

The temporary import for the aggregate build was removed afterward;
git diff --exit-code dev/lean/Asymptotics.lean passed.
No commit, push, board edit, other language build, lake update,
cache fetch, or Mathlib rebuild was run.
