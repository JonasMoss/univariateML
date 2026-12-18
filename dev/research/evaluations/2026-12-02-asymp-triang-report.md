# TASK-654 — triangular law, all free, interior truth (Lean)

Date: 2026-12-02. Branch: `codex/asymp-triang`. No commit, push, or board edit.

## Outcome

The all-free triangular MLE mixed-rate theorem is formalized in physical
coordinates, for every measurable sequence of global maximizers of the
likelihood, with interior truth. The entry point is
`Asymptotics.Endpoint.Triang.global_limit`. No uniqueness of maximizers is
required. In the requested notation, the theorem is exactly
\[
\left(\sqrt{n\log n}(\hat a-a_0),\sqrt{n\log n}(\hat b-b_0),
\sqrt n(\hat c-c_0)\right)
\Rightarrow N(0,2/c_a)\otimes N(0,2/c_b)\otimes
N(0,(c_0-a_0)(b_0-c_0)).
\]

Collision faces are allowed for fit candidates in the consistency
argument; interiority and strict support of the fitted sample are derived
where needed, not assumed of the estimator.

The six new modules (under `dev/lean/Asymptotics/Endpoint/`) are:

- `Triang.lean`: density, collision convention, sample likelihood, exact
  branch masses, probability measure, CDF, moment algebra and inversion.
- `TriangBounds.lean`: deterministic endpoint curvature, mode fraction
  perturbation, absorption, Lipschitz bounds and inverse-square perturbation.
- `TriangCharacteristic.lean`: independent-product joint limit for three
  mixed-scale row-i.i.d. sums with finite pairwise absolute cross moments.
- `TriangLimit.lean`: exact translated/reflected distance laws, critical
  edge normalization, mode CLT and moments, confinement and compact Wald
  consistency, empirical mode-count bracket, and joint oracle-score limit.
- `TriangCDF.lean`: finite count variances, Chebyshev estimates, relative
  uniform CDF bound and uniform local root-n empirical increment bound.
- `TriangFit.lean`: actual endpoint score equations, bounded remainder
  moments, Lipschitz remainders, two-scale secant localization, stochastic
  linearization, and unconditional assembly of the global-fit theorem.

The optional one-free-endpoint warm-up was not undertaken separately;
both critical marginal endpoint score laws were instantiated directly
from the existing generic edge machinery.

## Constants and normalization

Write \(w=b-a,\ l=c-a,\ h=b-c\), all positive at the truth.
The lower density at distance \(d\) is exactly \(2d/(wl)\) for
\(0<d\le l\); the upper reflected density is \(2d/(wh)\)
for \(0<d\le h\). Thus the density slopes are
\(c_a=2/(wl)\) and \(c_b=2/(wh)\). The CDF coefficients used by
`EdgeLaw` are **half** these slopes, namely \(1/(wl),1/(wh)\).
Both exponents are two and `Edge.critical_score` uses
\(r_n=\sqrt{n\log n}\), with limiting score at shift \(v\)
of mean \(-kv\) and variance \(k\), where \(k\) is the CDF
coefficient. Inverse information gives endpoint variances
\(1/k_a=wl=2/c_a\) and \(1/k_b=wh=2/c_b\), not their halves.
The lower physical endpoint is oriented opposite to the outward
distance-score convention; the upper physical endpoint uses its sign.
The mode score takes \(-1/l\) with probability \(l/w\), and
\(1/h\) with probability \(h/w\). Its mean is zero and variance
\(1/(lh)\). Its inverse-information variance is \(lh\).
The exact measure-theoretic moments and its ordinary CLT are proved.
The joint oracle-score theorem below establishes asymptotic independence
for the three coordinates using the common sample, not an assumption of
finite-sample independence.

## Completed arguments

### Global consistency (closed)

The parameter domain includes the collision faces and the density is
normalized on the entire domain, proved by integration and reflection.
Every positive likelihood fit contains the data. The density bound
\(2/w\), likelihood domination and \(\log u\le u-1\) imply that
the fitted width is at most twice the sample mean of the reciprocal
truth density. This is an alternative to the truth-entropy argument in
Smith-write §4.3: the reciprocal truth density is integrable because
the density cancels on the bounded support. The strong law controls
this sample mean. The strong law for indicators of two positive-mass
bands ensures a span of at least half the true width eventually.
Together these give deterministic compact containment, a.s. eventually.

The Wald contrast is the square-root density ratio, including zero
likelihood candidates. Competitiveness implies its empirical mean is
at least one. Its expected value is strictly less than one away from
the truth: the ordinary ratio has expectation at most one; equality
in the square-root bound implies a.e. density agreement under the truth.
Normalization then gives Lebesgue-a.e. agreement, and the positive
support and affine branch slopes identify both endpoints and the mode,
including the collision competitors. Rather than requiring a measurable
uncountable supremum of log densities, the proof constructs an explicit
capped upper density envelope on a parameter ball. The width stays
positive; outside expanded support the envelope is zero, and on the
left or right it bounds the corresponding ramp unless that denominator
can approach zero, in which case the peak bounds it. The envelope
converges pointwise away from three singleton locations (null under the
truth) and is dominated after square-root normalization by an integrable
multiple of the reciprocal truth density plus one. Dominated convergence
gives strict local envelopes. A finite compact cover, strong laws, and
`Confine.Basic.nullEvent_failure` prove consistency for every measurable
sequence of global maximizers, without restricting the fitted mode to
the interior in advance.

### Mode equation (closed)

At an interior positive-likelihood fit, the right mode log derivative is
the count sum with \(x_i\le c\) on the left and the left derivative uses
\(x_i<c\). The right derivative is nonpositive at a maximum; reflection
gives the left derivative nonnegative. The tangent cone proof works at
a sample knot, not merely at differentiable mode points. Almost sure
absence of ties follows from independence, the product law and the
nonatomic density. The two counts differ by at most one, and the
algebraic count bracket proves the requested \(1/n\) bound. Global
consistency discards collision fits in probability. Combining population
CDF inversion with the deterministic endpoint fraction perturbation
gives, locally at the fitted mode, the explicit bound
\[
|\hat c-c_0|\le 2(|\hat a-a_0|+|\hat b-b_0|)
 +2(b_0-a_0)(|F_n(\hat c)-F_0(\hat c)|+1/n).
\]
The probabilistic root-n estimate is supplied by the relative CDF bound
and the mixed localization proof below.

### Relative CDF and mixed localization (closed)

The empirical CDF argument avoids importing a DKW inequality. For
every positive tolerance and slope ε, the count variance is at most n
and Chebyshev on the grid c ± jD/√n controls deviations at the grid
points with a summable j⁻² bound. Monotonicity of the empirical CDF
and the global Lipschitz bound L = 2/w for the truth CDF interpolate
between grid points. The resulting high-probability event is

\[
 |F_n(x)-F_0(x)|\le (2\varepsilon+L)D/\sqrt n+\varepsilon|x-c|,
 \quad \text{all }x.
\]

Taking ε = 1/(4w) permits absorption in the deterministic mode bound.
In particular |ĉ−c| is bounded by a fixed multiple of the two endpoint
errors plus a tight root-n term. The same count machinery, now applied
to intervals of length O(1/√n), gives the separate uniform local
empirical increment estimate

\[
 \sup_{|x-c|\le K/\sqrt n}\sqrt n\,
 |(F_n(x)-F_0(x))-(F_n(c)-F_0(c))|\to_P 0.
\]

At positive-likelihood interior fits the two endpoint derivatives exist
even at a sample mode knot. Each endpoint score decomposes exactly into
an inverse-distance sum and a bounded branch correction:
the lower correction is 1/(B−A) + 1/(max(x,C)−A), the upper is
1/(B−A) + 1/(B−min(x,C)). Their finite second moments, exact means,
and uniform local Lipschitz bounds are proved, so normalized centered
truth remainders vanish by Chebyshev. Both first-order endpoint
equations and the mode-count bound hold simultaneously almost surely
when the fitted triple is interior.

The endpoint comparison uses the actual inverse-score secant instead
of requiring a preliminary intermediate-rate box. At a fixed consistent
radius, choosing a sufficiently small deterministic distance cutoff gives
arbitrarily large Bn curvature from the divergent truncated second
moment and a strong law. The generic critical square-sum LLN and
critical-radius clearance give an additional lower curvature H of order
r_n² along the segment from truth to a shift of size at most K/r_n.
For either feasible shift z, the exact inverse-score difference is at
least Bn|z| + H min(|z|,K/r_n), in absolute value. This is proved without
requiring differentiability in the mode parameter at a sample knot.
Summing over the two endpoints, the bounded branch correction is
absorbed by the fixed-radius curvature, using the mode error bridge.
Choosing K to dominate the tight normalized truth scores and the CDF
term forces both endpoints into the K/r_n box; the mode bound then
gives root-n tightness. This directly establishes `localization`
without the intermediate n⁻¹/⁴ cutoff from Smith-write §4.3.
The full deterministic comparison and its probability-event assembly
are both checked, not hypotheses left to the caller.

### Joint oracle-score limit (closed)

For integrable real marks X, Y, the bound |exp(iuX)−1|≤|uX| and a
covariance decomposition control the difference between joint and
factorized one-observation characteristic functions by

\[
 |uv|\bigl(E|XY|+E|X|E|Y|\bigr).
\]

The three-mark version follows by the same decomposition, controlling
all three pairs. Raising to the nth power costs at most n times the
one-row difference because the characteristic functions have modulus
at most one. In this problem the centered inverse distances are
integrable and their product is integrable via
1/[(x−a)(b−x)] = [1/(x−a)+1/(b−x)]/w. The mode mark is bounded.
Thus all cross moments are finite. The scale products n/r_n² and
n/(r_n√n) vanish; the individual marginal limits from the critical
edge and ordinary CLT machinery then imply the independent
product limit by characteristic-function convergence on ℝ³.
The actual inverse-information signs and factors are applied in
`joint_score_limit`. No assumption of independent empirical scores,
additional Lindeberg condition, or unknown cross moment is made.

### Stochastic linearization and joint fit limit (closed)

For the fitted endpoint shift z in the outward coordinate, the
normalized secant information is

\[
 Q_n(z)=r_n^{-2}\sum_i [d_i(d_i+z)]^{-1}.
\]

On the mixed tight box, generic critical clearance implies with
probability tending to one that |z|≤t d_i for every i, for any fixed
t>0. The inverse-square perturbation bound shows that Q_n differs
from the normalized truth square sum by at most 2t times that square
sum. The square LLN yields the respective limits k_a,k_b; the bounded
score remainders normalized by r_n vanish, since local parameter
changes are O_P(1/√n) and √n/r_n→0. The inverse-score identity yields
the two endpoint linearizations with explicit error bounds.

At the mode c the exact CDF has derivative 2/w, with a quadratic
remainder bounded by max(k_a,k_b)(ĉ−c)² on either branch.
The empirical increment estimate, the 1/n count discrepancy, and the
endpoint-fraction perturbation show that the leading mode term is
−w√n(F_n(c)−F_0(c)), exactly the normalized mode score multiplied
by lh. Endpoint errors disappear on the mode scale. Thus the entire
mixed-fit vector minus the oracle vector tends to zero in probability
(`linearization`). Slutsky gives `joint_limit`, and `global_limit`
supplies the consistency and tightness internally.

## Open items

None for the stated interior-truth, all-free global-fit theorem. All
hypotheses of the intermediate stochastic comparisons are supplied
by the preceding lemmas in the final assembly; in particular there
are no assumed moment identities, cross moments, empirical-process
estimates, curvature bounds or fitted-score remainder bounds.
No assertion is made about local-maximizer uniqueness, existence or
selection of a measurable maximizer on samples for which none is
available, or limits at mode/endpoint collision truths. Those are
outside the requested theorem, whose quantification is over sequences
of measurable global maximizers.

## Checks and timing

Final runs used the subsequently requested `/tmp/umvl-cpu/run4`
reservation, one Lean command at a time, waiting for it to terminate
before starting the next. All ran from `dev/lean/`, with
`LEAN_NUM_THREADS=1` and `nice -n 10`:

```sh
/usr/bin/time -f '%e s %M KB' /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake env lean Asymptotics/Endpoint/<module>.lean
```

| Module | Exit | Wall time (s) | Max RSS (KB) |
|---|---:|---:|---:|
| `TriangCharacteristic.lean` | 0 | 5.86 | 1721740 |
| `Triang.lean` | 0 | 18.78 | 1757188 |
| `TriangBounds.lean` | 0 | 1.91 | 1707880 |
| `TriangLimit.lean` | 0 | 5.82 | 2184408 |
| `TriangCDF.lean` | 0 | 8.55 | 1797692 |
| `TriangFit.lean` | 0 | 38.81 | 2351896 |

All six module checks passed. The slowest module was
`TriangFit.lean` (38.81 s, 2,351,896 KB peak RSS), followed by
`Triang.lean` (18.78 s). The peak RSS in this final module suite was
2,351,896 KB (about 2.24 GiB); the last successful iteration before
the final suite also reached 2,356,752 KB. Ordinary linter warnings
remain (including unused tactics, section variables and long lines);
no errors or placeholder warnings.

A temporary `TriangAudit.lean` imported the built module and used
`#print axioms` for the six main results. It passed in 15.72 s,
1,659,148 KB maximum RSS, and was then removed. Exact output:

```text
'Asymptotics.Endpoint.Triang.global_consistency' depends on axioms: [propext, Classical.choice, Quot.sound]
'Asymptotics.Endpoint.Triang.global_mode_count' depends on axioms: [propext, Classical.choice, Quot.sound]
'Asymptotics.Endpoint.Triang.localization' depends on axioms: [propext, Classical.choice, Quot.sound]
'Asymptotics.Endpoint.Triang.joint_score_limit' depends on axioms: [propext, Classical.choice, Quot.sound]
'Asymptotics.Endpoint.Triang.linearization' depends on axioms: [propext, Classical.choice, Quot.sound]
'Asymptotics.Endpoint.Triang.global_limit' depends on axioms: [propext, Classical.choice, Quot.sound]
```

Thus the complete theorem has no transitive `sorryAx` dependency;
only the usual Lean/Mathlib classical foundations appear.
The six retained source files contain no `sorry`, `admit`,
`axiom` or `native_decide` declarations or tactics.

The aggregate imports were temporarily added to
`dev/lean/Asymptotics.lean`, and the requested aggregate command was:

```sh
/usr/bin/time -f '%e s %M KB' /tmp/umvl-cpu/run4 nice -n 10 env LEAN_NUM_THREADS=1 /home/jonas/.elan/bin/lake build Asymptotics
```

The aggregate with all six modules completed successfully
(8676 jobs, 45.30 s, 2,122,684 KB peak RSS, exit 0).
After the axiom audit, a final repeat with the temporary imports
still present was green (8676 jobs, 2.74 s, 899,692 KB peak RSS,
exit 0). The six imports were removed again and
`git diff --exit-code dev/lean/Asymptotics.lean` returned 0.
No existing source is modified permanently. No Mathlib rebuild,
non-Lean build, Git-writing command, commit or board edit was run.

## Copied statements

The following 143 theorem declarations (including private helper
lemmas) are copied from the checked six modules, without proof bodies.
The section variables and imports are those in each corresponding
Lean module. Definitions, including `rate`, `scaledError`,
`limitLaw` and `GlobalFits`, are in the source.

### Triang.lean (18 statements)

```lean
theorem density_bounds {p : Param} (hp : p ∈ domain) (x : ℝ) :
    0 ≤ density p x ∧ density p x ≤ 2/(p.2.1-p.1)

theorem density_measurable (p : Param) : Measurable (density p)

theorem likelihood_upper {n : ℕ} (x : Fin n → ℝ) {p : Param} (hp : p ∈ domain) :
    likelihood x p ≤ (2/(p.2.1-p.1))^n

theorem feasible_of_positive {n : ℕ} {x : Fin n → ℝ} {p : Param}
    (h : 0 < likelihood x p) (i : Fin n) : p.1 ≤ x i ∧ x i ≤ p.2.1

theorem mode_count_bracket {a b c N L R : ℝ}
    (ha : a < c) (hb : c < b) (hn : 0 < N)
    (hl : 0 ≤ -L/(c-a)+(N-L)/(b-c))
    (hr : -R/(c-a)+(N-R)/(b-c) ≤ 0) :
    L/N ≤ (c-a)/(b-a) ∧ (c-a)/(b-a) ≤ R/N

theorem mode_cdf_bound {a b c N L R : ℝ}
    (ha : a < c) (hb : c < b) (hn : 0 < N)
    (hl : 0 ≤ -L/(c-a)+(N-L)/(b-c))
    (hr : -R/(c-a)+(N-R)/(b-c) ≤ 0) (hcount : R-L ≤ 1) :
    |R/N-(c-a)/(b-a)| ≤ 1/N

theorem critical_variances {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1) :
    2/leftSlope p = (p.2.1-p.1)*(p.2.2-p.1) ∧
    2/rightSlope p = (p.2.1-p.1)*(p.2.1-p.2.2)

theorem mode_moments {a b c : ℝ} (ha : a < c) (hb : c < b) :
    ((c-a)/(b-a))*(-1/(c-a)) + ((b-c)/(b-a))*(1/(b-c)) = 0 ∧
    ((c-a)/(b-a))*(-1/(c-a))^2 + ((b-c)/(b-a))*(1/(b-c))^2 =
      1/((c-a)*(b-c))

theorem density_left {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    {x : ℝ} (hx : p.1 ≤ x) (hc : x ≤ p.2.2) :
    density p x = leftSlope p * (x-p.1)

theorem density_right {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    {x : ℝ} (hc : p.2.2 ≤ x) (hx : x ≤ p.2.1) :
    density p x = rightSlope p * (p.2.1-x)

theorem left_mass {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    {z : ℝ} (hz : p.1 ≤ z) (hc : z ≤ p.2.2) :
    law p (Ioc p.1 z) = ENNReal.ofReal (leftSlope p * (z-p.1)^2/2)

theorem right_mass {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    {z : ℝ} (hc : p.2.2 ≤ z) (hz : z ≤ p.2.1) :
    law p (Ioc z p.2.1) = ENNReal.ofReal (rightSlope p * (p.2.1-z)^2/2)

theorem law_support {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1) :
    ∀ᵐ x ∂law p, x ∈ Ioo p.1 p.2.1

theorem left_probability {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1) :
    law p (Ioc p.1 p.2.2) = ENNReal.ofReal ((p.2.2-p.1)/(p.2.1-p.1))

theorem right_probability {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1) :
    law p (Ioc p.2.2 p.2.1) = ENNReal.ofReal ((p.2.1-p.2.2)/(p.2.1-p.1))

theorem law_probability {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1) :
    IsProbabilityMeasure (law p)

theorem population_mode_inversion {a b c x : ℝ} (ha : a < c) (hb : c < b)
    (hx : (a+c)/2 ≤ x) (hy : x ≤ (b+c)/2) :
    |x-c| ≤ 2*(b-a)*|cdfFormula (a,b,c) x-(x-a)/(b-a)|

theorem cdf_eq_formula {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    {x : ℝ} (hx : p.1 ≤ x) (hy : x ≤ p.2.1) :
    (law p).real (Iic x) = cdfFormula p x
```

### TriangBounds.lean (5 statements)

```lean
theorem endpointCurvature_lower {S T W L R B u v : ℝ}
    (hW : 0 ≤ W) (hS : B+2*W+L ≤ S) (hT : B+2*W+R ≤ T) :
    B*(u^2+v^2) ≤ endpointCurvature S T W L R u v

theorem mode_fraction_perturbation {a b A B c : ℝ}
    (hw : a < b) (hW : A < B) (ha : A ≤ c) (hb : c ≤ B) :
    |(c-A)/(B-A)-(c-a)/(b-a)| ≤ (|A-a|+|B-b|)/(b-a)

theorem absorb_localization {E M q U C D B : ℝ}
    (hC : 0 ≤ C) (hB : C*D < B)
    (hm : M ≤ D*E+q) (he : B*E ≤ U+C*M) :
    E ≤ (U+C*q)/(B-C*D)

theorem leftModeTerm_lipschitz {a c t x δ : ℝ} (hδ : 0 < δ)
    (hc : δ ≤ c-a) (ht : δ ≤ t-a) :
    |leftModeTerm a c x-leftModeTerm a t x| ≤ |c-t|/δ^2

theorem perturbed_inverse_square {d h : ℝ} (hd : 0 < d) (hh : |h| ≤ d/2) :
    0 < d+h ∧ d⁻¹^2/4 ≤ (d+h)⁻¹^2
```

### TriangCharacteristic.lean (18 statements)

Since the December 18 compression the generic phase estimates and
`rowSum` live in `Edge/Joint` and are exported under these names;
`joint_rowSum_of_cross` is an instance of `Edge.Joint.two_endpoints_score`,
and the `triplePack` statements and `rowSum_joint_char` were removed.

```lean
theorem phase_add (x y : ℝ) : phase (x+y) = phase x * phase y

theorem phase_bound (x : ℝ) : ‖phase x-1‖ ≤ |x|

theorem phase_measurable : Measurable phase

theorem phase_integrable {f : ℝ → ℝ} (hf : Measurable f) :
    Integrable (fun x ↦ phase (f x)) ν :=
  ⟨(phase_measurable.comp hf).aestronglyMeasurable,
    HasFiniteIntegral.of_bounded (ae_of_all _ (fun x ↦ (norm_phase (f x)).le))⟩

/-- A uniform covariance bound for characteristic factors. No second
moment of either individual score is required. -/
theorem phase_cov_bound {f g : ℝ → ℝ} (hf : Measurable f) (hg : Measurable g)
    (hfi : Integrable f ν) (hgi : Integrable g ν)
    (hfg : Integrable (fun x ↦ |f x| * |g x|) ν) (u v : ℝ) :
    ‖(∫ x, phase (u*f x+v*g x) ∂ν) -
      (∫ x, phase (u*f x) ∂ν)*(∫ x, phase (v*g x) ∂ν)‖ ≤
      |u| * |v| *((∫ x, |f x| * |g x| ∂ν) +
        (∫ x, |f x| ∂ν)*(∫ x, |g x| ∂ν))

theorem phase_cov_bound {f g : ℝ → ℝ} (hf : Measurable f) (hg : Measurable g)
    (hfi : Integrable f ν) (hgi : Integrable g ν)
    (hfg : Integrable (fun x ↦ |f x| * |g x|) ν) (u v : ℝ) :
    ‖(∫ x, phase (u*f x+v*g x) ∂ν) -
      (∫ x, phase (u*f x) ∂ν)*(∫ x, phase (v*g x) ∂ν)‖ ≤
      |u| * |v| *((∫ x, |f x| * |g x| ∂ν) +
        (∫ x, |f x| ∂ν)*(∫ x, |g x| ∂ν))

theorem phase_mean_norm_le {f : ℝ → ℝ} (hf : Measurable f) :
    ‖∫ x, phase (f x) ∂ν‖ ≤ 1

theorem phase_triple_bound {f g h : ℝ → ℝ}
    (hf : Measurable f) (hg : Measurable g) (hh : Measurable h)
    (hfi : Integrable f ν) (hgi : Integrable g ν) (hhi : Integrable h ν)
    (hfg : Integrable (fun x ↦ |f x| * |g x|) ν)
    (hfh : Integrable (fun x ↦ |f x| * |h x|) ν)
    (hgh : Integrable (fun x ↦ |g x| * |h x|) ν)
    (u v w : ℝ) :
    ‖(∫ x, phase (u*f x+v*g x+w*h x) ∂ν) -
      (∫ x, phase (u*f x) ∂ν)*(∫ x, phase (v*g x) ∂ν)*(∫ x, phase (w*h x) ∂ν)‖ ≤
      |u| * |v| * crossMoment ν f g +
      |u| * |w| * crossMoment ν f h +
      |v| * |w| * crossMoment ν g h

theorem pow_close (a b : ℂ) (ha : ‖a‖ ≤ 1) (hb : ‖b‖ ≤ 1) (n : ℕ) :
    ‖a^n-b^n‖ ≤ (n:ℝ)*‖a-b‖

theorem iid_phase_power (s : IIDSample P ν) {k : ℝ → ℝ}
    (hk : Measurable k) (n : ℕ) :
    (∫ ω, phase (∑ i ∈ Finset.range n,k (s.obs i ω)) ∂P) =
      (∫ x, phase (k x) ∂ν)^n

theorem triplePack_continuous : Continuous triplePack

theorem tripleUnpack_continuous : Continuous tripleUnpack

theorem tripleUnpack_pack (x : Triple) : tripleUnpack (triplePack x) = x

theorem inner_triplePack (x : Triple) (t : E3) :
    ⟪triplePack x,t⟫ = t 0*x.1+t 1*x.2.1+t 2*x.2.2

theorem triple_prod_char {Q R T : Measure ℝ}
    [IsProbabilityMeasure Q] [IsProbabilityMeasure R] [IsProbabilityMeasure T] (t : E3) :
    charFun ((Q.prod (R.prod T)).map triplePack) t =
      charFun Q (t 0)*charFun R (t 1)*charFun T (t 2)

theorem rowSum_aemeasurable (s : IIDSample P ν) {f : ℝ → ℝ} (hf : Measurable f)
    (u : ℕ → ℝ) (n : ℕ) : AEMeasurable (rowSum s f u n) P

theorem rowSum_char (s : IIDSample P ν) {f : ℝ → ℝ} (hf : Measurable f)
    (u : ℕ → ℝ) (n : ℕ) (t : ℝ) :
    charFun (P.map (rowSum s f u n)) t = (∫ x,phase ((t*u n)*f x) ∂ν)^n

theorem rowSum_joint_char (s : IIDSample P ν) {f g h : ℝ → ℝ}
    (hf : Measurable f) (hg : Measurable g) (hh : Measurable h)
    (u v w : ℕ → ℝ) (n : ℕ) (t : E3) :
    charFun (P.map (fun ω ↦ triplePack
      (rowSum s f u n ω,rowSum s g v n ω,rowSum s h w n ω))) t =
      (∫ x,phase ((t 0*u n)*f x+(t 1*v n)*g x+(t 2*w n)*h x) ∂ν)^n

theorem joint_rowSum_of_cross (s : IIDSample P ν) {f g h : ℝ → ℝ}
    (hf : Measurable f) (hg : Measurable g) (hh : Measurable h)
    (hfi : Integrable f ν) (hgi : Integrable g ν) (hhi : Integrable h ν)
    (hfg : Integrable (fun x ↦ |f x| * |g x|) ν)
    (hfh : Integrable (fun x ↦ |f x| * |h x|) ν)
    (hgh : Integrable (fun x ↦ |g x| * |h x|) ν)
    (u v w : ℕ → ℝ)
    (huv : Tendsto (fun (n : ℕ) ↦ (n:ℝ)* (|u n| * |v n|)) atTop (𝓝 0))
    (huw : Tendsto (fun (n : ℕ) ↦ (n:ℝ)* (|u n| * |w n|)) atTop (𝓝 0))
    (hvw : Tendsto (fun (n : ℕ) ↦ (n:ℝ)* (|v n| * |w n|)) atTop (𝓝 0))
    {Q R T : Measure ℝ} [IsProbabilityMeasure Q] [IsProbabilityMeasure R] [IsProbabilityMeasure T]
    (hF : TendstoInDistribution (rowSum s f u) atTop id (fun _ ↦ P) Q)
    (hG : TendstoInDistribution (rowSum s g v) atTop id (fun _ ↦ P) R)
    (hH : TendstoInDistribution (rowSum s h w) atTop id (fun _ ↦ P) T) :
    TendstoInDistribution (fun n ω ↦
      (rowSum s f u n ω,rowSum s g v n ω,rowSum s h w n ω))
      atTop id (fun _ ↦ P) (Q.prod (R.prod T))
```

### TriangCDF.lean (9 statements)

```lean
theorem countSet_moments (s : IIDSample P ν) {A : Set ℝ} (hA : MeasurableSet A) (n : ℕ) :
    MemLp (countSet s A n) 2 P ∧
    (∫ ω,countSet s A n ω ∂P) = (n:ℝ)*ν.real A ∧
    Var[countSet s A n;P] ≤ (n:ℝ)*ν.real A

theorem countSet_tail (s : IIDSample P ν) {A : Set ℝ} (hA : MeasurableSet A)
    (n : ℕ) {t : ℝ} (ht : 0 < t) :
    P {ω | t ≤ |countSet s A n ω-(n:ℝ)*ν.real A|} ≤
      ENNReal.ofReal ((n:ℝ)*ν.real A/t^2)

theorem ecdf_mono (s : IIDSample P ν) (n : ℕ) (ω : Ω) : Monotone (ecdf s n ω)

theorem ecdf_tail (s : IIDSample P ν) {n : ℕ} (hn : 0 < n) (x : ℝ) {t : ℝ}
    (ht : 0 < t) :
    P {ω | t ≤ (Real.sqrt (n:ℝ))*|ecdf s n ω x-ν.real (Iic x)|} ≤
      ENNReal.ofReal (1/t^2)

theorem relative_ecdf (s : IIDSample P ν) {n : ℕ} (hn : 0<n)
    (c L ε D : ℝ) (hL : 0 ≤ L) (hε : 0<ε) (hD : 0<D)
    (hF : ∀ x y : ℝ, x ≤ y → ν.real (Iic y)-ν.real (Iic x) ≤ L*(y-x)) :
    P {ω | ¬ ∀ x : ℝ, |ecdf s n ω x-ν.real (Iic x)| ≤
      (2*ε+L)*D/Real.sqrt (n:ℝ)+ε*|x-c|} ≤
      2 * ENNReal.ofReal ((∑' j : ℕ, 1/((j:ℝ)+1)^2)/(ε*D)^2)

theorem ecdf_diff_interval (s : IIDSample P ν) (n : ℕ) (ω : Ω)
    {x y : ℝ} (hxy : x ≤ y) :
    ecdf s n ω y-ecdf s n ω x = (n:ℝ)⁻¹*countSet s (Ioc x y) n ω

theorem cdf_diff_interval {x y : ℝ} (hxy : x ≤ y) :
    ν.real (Iic y)-ν.real (Iic x)=ν.real (Ioc x y)

theorem ecdf_increment_tail (s : IIDSample P ν) {n : ℕ} (hn : 0<n)
    (c x : ℝ) {t : ℝ} (ht : 0<t) :
    P {ω | t ≤ Real.sqrt (n:ℝ)*|ecdfIncrement s n ω c x|} ≤
      ENNReal.ofReal (ν.real (Ioc (min c x) (max c x))/t^2)

theorem local_ecdf_increment (s : IIDSample P ν) (c L K : ℝ) (hL : 0 ≤ L) (hK : 0<K)
    (hF : ∀ x y : ℝ, x ≤ y → ν.real (Iic y)-ν.real (Iic x) ≤ L*(y-x))
    {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun (n : ℕ) ↦ P {ω | ¬ ∀ x : ℝ, |x-c| ≤ K/Real.sqrt (n:ℝ) →
      Real.sqrt (n:ℝ)*|ecdfIncrement s n ω c x| ≤ ε}) atTop (𝓝 0)
```

### TriangLimit.lean (52 statements)

```lean
theorem zero_left_edge {w t : ℝ} (ht : 0 < t) (hw : t < w) :
    Edge.EdgeLaw (law (0,w,t)) (1/(w*t)) 2

theorem zero_left_density {w t : ℝ} (ht : 0 < t) (hw : t < w) :
    Edge.EdgeDensity (law (0,w,t)) (1/(w*t)) 2 (density (0,w,t))

theorem density_translate (a b c x : ℝ) :
    density (0,b-a,c-a) (x-a) = density (a,b,c) x

theorem density_reflect (a b c x : ℝ) :
    density (0,b-a,b-c) (b-x) = density (a,b,c) x

private theorem map_law_of_preserving {p q : Param} {f : ℝ → ℝ}
    (hf : MeasurePreserving f volume volume) (he : ∀ x, density q (f x) = density p x) :
    (law p).map f = law q

theorem law_translate (a b c : ℝ) :
    (law (a,b,c)).map (fun x ↦ x-a) = law (0,b-a,c-a)

theorem law_reflect (a b c : ℝ) :
    (law (a,b,c)).map (fun x ↦ b-x) = law (0,b-a,b-c)

theorem left_critical_score {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (v : ℝ) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Edge.score (law (0,b-a,c-a)) 2
      (Real.sqrt ((n:ℝ)*Real.log n)) n (fun i ↦ s.obs i ω-a) v)
      atTop id (fun _ ↦ P)
      (gaussianReal (-(1/((b-a)*(c-a)))*v) (1/((b-a)*(c-a))).toNNReal)

theorem right_critical_score {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (v : ℝ) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ Edge.score (law (0,b-a,b-c)) 2
      (Real.sqrt ((n:ℝ)*Real.log n)) n (fun i ↦ b-s.obs i ω) v)
      atTop id (fun _ ↦ P)
      (gaussianReal (-(1/((b-a)*(b-c)))*v) (1/((b-a)*(b-c))).toNNReal)

theorem left_square_lln {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹^2)/(Real.sqrt ((n:ℝ)*Real.log n))^2)
      atTop (fun _ ↦ 1/((b-a)*(c-a)))

theorem right_square_lln {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦
      (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹^2)/(Real.sqrt ((n:ℝ)*Real.log n))^2)
      atTop (fun _ ↦ 1/((b-a)*(b-c)))

theorem left_inverse_integrable {a b c : ℝ} (ha : a<c) (hb : c<b) :
    Integrable (fun x ↦ (x-a)⁻¹) (law (a,b,c))

theorem right_inverse_integrable {a b c : ℝ} (ha : a<c) (hb : c<b) :
    Integrable (fun x ↦ (b-x)⁻¹) (law (a,b,c))

theorem inverse_cross_integrable {a b c : ℝ} (ha : a<c) (hb : c<b) :
    Integrable (fun x ↦ (x-a)⁻¹*(b-x)⁻¹) (law (a,b,c))

theorem modeScore_measurable (p : Param) : Measurable (modeScore p)

private theorem mode_integral {a b c : ℝ} (ha : a<c) (hb : c<b) (u v : ℝ) :
    (∫ x, (if x ≤ c then u else v) ∂law (a,b,c)) =
      ((c-a)/(b-a))*u+((b-c)/(b-a))*v

theorem mode_score_moments {a b c : ℝ} (ha : a<c) (hb : c<b) :
    let ν := law (a,b,c)
    MemLp (modeScore (a,b,c)) 2 ν ∧
    (∫ x, modeScore (a,b,c) x ∂ν) = 0 ∧
    Var[modeScore (a,b,c); ν] = 1/((c-a)*(b-c))

theorem mode_score_limit {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) :
    TendstoInDistribution (normalizedScore s (modeScore (a,b,c)))
      atTop id (fun _ ↦ P) (gaussianReal 0 (1/((c-a)*(b-c))).toNNReal)

theorem interior_density_positive {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    {x : ℝ} (hx : p.1 < x) (hy : x < p.2.1) : 0 < density p x

theorem reciprocal_integrable {p : Param} (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1) :
    Integrable (fun x ↦ (density p x)⁻¹) (law p)

theorem width_bound {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {p q : Param}
    (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (hx : ∀ i, x i ∈ Ioo p.1 p.2.1) (hq : q ∈ domain)
    (hmax : likelihood x p ≤ likelihood x q) :
    q.2.1-q.1 ≤ 2*((n:ℝ)⁻¹*∑ i, (density p (x i))⁻¹)

private theorem band_eventually_hit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {A : Set ℝ} (hA : MeasurableSet A) (hpos : 0 < ν.real A) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ i : Fin n, s.obs i ω ∈ A

theorem global_compact_containment {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    ∃ K : Set Param, IsCompact K ∧ K ⊆ domain ∧
      ∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ K

private theorem right_mode_derivative {a b c x : ℝ} (ha : a<c) (hb : c<b)
    (hx : a<x) (hy : x<b) :
    HasDerivWithinAt (fun t ↦ Real.log (density (a,b,t) x))
      (if x ≤ c then -1/(c-a) else 1/(b-c)) (Ici c) c

theorem right_mode_score_nonpos {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b)
    (hm : ∀ t ∈ Ioo a b, likelihood x (a,b,t) ≤ likelihood x (a,b,c)) :
    (∑ i, (if x i ≤ c then -1/(c-a) else 1/(b-c) : ℝ)) ≤ 0

theorem left_mode_score_nonneg {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b)
    (hm : ∀ t ∈ Ioo a b, likelihood x (a,b,t) ≤ likelihood x (a,b,c)) :
    0 ≤ ∑ i, (if x i < c then -1/(c-a) else 1/(b-c) : ℝ)

theorem finite_mode_bound {n : ℕ} (hn : 0 < n) {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b) (hinj : Function.Injective x)
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    |(∑ i, (if x i ≤ c then (1:ℝ) else 0))/(n:ℝ)-(c-a)/(b-a)| ≤ 1/(n:ℝ)

theorem sample_no_ties (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) : ∀ᵐ ω ∂P, Function.Injective (fun i ↦ s.obs i ω)

theorem collision_left_density {a b x : ℝ} (hab : a<b) (hx : a ≤ x) (hy : x ≤ b) :
    density (a,b,a) x = 2/((b-a)^2)*(b-x)

theorem collision_left_probability {a b : ℝ} (hab : a<b) :
    IsProbabilityMeasure (law (a,b,a))

theorem law_probability_domain {p : Param} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p)

theorem density_integrable_mass {q : Param} (hq : q ∈ domain) :
    Integrable (density q) volume ∧ (∫ x, density q x) = 1

theorem ratio_integrable_mean_le {p q : Param} (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (hq : q ∈ domain) :
    Integrable (fun x ↦ density q x / density p x) (law p) ∧
      (∫ x, density q x / density p x ∂law p) ≤ 1

theorem density_agreement_of_nonseparation {p q : Param}
    (ha : p.1<p.2.2) (hb : p.2.2<p.2.1) (hq : q ∈ domain)
    (hbad : 1 ≤ ∫ x, Real.sqrt (density q x/density p x) ∂law p) :
    density q =ᵐ[law p] density p

theorem domain_density_positive {q : Param} (hq : q ∈ domain) {x : ℝ}
    (hx : q.1<x) (hy : x<q.2.1) : 0 < density q x

theorem density_agreement_volume {p q : Param} (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (hq : q ∈ domain) (he : density q =ᵐ[law p] density p) :
    density q =ᵐ[volume] density p

private theorem ae_exists_Ioo {f g : ℝ → ℝ} (he : f =ᵐ[volume] g)
    {l u : ℝ} (h : l<u) : ∃ x ∈ Ioo l u, f x=g x

theorem density_identifiable {p q : Param} (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (hq : q ∈ domain) (he : density q =ᵐ[law p] density p) : q=p

theorem sqrt_ratio_strict {p q : Param} (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (hq : q ∈ domain) (hne : q ≠ p) :
    (∫ x, Real.sqrt (density q x/density p x) ∂law p) < 1

theorem upperDensity_measurable (z : Param) (e : ℝ) : Measurable (upperDensity z e)

theorem upperDensity_bounds {z : Param} {e : ℝ} (hw : 4*e ≤ z.2.1-z.1)
    (he : 0 < e) (x : ℝ) : 0 ≤ upperDensity z e x ∧ upperDensity z e x ≤ 4/(z.2.1-z.1)

theorem density_le_upper {z q : Param} (hq : q ∈ domain) {e : ℝ}
    (hw : 4*e ≤ z.2.1-z.1) (he : 0 < e) (hnear : dist q z < e) (x : ℝ) :
    density q x ≤ upperDensity z e x

theorem upperDensity_tendsto {z : Param} (hz : z ∈ domain) {x : ℝ}
    (ha : x ≠ z.1) (hb : x ≠ z.2.1) (hc : x ≠ z.2.2) :
    Tendsto (fun e ↦ upperDensity z e x) (𝓝 0) (𝓝 (density z x))

theorem compact_sqrt_separation (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (K : Set Param) (_hK : IsCompact K) (hdom : K ⊆ domain)
    {z : Param} (hz : z ∈ K) (hne : z ≠ p) :
    ∃ (U : Set Param) (g : ℝ → ℝ), IsOpen U ∧ z ∈ U ∧
      Measurable g ∧ Integrable g (law p) ∧
      (∀ᵐ x ∂law p, ∀ q ∈ K ∩ U, Real.sqrt (density q x / density p x) ≤ g x) ∧
      (∫ x, g x ∂law p) < 1

theorem sqrt_ratio_competitive {n : ℕ} {x : Fin n → ℝ} {p q : Param}
    (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (hx : ∀ i, x i ∈ Ioo p.1 p.2.1) (hq : q ∈ domain)
    (hmax : likelihood x p ≤ likelihood x q) :
    (n:ℝ) ≤ ∑ i, Real.sqrt (density q (x i)/density p (x i))

theorem global_consistency (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) : Consistent P m.estimate p

theorem mode_count_of_consistency (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) (hm : GlobalFits s m)
    (hc : Consistent P m.estimate p) :
    Tendsto (fun (n : ℕ) ↦ P {ω | ¬ (|(n:ℝ)⁻¹ *
      (∑ i ∈ Finset.range n, (if s.obs i ω ≤ (m.estimate n ω).2.2 then 1 else 0 : ℝ)) -
      ((m.estimate n ω).2.2-(m.estimate n ω).1)/
      ((m.estimate n ω).2.1-(m.estimate n ω).1)| ≤ (n:ℝ)⁻¹)}) atTop (𝓝 0)

theorem global_mode_count (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) (hm : GlobalFits s m) :
    Tendsto (fun (n : ℕ) ↦ P {ω | ¬ (|(n:ℝ)⁻¹ *
      (∑ i ∈ Finset.range n, (if s.obs i ω ≤ (m.estimate n ω).2.2 then 1 else 0 : ℝ)) -
      ((m.estimate n ω).2.2-(m.estimate n ω).1)/
      ((m.estimate n ω).2.1-(m.estimate n ω).1)| ≤ (n:ℝ)⁻¹)}) atTop (𝓝 0) :=
  mode_count_of_consistency ha hb s m hm (global_consistency ha hb s m hm)

/-- Deterministic localization bridge: the mode error is bounded by
twice the total endpoint error plus twice the truth width times the
empirical CDF and count errors. No rate for the latter is presumed. -/
theorem mode_error_bound {a b c A B C F ε η : ℝ}
    (ha : a<c) (hb : c<b) (hA : A<B) (hAC : A≤C) (hCB : C≤B)
    (hnear1 : (a+c)/2 ≤ C) (hnear2 : C ≤ (b+c)/2)
    (hCDF : |F-(law (a,b,c)).real (Iic C)| ≤ ε)
    (hcount : |F-(C-A)/(B-A)| ≤ η) :
    |C-c| ≤ 2*(|A-a|+|B-b|)+2*(b-a)*(ε+η)

theorem mode_error_bound {a b c A B C F ε η : ℝ}
    (ha : a<c) (hb : c<b) (hA : A<B) (hAC : A≤C) (hCB : C≤B)
    (hnear1 : (a+c)/2 ≤ C) (hnear2 : C ≤ (b+c)/2)
    (hCDF : |F-(law (a,b,c)).real (Iic C)| ≤ ε)
    (hcount : |F-(C-A)/(B-A)| ≤ η) :
    |C-c| ≤ 2*(|A-a|+|B-b|)+2*(b-a)*(ε+η)

private theorem scale_normal_inverse {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {X : ℕ → Ω → ℝ} {d : ℝ} (hd : 0 < d)
    (h : TendstoInDistribution X atTop id (fun _ ↦ P) (gaussianReal 0 (1/d).toNNReal))
    (z : ℝ) (hz : z^2 = d^2) :
    TendstoInDistribution (fun n ω ↦ z*X n ω) atTop id (fun _ ↦ P)
      (gaussianReal 0 d.toNNReal)

private theorem rate_cross_scales :
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*((rate n)⁻¹ * (rate n)⁻¹)) atTop (𝓝 0) ∧
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*((rate n)⁻¹ * (Real.sqrt (n:ℝ))⁻¹)) atTop (𝓝 0)

theorem joint_score_limit (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) :
    TendstoInDistribution (oracleVector s) atTop id (fun _ ↦ P) (limitLaw p)
```

### TriangFit.lean (41 statements)

```lean
theorem leftRem_measurable (q : Param) : Measurable (leftRem q)

theorem rightRem_measurable (q : Param) : Measurable (rightRem q)

theorem leftRem_max (q : Param) (x : ℝ) :
    leftRem q x = (q.2.1-q.1)⁻¹+(max x q.2.2-q.1)⁻¹

theorem rightRem_min (q : Param) (x : ℝ) :
    rightRem q x = (q.2.1-q.1)⁻¹+(q.2.1-min x q.2.2)⁻¹

private theorem endpoint_log_derivative {a b c x : ℝ}
    (ha : a<c) (hb : c<b) (hx : a<x) (hy : x<b) :
    HasDerivAt (fun t ↦ Real.log (density (t,b,c) x))
      (leftRem (a,b,c) x-(x-a)⁻¹) a

theorem left_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b)
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    (∑ i,leftRem (a,b,c) (x i)) = ∑ i,(x i-a)⁻¹

theorem density_neg (a b c x : ℝ) : density (-b,-a,-c) (-x) = density (a,b,c) x

theorem right_score_zero {n : ℕ} {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x : Fin n → ℝ) (hx : ∀ i, a < x i ∧ x i < b)
    (hm : IsMaxOn (likelihood x) domain (a,b,c)) :
    (∑ i,rightRem (a,b,c) (x i)) = ∑ i,(b-x i)⁻¹

theorem leftRem_bounded {a b c : ℝ} (ha : a<c) (hb : c<b) (x : ℝ) :
    0 ≤ leftRem (a,b,c) x ∧ leftRem (a,b,c) x ≤ (b-a)⁻¹+(c-a)⁻¹

theorem rightRem_bounded {a b c : ℝ} (ha : a<c) (hb : c<b) (x : ℝ) :
    0 ≤ rightRem (a,b,c) x ∧ rightRem (a,b,c) x ≤ (b-a)⁻¹+(b-c)⁻¹

theorem leftRem_memLp {a b c : ℝ} (ha : a<c) (hb : c<b) :
    MemLp (leftRem (a,b,c)) 2 (law (a,b,c))

theorem rightRem_memLp {a b c : ℝ} (ha : a<c) (hb : c<b) :
    MemLp (rightRem (a,b,c)) 2 (law (a,b,c))

theorem left_branch_inverse_mean {a b c : ℝ} (ha : a<c) (hb : c<b) :
    (∫ x in Iic c,(x-a)⁻¹ ∂law (a,b,c))=2/(b-a)

theorem right_branch_inverse_mean {a b c : ℝ} (ha : a<c) (hb : c<b) :
    (∫ x in Ioi c,(b-x)⁻¹ ∂law (a,b,c))=2/(b-a)

theorem leftRem_mean {a b c : ℝ} (ha : a<c) (hb : c<b) :
    (∫ x,leftRem (a,b,c) x ∂law (a,b,c)) =
      ∫ x,x⁻¹ ∂law (0,b-a,c-a)

theorem rightRem_mean {a b c : ℝ} (ha : a<c) (hb : c<b) :
    (∫ x,rightRem (a,b,c) x ∂law (a,b,c)) =
      ∫ x,x⁻¹ ∂law (0,b-a,b-c)

private theorem inv_lipschitz {u v δ : ℝ} (hδ : 0<δ) (hu : δ≤u) (hv : δ≤v) :
    |u⁻¹-v⁻¹|≤|u-v|/δ^2

theorem leftRem_lipschitz {p q : Param} {δ : ℝ} (hδ : 0<δ)
    (hp : δ≤p.2.2-p.1 ∧ δ≤p.2.1-p.2.2)
    (hq : δ≤q.2.2-q.1 ∧ δ≤q.2.1-q.2.2) (x : ℝ) :
    |leftRem q x-leftRem p x| ≤ 2*totalError q p/δ^2

theorem rightRem_lipschitz {p q : Param} {δ : ℝ} (hδ : 0<δ)
    (hp : δ≤p.2.2-p.1 ∧ δ≤p.2.1-p.2.2)
    (hq : δ≤q.2.2-q.1 ∧ δ≤q.2.1-q.2.2) (x : ℝ) :
    |rightRem q x-rightRem p x| ≤ 2*totalError q p/δ^2

theorem fixed_curvature_cutoff {ν : Measure ℝ} [IsProbabilityMeasure ν] {k : ℝ}
    (h : Edge.EdgeLaw ν k 2) {f : ℝ → ℝ} (hf : Edge.EdgeDensity ν k 2 f)
    (s : IIDSample P ν) (B : ℝ) (hB : 0<B) :
    ∃ δ > 0, Tendsto (fun n ↦ P {ω | ∑ i ∈ Finset.range n,
      (tailInverse δ (s.obs i ω))^2 < 4*B*(n:ℝ)}) atTop (𝓝 0)

theorem fixed_curvature_point {d : ℕ → ℝ} {n : ℕ} {δ B u v : ℝ}
    (hδ : 0<δ) (hd : ∀ i ∈ Finset.range n,0<d i)
    (hB : 4*B*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δ (d i))^2)
    (hu : 0≤u ∧ u≤δ) (hv : 0≤v ∧ v≤δ) :
    B*(n:ℝ) ≤ ∑ i ∈ Finset.range n,((d i+u)*(d i+v))⁻¹

theorem inverse_change {d : ℕ → ℝ} {n : ℕ} {z : ℝ}
    (hd : ∀ i ∈ Finset.range n,0<d i) (hz : ∀ i ∈ Finset.range n,0<d i+z) :
    (∑ i ∈ Finset.range n,(d i+z)⁻¹)-(∑ i ∈ Finset.range n,(d i)⁻¹) =
      -z*∑ i ∈ Finset.range n,(d i*(d i+z))⁻¹

theorem two_scale_inverse_change {d : ℕ → ℝ} {n : ℕ} {z δ B H k : ℝ}
    (hd : ∀ i ∈ Finset.range n,0<d i) (hz : ∀ i ∈ Finset.range n,0<d i+z)
    (hδ : 0<δ) (hB : 0≤B) (hH : 0≤H) (hk : 0<k)
    (hnear : |z|≤δ) (hclear : ∀ i ∈ Finset.range n,k≤d i)
    (hfixed : 4*B*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δ (d i))^2)
    (hcrit : 2*(B*(n:ℝ)+H) ≤ ∑ i ∈ Finset.range n,(d i)⁻¹^2) :
    B*(n:ℝ)*|z|+H*min |z| k ≤
      |(∑ i ∈ Finset.range n,(d i+z)⁻¹)-(∑ i ∈ Finset.range n,(d i)⁻¹)|

theorem truth_cdf_lipschitz {a b c : ℝ} (ha : a<c) (hb : c<b)
    (x y : ℝ) (hxy : x≤y) :
    (law (a,b,c)).real (Iic y)-(law (a,b,c)).real (Iic x) ≤ 2/(b-a)*(y-x)

theorem remainder_sum_negligible {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) {f : ℝ → ℝ} (hf : Measurable f) (hLp : MemLp f 2 ν) :
    TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n,f (s.obs i ω))-(n:ℝ)*(∫ x,f x ∂ν))/rate n)
      atTop (fun _ ↦ 0)

theorem fit_equations_ae (ha : p.1<p.2.2) (hb : p.2.2<p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param) (hm : GlobalFits s m)
    {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, let q := m.estimate n ω
      q.1<q.2.2 ∧ q.2.2<q.2.1 →
      (∀ i ∈ Finset.range n, p.1<s.obs i ω ∧ s.obs i ω<p.2.1 ∧
          q.1<s.obs i ω ∧ s.obs i ω<q.2.1) ∧
      (∑ i ∈ Finset.range n,leftRem q (s.obs i ω)) =
        (∑ i ∈ Finset.range n,(s.obs i ω-q.1)⁻¹) ∧
      (∑ i ∈ Finset.range n,rightRem q (s.obs i ω)) =
        (∑ i ∈ Finset.range n,(q.2.1-s.obs i ω)⁻¹) ∧
      |ecdf s n ω q.2.2-(q.2.2-q.1)/(q.2.1-q.1)|≤(n:ℝ)⁻¹

theorem rem_sum_difference {p q : Param} {δ : ℝ} (hδ : 0<δ)
    (hp : δ≤p.2.2-p.1 ∧ δ≤p.2.1-p.2.2)
    (hq : δ≤q.2.2-q.1 ∧ δ≤q.2.1-q.2.2) (n : ℕ) (x : ℕ → ℝ) :
    |(∑ i ∈ Finset.range n,leftRem q (x i))-(∑ i ∈ Finset.range n,leftRem p (x i))|
      ≤ (n:ℝ)*(2*totalError q p/δ^2) ∧
    |(∑ i ∈ Finset.range n,rightRem q (x i))-(∑ i ∈ Finset.range n,rightRem p (x i))|
      ≤ (n:ℝ)*(2*totalError q p/δ^2)

theorem localization_point {a b c A B C : ℝ} {n : ℕ}
    (ha : a<c) (hb : c<b) (hA : A<C) (hB : C<B)
    (x : ℕ → ℝ) (F : ℝ)
    (hx : ∀ i ∈ Finset.range n,a<x i ∧ x i<b ∧ A<x i ∧ x i<B)
    {δ δa δb K U V J H r N : ℝ}
    (hδ : 0<δ) (hδa : 0<δa) (hδb : 0<δb)
    (hgap : δ≤c-a ∧ δ≤b-c ∧ δ≤C-A ∧ δ≤B-C)
    (hnear : |A-a|≤δa ∧ |B-b|≤δb ∧ (a+c)/2≤C ∧ C≤(b+c)/2)
    (hr : 0<r) (hN : 0<N) (hNr : N≤r)
    (hN2 : N^2=(n:ℝ)) (hK : 0<K) (hU : 0≤U) (hV : 0≤V)
    (hJ : 0<J) (hH : 0<H)
    (habsorb : 20/δ^2≤J)
    (hlarge : 2*V+8*U/δ^2 < H*K/r^2)
    (hCDF : |F-(law (a,b,c)).real (Iic C)|≤ U/(4*(b-a)*N)+|C-c|/(4*(b-a)))
    (hcount : |F-(C-A)/(B-A)|≤ U/(4*(b-a)*N))
    (hleft : (∑ i ∈ Finset.range n,leftRem (A,B,C) (x i)) =
      ∑ i ∈ Finset.range n,(x i-A)⁻¹)
    (hright : (∑ i ∈ Finset.range n,rightRem (A,B,C) (x i)) =
      ∑ i ∈ Finset.range n,(B-x i)⁻¹)
    (hscoreA : |(∑ i ∈ Finset.range n,leftRem (a,b,c) (x i))-
      (∑ i ∈ Finset.range n,(x i-a)⁻¹)|≤V*r)
    (hscoreB : |(∑ i ∈ Finset.range n,rightRem (a,b,c) (x i))-
      (∑ i ∈ Finset.range n,(b-x i)⁻¹)|≤V*r)
    (hclearA : ∀ i ∈ Finset.range n,K/r≤x i-a)
    (hclearB : ∀ i ∈ Finset.range n,K/r≤b-x i)
    (hfixedA : 4*J*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δa (x i-a))^2)
    (hfixedB : 4*J*(n:ℝ) ≤ ∑ i ∈ Finset.range n,(tailInverse δb (b-x i))^2)
    (hcritA : 2*(J*(n:ℝ)+H) ≤ ∑ i ∈ Finset.range n,(x i-a)⁻¹^2)
    (hcritB : 2*(J*(n:ℝ)+H) ≤ ∑ i ∈ Finset.range n,(b-x i)⁻¹^2) :
    r*|A-a|≤K ∧ r*|B-b|≤K ∧ N*|C-c|≤8*K+2*U

private theorem vanishing_union {A B : ℕ → Set Ω}
    (ha : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0))
    (hb : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (A n ∪ B n)) atTop (𝓝 0) :=
  tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (by simpa only [zero_add] using ha.add hb) (fun _ ↦ bot_le) (fun n ↦ measure_union_le _ _)

private theorem vanishing_measure_of_real {A : ℕ → Set Ω}
    (ha : Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (A n)) atTop (𝓝 0)

private theorem vanishing_measure_of_real {A : ℕ → Set Ω}
    (ha : Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (A n)) atTop (𝓝 0)

private theorem relative_ecdf_radius {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (s : IIDSample P ν) (c L ε : ℝ) (hL : 0≤L) (hε : 0<ε)
    (hF : ∀ x y : ℝ, x≤y → ν.real (Iic y)-ν.real (Iic x)≤L*(y-x))
    {η : ℝ≥0∞} (hη : 0<η) :
    ∃ D>0, ∀ n>0, P {ω | ¬ ∀ x : ℝ, |ecdf s n ω x-ν.real (Iic x)|≤
      (2*ε+L)*D/Real.sqrt (n:ℝ)+ε*|x-c|}<η

private theorem normalized_truth_scores {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) :
    (TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n,leftRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(s.obs i ω-a)⁻¹))/rate n +
      Edge.score (law (0,b-a,c-a)) 2 (rate n) n (fun i ↦ s.obs i ω-a) 0)
      atTop (fun _ ↦ 0)) ∧
    (TendstoInMeasure P (fun n ω ↦
      ((∑ i ∈ Finset.range n,rightRem (a,b,c) (s.obs i ω))-
        (∑ i ∈ Finset.range n,(b-s.obs i ω)⁻¹))/rate n +
      Edge.score (law (0,b-a,b-c)) 2 (rate n) n (fun i ↦ b-s.obs i ω) 0)
      atTop (fun _ ↦ 0))

theorem localization (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (hc : Consistent P m.estimate p) :
    BoundedInProbability P (scaledError m p)

theorem mode_cdf_taylor {a b c x : ℝ} (ha : a<c) (hb : c<b)
    (hx : a≤x) (hy : x≤b) :
    |(law (a,b,c)).real (Iic x)-(law (a,b,c)).real (Iic c)-2/(b-a)*(x-c)| ≤
      max (1/((b-a)*(c-a))) (1/((b-a)*(b-c)))*(x-c)^2

theorem mode_oracle_identity {a b c : ℝ} (ha : a<c) (hb : c<b)
    (s : IIDSample P (law (a,b,c))) {n : ℕ} (hn : 0<n) (ω : Ω) :
    ((c-a)*(b-c))*normalizedScore s (modeScore (a,b,c)) n ω =
      -(b-a)*Real.sqrt (n:ℝ)*(ecdf s n ω c-(law (a,b,c)).real (Iic c))

theorem mode_linearization_point {a b c A B C F Fc inc : ℝ}
    (ha : a<c) (hb : c<b) (hA : A<C) (hB : C<B)
    (hx : a≤C) (hy : C≤b) (N : ℝ) (hN : 0≤N)
    (hinc : inc=F-(law (a,b,c)).real (Iic C)-(Fc-(law (a,b,c)).real (Iic c))) :
    |N*(C-c)+(b-a)*N*(Fc-(law (a,b,c)).real (Iic c))| ≤
      (b-a)*N*|F-(C-A)/(B-A)| + N*(|A-a|+|B-b|)+
      (b-a)*N*|inc|+
      (b-a)*N*max (1/((b-a)*(c-a))) (1/((b-a)*(b-c)))*(C-c)^2

theorem secant_square_bound {d : ℕ → ℝ} {n : ℕ} {r z η : ℝ}
    (hr : 0<r) (hη : 0≤η) (hη2 : η≤1/2)
    (hd : ∀ i ∈ Finset.range n,0<d i)
    (hz : ∀ i ∈ Finset.range n,|z|≤η*d i) :
    |(∑ i ∈ Finset.range n,(d i*(d i+z))⁻¹)/r^2-
      (∑ i ∈ Finset.range n,(d i)⁻¹^2)/r^2| ≤
      2*η*((∑ i ∈ Finset.range n,(d i)⁻¹^2)/r^2)

theorem inverse_linearization_point {d : ℕ → ℝ} {n : ℕ} {r z k S R0 R1 : ℝ}
    (hr : 0<r) (hk : 0<k) (hd : ∀ i ∈ Finset.range n,0<d i)
    (hz : ∀ i ∈ Finset.range n,0<d i+z)
    (hfit : R1=∑ i ∈ Finset.range n,(d i+z)⁻¹) :
    |r*z-S/k| ≤ (|r*z| *
      |(∑ i ∈ Finset.range n,(d i*(d i+z))⁻¹)/r^2-k|+
      |(R0-∑ i ∈ Finset.range n,(d i)⁻¹)/r+S|+|R1-R0|/r)/k

theorem linearization (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (hc : Consistent P m.estimate p)
    (ht : BoundedInProbability P (scaledError m p)) :
    TendstoInMeasure P (fun n ω ↦ scaledError m p n ω-oracleVector s n ω)
      atTop (fun _ ↦ 0)

theorem joint_limit (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) (hc : Consistent P m.estimate p)
    (ht : BoundedInProbability P (scaledError m p)) :
    TendstoInDistribution (scaledError m p) atTop id (fun _ ↦ P) (limitLaw p)

theorem global_limit (ha : p.1 < p.2.2) (hb : p.2.2 < p.2.1)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFits s m) :
    TendstoInDistribution (scaledError m p) atTop id (fun _ ↦ P) (limitLaw p)
```
