# Lattice atoms milestone in Lean (TASK-655)

2026-12-02 · branch codex/asymp-atoms

## Disposition

All three requested mathematical targets have proofs without unfinished
lemmas in the new modules. No postulated moment or remainder identities
are used. The only source changes are the three new Lean modules and
this report; the umbrella import change is temporary for integration.

- **Exact atom:** probability-law-valued mass likelihood, maximized
  uniquely by the Dirac law for positive sample size. All observation
  indices equal the atom almost surely. LR is computed as twice the
  logarithm of a ratio of strictly positive likelihoods at the atom.
  The set of accessible laws is an input containing the Dirac law; no
  topological closure identification for arbitrary families is asserted.
  The fixed-size closed binomial family is instantiated explicitly.
- **Rare counts:** the exact law of the IID total is Bin(n*m,p), proved
  by characteristic functions and convolution. The actual sample mass
  likelihood has its unique maximum at the count divided by n*m
  (the reduced-likelihood theorem from UnivariateML is reused, with
  its identity to the actual product proved including endpoint cases).
  The nonnegative intensity h includes zero. Initial invalid rows are
  clamped by min(1,h/N), with N=n*m; the clamp is inactive eventually
  and uniformly for h <= H once N >= H and N > 0.
  Total variation is expressed eventwise, i.e. for every subset of
  the natural counts, without a factor of two. The one-trial
  Bernoulli--Poisson comparison, convolution contraction, induction,
  and Poisson mean error bound are all proved. Thus the bound is
  N*p^2+|N*p-h| for any p, and H^2/N uniformly on [0,H] on valid rows.
  Count and real-valued scaled estimate converge weakly; the latter
  uses the continuous embedding of the natural counts into the reals.
- **Coverage:** the plug-in binomial Wald event excludes K=0 at every
  positive trial probability. The limsup bound (not an assertion of
  convergence at discrete ties) is 1-exp(-h), and the infimum of
  limsup coverages on each open right neighborhood of zero is zero.
  The result holds for every fixed Wald cutoff z, hence also the
  nominal normal cutoff. Clopper--Pearson is defined directly as
  inclusive equal-tailed exact test inversion, not via numerical
  beta quantiles. Each tail error is at most alpha/2, and the union
  bound proves coverage >= 1-alpha for all p in [0,1] and N,
  including zero trials and both probability endpoints.

## Open items

No unfinished target or named sorry. The parameter-free conditional
reconstruction of the full binomial experiment, beta-quantile formula
for the exact interval endpoints, and exact convergence of the Wald
coverage at ties are not claimed; these are not required by the
three stated targets. The count law, TV bound and limsup statements
do not rely on these additional results.

## Statements proved (copied from the source)

All declarations below are in namespace `Asymptotics.Lattice`.
Implicit section variables are as declared in their respective files.

### [Atom.lean](../../lean/Asymptotics/Lattice/Atom.lean)

```lean
theorem atom_sample (s : IIDSample P (Measure.dirac a)) :
    ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω = a
```

```lean
theorem atom_mass_one_iff (μ : ProbabilityMeasure A) :
    (μ : Measure A).real {a} = 1 ↔ (μ : Measure A) = Measure.dirac a
```

```lean
theorem atom_unique_max {n : ℕ} (hn : 0 < n) (C : Set (ProbabilityMeasure A))
    (d : ProbabilityMeasure A) (hd : (d : Measure A) = Measure.dirac a)
    (hC : d ∈ C) (μ : ProbabilityMeasure A) (_hμ : μ ∈ C) :
    IsMaxOn (massLikelihood (fun _ : Fin n ↦ a)) C μ ↔ μ = d
```

```lean
theorem atom_lr_zero {n : ℕ} (C : Set (ProbabilityMeasure A))
    (d : ProbabilityMeasure A) (hd : (d : Measure A) = Measure.dirac a) (hC : d ∈ C) :
    2 * Real.log (sSup (massLikelihood (fun _ : Fin n ↦ a) '' C) /
      massLikelihood (fun _ : Fin n ↦ a) d) = 0
```

```lean
theorem binomial_zero_atom (m : ℕ) :
    binomial m (0 : I) = Measure.dirac 0
```

```lean
theorem atom_exact_experiment (s : IIDSample P (Measure.dirac a)) {n : ℕ} (hn : 0 < n)
    (C : Set (ProbabilityMeasure A)) (d : ProbabilityMeasure A)
    (hd : (d : Measure A) = Measure.dirac a) (hC : d ∈ C) :
    ∀ᵐ ω ∂P,
      (∀ μ ∈ C, IsMaxOn (massLikelihood (fun i : Fin n ↦ s.obs i ω)) C μ ↔ μ = d) ∧
      2 * Real.log (sSup (massLikelihood (fun i : Fin n ↦ s.obs i ω) '' C) /
        massLikelihood (fun i : Fin n ↦ s.obs i ω) d) = 0
```

```lean
theorem binomial_atom_exact (m : ℕ) (s : IIDSample P (binomial m 0)) {n : ℕ}
    (hn : 0 < n) :
    ∀ᵐ ω ∂P,
      (∀ i : ℕ, s.obs i ω = 0) ∧
      (∀ μ ∈ closedBinomial m,
        IsMaxOn (massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closedBinomial m) μ ↔
          (μ : Measure ℕ) = Measure.dirac 0) ∧
      2 * Real.log (sSup (massLikelihood (fun i : Fin n ↦ s.obs i ω) '' closedBinomial m) /
        massLikelihood (fun i : Fin n ↦ s.obs i ω) ⟨binomial m 0, inferInstance⟩) = 0
```

### [RareCount.lean](../../lean/Asymptotics/Lattice/RareCount.lean)

```lean
theorem binomial_charFun (N : ℕ) (p : I) (t : ℝ) :
    charFun (Bin(ℝ, N, p)) t =
      ((p : ℝ) * Complex.exp ((t : ℂ) * Complex.I) + (1 - (p : ℝ))) ^ N
```

```lean
theorem binomial_conv (N M : ℕ) (p : I) :
    binomial N p ∗ binomial M p = binomial (N+M) p
```

```lean
theorem binomial_total_law {m : ℕ} {p : I} (s : IIDSample P (binomial m p)) (n : ℕ) :
    HasLaw (fun ω ↦ ∑ i ∈ Finset.range n, s.obs i ω) (binomial (n*m) p) P
```

```lean
theorem scaled_mle {N k : ℕ} (hN : 0 < N) (hk : k ≤ N) {p : ℝ} (hp : p ∈ Icc 0 1) :
    IsMaxOn (UnivariateML.Discrete.Binomial.likelihood k (N-k)) (Icc 0 1) p ↔
      (N : ℝ) * p = k
```

```lean
theorem rare_mean (m : ℕ) (hm : 0 < m) (h : ℝ≥0) :
    ∀ᶠ n : ℕ in atTop, ((n*m : ℕ) : ℝ) * (rareP (n*m) h : ℝ) = h
```

```lean
theorem rare_mass_limit (m : ℕ) (hm : 0 < m) (h : ℝ≥0) (k : ℕ) :
    Tendsto (fun n : ℕ ↦ (binomial (n*m) (rareP (n*m) h)).real {k}) atTop
      (𝓝 ((poissonMeasure h).real {k}))
```

```lean
theorem tv_triangle {μ ν ρ : Measure ℕ} {a b : ℝ}
    (h₁ : TVBound μ ν a) (h₂ : TVBound ν ρ b) : TVBound μ ρ (a+b)
```

```lean
theorem tv_conv_left {μ ν : Measure ℕ} [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    {b : ℝ} (h : TVBound μ ν b) (ρ : Measure ℕ) [IsProbabilityMeasure ρ] :
    TVBound (ρ ∗ μ) (ρ ∗ ν) b
```

```lean
theorem bernoulli_poisson_tv (p : I) :
    TVBound (binomial 1 p) (poissonMeasure (⟨p, p.2.1⟩ : ℝ≥0)) ((p : ℝ)^2)
```

```lean
theorem le_cam_binomial (N : ℕ) (p : I) :
    TVBound (binomial N p) (poissonMeasure (N • (⟨p, p.2.1⟩ : ℝ≥0))) ((N : ℝ)*(p : ℝ)^2)
```

```lean
theorem poisson_dirac_tv (r : ℝ≥0) :
    TVBound (Measure.dirac 0) (poissonMeasure r) (r : ℝ)
```

```lean
theorem poisson_mean_tv (r s : ℝ≥0) :
    TVBound (poissonMeasure r) (poissonMeasure s) |(r : ℝ) - s|
```

```lean
theorem binomial_poisson_tv (N : ℕ) (p : I) (h : ℝ≥0) :
    TVBound (binomial N p) (poissonMeasure h)
      ((N : ℝ)*(p : ℝ)^2 + |(N : ℝ)*(p : ℝ) - h|)
```

```lean
theorem rare_uniform_tv (N : ℕ) (H : ℝ≥0) (hN : 0 < N) (hH : (H : ℝ) ≤ N)
    (h : ℝ≥0) (hh : h ≤ H) :
    TVBound (binomial N (rareP N h)) (poissonMeasure h) ((H : ℝ)^2 / N)
```

```lean
theorem rare_event_limit (m : ℕ) (hm : 0 < m) (h : ℝ≥0) (S : Set ℕ) :
    Tendsto (fun n : ℕ ↦ (binomial (n*m) (rareP (n*m) h)).real S) atTop
      (𝓝 ((poissonMeasure h).real S))
```

```lean
theorem rare_count_limit {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    (m : ℕ) (hm : 0 < m) (h : ℝ≥0)
    (s : ∀ n, IIDSample (P n) (binomial m (rareP (n*m) h))) :
    TendstoInDistribution (fun n ω ↦ ∑ i ∈ Finset.range n, (s n).obs i ω)
      atTop id P (poissonMeasure h)
```

```lean
theorem reduced_eq_power (k f : ℕ) (p : ℝ) (hp : p ∈ Icc 0 1) :
    likelihood k f p = p^k * (1-p)^f
```

```lean
theorem sample_scaled_mle {n m : ℕ} (x : Fin n → ℕ) (hn : 0 < n*m)
    (hx : ∀ i, x i ≤ m) (p : ℝ) (hp : p ∈ Icc 0 1) :
    IsMaxOn (sampleLikelihood x m) (Icc 0 1) p ↔
      ((n*m : ℕ) : ℝ) * p = (∑ i, x i : ℕ)
```

```lean
theorem scaled_estimate_limit {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    (m : ℕ) (hm : 0 < m) (h : ℝ≥0)
    (s : ∀ n, IIDSample (P n) (binomial m (rareP (n*m) h))) :
    TendstoInDistribution (fun n ω ↦ ((n*m : ℕ) : ℝ) *
      countEstimate (n*m) (∑ i ∈ Finset.range n, (s n).obs i ω))
      atTop (fun k : ℕ ↦ (k : ℝ)) P (poissonMeasure h)
```

```lean
theorem wald_excludes_zero (N : ℕ) {p : ℝ} (hp : 0 < p) (z : ℝ) :
    0 ∉ waldCountEvent N p z
```

```lean
theorem wald_coverage_limsup (m : ℕ) (hm : 0 < m) (h : ℝ≥0) (hh : 0 < h) (z : ℝ) :
    limsup (rareWaldCoverage m h z) atTop ≤ 1 - Real.exp (-(h : ℝ))
```

```lean
theorem wald_arbitrarily_small (m : ℕ) (hm : 0 < m) (z ε η : ℝ)
    (hε : 0 < ε) (hη : 0 < η) :
    ∃ h : ℝ≥0, 0 < h ∧ (h : ℝ) < ε ∧
      limsup (rareWaldCoverage m h z) atTop < η
```

```lean
theorem countEstimate_is_mle {m n : ℕ} {p : I}
    (s : IIDSample P (binomial m p)) (hn : 0 < n*m) :
    ∀ᵐ ω ∂P,
      let q := countEstimate (n*m) (∑ i : Fin n, s.obs i ω)
      q ∈ Icc 0 1 ∧
        IsMaxOn (UnivariateML.Discrete.Binomial.sampleLikelihood
          (fun i : Fin n ↦ s.obs i ω) m) (Icc 0 1) q
```

```lean
theorem wald_infimum_zero (m : ℕ) (hm : 0 < m) (z ε : ℝ) (hε : 0 < ε) :
    sInf {c : ℝ | ∃ h : ℝ≥0, 0 < h ∧ (h : ℝ) < ε ∧
      c = limsup (rareWaldCoverage m h z) atTop} = 0
```

### [ExactInterval.lean](../../lean/Asymptotics/Lattice/ExactInterval.lean)

```lean
theorem upper_tail_error (μ : Measure ℕ) [IsProbabilityMeasure μ] {β : ℝ}
    (hβ : 0 ≤ β) : μ.real {k | μ.real (Ici k) < β} ≤ β
```

```lean
theorem lower_tail_error (μ : Measure ℕ) [IsProbabilityMeasure μ]
    (N : ℕ) (hN : μ.real (Iic N) = 1) {β : ℝ} (hβ : 0 ≤ β) (hβ1 : β ≤ 1) :
    μ.real {k | μ.real (Iic k) < β} ≤ β
```

```lean
theorem binomial_support_real (N : ℕ) (p : I) : (binomial N p).real (Iic N) = 1
```

```lean
theorem cp_coverage (N : ℕ) (p : I) {α : ℝ} (hα : 0 ≤ α) (hα1 : α ≤ 1) :
    1 - α ≤ (binomial N p).real {k | p ∈ cpSet N k α}
```

## Validation

Standalone checks used the requested command and /usr/bin/time format,
one Lean process at a time. Successful final per-module checks:

| Module | Wall time (s) | Maximum RSS (KB) |
|---|---:|---:|
| Atom | 1.47 | 1,682,224 |
| RareCount | 2.39 | 1,753,764 |
| ExactInterval | 1.66 | 1,572,232 |

RareCount was the slowest and highest-memory final standalone check.
Across iterative checks the longest observed check was RareCount
(6.98 s, with an elaboration error subsequently resolved); the highest
observed standalone peak was 1,753,764 KB (successful RareCount).
Non-fatal linter warnings concern proof style only.

Integrated build (temporary imports placed in the header):
**success**, exit status 0, `Build completed successfully (8656 jobs).`
Wall time 10.23 s, maximum RSS 1,569,796 KB.
The initial integrated attempt had the imports after the module section,
which Lean rejected at the umbrella file after building stale repository
dependencies (108.36 s, 2,181,628 KB). The final attempt corrected the
import placement, built all three new modules, and passed. The temporary
imports were removed after each attempt; `git diff --exit-code
dev/lean/Asymptotics.lean` passed after the final build. No Mathlib rebuild,
package updates, C++/R/JS builds, git writes, or board edits were made.
