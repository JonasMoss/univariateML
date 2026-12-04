# TASK-668 — lattice cells, atomic truths and rare counts

2026-12-04. Branch codex/asymp-latt. New Lean modules only; the coverage CSV, existence library and aggregation file are not changed in the deliverable.

## Scope and status

The literal selection on local_type == "lattice-cell" or route starting "lattice support-change" or "Lattice/" contains **100 rows** (zero-based data indices below, excluding the CSV header). **56 closed at the law/count or exact-cell level specified below, 20 partial, 24 open**. This is a substantive partial sweep, not a claim that all 100 rows are finished. An open/partial row identifies the remaining mathematical proof obligation; it does not assert an impossibility theorem. No full Gaussian limit or global maximizer guarantee is asserted from an unproved separation hypothesis.

The closed atomic statements use actual *leakage probability* as coordinate. They prove accessibility of the atom in weak law closure, a.s. simultaneous constant observations, the unique maximizing **law** for every nonempty sample and identically zero LR deviance, plus a Poisson rare-*count* observation law at leakage h/n (compact-uniform TV bound for n sufficiently large for the chart). This is not coefficient identification when several parameter paths induce the same atom. Nor does smooth total leakage imply that the **whole marked experiment** is equivalent to a scalar Poisson experiment: the conditional law of the leaking mark can retain nuisance information. The proof covers count reduction, not sufficiency. A full marked-Poisson assertion needs conditional-mark control. Every atomic chart described as closed has an actual normalized law and actual small positive leakage values; no assumption of atom attainability is left over.

Integer-cell theorems use a.s. eventual exact exclusion, stronger than vanishing error probability for measurable fits. Fixed finite-population recovery is explicitly of a law class, including aliases. The unbounded-size binomial at held probability excludes all larger sizes via the decreasing increments. The jointly free finite-binomial result excludes all incorrect finite cells uniformly over probabilities and identifies the conditional nuisance MLE. Exact medians/extrema are tied to actual existence-library likelihoods.

### Mechanism corrections

* An interior two-point limit with two strictly positive weights is not atomic truth. The minority count is **binomial at fixed positive weight**, not Poisson; both mixture coordinates fluctuate. Poisson describes leakage **outside** the limiting pair support, or an additional minority-depletion limit when its weight shrinks at 1/n. The saturated empirical pair is the unique maximizing law even against arbitrary off-support competitors. At held mixture parameters saturation may be infeasible.
* Fixed integer latent mean in the rounded normal gives adjacent half/half at scale zero, not a constant observation. The off-boundary atom chart does not close that branch.
* Negative hypergeometric comparisons involving a change of stopping count must use total counts, not offsets. The omitted factor in a held-stopping likelihood cannot be discarded across stopping counts.
* For Skellam with one positive rate and opposite rate h/n, impossible-side observation intensity is e^(-positive rate) h, not h itself. Latent opposite-side draws are a different statistic.
* A finite-grid KL gap does not imply a gap on an unbounded integer grid or its closure. The new uniform finite-support theorem separates the statistical step from the family-specific uniform mass-vector gap.

## Generic formal results

The following are copied public statements from the new modules. The assumptions in a generic statement are mathematical interfaces, not evidence that every family-specific hypothesis holds. The family chart theorems in the row table supply actual normalized laws and small leakage values rather than posit smoothness of an unidentified coefficient.


### Asymptotics/Lattice/Leakage.lean

```lean
theorem escapeCount_law {P : Measure Ω} [IsProbabilityMeasure P]
    {μ : Measure A} [IsProbabilityMeasure μ] (s : IIDSample P μ)
    {S : Set A} (hS : MeasurableSet S) (n : ℕ) :
    HasLaw (fun ω ↦ ∑ i ∈ Finset.range n, escapeMark S (s.obs i ω))
      (binomial n (leakage μ S)) P
```

```lean
theorem escapeCount_tv {P : Measure Ω} [IsProbabilityMeasure P]
    {μ : Measure A} [IsProbabilityMeasure μ] (s : IIDSample P μ)
    {S : Set A} (hS : MeasurableSet S) (n : ℕ) (h : ℝ≥0) :
    TVBound (P.map (fun ω ↦ ∑ i ∈ Finset.range n, escapeMark S (s.obs i ω)))
      (poissonMeasure h)
      ((n : ℝ) * (leakage μ S : ℝ)^2 + |(n : ℝ) * (leakage μ S : ℝ) - h|)
```

```lean
theorem escapeCount_event_limit {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {μ : ℕ → Measure A} [∀ n, IsProbabilityMeasure (μ n)]
    (s : ∀ n, IIDSample (P n) (μ n)) {S : Set A} (hS : MeasurableSet S)
    (h : ℝ≥0)
    (hl : Tendsto (fun n : ℕ ↦ (n : ℝ) * (leakage (μ n) S : ℝ))
      atTop (𝓝 (h : ℝ))) (T : Set ℕ) :
    Tendsto (fun n ↦ ((P n).map
      (fun ω ↦ ∑ i ∈ Finset.range n, escapeMark S ((s n).obs i ω))).real T)
      atTop (𝓝 ((poissonMeasure h).real T))
```

```lean
theorem escapeCount_uniform_bound {P : Measure Ω} [IsProbabilityMeasure P]
    {μ : Measure A} [IsProbabilityMeasure μ] (s : IIDSample P μ)
    {S : Set A} (hS : MeasurableSet S) (n : ℕ) (hn : 0 < n)
    (h H : ℝ≥0) (hh : h ≤ H) (δ : ℝ) (_hδ : 0 ≤ δ)
    (herr : |(n : ℝ) * (leakage μ S : ℝ) - h| ≤ δ) :
    TVBound (P.map (fun ω ↦ ∑ i ∈ Finset.range n, escapeMark S (s.obs i ω)))
      (poissonMeasure h) (((H : ℝ)+δ)^2 / n + δ)
```

```lean
theorem escapeCount_limit {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {μ : ℕ → Measure A} [∀ n, IsProbabilityMeasure (μ n)]
    (s : ∀ n, IIDSample (P n) (μ n)) {S : Set A} (hS : MeasurableSet S)
    (h : ℝ≥0)
    (hl : Tendsto (fun n : ℕ ↦ (n : ℝ) * (leakage (μ n) S : ℝ))
      atTop (𝓝 (h : ℝ))) :
    TendstoInDistribution (fun n ω ↦ ∑ i ∈ Finset.range n, escapeMark S ((s n).obs i ω))
      atTop id P (poissonMeasure h)
```

```lean
theorem atom_event_bound [MeasurableSingletonClass A] (μ : Measure A)
    [IsProbabilityMeasure μ] (a : A) (T : Set A) (hT : MeasurableSet T) :
    |μ.real T - (Measure.dirac a).real T| ≤ 1 - μ.real {a}
```

```lean
theorem leakage_chart_of_sup {X : Type*} [TopologicalSpace X] [PreconnectedSpace X]
    (f : X → ℝ) (hf : Continuous f) (hsup : IsLUB (Set.range f) 1)
    (x : X) (_hx : f x < 1) :
    ∀ q ∈ Ioo 0 (1-f x), ∃ y, f y = 1-q
```

```lean
theorem singleton_leakage_tv [MeasurableSingletonClass A]
    {P : Measure Ω} [IsProbabilityMeasure P] {μ : Measure A} [IsProbabilityMeasure μ]
    (s : IIDSample P μ) (a : A) (n : ℕ) (hn : 0 < n)
    (h H : ℝ≥0) (hh : h ≤ H)
    (hmass : μ.real {a} = 1-(h : ℝ)/n) :
    TVBound (P.map (fun ω ↦ ∑ i ∈ Finset.range n, escapeMark {a} (s.obs i ω)))
      (poissonMeasure h) ((H : ℝ)^2/n)
```

```lean
theorem atom_mem_closure_of_leakage_chart [MetricSpace A] [BorelSpace A]
    [MeasurableSingletonClass A]
    (C : Set (ProbabilityMeasure A)) (d : ProbabilityMeasure A) (a : A)
    (hd : (d : Measure A) = Measure.dirac a) (ε : ℝ) (hε : 0 < ε)
    (chart : ∀ q ∈ Ioo 0 ε, ∃ μ ∈ C, (μ : Measure A).real {a} = 1-q) :
    d ∈ closure C
```

```lean
theorem atom_chart_exact [MetricSpace A] [BorelSpace A] [MeasurableSingletonClass A]
    [Countable A] {P : Measure Ω} (a : A) (s : IIDSample P (Measure.dirac a))
    {n : ℕ} (hn : 0 < n) (C : Set (ProbabilityMeasure A)) (d : ProbabilityMeasure A)
    (hd : (d : Measure A) = Measure.dirac a) (ε : ℝ) (hε : 0 < ε)
    (chart : ∀ q ∈ Ioo 0 ε, ∃ μ ∈ C, (μ : Measure A).real {a} = 1-q) :
    ∀ᵐ ω ∂P,
      (∀ i : ℕ, s.obs i ω = a) ∧
      (∀ μ ∈ closure C,
        IsMaxOn (massLikelihood (fun i : Fin n ↦ s.obs i ω)) (closure C) μ ↔ μ = d) ∧
      2 * Real.log (sSup (massLikelihood (fun i : Fin n ↦ s.obs i ω) '' closure C) /
        massLikelihood (fun i : Fin n ↦ s.obs i ω) d) = 0
```


### Asymptotics/Lattice/Cells.lean

```lean
theorem eventually_occupied (s : IIDSample P μ) {S : Set A}
    (hS : MeasurableSet S) (hp : 0 < μ.real S) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ i ∈ Finset.range n, s.obs i ω ∈ S
```

```lean
theorem eventually_full_occupancy [MeasurableSingletonClass A] (s : IIDSample P μ)
    (F : Finset A) (hp : ∀ a ∈ F, 0 < μ.real {a}) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ a ∈ F, ∃ i ∈ Finset.range n, s.obs i ω = a
```

```lean
theorem missing_atom_excluded [MeasurableSingletonClass A] [Countable A]
    {n : ℕ} (x : Fin n → A) (truth candidate : ProbabilityMeasure A)
    (htrue : 0 < massLikelihood x truth)
    (a : A) (ha : ∃ i, x i = a) (hz : (candidate : Measure A).real {a} = 0) :
    massLikelihood x candidate < massLikelihood x truth
```

```lean
theorem finite_cell_KL {ι : Type*} (F : Finset ι) (p q : ι → ℝ)
    (hp : ∀ i ∈ F, 0 < p i) (hq : ∀ i ∈ F, 0 < q i)
    (hpone : ∑ i ∈ F, p i = 1) (hqone : ∑ i ∈ F, q i ≤ 1)
    (hne : ∃ i ∈ F, p i ≠ q i) :
    ∑ i ∈ F, p i * Real.log (q i / p i) < 0
```

```lean
theorem finite_support_competitor [MeasurableSingletonClass A] [Countable A]
    (truth candidate : ProbabilityMeasure A) (s : IIDSample P (truth : Measure A))
    (F : Finset A) (hp : ∀ a ∈ F, 0 < (truth : Measure A).real {a})
    (hsupport : (truth : Measure A).real F = 1)
    (hne : ∃ a ∈ F, (truth : Measure A).real {a} ≠ (candidate : Measure A).real {a}) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      massLikelihood (fun i : Fin n ↦ s.obs i ω) candidate <
      massLikelihood (fun i : Fin n ↦ s.obs i ω) truth
```

```lean
theorem finite_grid_recovery [MeasurableSingletonClass A] [Countable A]
    (truth : ProbabilityMeasure A) (s : IIDSample P (truth : Measure A))
    (F : Finset A) (hp : ∀ a ∈ F, 0 < (truth : Measure A).real {a})
    (hsupport : (truth : Measure A).real F = 1)
    (C : Finset (ProbabilityMeasure A)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ C,
      (∃ a ∈ F, (truth : Measure A).real {a} ≠ (q : Measure A).real {a}) →
      massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
      massLikelihood (fun i : Fin n ↦ s.obs i ω) truth
```

```lean
theorem finite_support_identifies_law [MeasurableSingletonClass A] [Countable A]
    (p q : ProbabilityMeasure A) (F : Finset A)
    (hp : (p : Measure A).real F = 1)
    (he : ∀ a ∈ F, (p : Measure A).real {a} = (q : Measure A).real {a}) :
    p = q
```

```lean
theorem nuisance_maximizes_of_cell_recovery {K E : Type*} [MeasurableSpace K] [MeasurableSpace E]
    (s : IIDSample P μ) (ℓ : A → K × E → ℝ) (D : Set (K × E))
    (k : K) (m : EstimatorSequence Ω (K × E))
    (hmax : MaximizesInProbability s ℓ D m)
    (hcell : Tendsto (fun n ↦ P {ω | (m.estimate n ω).1 ≠ k}) atTop (𝓝 0)) :
    MaximizesInProbability s (fun x e ↦ ℓ x (k,e)) {e | (k,e) ∈ D}
      ⟨fun n ω ↦ (m.estimate n ω).2, fun n ↦ measurable_snd.comp (m.measurable_estimate n)⟩
```


### Asymptotics/Lattice/UniformCells.lean

```lean
theorem cell_log_bound {p q : ℝ} (hp : p ∈ Ioc 0 1) (hq : q ∈ Ioc 0 1) :
    p * Real.log (q/p) ≤ q-p-(q-p)^2/4
```

```lean
theorem finite_cell_uniform_KL {A : Type*} (F : Finset A) (p q : A → ℝ)
    (hp : ∀ a ∈ F, p a ∈ Ioc 0 1) (hq : ∀ a ∈ F, q a ∈ Ioc 0 1)
    (hpsum : ∑ a ∈ F, p a = 1) (hqsum : ∑ a ∈ F, q a ≤ 1)
    (δ : ℝ) (hδ : 0 ≤ δ)
    (hgap : ∃ a ∈ F, δ ≤ |q a-p a|) :
    ∑ a ∈ F, p a * Real.log (q a/p a) ≤ -δ^2/4
```

```lean
theorem cellFreq_limit {μ : Measure A} [IsProbabilityMeasure μ]
    (s : IIDSample P μ) (a : A) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ cellFreq (fun i : Fin n ↦ s.obs i ω) a)
      atTop (𝓝 (μ.real {a}))
```

```lean
theorem uniform_finite_support_recovery
    (truth : ProbabilityMeasure A) (s : IIDSample P (truth : Measure A))
    (F : Finset A) (hp : ∀ a ∈ F, 0 < (truth : Measure A).real {a})
    (hsupport : (truth : Measure A).real F = 1)
    (C : Set (ProbabilityMeasure A)) (δ : ℝ) (hδ : 0 < δ)
    (hgap : ∀ q ∈ C, ∃ a ∈ F, δ ≤ |(q : Measure A).real {a} - (truth : Measure A).real {a}|) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ C,
      massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
      massLikelihood (fun i : Fin n ↦ s.obs i ω) truth
```


### Asymptotics/Lattice/TwoPoint.lean

```lean
theorem pairCount_law {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (a b : A) (hab : a ≠ b) (p : I)
    (s : IIDSample P (pairLaw a b p : Measure A)) (n : ℕ) :
    HasLaw (fun ω ↦ ∑ i ∈ Finset.range n, escapeMark {a} (s.obs i ω))
      (binomial n p) P
```

```lean
theorem pair_saturated_mle {n : ℕ} (hn : 0 < n) (a b : A) (hab : a ≠ b)
    (x : Fin n → A) (hx : ∀ i, x i = a ∨ x i = b) :
    ∃ p : I, (n:ℝ)*(p:ℝ) = (∑ i : Fin n, if x i = b then (1:ℕ) else 0 : ℕ) ∧
      ∀ q : ProbabilityMeasure A,
        massLikelihood x q ≤ massLikelihood x (pairLaw a b p) ∧
        (massLikelihood x q = massLikelihood x (pairLaw a b p) ↔ q = pairLaw a b p)
```

```lean
theorem pair_mem_closure_of_mass_limits [MetricSpace A] [BorelSpace A]
    {ι : Type*} {l : Filter ι} [l.NeBot] [l.IsCountablyGenerated]
    (C : Set (ProbabilityMeasure A)) (a b : A) (hab : a ≠ b) (p : I)
    (μ : ι → ProbabilityMeasure A) (hC : ∀ᶠ t in l, μ t ∈ C)
    (ha : Tendsto (fun t ↦ (μ t : Measure A).real {a}) l (𝓝 (1-(p:ℝ))))
    (hb : Tendsto (fun t ↦ (μ t : Measure A).real {b}) l (𝓝 (p:ℝ))) :
    pairLaw a b p ∈ closure C
```


### Asymptotics/Lattice/CountLaw.lean

```lean
theorem countLaw_mass (p : A → ℝ) (hp : ∀ k, 0 ≤ p k) (hs : HasSum p 1) (k : A) :
    (countLaw p hp hs : Measure A).real {k} = p k
```

```lean
theorem weightLaw_mass (w : A → ℝ) (hw : ∀ k, 0 ≤ w k)
    (hs : Summable w) (ht : 0 < ∑' k, w k) (k : A) :
    (weightLaw w hw hs ht : Measure A).real {k} = w k / ∑' j, w j
```


## Coverage-row adjudication

**Closed** counts the law/count or exact-cell mechanism, not a marked experiment or nonidentified coefficient rates. **Partial** means a substantive component is proved but the full predicted row is unfinished. **Open** gives the specific remaining hypothesis/proof obligation. All 100 rows are separate so no hold mask or atlas limit is silently substituted. Named declarations are in Asymptotics/Families, with namespace Asymptotics. unless noted Lattice (= Asymptotics.Lattice).

| Data row | Family | Regime | Point | Status | Instance theorem or obstruction |
|---:|---|---|---|---|---|
| 0 | bbinom | all free | interior | Open | uniform_finite_support_recovery available once positive finite-cell separation proved. Need beta-binomial larger-size and closure separation (including endpoint/Bernoulli aliases and limit laws), and held-cell shape information/regularity. |
| 5 | bbinom | all free | endpoint atoms (compatible shape limits) | Closed | BetaBinomialAtoms.heldAlpha_leakage_charts / heldBeta_leakage_charts; fixed positive size and compatible held shape, both endpoints; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 6 | bbinom | all free | two-point endpoint mixture at finite size>=2 | Partial | Lattice.betaBinomial_endpoint_pair_closure, pair_saturated_mle, pairCount_law. Interior pair is binomial, not rare; off-support leakage chart and joint nuisance/leakage limit not discharged. |
| 7 | bbinom | alpha | interior | Open | uniform_finite_support_recovery available once positive finite-cell separation proved. Need beta-binomial larger-size and closure separation (including endpoint/Bernoulli aliases and limit laws), and held-cell shape information/regularity. |
| 11 | bbinom | alpha | endpoint atoms (compatible shape limits) | Closed | BetaBinomialAtoms.heldAlpha_leakage_charts / heldBeta_leakage_charts; fixed positive size and compatible held shape, both endpoints; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 15 | bbinom | alpha+size | endpoint atoms (compatible shape limits) | Closed | BetaBinomialAtoms.heldAlpha_leakage_charts / heldBeta_leakage_charts; fixed positive size and compatible held shape, both endpoints; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 16 | bbinom | beta | interior | Open | uniform_finite_support_recovery available once positive finite-cell separation proved. Need beta-binomial larger-size and closure separation (including endpoint/Bernoulli aliases and limit laws), and held-cell shape information/regularity. |
| 19 | bbinom | beta | endpoint atoms (compatible shape limits) | Closed | BetaBinomialAtoms.heldAlpha_leakage_charts / heldBeta_leakage_charts; fixed positive size and compatible held shape, both endpoints; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 23 | bbinom | beta+size | endpoint atoms (compatible shape limits) | Closed | BetaBinomialAtoms.heldAlpha_leakage_charts / heldBeta_leakage_charts; fixed positive size and compatible held shape, both endpoints; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 26 | bbinom | size | two-point law on 0 and n [atlas limit 2] | Partial | Lattice.betaBinomial_endpoint_pair_closure, pair_saturated_mle, pairCount_law. Interior pair is binomial, not rare; off-support leakage chart and joint nuisance/leakage limit not discharged. |
| 27 | bbinom | size | endpoint atoms at 0 or size [atlas limit 3] | Closed | BetaBinomialAtoms.heldAlpha_leakage_charts / heldBeta_leakage_charts; fixed positive size and compatible held shape, both endpoints; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 30 | bbinom | size | endpoint atoms (compatible shape limits) | Closed | BetaBinomialAtoms.heldAlpha_leakage_charts / heldBeta_leakage_charts; fixed positive size and compatible held shape, both endpoints; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 64 | binom | all free | interior | Partial | BinomialCells.larger_size_separation, allFree_size_exact, allFree_argmax_exact: uniform over every finite wrong-size and probability including endpoints; nuisance exactly fixed-size count MLE. Existing ExpFamily.Binom.mle_limit is held-size Gaussian theorem. Named Poisson closure competitor and final probability-level root-n stitching not discharged. |
| 66 | binom | all free | prob=0 (atom) | Closed | Lattice.allBinomial_atom_exact / fixedBinomial_atom_exact; binomial_atom_leakage_chart. Positive size for nontrivial leakage; size zero is a constant law. |
| 67 | binom | all free | prob=1 (atom) | Closed | Lattice.allBinomial_atom_exact / fixedBinomial_atom_exact; binomial_atom_leakage_chart. Positive size for nontrivial leakage; size zero is a constant law. |
| 69 | binom | prob | interior | Closed | BinomialCells.heldProb_size_exact: occupancy + strict KL against size m+1 + monotone size increments, all larger sizes excluded without a grid cap. |
| 73 | binom | size | prob=0 (atom) | Closed | Lattice.allBinomial_atom_exact / fixedBinomial_atom_exact; binomial_atom_leakage_chart. Positive size for nontrivial leakage; size zero is a constant law. |
| 74 | binom | size | prob=1 (atom) | Closed | Lattice.allBinomial_atom_exact / fixedBinomial_atom_exact; binomial_atom_leakage_chart. Positive size for nontrivial leakage; size zero is a constant law. |
| 82 | bnbinom | alpha | pois [atlas limit 3] | Closed | BetaNegBinomAtoms.size_leakage_chart, beta_leakage_chart, alpha_leakage_chart; use a compatible free-coordinate path (size or beta ↓ 0, alpha ↑ ∞). Displayed zero-mean Poisson limit is an atom; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 84 | bnbinom | alpha+beta | pois [atlas limit 3] | Closed | BetaNegBinomAtoms.size_leakage_chart, beta_leakage_chart, alpha_leakage_chart; use a compatible free-coordinate path (size or beta ↓ 0, alpha ↑ ∞). Displayed zero-mean Poisson limit is an atom; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 87 | bnbinom | alpha+size | pois [atlas limit 3] | Closed | BetaNegBinomAtoms.size_leakage_chart, beta_leakage_chart, alpha_leakage_chart; use a compatible free-coordinate path (size or beta ↓ 0, alpha ↑ ∞). Displayed zero-mean Poisson limit is an atom; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 90 | bnbinom | beta | pois [atlas limit 3] | Closed | BetaNegBinomAtoms.size_leakage_chart, beta_leakage_chart, alpha_leakage_chart; use a compatible free-coordinate path (size or beta ↓ 0, alpha ↑ ∞). Displayed zero-mean Poisson limit is an atom; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 92 | bnbinom | beta+size | pois [atlas limit 3] | Closed | BetaNegBinomAtoms.size_leakage_chart, beta_leakage_chart, alpha_leakage_chart; use a compatible free-coordinate path (size or beta ↓ 0, alpha ↑ ∞). Displayed zero-mean Poisson limit is an atom; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 95 | bnbinom | size | pois [atlas limit 3] | Closed | BetaNegBinomAtoms.size_leakage_chart, beta_leakage_chart, alpha_leakage_chart; use a compatible free-coordinate path (size or beta ↓ 0, alpha ↑ ∞). Displayed zero-mean Poisson limit is an atom; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 112 | cmb | all free | interior | Open | uniform_finite_support_recovery and nuisance_maximizes_of_cell_recovery proved. Need positive separation from all larger-size and boundary-approaching alternatives, cap convention and small-size aliases; for nuisance masks conditional CMB information/regularity also needed. |
| 113 | cmb | all free | adjacent two-point law [atlas limit 3] | Partial | Lattice.cmb_adjacent_pair_closure, pair_saturated_mle, pairCount_law give arbitrary interior adjacent mixture closure and saturated closure fit. Need off-pair leakage chart and joint limit; positive minority weight is not rare. |
| 114 | cmb | all free | endpoint two-point law [atlas limit 4] | Partial | Lattice.cmb_endpoint_pair_closure and same saturation/count results. Need off-pair leakage chart and joint limit; fixed positive endpoint mixture is not an atom. |
| 115 | cmb | all free | prob=0 (atom) | Closed | CMBAtoms.leakage_charts_nat, lower_atom_path_nat, upper_atom_path_nat; positive size and arbitrary fixed finite dispersion; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 116 | cmb | all free | prob=1 (atom) | Closed | CMBAtoms.leakage_charts_nat, lower_atom_path_nat, upper_atom_path_nat; positive size and arbitrary fixed finite dispersion; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 119 | cmb | nu | interior | Open | uniform_finite_support_recovery and nuisance_maximizes_of_cell_recovery proved. Need positive separation from all larger-size and boundary-approaching alternatives, cap convention and small-size aliases; for nuisance masks conditional CMB information/regularity also needed. |
| 121 | cmb | nu | prob=0 (atom) | Closed | CMBAtoms.leakage_charts_nat, lower_atom_path_nat, upper_atom_path_nat; positive size and arbitrary fixed finite dispersion; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 122 | cmb | nu | prob=1 (atom) | Closed | CMBAtoms.leakage_charts_nat, lower_atom_path_nat, upper_atom_path_nat; positive size and arbitrary fixed finite dispersion; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 125 | cmb | nu+prob | interior | Open | uniform_finite_support_recovery and nuisance_maximizes_of_cell_recovery proved. Need positive separation from all larger-size and boundary-approaching alternatives, cap convention and small-size aliases; for nuisance masks conditional CMB information/regularity also needed. |
| 130 | cmb | nu+size | prob=0 (atom) | Closed | CMBAtoms.leakage_charts_nat, lower_atom_path_nat, upper_atom_path_nat; positive size and arbitrary fixed finite dispersion; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 131 | cmb | nu+size | prob=1 (atom) | Closed | CMBAtoms.leakage_charts_nat, lower_atom_path_nat, upper_atom_path_nat; positive size and arbitrary fixed finite dispersion; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 134 | cmb | prob | interior | Open | uniform_finite_support_recovery and nuisance_maximizes_of_cell_recovery proved. Need positive separation from all larger-size and boundary-approaching alternatives, cap convention and small-size aliases; for nuisance masks conditional CMB information/regularity also needed. |
| 135 | cmb | prob | point mass [atlas limit 2] | Closed | CMBAtoms.heldProb_atom_chart: even positive size, central cell, any held interior probability. With size free use a compatible even-size slice; not every cell is accessible at held probability; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 136 | cmb | prob | adjacent two-point law [atlas limit 3] | Open | Held-probability central pair has fixed mixture ratio (Discrete3CMB.odd_center_supremum). Arbitrary saturation violates hold. Need finite-parameter exclusion, held-p local leakage/estimator proof, and size-free aliases. |
| 137 | cmb | prob | endpoint two-point law [atlas limit 4] | Open | Held-probability endpoint ratio fixed by log odds and size (Discrete3CMB.endpoint_supremum). Need compatible held-mixture leakage and global/size exclusion. |
| 141 | cmb | prob+size | point mass [atlas limit 2] | Closed | CMBAtoms.heldProb_atom_chart: even positive size, central cell, any held interior probability. With size free use a compatible even-size slice; not every cell is accessible at held probability; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 142 | cmb | prob+size | adjacent two-point law [atlas limit 3] | Open | Held-probability central pair has fixed mixture ratio (Discrete3CMB.odd_center_supremum). Arbitrary saturation violates hold. Need finite-parameter exclusion, held-p local leakage/estimator proof, and size-free aliases. |
| 143 | cmb | prob+size | endpoint two-point law [atlas limit 4] | Open | Held-probability endpoint ratio fixed by log odds and size (Discrete3CMB.endpoint_supremum). Need compatible held-mixture leakage and global/size exclusion. |
| 147 | cmb | size | point mass [atlas limit 2] | Closed | CMBAtoms.interior_atom_chart for arbitrary interior cell; endpoint cases from leakage_charts_nat; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 148 | cmb | size | adjacent two-point law [atlas limit 3] | Partial | Lattice.cmb_adjacent_pair_closure, pair_saturated_mle, pairCount_law give arbitrary interior adjacent mixture closure and saturated closure fit. Need off-pair leakage chart and joint limit; positive minority weight is not rare. |
| 149 | cmb | size | endpoint two-point law [atlas limit 4] | Partial | Lattice.cmb_endpoint_pair_closure and same saturation/count results. Need off-pair leakage chart and joint limit; fixed positive endpoint mixture is not an atom. |
| 150 | cmb | size | prob=0 (atom) | Closed | CMBAtoms.leakage_charts_nat, lower_atom_path_nat, upper_atom_path_nat; positive size and arbitrary fixed finite dispersion; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 151 | cmb | size | prob=1 (atom) | Closed | CMBAtoms.leakage_charts_nat, lower_atom_path_nat, upper_atom_path_nat; positive size and arbitrary fixed finite dispersion; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 155 | cmp | all free | adjacent two-point law [atlas limit 1] | Partial | Existing Discrete4CMP.adjacent_path, normalized CMPAtoms.law and generic pair_mem_closure_of_mass_limits give route. Arbitrary mixture ratio and complete pair closure/local leakage/argmax not assembled. |
| 156 | cmp | all free | point mass [atlas limit 2] | Closed | CMPAtoms.positive_atom_chart, exposed positive-count ray; zero case via zero_atom_chart; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 157 | cmp | all free | lambda=0 (atom) | Closed | CMPAtoms.zero_atom_chart and zero_atom_path; held nonnegative dispersion including geometric dispersion zero; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 160 | cmp | lambda | adjacent two-point law [atlas limit 1] | Open | Held lambda permits special adjacent rays (e.g. 0 and 1); arbitrary adjacent pair shifts violate hold. Need compatibility-specific closure fit and leakage. |
| 164 | cmp | nu | lambda=0 (atom) | Closed | CMPAtoms.zero_atom_chart and zero_atom_path; held nonnegative dispersion including geometric dispersion zero; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 178 | dgamma | all free | point mass [atlas limit 1] | Closed | DiscreteGamma.cellAtom_leakage_chart, latent mean strictly within cell; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 179 | dgamma | all free | adjacent two-point law (binomial size 1, translated) [atlas limit 2] | Partial | Lattice.discreteGamma_adjacent_pair_closure, pair_saturated_mle and pairCount_law. All mixture laws accessible; quantile-path and joint off-support leakage/nuisance local limit remain. |
| 181 | dgamma | rate | point mass at zero [atlas limit 3] | Closed | DiscreteGamma.zeroAtom_shape_leakage_chart / zeroAtom_shape_path; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 184 | dgamma | shape | point mass at zero [atlas limit 3] | Closed | DiscreteGamma.zeroAtom_rate_leakage_chart / zeroAtom_rate_path; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 185 | dlaplace | all free | interior | Partial | DiscreteLaplaceAtoms.location_exact and strict_crossing: exact location even with scale unknown, same ordering for every interior scale. Need absolute-deviation moment/CLT, derivative of scale map and inverse information identity. |
| 186 | dlaplace | all free | point mass at location [atlas limit 1] | Closed | DiscreteLaplaceAtoms.atom_leakage_chart, explicit q=2b/(1+b), inverse b=q/(2-q); combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 188 | dlaplace | location | point mass at location [atlas limit 1] | Closed | DiscreteLaplaceAtoms.atom_leakage_chart, explicit q=2b/(1+b), inverse b=q/(2-q); combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 190 | dlaplace | scale | interior | Closed | DiscreteLaplaceAtoms.heldScale_exact, strict_crossing and location_exact exclude every incorrect integer location simultaneously. |
| 192 | dnorm | all free | point mass [atlas limit 1] | Closed | DiscreteNormal.atom_leakage_chart and atom_path with latent mean strictly inside cell; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 193 | dnorm | all free | adjacent two-point law (translated Bernoulli) [atlas limit 2] | Partial | Lattice.discreteNormal_adjacent_pair_closure, pair_saturated_mle and pairCount_law. Full mixture closure; off-pair leakage and joint limit not discharged. |
| 195 | dnorm | mean | zero-scale limit [atlas limit 3] | Partial | DiscreteNormal.atom_leakage_chart closes off-integer-mean branch. Exactly integer latent mean gives adjacent half/half (Discrete4DNorm.adjacent_path at t=0), requiring separate held-mean pair leakage and fit. |
| 198 | dunif | all free | interior | Closed | DiscreteUniformCells.uniform_cell_exact: joint, lower-held and upper-held cases, exact recovery a.s. eventually of actual likelihood argmax. |
| 200 | dunif | max | interior | Closed | DiscreteUniformCells.uniform_cell_exact: joint, lower-held and upper-held cases, exact recovery a.s. eventually of actual likelihood argmax. |
| 203 | dunif | min | interior | Closed | DiscreteUniformCells.uniform_cell_exact: joint, lower-held and upper-held cases, exact recovery a.s. eventually of actual likelihood argmax. |
| 206 | dweibull | all free | degenerate [atlas limit 1] | Closed | DiscreteWeibullAtoms.point_leakage_chart; zero path via zero_leakage_chart; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 207 | dweibull | all free | adjacent two-point law [atlas limit 3] | Partial | Lattice.discreteWeibull_adjacent_pair_closure, pair_saturated_mle and pairCount_law; arbitrary adjacent and zero/one (j=0). Off-pair leakage and joint local limit not discharged. |
| 208 | dweibull | all free | adjacent two-point [atlas limit 4] | Partial | Lattice.discreteWeibull_adjacent_pair_closure, pair_saturated_mle and pairCount_law; arbitrary adjacent and zero/one (j=0). Off-pair leakage and joint local limit not discharged. |
| 210 | dweibull | shape1 | Bernoulli(shape1) [atlas limit 5] | Open | Held q is an interior Bernoulli mixture of fixed weight; arbitrary pair saturation violates hold. Existing held_probability_binary_supremum is deterministic boundary result; need nuisance-free local leakage and fit. |
| 213 | dweibull | shape2 | degenerate [atlas limit 2] | Closed | DiscreteWeibullAtoms.zero_leakage_chart at fixed positive beta; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 412 | geom | all free | prob=1 (atom) | Closed | NbinomHeldProb.size_one_geometric_mass, heldSize_leakage_chart (size one), prob_one_atom_path; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 482 | hyper | all free | interior | Open | HypergeometricCells normalizes actual masses and proves fixed-grid recovery. Unknown N needs uniform law separation from growing-grid binomial/Poisson/degenerate faces and aliases; finite-grid proof does not imply it. |
| 485 | hyper | N | interior | Closed | HypergeometricCells.fixedPopulation_recovery plus finite_support_identifies_law for literal finite fixed-N grid and its held-margin restrictions. Exact recovery of law equivalence class, not labels or binary aliases. |
| 486 | hyper | N+k | interior | Closed | HypergeometricCells.fixedPopulation_recovery plus finite_support_identifies_law for literal finite fixed-N grid and its held-margin restrictions. Exact recovery of law equivalence class, not labels or binary aliases. |
| 487 | hyper | N+m | interior | Closed | HypergeometricCells.fixedPopulation_recovery plus finite_support_identifies_law for literal finite fixed-N grid and its held-margin restrictions. Exact recovery of law equivalence class, not labels or binary aliases. |
| 488 | hyper | k | interior | Open | HypergeometricCells normalizes actual masses and proves fixed-grid recovery. Unknown N needs uniform law separation from growing-grid binomial/Poisson/degenerate faces and aliases; finite-grid proof does not imply it. |
| 490 | hyper | k+m | interior | Partial | HypergeometricCells.mass_sum, law_mass and uniform KL ready. Existing population_mass_limit and population_single_crossing supply route, but uniform population exclusion or strict neighbor signs against truth not discharged. |
| 491 | hyper | k+m | degenerate [atlas limit 1] | Partial | Existing Hypergeometric.population_mass_limit proves atom path; HypergeometricCells.law normalizes it and atom_event_bound gives TV approach. Integer N requires leakage mesh n(1-P0(N_n))→h (first-order K*d/N with integer rounding), not exact h/n coordinate. |
| 492 | hyper | m | interior | Open | HypergeometricCells normalizes actual masses and proves fixed-grid recovery. Unknown N needs uniform law separation from growing-grid binomial/Poisson/degenerate faces and aliases; finite-grid proof does not imply it. |
| 552 | lgser | all free | theta down to 0 (atom at one) | Closed | LogSeriesAtom.atom_leakage_chart, atom_path, normalized countLaw; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 592 | nbinom | all free | prob=1 (atom) | Closed | NbinomHeldProb.heldSize_leakage_chart and prob_one_atom_path, positive size slice; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 593 | nbinom | all free | size=0 (atom) | Closed | NbinomHeldProb.heldProb_leakage_chart and size_zero_atom_path; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 595 | nbinom | prob | size=0 (atom) | Closed | NbinomHeldProb.heldProb_leakage_chart and size_zero_atom_path; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 598 | nbinom | size | prob=1 (atom) | Closed | NbinomHeldProb.heldSize_leakage_chart and prob_one_atom_path, positive size slice; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 599 | nhyper | all free | interior | Open | Negative hypergeometric normalization on total counts r+y, law-equivalence identity and population-tail exclusion remain. Changing stopping count requires comparing on common total-count support, not y-offset support. |
| 601 | nhyper | N | interior | Open | Fixed-N finite-grid route available, but stopped-draw normalization on common total-count space and cell class identity not discharged. Reduced likelihood in NegHypergeometric cannot be compared naively across r. |
| 602 | nhyper | N+m | interior | Open | Fixed-N finite-grid route available, but stopped-draw normalization on common total-count space and cell class identity not discharged. Reduced likelihood in NegHypergeometric cannot be compared naively across r. |
| 603 | nhyper | N+r | interior | Open | Fixed-N finite-grid route available, but stopped-draw normalization on common total-count space and cell class identity not discharged. Reduced likelihood in NegHypergeometric cannot be compared naively across r. |
| 604 | nhyper | m | interior | Open | Negative hypergeometric normalization on total counts r+y, law-equivalence identity and population-tail exclusion remain. Changing stopping count requires comparing on common total-count support, not y-offset support. |
| 605 | nhyper | m+r | interior | Open | Negative hypergeometric normalization on total counts r+y, law-equivalence identity and population-tail exclusion remain. Changing stopping count requires comparing on common total-count support, not y-offset support. |
| 606 | nhyper | r | interior | Open | Negative hypergeometric normalization on total counts r+y, law-equivalence identity and population-tail exclusion remain. Changing stopping count requires comparing on common total-count support, not y-offset support. |
| 755 | pig | shape | pois [atlas limit 2] | Open | PIG held shape, mean ↓ 0: need normalized Poisson–inverse-Gaussian mixture and equality to existence masses, plus actual zero-cell leakage chart. Existing held_shape_all_zero is likelihood boundary result, not count experiment. |
| 757 | pois | all free | lambda=0 (atom) | Closed | Lattice.poisson_atom_exact and poisson_local_exact: total has exactly Poisson(h) at rate h/n for every positive n, atom law exact, zero LR. |
| 850 | skellam | all free | mu1=0 (boundary member) | Partial | SkellamLeakage.local_escape_tv / reflected_local_escape_tv as oriented; actual difference-of-independent-Poissons law, explicit intensity e^(-positive rate)h and O(h²/n) mean remainder. Boundary-law argmax and positive nuisance Gaussian limit not discharged. |
| 851 | skellam | all free | mu2=0 (boundary member) | Partial | SkellamLeakage.local_escape_tv / reflected_local_escape_tv as oriented; actual difference-of-independent-Poissons law, explicit intensity e^(-positive rate)h and O(h²/n) mean remainder. Boundary-law argmax and positive nuisance Gaussian limit not discharged. |
| 853 | skellam | mu1 | mu2=0 (boundary member) | Partial | SkellamLeakage.local_escape_tv / reflected_local_escape_tv as oriented; actual difference-of-independent-Poissons law, explicit intensity e^(-positive rate)h and O(h²/n) mean remainder. Boundary-law argmax and positive nuisance Gaussian limit not discharged. |
| 856 | skellam | mu2 | mu1=0 (boundary member) | Partial | SkellamLeakage.local_escape_tv / reflected_local_escape_tv as oriented; actual difference-of-independent-Poissons law, explicit intensity e^(-positive rate)h and O(h²/n) mean remainder. Boundary-law argmax and positive nuisance Gaussian limit not discharged. |
| 1020 | yulesimon | all free | point mass at one [atlas limit 1] | Closed | YuleSimonAtom.atom_leakage_chart on shape >=1 submodel, normalized survival product; massOffset_likelihood connects to existence objective; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |
| 1023 | zeta | all free | point mass at one [atlas limit 1] | Closed | ZetaAtom.atom_leakage_chart, atom_path; normalized law on actual counts starting at one; combine with Lattice.atom_chart_exact and singleton_leakage_tv. |


## Closed coverage keys (family, regime, point)


- 5: bbinom, all free, endpoint atoms (compatible shape limits)

- 11: bbinom, alpha, endpoint atoms (compatible shape limits)

- 15: bbinom, alpha+size, endpoint atoms (compatible shape limits)

- 19: bbinom, beta, endpoint atoms (compatible shape limits)

- 23: bbinom, beta+size, endpoint atoms (compatible shape limits)

- 27: bbinom, size, endpoint atoms at 0 or size [atlas limit 3]

- 30: bbinom, size, endpoint atoms (compatible shape limits)

- 66: binom, all free, prob=0 (atom)

- 67: binom, all free, prob=1 (atom)

- 69: binom, prob, interior

- 73: binom, size, prob=0 (atom)

- 74: binom, size, prob=1 (atom)

- 82: bnbinom, alpha, pois [atlas limit 3]

- 84: bnbinom, alpha+beta, pois [atlas limit 3]

- 87: bnbinom, alpha+size, pois [atlas limit 3]

- 90: bnbinom, beta, pois [atlas limit 3]

- 92: bnbinom, beta+size, pois [atlas limit 3]

- 95: bnbinom, size, pois [atlas limit 3]

- 115: cmb, all free, prob=0 (atom)

- 116: cmb, all free, prob=1 (atom)

- 121: cmb, nu, prob=0 (atom)

- 122: cmb, nu, prob=1 (atom)

- 130: cmb, nu+size, prob=0 (atom)

- 131: cmb, nu+size, prob=1 (atom)

- 135: cmb, prob, point mass [atlas limit 2]

- 141: cmb, prob+size, point mass [atlas limit 2]

- 147: cmb, size, point mass [atlas limit 2]

- 150: cmb, size, prob=0 (atom)

- 151: cmb, size, prob=1 (atom)

- 156: cmp, all free, point mass [atlas limit 2]

- 157: cmp, all free, lambda=0 (atom)

- 164: cmp, nu, lambda=0 (atom)

- 178: dgamma, all free, point mass [atlas limit 1]

- 181: dgamma, rate, point mass at zero [atlas limit 3]

- 184: dgamma, shape, point mass at zero [atlas limit 3]

- 186: dlaplace, all free, point mass at location [atlas limit 1]

- 188: dlaplace, location, point mass at location [atlas limit 1]

- 190: dlaplace, scale, interior

- 192: dnorm, all free, point mass [atlas limit 1]

- 198: dunif, all free, interior

- 200: dunif, max, interior

- 203: dunif, min, interior

- 206: dweibull, all free, degenerate [atlas limit 1]

- 213: dweibull, shape2, degenerate [atlas limit 2]

- 412: geom, all free, prob=1 (atom)

- 485: hyper, N, interior

- 486: hyper, N+k, interior

- 487: hyper, N+m, interior

- 552: lgser, all free, theta down to 0 (atom at one)

- 592: nbinom, all free, prob=1 (atom)

- 593: nbinom, all free, size=0 (atom)

- 595: nbinom, prob, size=0 (atom)

- 598: nbinom, size, prob=1 (atom)

- 757: pois, all free, lambda=0 (atom)

- 1020: yulesimon, all free, point mass at one [atlas limit 1]

- 1023: zeta, all free, point mass at one [atlas limit 1]


## Verification and resource use

All checks were Lean, from dev/lean, under the specified CPU reservation, nice -n 10 and LEAN_NUM_THREADS=1. Iteration used timeout 1200. No Mathlib rebuild, lake update, or cache fetch was performed. No C++/R/JS commands, git writes or board edits. The first aggregation attempt placed imports after the root module's end; it rebuilt the existing Asymptotics dependency stack but failed on the misplaced imports. Corrected placement at the root header; intermediate builds caught ordinary elaboration errors and were retried. The final integrated build included every one of the 22 new modules.

| Run | Elapsed wall | Peak RSS (KiB) | Result |
|---|---:|---:|---|
| Initial aggregate dependency replay/build | 6:44.06 | 2,079,780 | Failed: import placement; restored |
| Generic Cells direct check | 3.78 s | 1,706,276 | Pass |
| Leakage direct check (then-current version) | 2.59 s | 1,714,052 | Pass |
| Intermediate aggregate (9 new family/generic modules) | 11.57 s | 1,535,752 | Pass |
| Intermediate aggregate (all then-current, 19 new modules) | 18.37 s | 1,546,044 | Pass |
| **Final lake build Asymptotics (22 new modules)** | **19.24 s** | **1,755,292** | **Pass; 9150 jobs, exit 0** |

Peak RSS is GNU time's maximum resident set size for the wrapped command, not the sum of simultaneous processes. Timings below are the most recent successful Lake build timings for each new module; cached/replayed modules need not rebuild in the final check.

| Module | Successful build elapsed |
|---|---:|
| Asymptotics.Families.BetaBinomialAtoms | 1.9s |
| Asymptotics.Families.BetaNegBinomAtoms | 1.7s |
| Asymptotics.Families.BinomialAllFreeCells | 3.7s |
| Asymptotics.Families.BinomialCells | 2.1s |
| Asymptotics.Families.BinomialPoissonAtoms | 1.7s |
| Asymptotics.Families.CMBAtoms | 1.8s |
| Asymptotics.Families.CMPAtoms | 2.2s |
| Asymptotics.Families.DiscreteGammaAtoms | 3.3s |
| Asymptotics.Families.DiscreteLaplaceAtoms | 6.5s |
| Asymptotics.Families.DiscreteNormalAtoms | 2.8s |
| Asymptotics.Families.DiscreteUniformCells | 3.5s |
| Asymptotics.Families.DiscreteWeibullAtoms | 3.5s |
| Asymptotics.Families.HypergeometricCells | 2.9s |
| Asymptotics.Families.NbinomAtoms | 1.8s |
| Asymptotics.Families.PairClosureInstances | 2.6s |
| Asymptotics.Families.PositiveCountAtoms | 3.8s |
| Asymptotics.Families.SkellamLeakage | 3.5s |
| Asymptotics.Lattice.Cells | 1.8s |
| Asymptotics.Lattice.CountLaw | 1.7s |
| Asymptotics.Lattice.Leakage | 1.9s |
| Asymptotics.Lattice.TwoPoint | 4.0s |
| Asymptotics.Lattice.UniformCells | 4.7s |

After final build, temporary imports were removed and git diff --exit-code dev/lean/Asymptotics.lean returned success. The new Lean sources contain no sorry, admit, axiom or native_decide tokens. Existing tracked files were restored byte-for-byte and no commit was made.

## Remaining work

The 44 unclosed rows above need mathematical work, not another build retry. Priorities: (1) apply the new uniform finite-support KL lemma to remaining size/population alternatives after proving uniform mass-vector separation, (2) finish held-cell conditional information and root-n transfer and the discrete Laplace absolute-deviation CLT, (3) prove leakage charts and joint marked-count/mixture limits at non-atomic pair faces, respecting held weights, (4) normalize stopped-draw laws and PIG mixing law and establish the discrete N mesh and Skellam global face selection. These are not presented as proved by the generic theorems alone.
