module

public import Asymptotics.Lattice.Atom
public import Asymptotics.Lattice.RareCount
import all Asymptotics.Lattice.RareCount

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped unitInterval NNReal ENNReal

namespace Asymptotics.Lattice

variable {A Ω : Type*} [MeasurableSpace A] [MeasurableSpace Ω]

/-- The probability of leaving a measurable support set. -/
noncomputable def leakage (μ : Measure A) [IsProbabilityMeasure μ] (S : Set A) : I :=
  ⟨μ.real Sᶜ, measureReal_nonneg, by simp⟩

/-- Each observation is reduced to a binary mark recording escape from S. -/
noncomputable def escapeMark (S : Set A) (x : A) : ℕ := by
  classical
  exact if x ∈ S then 0 else 1

theorem escapeMark_measurable {S : Set A} (hS : MeasurableSet S) :
    Measurable (escapeMark S) := by
  classical
  exact measurable_const.piecewise hS measurable_const

theorem escapeMark_map (μ : Measure A) [IsProbabilityMeasure μ]
    {S : Set A} (hS : MeasurableSet S) :
    μ.map (escapeMark S) = binomial 1 (leakage μ S) := by
  classical
  apply Measure.ext_of_measureReal_singleton
  intro k
  rw [map_measureReal_apply (escapeMark_measurable hS) (measurableSet_singleton k)]
  cases k with
  | zero =>
    have he : escapeMark S ⁻¹' {0} = S := by
      ext x
      by_cases hx : x ∈ S <;> simp [escapeMark, hx]
    rw [he, binomial_real_zero, pow_one]
    change μ.real S = 1 - μ.real Sᶜ
    rw [probReal_compl_eq_one_sub hS]
    ring
  | succ k =>
    cases k with
    | zero =>
      have he : escapeMark S ⁻¹' {1} = Sᶜ := by
        ext x
        by_cases hx : x ∈ S <;> simp [escapeMark, hx]
      change μ.real (escapeMark S ⁻¹' {1}) = (binomial 1 (leakage μ S)).real {1}
      rw [he, binomial_real_self, pow_one]
      rfl
    | succ k =>
      have he : escapeMark S ⁻¹' {k.succ.succ} = ∅ := by
        ext x
        by_cases hx : x ∈ S <;> simp [escapeMark, hx]
      rw [he, binomial_real_singleton, Nat.choose_eq_zero_of_lt (by omega)]
      simp

/-- The number of escaped observations is exactly binomial, even if the
conditional distribution of the escaped observations varies with the parameter. -/
theorem escapeCount_law {P : Measure Ω} [IsProbabilityMeasure P]
    {μ : Measure A} [IsProbabilityMeasure μ] (s : IIDSample P μ)
    {S : Set A} (hS : MeasurableSet S) (n : ℕ) :
    HasLaw (fun ω ↦ ∑ i ∈ Finset.range n, escapeMark S (s.obs i ω))
      (binomial n (leakage μ S)) P := by
  let t : IIDSample P (binomial 1 (leakage μ S)) :=
    ⟨fun i ω ↦ escapeMark S (s.obs i ω),
      s.independent.comp (fun _ ↦ escapeMark S) (fun _ ↦ escapeMark_measurable hS),
      fun i ↦ by
        rw [← escapeMark_map μ hS]
        exact HasLaw.comp ⟨(escapeMark_measurable hS).aemeasurable, rfl⟩ (s.law i)⟩
  simpa [t] using binomial_total_law t n

/-- A bound valid for arbitrary leakage coordinates; no smoothness is needed
when the actual leakage probability itself is used as coordinate. -/
theorem escapeCount_tv {P : Measure Ω} [IsProbabilityMeasure P]
    {μ : Measure A} [IsProbabilityMeasure μ] (s : IIDSample P μ)
    {S : Set A} (hS : MeasurableSet S) (n : ℕ) (h : ℝ≥0) :
    TVBound (P.map (fun ω ↦ ∑ i ∈ Finset.range n, escapeMark S (s.obs i ω)))
      (poissonMeasure h)
      ((n : ℝ) * (leakage μ S : ℝ)^2 + |(n : ℝ) * (leakage μ S : ℝ) - h|) := by
  rw [(escapeCount_law s hS n).map_eq]
  exact binomial_poisson_tv n (leakage μ S) h

/-- Pointwise Poisson limit for the escape count whenever n times the
actual escape probability converges. This includes first-order smooth
leakage paths, but does not assert sufficiency of the escape count. -/
theorem escapeCount_event_limit {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {μ : ℕ → Measure A} [∀ n, IsProbabilityMeasure (μ n)]
    (s : ∀ n, IIDSample (P n) (μ n)) {S : Set A} (hS : MeasurableSet S)
    (h : ℝ≥0)
    (hl : Tendsto (fun n : ℕ ↦ (n : ℝ) * (leakage (μ n) S : ℝ))
      atTop (𝓝 (h : ℝ))) (T : Set ℕ) :
    Tendsto (fun n ↦ ((P n).map
      (fun ω ↦ ∑ i ∈ Finset.range n, escapeMark S ((s n).obs i ω))).real T)
      atTop (𝓝 ((poissonMeasure h).real T)) := by
  have hp : Tendsto (fun n : ℕ ↦ (leakage (μ n) S : ℝ)) atTop (𝓝 0) := by
    have hd := hl.div_atTop (tendsto_natCast_atTop_atTop (R := ℝ))
    apply hd.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    have hne : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    field_simp
  have hsq : Tendsto (fun n : ℕ ↦ (n : ℝ) * (leakage (μ n) S : ℝ)^2)
      atTop (𝓝 0) := by
    simpa only [mul_zero, pow_two, mul_assoc] using hl.mul hp
  have hb : Tendsto (fun n : ℕ ↦ (n : ℝ) * (leakage (μ n) S : ℝ)^2 +
      |(n : ℝ) * (leakage (μ n) S : ℝ) - h|) atTop (𝓝 0) := by
    simpa using hsq.add ((hl.sub (tendsto_const_nhds (x := (h : ℝ)))).abs)
  apply tendsto_iff_dist_tendsto_zero.mpr
  apply squeeze_zero' (Eventually.of_forall fun _ ↦ dist_nonneg) ?_ hb
  exact Eventually.of_forall fun n ↦ by
    rw [Real.dist_eq]
    have ht := escapeCount_tv (s n) hS n h
    unfold TVBound at ht
    exact ht T

/-- Uniform deterministic bound for any compact intensity interval, given
a uniform first-order approximation to the leakage. -/
theorem escapeCount_uniform_bound {P : Measure Ω} [IsProbabilityMeasure P]
    {μ : Measure A} [IsProbabilityMeasure μ] (s : IIDSample P μ)
    {S : Set A} (hS : MeasurableSet S) (n : ℕ) (hn : 0 < n)
    (h H : ℝ≥0) (hh : h ≤ H) (δ : ℝ) (_hδ : 0 ≤ δ)
    (herr : |(n : ℝ) * (leakage μ S : ℝ) - h| ≤ δ) :
    TVBound (P.map (fun ω ↦ ∑ i ∈ Finset.range n, escapeMark S (s.obs i ω)))
      (poissonMeasure h) (((H : ℝ)+δ)^2 / n + δ) := by
  have hnp : 0 < (n : ℝ) := by exact_mod_cast hn
  have hle : (n : ℝ) * (leakage μ S : ℝ) ≤ (H : ℝ)+δ := by
    have ht := le_trans (le_abs_self ((n : ℝ) * (leakage μ S : ℝ) - h)) herr
    have hh' : (h : ℝ) ≤ H := hh
    linarith
  have h0 : 0 ≤ (n : ℝ) * (leakage μ S : ℝ) := by
    exact mul_nonneg hnp.le (leakage μ S).2.1
  have hs : ((n : ℝ) * (leakage μ S : ℝ))^2 ≤ ((H : ℝ)+δ)^2 := by
    gcongr
  have hs' : (n : ℝ) * (leakage μ S : ℝ)^2 ≤ ((H : ℝ)+δ)^2 / n := by
    apply (le_div_iff₀ hnp).2
    convert hs using 1
    ring
  intro T
  exact (escapeCount_tv s hS n h T).trans (add_le_add hs' herr)

/-- Weak convergence of the count, not just convergence of singleton masses. -/
theorem escapeCount_limit {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : ∀ n, Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    {μ : ℕ → Measure A} [∀ n, IsProbabilityMeasure (μ n)]
    (s : ∀ n, IIDSample (P n) (μ n)) {S : Set A} (hS : MeasurableSet S)
    (h : ℝ≥0)
    (hl : Tendsto (fun n : ℕ ↦ (n : ℝ) * (leakage (μ n) S : ℝ))
      atTop (𝓝 (h : ℝ))) :
    TendstoInDistribution (fun n ω ↦ ∑ i ∈ Finset.range n, escapeMark S ((s n).obs i ω))
      atTop id P (poissonMeasure h) := by
  refine ⟨fun n ↦ (escapeCount_law (s n) hS n).aemeasurable, aemeasurable_id, ?_⟩
  apply tendsto_of_forall_isClosed_limsup_real_le'
  intro T hT
  change limsup (fun n ↦ ((P n).map (fun ω ↦ ∑ i ∈ Finset.range n,
    escapeMark S ((s n).obs i ω))).real T) atTop ≤ ((poissonMeasure h).map id).real T
  rw [Measure.map_id]
  exact (escapeCount_event_limit s hS h hl T).limsup_eq.le

/-- An atom is approached in total variation exactly as its singleton mass
approaches one. In particular pointwise singleton convergence here is sufficient
for closure membership in the law topology. -/
theorem atom_event_bound [MeasurableSingletonClass A] (μ : Measure A)
    [IsProbabilityMeasure μ] (a : A) (T : Set A) (hT : MeasurableSet T) :
    |μ.real T - (Measure.dirac a).real T| ≤ 1 - μ.real {a} := by
  by_cases ha : a ∈ T
  · rw [show (Measure.dirac a).real T = 1 by simp [measureReal_def, hT, ha],
      abs_of_nonpos (sub_nonpos.mpr (by simp))]
    have h := measureReal_mono (μ := μ) (singleton_subset_iff.mpr ha)
    linarith
  · rw [show (Measure.dirac a).real T = 0 by simp [measureReal_def, hT, ha],
      sub_zero, abs_of_nonneg measureReal_nonneg]
    have hs : T ⊆ ({a} : Set A)ᶜ := by
      intro x hx hxa
      exact ha (mem_singleton_iff.mp hxa ▸ hx)
    exact (measureReal_mono hs).trans_eq
      (probReal_compl_eq_one_sub (measurableSet_singleton a))

/-- A continuous singleton mass with supremum one and one non-atomic
parameter gives an actual local leakage coordinate. This works even if the
original coefficient has no finite boundary value or smooth chart there. -/
theorem leakage_chart_of_sup {X : Type*} [TopologicalSpace X] [PreconnectedSpace X]
    (f : X → ℝ) (hf : Continuous f) (hsup : IsLUB (Set.range f) 1)
    (x : X) (_hx : f x < 1) :
    ∀ q ∈ Ioo 0 (1-f x), ∃ y, f y = 1-q := by
  intro q hq
  have he : ∃ y, 1-q < f y := by
    by_contra! h
    have hh := hsup.2 (show 1-q ∈ upperBounds (Set.range f) from
      fun z hz ↦ by obtain ⟨y,rfl⟩ := hz; exact h y)
    linarith [hq.1]
  obtain ⟨y,hy⟩ := he
  exact intermediate_value_univ x y hf
    ⟨by linarith [hq.2],hy.le⟩

/-- At actual leakage h/n the total variation bound is h²/n, uniformly
bounded by H²/n on compact intensity sets. -/
theorem singleton_leakage_tv [MeasurableSingletonClass A]
    {P : Measure Ω} [IsProbabilityMeasure P] {μ : Measure A} [IsProbabilityMeasure μ]
    (s : IIDSample P μ) (a : A) (n : ℕ) (hn : 0 < n)
    (h H : ℝ≥0) (hh : h ≤ H)
    (hmass : μ.real {a} = 1-(h : ℝ)/n) :
    TVBound (P.map (fun ω ↦ ∑ i ∈ Finset.range n, escapeMark {a} (s.obs i ω)))
      (poissonMeasure h) ((H : ℝ)^2/n) := by
  have he : (leakage μ {a} : ℝ) = (h : ℝ)/n := by
    unfold leakage
    change μ.real ({a}ᶜ) = (h : ℝ)/n
    rw [probReal_compl_eq_one_sub (measurableSet_singleton a), hmass]
    ring
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have ht := escapeCount_tv s (measurableSet_singleton a) n h
  rw [he, mul_comm (n:ℝ) ((h:ℝ)/n), div_mul_cancel₀ _ hn'] at ht
  simp only [sub_self,abs_zero,add_zero] at ht
  intro T
  apply (ht T).trans
  rw [show (n:ℝ)*((h:ℝ)/n)^2 = (h:ℝ)^2/n by field_simp]
  gcongr

/-- A local leakage chart proves actual weak closure membership of the atom.
No hypothesis asserting attainability of the closure law is left over. -/
theorem atom_mem_closure_of_leakage_chart [MetricSpace A] [BorelSpace A]
    [MeasurableSingletonClass A]
    (C : Set (ProbabilityMeasure A)) (d : ProbabilityMeasure A) (a : A)
    (hd : (d : Measure A) = Measure.dirac a) (ε : ℝ) (hε : 0 < ε)
    (chart : ∀ q ∈ Ioo 0 ε, ∃ μ ∈ C, (μ : Measure A).real {a} = 1-q) :
    d ∈ closure C := by
  classical
  let q (n : ℕ) := ε / ((n:ℝ)+2)
  have hq (n : ℕ) : q n ∈ Ioo 0 ε := by
    unfold q
    refine ⟨div_pos hε (by positivity),?_⟩
    exact (div_lt_iff₀ (by positivity)).mpr (by nlinarith [Nat.cast_nonneg (α := ℝ) n])
  choose μ hc hm using fun n ↦ chart (q n) (hq n)
  have hq0 : Tendsto q atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop
      (tendsto_atTop_add_const_right atTop 2 (tendsto_natCast_atTop_atTop (R := ℝ)))
  have hlim : Tendsto μ atTop (𝓝 d) := by
    apply tendsto_of_forall_isClosed_limsup_real_le'
    intro T hT
    have h : Tendsto (fun n ↦ (μ n : Measure A).real T) atTop (𝓝 ((d : Measure A).real T)) := by
      apply tendsto_iff_dist_tendsto_zero.mpr
      apply squeeze_zero' (Eventually.of_forall fun _ ↦ dist_nonneg) ?_ hq0
      exact Eventually.of_forall fun n ↦ by
        rw [Real.dist_eq, hd]
        have hb := atom_event_bound (μ n : Measure A) a T hT.measurableSet
        rw [hm n] at hb
        linarith
    exact h.limsup_eq.le
  exact mem_closure_of_tendsto hlim (Eventually.of_forall hc)

/-- Complete atomic-truth likelihood conclusion for a family with an actual
local leakage chart; the atom is in its weak closure, exactly fits the
constant sample, and has identically zero likelihood ratio deviance. -/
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
        massLikelihood (fun i : Fin n ↦ s.obs i ω) d) = 0 := by
  have hdC := atom_mem_closure_of_leakage_chart C d a hd ε hε chart
  filter_upwards [atom_sample s, atom_exact_experiment s hn (closure C) d hd hdC]
    with ω hw h
  exact ⟨hw,h⟩

end Asymptotics.Lattice
end
