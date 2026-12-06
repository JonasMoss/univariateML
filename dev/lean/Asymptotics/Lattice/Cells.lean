module

public import Asymptotics.Basic.Empirical
public import Asymptotics.Lattice.Atom
import all Asymptotics.Lattice.Atom

set_option linter.style.header false

public section

open MeasureTheory ProbabilityTheory Set Filter Topology
open scoped ENNReal

namespace Asymptotics.Lattice

variable {A Ω : Type*} [MeasurableSpace A] [MeasurableSpace Ω]
  {P : Measure Ω} [IsProbabilityMeasure P] {μ : Measure A} [IsProbabilityMeasure μ]

omit [IsProbabilityMeasure P] in
/-- Every measurable positive-mass cell is eventually occupied almost surely. -/
theorem eventually_occupied (s : IIDSample P μ) {S : Set A}
    (hS : MeasurableSet S) (hp : 0 < μ.real S) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ i ∈ Finset.range n, s.obs i ω ∈ S := by
  let f : A → ℝ := S.indicator (fun _ ↦ 1)
  have hf : Integrable f μ := (integrable_const 1).indicator hS
  have hm : Measurable f := measurable_const.indicator hS
  have hi : ∫ x, f x ∂μ = μ.real S := by
    simp [f, integral_indicator hS, integral_const, measureReal_def]
  have h := s.empiricalMean_tendsto_ae hm hf
  rw [hi] at h
  filter_upwards [h] with ω hω
  filter_upwards [hω.eventually (Ioi_mem_nhds hp)] with n hn
  by_contra! hh
  have hz : empiricalMean s f n ω = 0 := by
    unfold empiricalMean
    have hsum : ∑ i ∈ Finset.range n, f (s.obs i ω) = 0 :=
      Finset.sum_eq_zero fun i hi ↦ by simp [f, hh i hi]
    rw [hsum]
    simp
  exact (lt_irrefl (0 : ℝ)) (hz ▸ hn)

omit [IsProbabilityMeasure P] in
/-- Simultaneous occupancy of every atom in a finite support. -/
theorem eventually_full_occupancy [MeasurableSingletonClass A] (s : IIDSample P μ)
    (F : Finset A) (hp : ∀ a ∈ F, 0 < μ.real {a}) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ a ∈ F, ∃ i ∈ Finset.range n, s.obs i ω = a := by
  classical
  induction F using Finset.induction_on with
  | empty => simp
  | @insert a F ha ih =>
    have h := eventually_occupied s (measurableSet_singleton a) (hp a (Finset.mem_insert_self _ _))
    have hF := ih (fun b hb ↦ hp b (Finset.mem_insert_of_mem hb))
    filter_upwards [h, hF] with ω hω hωF
    filter_upwards [hω, hωF] with n hn hnF
    intro b hb
    rcases Finset.mem_insert.mp hb with rfl | hb
    · obtain ⟨i, hi, hia⟩ := hn
      exact ⟨i, hi, hia⟩
    · exact hnF b hb

/-- Once the true support is occupied, any competitor missing one of its
atoms has zero likelihood. The true likelihood must be strictly positive. -/
theorem missing_atom_excluded [MeasurableSingletonClass A] [Countable A]
    {n : ℕ} (x : Fin n → A) (truth candidate : ProbabilityMeasure A)
    (htrue : 0 < massLikelihood x truth)
    (a : A) (ha : ∃ i, x i = a) (hz : (candidate : Measure A).real {a} = 0) :
    massLikelihood x candidate < massLikelihood x truth := by
  obtain ⟨i, hi⟩ := ha
  have h0 : massLikelihood x candidate = 0 := by
    unfold massLikelihood
    exact Finset.prod_eq_zero (Finset.mem_univ i) (hi ▸ hz)
  rw [h0]
  exact htrue

/-- A finite-cell strict KL inequality, allowing the alternative to put
positive mass outside the true support. -/
theorem finite_cell_KL {ι : Type*} (F : Finset ι) (p q : ι → ℝ)
    (hp : ∀ i ∈ F, 0 < p i) (hq : ∀ i ∈ F, 0 < q i)
    (hpone : ∑ i ∈ F, p i = 1) (hqone : ∑ i ∈ F, q i ≤ 1)
    (hne : ∃ i ∈ F, p i ≠ q i) :
    ∑ i ∈ F, p i * Real.log (q i / p i) < 0 := by
  have hle (i : ι) (hi : i ∈ F) :
      p i * Real.log (q i / p i) ≤ q i - p i := by
    have h := mul_le_mul_of_nonneg_left
      (Real.log_le_sub_one_of_pos (div_pos (hq i hi) (hp i hi))) (hp i hi).le
    have he : p i * (q i / p i - 1) = q i - p i := by
      field_simp [(hp i hi).ne']
    exact he ▸ h
  obtain ⟨i, hi, hne⟩ := hne
  have hs : q i / p i ≠ 1 := by
    intro h
    exact hne ((div_eq_iff (hp i hi).ne').mp h ▸ by ring)
  have hstrict : p i * Real.log (q i / p i) < q i - p i := by
    have h := mul_lt_mul_of_pos_left
      (Real.log_lt_sub_one_of_pos (div_pos (hq i hi) (hp i hi)) hs) (hp i hi)
    have he : p i * (q i / p i - 1) = q i - p i := by field_simp [(hp i hi).ne']
    exact he ▸ h
  have hsum := Finset.sum_lt_sum hle ⟨i, hi, hstrict⟩
  rw [Finset.sum_sub_distrib, hpone] at hsum
  linarith

omit [IsProbabilityMeasure P] in
/-- A single distinct probability-law competitor is eventually strictly
worse on a finite-support truth. No separation assumption is needed. -/
theorem finite_support_competitor [MeasurableSingletonClass A] [Countable A]
    (truth candidate : ProbabilityMeasure A) (s : IIDSample P (truth : Measure A))
    (F : Finset A) (hp : ∀ a ∈ F, 0 < (truth : Measure A).real {a})
    (hsupport : (truth : Measure A).real F = 1)
    (hne : ∃ a ∈ F, (truth : Measure A).real {a} ≠ (candidate : Measure A).real {a}) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      massLikelihood (fun i : Fin n ↦ s.obs i ω) candidate <
      massLikelihood (fun i : Fin n ↦ s.obs i ω) truth := by
  classical
  let p (a : A) := (truth : Measure A).real {a}
  let q (a : A) := (candidate : Measure A).real {a}
  have hstay : ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω ∈ F := by
    rw [ae_all_iff]
    intro i
    rw [(s.law i).ae_iff (p := fun a ↦ a ∈ F) (by fun_prop)]
    rw [ae_iff]
    change (truth : Measure A) (↑F : Set A)ᶜ = 0
    have hz : (truth : Measure A).real (↑F : Set A)ᶜ = 0 := by
      rw [probReal_compl_eq_one_sub F.measurableSet, hsupport, sub_self]
    rw [← ENNReal.ofReal_toReal (measure_ne_top _ _), ← measureReal_def, hz, ENNReal.ofReal_zero]
  by_cases hq : ∀ a ∈ F, 0 < q a
  · let f : A → ℝ := fun x ↦ ∑ a ∈ F,
        ({a} : Set A).indicator (fun _ ↦ Real.log (q a / p a)) x
    have hi (a : A) : Integrable (({a} : Set A).indicator
        (fun _ ↦ Real.log (q a / p a))) (truth : Measure A) :=
      (integrable_const _).indicator (measurableSet_singleton a)
    have hf : Integrable f (truth : Measure A) :=
      by
        convert integrable_finsetSum' F (fun a _ ↦ hi a) using 1
        funext x
        exact (Finset.sum_apply x F _).symm
    have hfm : Measurable f := Finset.measurable_sum _ (fun a _ ↦
      measurable_const.indicator (measurableSet_singleton a))
    have hmean : ∫ x, f x ∂(truth : Measure A) < 0 := by
      unfold f
      rw [integral_finsetSum _ (fun a _ ↦ hi a)]
      simp only [integral_indicator (measurableSet_singleton _), setIntegral_const,
        smul_eq_mul]
      apply finite_cell_KL F p q hp hq
      · change ∑ a ∈ F, (truth : Measure A).real {a} = 1
        rw [sum_measureReal_singleton, hsupport]
      · change ∑ a ∈ F, (candidate : Measure A).real {a} ≤ 1
        rw [sum_measureReal_singleton]
        exact measureReal_le_one
      · exact hne
    have hfreq := s.empiricalMean_tendsto_ae hfm hf
    filter_upwards [hstay, hfreq] with ω hw ht
    filter_upwards [ht.eventually (Iio_mem_nhds hmean), eventually_gt_atTop (0 : ℕ)]
      with n hn hnpos
    have he (a : A) (ha : a ∈ F) : f a = Real.log (q a / p a) := by
      unfold f
      rw [Finset.sum_eq_single_of_mem a ha]
      · simp
      · intro b _ hb
        simp [Set.indicator_of_notMem, Ne.symm hb]
    have hsum : ∑ i ∈ Finset.range n, f (s.obs i ω) < 0 := by
      change empiricalMean s f n ω < 0 at hn
      unfold empiricalMean at hn
      rw [smul_eq_mul] at hn
      by_contra! hh
      exact (not_lt_of_ge (mul_nonneg (inv_nonneg.mpr (by positivity)) hh)) hn
    have hsum' : ∑ i : Fin n, Real.log (q (s.obs i ω) / p (s.obs i ω)) < 0 := by
      rw [← Fin.sum_univ_eq_sum_range (f := fun i : ℕ ↦ f (s.obs i ω))] at hsum
      convert hsum using 1
      apply Finset.sum_congr rfl
      intro i _
      exact (he _ (hw _)).symm
    have hposp : 0 < massLikelihood (fun i : Fin n ↦ s.obs i ω) truth :=
      Finset.prod_pos fun i _ ↦ hp _ (hw i)
    have hposq : 0 < massLikelihood (fun i : Fin n ↦ s.obs i ω) candidate :=
      Finset.prod_pos fun i _ ↦ hq _ (hw i)
    apply (Real.strictMonoOn_log.lt_iff_lt hposq hposp).mp
    change Real.log (∏ i : Fin n, q (s.obs i ω)) < Real.log (∏ i : Fin n, p (s.obs i ω))
    rw [Real.log_prod (s := Finset.univ) (f := fun i : Fin n ↦ q (s.obs i ω))
        (fun i _ ↦ (hq _ (hw i)).ne'),
      Real.log_prod (s := Finset.univ) (f := fun i : Fin n ↦ p (s.obs i ω))
        (fun i _ ↦ (hp _ (hw i)).ne')]
    have hh : (∑ i : Fin n, Real.log (q (s.obs i ω) / p (s.obs i ω))) =
        (∑ i : Fin n, Real.log (q (s.obs i ω))) -
          ∑ i : Fin n, Real.log (p (s.obs i ω)) := by
      rw [← Finset.sum_sub_distrib]
      apply Finset.sum_congr rfl
      intro i _
      exact Real.log_div (hq _ (hw i)).ne' (hp _ (hw i)).ne'
    rw [hh] at hsum'
    exact sub_neg.mp hsum'
  · push Not at hq
    obtain ⟨a, ha, hqa⟩ := hq
    have hz : q a = 0 := le_antisymm hqa measureReal_nonneg
    have hoc := eventually_occupied s (measurableSet_singleton a) (hp a ha)
    filter_upwards [hstay, hoc] with ω hw ho
    filter_upwards [ho] with n hn
    obtain ⟨i, hi, hia⟩ := hn
    exact missing_atom_excluded _ truth candidate
      (Finset.prod_pos fun j _ ↦ hp _ (hw j)) a
      ⟨⟨i, Finset.mem_range.mp hi⟩, hia⟩ hz

omit [IsProbabilityMeasure P] in
/-- On a literal finite grid, all likelihood maximizers eventually agree with
the truth on its support, including possible coefficient aliases. -/
theorem finite_grid_recovery [MeasurableSingletonClass A] [Countable A]
    (truth : ProbabilityMeasure A) (s : IIDSample P (truth : Measure A))
    (F : Finset A) (hp : ∀ a ∈ F, 0 < (truth : Measure A).real {a})
    (hsupport : (truth : Measure A).real F = 1)
    (C : Finset (ProbabilityMeasure A)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ C,
      (∃ a ∈ F, (truth : Measure A).real {a} ≠ (q : Measure A).real {a}) →
      massLikelihood (fun i : Fin n ↦ s.obs i ω) q <
      massLikelihood (fun i : Fin n ↦ s.obs i ω) truth := by
  classical
  induction C using Finset.induction_on with
  | empty => simp
  | @insert q C hq ih =>
    by_cases he : ∃ a ∈ F, (truth : Measure A).real {a} ≠ (q : Measure A).real {a}
    · have h := finite_support_competitor truth q s F hp hsupport he
      filter_upwards [h, ih] with ω hw hC
      filter_upwards [hw, hC] with n hn hCn
      intro r hr hrne
      rcases Finset.mem_insert.mp hr with rfl | hr
      · exact hn
      · exact hCn r hr hrne
    · filter_upwards [ih] with ω hC
      filter_upwards [hC] with n hCn
      intro r hr hrne
      rcases Finset.mem_insert.mp hr with rfl | hr
      · exact (he hrne).elim
      · exact hCn r hr hrne

/-- Agreement on the finite true support determines the entire law,
even for a competitor with potentially unbounded support. -/
theorem finite_support_identifies_law [MeasurableSingletonClass A] [Countable A]
    (p q : ProbabilityMeasure A) (F : Finset A)
    (hp : (p : Measure A).real F = 1)
    (he : ∀ a ∈ F, (p : Measure A).real {a} = (q : Measure A).real {a}) :
    p = q := by
  classical
  have hq : (q : Measure A).real F = 1 := by
    rw [← sum_measureReal_singleton, ← hp, ← sum_measureReal_singleton]
    exact Finset.sum_congr rfl (fun a ha ↦ (he a ha).symm)
  have hz (μ : ProbabilityMeasure A) (hμ : (μ : Measure A).real F = 1) :
      (μ : Measure A) (↑F : Set A)ᶜ = 0 := by
    have h := probReal_compl_eq_one_sub (μ := (μ : Measure A)) F.measurableSet
    rw [hμ,sub_self] at h
    rw [← ENNReal.ofReal_toReal (measure_ne_top _ _), ← measureReal_def, h, ENNReal.ofReal_zero]
  apply ProbabilityMeasure.toMeasure_injective
  apply Measure.ext_of_measureReal_singleton
  intro a
  by_cases ha : a ∈ F
  · exact he a ha
  · have hs : ({a} : Set A) ⊆ (↑F : Set A)ᶜ := by
      simpa using ha
    have hpz := measure_mono_null hs (hz p hp)
    have hqz := measure_mono_null hs (hz q hq)
    simp [measureReal_def,hpz,hqz]

/-- Restricting a joint maximizer to the true integer cell gives a nuisance
maximizer, with failure probability bounded by the joint fit and cell errors.
This is the interface to any held-cell regular theorem. -/
theorem nuisance_maximizes_of_cell_recovery {K E : Type*} [MeasurableSpace K] [MeasurableSpace E]
    (s : IIDSample P μ) (ℓ : A → K × E → ℝ) (D : Set (K × E))
    (k : K) (m : EstimatorSequence Ω (K × E))
    (hmax : MaximizesInProbability s ℓ D m)
    (hcell : Tendsto (fun n ↦ P {ω | (m.estimate n ω).1 ≠ k}) atTop (𝓝 0)) :
    MaximizesInProbability s (fun x e ↦ ℓ x (k,e)) {e | (k,e) ∈ D}
      ⟨fun n ω ↦ (m.estimate n ω).2, fun n ↦ measurable_snd.comp (m.measurable_estimate n)⟩ := by
  unfold MaximizesInProbability at hmax ⊢
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (show Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ D ∧
      IsMaxOn (sampleLogLikelihood s ℓ n ω) D (m.estimate n ω))} +
      P {ω | (m.estimate n ω).1 ≠ k}) atTop (𝓝 0) from by
        simpa only [zero_add] using hmax.add hcell)
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  apply Eventually.of_forall
  intro n
  apply (measure_mono (t := {ω | ¬ (m.estimate n ω ∈ D ∧
      IsMaxOn (sampleLogLikelihood s ℓ n ω) D (m.estimate n ω))} ∪
      {ω | (m.estimate n ω).1 ≠ k}) ?_).trans (measure_union_le _ _)
  intro ω hbad
  by_contra h
  have hgood : m.estimate n ω ∈ D ∧ IsMaxOn (sampleLogLikelihood s ℓ n ω) D (m.estimate n ω) :=
    not_not.mp (fun hn ↦ h (Or.inl hn))
  have hk : (m.estimate n ω).1 = k := not_not.mp (fun hn ↦ h (Or.inr hn))
  have he : (k,(m.estimate n ω).2) = m.estimate n ω := Prod.ext hk.symm rfl
  apply hbad
  refine ⟨?_,?_⟩
  · change (k,(m.estimate n ω).2) ∈ D
    rw [he]
    exact hgood.1
  · intro e heD
    change sampleLogLikelihood s ℓ n ω (k,e) ≤
      sampleLogLikelihood s ℓ n ω (k,(m.estimate n ω).2)
    rw [he]
    exact hgood.2 heD

end Asymptotics.Lattice
end
