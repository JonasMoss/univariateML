module

public import Asymptotics.Lattice.Leakage
import all Asymptotics.Lattice.Leakage
import Mathlib.MeasureTheory.Measure.Prod

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal ENNReal

namespace Asymptotics.SkellamLeakage

/-- The Skellam law as the difference of independent Poisson counts, including
the one-sided Poisson faces. -/
noncomputable def law (lam₁ lam₂ : ℝ≥0) : Measure ℤ :=
  ((poissonMeasure lam₁).prod (poissonMeasure lam₂)).map
    (fun z : ℕ × ℕ ↦ (z.1:ℤ)-(z.2:ℤ))

instance law_probability (lam₁ lam₂ : ℝ≥0) : IsProbabilityMeasure (law lam₁ lam₂) := by
  unfold law
  exact ⟨by rw [Measure.map_apply (by fun_prop) MeasurableSet.univ]; simp⟩

theorem poisson_pos_mass (t : ℝ≥0) : (poissonMeasure t).real (Ioi 0) = 1-Real.exp (-(t:ℝ)) := by
  rw [show (Ioi (0:ℕ)) = ({0}:Set ℕ)ᶜ by ext k; simp; omega,
    probReal_compl_eq_one_sub (measurableSet_singleton 0),poissonMeasure_real_singleton]
  simp

theorem poisson_two_tail (t : ℝ≥0) :
    (poissonMeasure t).real (Ici 2) ≤ (t:ℝ)^2 := by
  have h : (poissonMeasure t).real (Ici 2) = 1-(1+(t:ℝ))*Real.exp (-(t:ℝ)) := by
    rw [show (Ici (2:ℕ)) = ({0}∪{1})ᶜ by ext k; simp; omega,
      probReal_compl_eq_one_sub (MeasurableSet.of_discrete),
      measureReal_union (by simp : Disjoint ({0}:Set ℕ) {1}) (measurableSet_singleton 1),
      poissonMeasure_real_singleton,poissonMeasure_real_singleton]
    norm_num
    ring
  rw [h]
  have he := Real.add_one_le_exp (-(t:ℝ))
  have hh := mul_le_mul_of_nonneg_left (show 1-(t:ℝ) ≤ Real.exp (-(t:ℝ)) by linarith)
    (show 0 ≤ 1+(t:ℝ) by positivity)
  nlinarith

/-- Only a rare negative-side Poisson draw can create a negative observation.
The error in the one-leakage approximation is bounded by the probability of
two or more negative-side draws. -/
theorem leakage_bounds (lam t : ℝ≥0) :
    let L := (law lam t).real (Iio 0)
    Real.exp (-(lam:ℝ))*(1-Real.exp (-(t:ℝ))) ≤ L ∧
    L ≤ Real.exp (-(lam:ℝ))*(1-Real.exp (-(t:ℝ)))+(t:ℝ)^2 := by
  intro L
  let M := (poissonMeasure lam).prod (poissonMeasure t)
  let E : Set (ℕ × ℕ) := {z | z.1 < z.2}
  let A : Set (ℕ × ℕ) := ({0}:Set ℕ) ×ˢ Ioi (0:ℕ)
  let B : Set (ℕ × ℕ) := (univ:Set ℕ) ×ˢ Ici (2:ℕ)
  have hE : L = M.real E := by
    unfold L law
    rw [map_measureReal_apply (by fun_prop) measurableSet_Iio]
    congr 1
    ext z
    change ((z.1:ℤ)-(z.2:ℤ) < 0) ↔ z.1 < z.2
    omega
  have hA : M.real A = Real.exp (-(lam:ℝ))*(1-Real.exp (-(t:ℝ))) := by
    unfold M A
    rw [measureReal_def, Measure.prod_prod, ENNReal.toReal_mul, ← measureReal_def,
      ← measureReal_def,poissonMeasure_real_singleton,poisson_pos_mass]
    simp
  have hB : M.real B ≤ (t:ℝ)^2 := by
    unfold M B
    rw [measureReal_def,Measure.prod_prod,measure_univ,one_mul,← measureReal_def]
    exact poisson_two_tail t
  have hlow : A ⊆ E := by
    intro z hz
    have h := hz.1
    change z.1 = 0 at h
    change z.1 < z.2
    rw [h]
    exact hz.2
  have hup : E ⊆ A ∪ B := by
    intro z hz
    change z.1 < z.2 at hz
    by_cases h : z.1=0
    · left
      exact ⟨h,by change 0 < z.2; omega⟩
    · right
      exact ⟨mem_univ _,by change 2 ≤ z.2; omega⟩
  rw [hE,← hA]
  exact ⟨measureReal_mono hlow,(measureReal_mono hup).trans
    ((measureReal_union_le _ _).trans (add_le_add_right hB _))⟩

/-- At t=h/n the off-support intensity approaches e^{-lam}h with explicit
O(1/n) error in the mean of the rare-observation count. -/
theorem local_leakage_mean_bound (lam h : ℝ≥0) (n : ℕ) (hn : 0 < n) :
    |(n:ℝ)*(law lam (h/n)).real (Iio 0)-Real.exp (-(lam:ℝ))*(h:ℝ)| ≤ (h:ℝ)^2/n := by
  have hnR : 0 < (n:ℝ) := by exact_mod_cast hn
  let t : ℝ≥0 := h/n
  have ht : (t:ℝ)=(h:ℝ)/n := by simp [t]
  obtain ⟨hlo,hhi⟩ := leakage_bounds lam t
  have hupper : 1-Real.exp (-(t:ℝ)) ≤ (t:ℝ) := by
    linarith [Real.add_one_le_exp (-(t:ℝ))]
  have hlower : (t:ℝ)-(t:ℝ)^2 ≤ 1-Real.exp (-(t:ℝ)) := by
    have he : Real.exp (-(t:ℝ)) ≤ 1/(1+(t:ℝ)) := by
      rw [Real.exp_neg,one_div]
      exact inv_anti₀ (by positivity) (by simpa [add_comm] using Real.add_one_le_exp (t:ℝ))
    have hh : (t:ℝ)-(t:ℝ)^2 ≤ 1-1/(1+(t:ℝ)) := by
      have h := (div_le_iff₀ (by positivity : 0 < 1+(t:ℝ))).2
        (show (1:ℝ) ≤ (1-(t:ℝ)+(t:ℝ)^2)*(1+(t:ℝ)) by
          nlinarith [mul_nonneg t.coe_nonneg (sq_nonneg (t:ℝ))])
      linarith
    linarith
  have hE0 : 0 ≤ Real.exp (-(lam:ℝ)) := (Real.exp_pos _).le
  have hE1 : Real.exp (-(lam:ℝ)) ≤ 1 := Real.exp_le_one_iff.mpr (neg_nonpos.mpr lam.coe_nonneg)
  have hu := mul_le_mul_of_nonneg_left hupper hE0
  have hl := mul_le_mul_of_nonneg_left hlower hE0
  have hlow : Real.exp (-(lam:ℝ))*(t:ℝ)-(t:ℝ)^2 ≤ (law lam t).real (Iio 0) := by
    have hh := mul_le_mul_of_nonneg_right hE1 (sq_nonneg (t:ℝ))
    linarith
  have hhigh : (law lam t).real (Iio 0) ≤ Real.exp (-(lam:ℝ))*(t:ℝ)+(t:ℝ)^2 := by linarith
  apply abs_le.mpr
  have he : (n:ℝ)*(t:ℝ) = h := by rw [ht,mul_comm,div_mul_cancel₀ _ hnR.ne']
  have he2 : (n:ℝ)*(t:ℝ)^2 = (h:ℝ)^2/n := by rw [ht]; field_simp
  have h1 := mul_le_mul_of_nonneg_left hlow hnR.le
  have h2 := mul_le_mul_of_nonneg_left hhigh hnR.le
  change -( (h:ℝ)^2/n) ≤ (n:ℝ)*(law lam t).real (Iio 0)-Real.exp (-(lam:ℝ))*(h:ℝ) ∧ _
  constructor <;> nlinarith [he,he2]

noncomputable def intensity (lam h : ℝ≥0) : ℝ≥0 :=
  ⟨Real.exp (-(lam:ℝ))*(h:ℝ),by positivity⟩

/-- Compact-local rare-count experiment on the nonnegative Poisson face,
with positive nuisance fixed. -/
theorem local_escape_tv {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (lam h : ℝ≥0) (n : ℕ) (hn : 0 < n)
    (s : IIDSample P (law lam (h/n))) :
    Lattice.TVBound (P.map (fun ω ↦ ∑ i ∈ Finset.range n,
      Lattice.escapeMark (Ici (0:ℤ)) (s.obs i ω)))
      (poissonMeasure (intensity lam h))
      (((intensity lam h:ℝ)+(h:ℝ)^2/n)^2/n+(h:ℝ)^2/n) := by
  apply Lattice.escapeCount_uniform_bound s measurableSet_Ici n hn
    (intensity lam h) (intensity lam h) le_rfl _ (by positivity)
  change |(n:ℝ)*(law lam (h/n)).real (Ici (0:ℤ))ᶜ-(intensity lam h:ℝ)| ≤ _
  rw [compl_Ici]
  exact local_leakage_mean_bound lam h n hn

/-- Exchange of the two Poisson rates reflects the entire Skellam law. -/
theorem reflection (lam t : ℝ≥0) :
    law t lam = (law lam t).map Neg.neg := by
  unfold law
  rw [← Measure.prod_swap (μ := poissonMeasure lam) (ν := poissonMeasure t),
    Measure.map_map (by fun_prop) measurable_swap,Measure.map_map (by fun_prop) (by fun_prop)]
  congr 1
  funext z
  simp

theorem reflected_local_leakage_mean_bound (lam h : ℝ≥0) (n : ℕ) (hn : 0 < n) :
    |(n:ℝ)*(law (h/n) lam).real (Ioi 0)-Real.exp (-(lam:ℝ))*(h:ℝ)| ≤ (h:ℝ)^2/n := by
  rw [reflection, map_measureReal_apply (by fun_prop) measurableSet_Ioi,
    show Neg.neg ⁻¹' Ioi (0:ℤ) = Iio 0 by ext j; simp]
  exact local_leakage_mean_bound lam h n hn

theorem reflected_local_escape_tv {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (lam h : ℝ≥0) (n : ℕ) (hn : 0 < n)
    (s : IIDSample P (law (h/n) lam)) :
    Lattice.TVBound (P.map (fun ω ↦ ∑ i ∈ Finset.range n,
      Lattice.escapeMark (Iic (0:ℤ)) (s.obs i ω)))
      (poissonMeasure (intensity lam h))
      (((intensity lam h:ℝ)+(h:ℝ)^2/n)^2/n+(h:ℝ)^2/n) := by
  apply Lattice.escapeCount_uniform_bound s measurableSet_Iic n hn
    (intensity lam h) (intensity lam h) le_rfl _ (by positivity)
  change |(n:ℝ)*(law (h/n) lam).real (Iic (0:ℤ))ᶜ-(intensity lam h:ℝ)| ≤ _
  rw [compl_Iic]
  exact reflected_local_leakage_mean_bound lam h n hn

end Asymptotics.SkellamLeakage
end
