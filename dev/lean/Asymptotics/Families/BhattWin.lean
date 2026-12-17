module

public import Asymptotics.Families.BhattClosed

set_option linter.style.header false

/-! # Comparing a closed Bhattacharjee fit with all competitors

A strict improvement is witnessed by a positive-noise competitor, even
if the original improvement uses a uniform interval with endpoint ties.
This makes the winning relation relatively closed.

## Deviations

Half-width is free and the hard interval is inclusive.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory UnivariateML.SkewLSGaussian
namespace Asymptotics.BhattClosed
open Bhatt (Param fitDensity fitDomain)

def win (held : Bool) (m : ℝ) {n : ℕ} (x : Fin n → ℝ) (q : Param) : Prop :=
  q ∈ chart held m ∧ ∀ p ∈ chart held m, (∏ i, density (x i) p) ≤ ∏ i, density (x i) q

variable {held : Bool} {m : ℝ} {n : ℕ} {x : Fin n → ℝ} {q : Param}

theorem win.prod_pos (hw : win held m x q) : 0 < ∏ i, density (x i) q := by
  have hs : (0,m,1) ∈ chart held m := by simp [chart,D]
  apply lt_of_lt_of_le _ (hw.2 _ hs)
  apply Finset.prod_pos
  intro i _
  rw [density_soft (by norm_num)]
  exact Bhatt.fitDensity_pos (by simp [fitDomain]) _

theorem win.pos (hw : win held m x q) (i : Fin n) : 0 < density (x i) q := by
  refine lt_of_le_of_ne' (density_nonneg hw.1.1 _) fun h ↦ hw.prod_pos.ne' ?_
  exact Finset.prod_eq_zero (Finset.mem_univ i) h

theorem win.log_le (hw : win held m x q) {p : Param} (hp : p ∈ chart held m)
    (hpos : ∀ i, 0 < density (x i) p) :
    ∑ i, log (density (x i) p) ≤ ∑ i, log (density (x i) q) := by
  rw [← log_prod (fun i _ ↦ (hpos i).ne'), ← log_prod (fun i _ ↦ (hw.pos i).ne')]
  exact log_le_log (Finset.prod_pos fun i _ ↦ hpos i) (hw.2 _ hp)

theorem win_of_soft (hq : q ∈ chart held m)
    (h : ∀ p ∈ chart held m, 0 < p.2.2 →
      (∏ i, density (x i) p) ≤ ∏ i, density (x i) q) : win held m x q := by
  refine ⟨hq, fun p hp ↦ ?_⟩
  rcases hp.1.2.1.eq_or_lt with hs | hs
  case inr => exact h _ hp hs
  have hr := width_pos hp.1 hs.symm
  by_cases hc : ∀ i, |x i - p.2.1| ≤ p.1
  · have he : (∏ i, density (x i) p) = (1/(2*p.1))^n := by
      simp_rw [density_hard hs.symm, ite_eq_left (hc _)]
      simp
    rw [he]
    refine Bhatt.moving_width_cover_competes x hr hc ?_
    intro a ha s hs'
    have hp' : (a,p.2.1,s) ∈ chart held m :=
      ⟨fit_subset ⟨ha.le,hs'⟩, hp.2⟩
    have hb := h _ hp' hs'
    simp_rw [density_soft (p := (a,p.2.1,s)) hs'] at hb
    rw [Bhatt.fitDensity_eq_likelihood x (a,p.2.1,s)]
    exact hb
  push Not at hc
  obtain ⟨i,hi⟩ := hc
  have hz : density (x i) p = 0 := by rw [density_hard hs.symm,ite_eq_right hi.not_ge]
  rw [Finset.prod_eq_zero (Finset.mem_univ i) hz]
  exact Finset.prod_nonneg (fun _ _ ↦ density_nonneg hq.1 _)

private theorem soft_cont {p : Param} (hs : 0 < p.2.2) :
    Continuous (fun y ↦ density y p) := by
  simp_rw [density_soft hs]
  by_cases h : p.1 = 0
  · simp only [fitDensity,h,ite_true]
    exact (Bhatt.phi_cont.comp (by fun_prop)).div_const _
  simp only [fitDensity,h,ite_false,Bhatt.density]
  exact ((cdf_continuous.comp (by fun_prop)).sub (cdf_continuous.comp (by fun_prop))).div_const _

theorem win_measurable (held : Bool) (m : ℝ) (n : ℕ) :
    MeasurableSet {z : (Fin n → ℝ) × Param | win held m z.1 z.2} := by
  let S : Set ((Fin n → ℝ) × Param) := univ ×ˢ chart held m
  have hS : MeasurableSet S := by
    apply MeasurableSet.univ.prod
    obtain ⟨U,Z,hu,hz,h⟩ := chart_locallyClosed held m
    rw [h]
    exact hu.measurableSet.inter hz.measurableSet
  let L (z : S) (p : Param) : ℝ := ∏ i, density (z.val.1 i) p
  let F (z : S) : EReal := L z z.val.2
  have hu : UpperSemicontinuous F := upperSemicontinuousOn_iff_restrict.mpr
    (upperSemicontinuousOn_product (K := chart held m)
      (fun _ hp ↦ density_nonneg hp.1)
      (density_usc.mono (fun _ h ↦ ⟨h.1,h.2.1⟩)) n)
  have hc (p : Param) (hs : 0 < p.2.2) : Continuous (fun z : S ↦ L z p) :=
    continuous_finsetProd _ fun i _ ↦ (soft_cont hs).comp
      ((continuous_apply i).comp continuous_subtype_val.fst)
  have hclosed : IsClosed {z : S | win held m z.val.1 z.val.2} := by
    rw [← isOpen_compl_iff, isOpen_iff_mem_nhds]
    intro z hz
    have hi : ∃ p ∈ chart held m, 0 < p.2.2 ∧ L z z.val.2 < L z p := by
      by_contra! h
      exact hz (win_of_soft z.property.2 h)
    obtain ⟨p,hp,hs,hlt⟩ := hi
    obtain ⟨a, ha, hb⟩ := exists_between hlt
    have hf : ∀ᶠ y in 𝓝 z, F y < (a : EReal) := hu z _ (EReal.coe_lt_coe_iff.mpr ha)
    filter_upwards [hf, ((hc p hs).tendsto z).eventually (lt_mem_nhds hb)] with y hy hy'
    exact fun hm ↦ ((EReal.coe_lt_coe_iff.mp hy).trans hy').not_ge (hm.2 p hp)
  convert (MeasurableEmbedding.subtype_coe hS).measurableSet_image.mpr
    hclosed.measurableSet using 1
  ext z
  constructor
  · intro hz
    exact ⟨⟨z,mem_univ _,hz.1⟩,hz,rfl⟩
  · rintro ⟨w,hw,rfl⟩
    exact hw

#print axioms win_measurable

end Asymptotics.BhattClosed
end
