module

public import Asymptotics.Confine.Basic
public import Mathlib.Analysis.Convex.Function

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics

variable {Ω X E : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
  [NormedAddCommGroup E] [NormedSpace ℝ E]

/-- A positive-margin sphere exclusion for a concave likelihood extends
to every escaping parameter, with the same margin. -/
theorem excludes_outside_ball_of_concave (s : IIDSample P ν)
    {L : X → E → ℝ} {D : Set E} {p : E} (hp : p ∈ D)
    (hconc : ∀ x, ConcaveOn ℝ D (L x)) {r δ : ℝ} (hr : 0 < r) (hδ : 0 < δ)
    (hE : Excludes P (meanGap s L p) (D ∩ Metric.sphere p r) δ) :
    Excludes P (meanGap s L p) (D ∩ {q | r ≤ dist q p}) δ := by
  obtain ⟨G,hG,hbound⟩ := hE
  refine ⟨G,hG,?_⟩
  intro n w hw q hq
  have hd : r ≤ ‖q-p‖ := by simpa [dist_eq_norm] using hq.2
  let t := r/‖q-p‖
  have ht : 0 < t := div_pos hr (hr.trans_le hd)
  have ht1 : t ≤ 1 := (div_le_one₀ (hr.trans_le hd)).mpr hd
  let z := (1-t) • p+t • q
  have hzD : z ∈ D := (hconc (s.obs 0 w)).1 hp hq.1 (sub_nonneg.mpr ht1) ht.le (by ring)
  have hz : dist z p = r := by
    rw [dist_eq_norm]
    have he : z-p = t • (q-p) := by
      dsimp [z]
      rw [sub_smul,one_smul,smul_sub]
      abel
    rw [he,norm_smul,Real.norm_of_nonneg ht.le]
    exact div_mul_cancel₀ _ (hr.trans_le hd).ne'
  have hstrict := hbound n w hw z ⟨hzD,Metric.mem_sphere.mpr hz⟩
  have hpt (i : ℕ) : (1-t)*L (s.obs i w) p+t*L (s.obs i w) q ≤ L (s.obs i w) z := by
    simpa [z,smul_eq_mul] using
      (hconc (s.obs i w)).2 hp hq.1 (sub_nonneg.mpr ht1) ht.le (by ring)
  have hsum := Finset.sum_le_sum (s:=Finset.range n) (fun i _ ↦ hpt i)
  simp only [Finset.sum_add_distrib,← Finset.mul_sum] at hsum
  have hm := mul_le_mul_of_nonneg_left hsum (inv_nonneg.mpr (Nat.cast_nonneg n : 0 ≤ (n:ℝ)))
  have hgap : meanGap s L p n w z ≤ t*meanGap s L p n w q := by
    unfold meanGap empiricalMean
    simp only [smul_eq_mul]
    nlinarith only [hm]
  by_contra! hq'
  have hh := mul_le_mul_of_nonneg_left hq' ht.le
  have hh' := mul_le_mul_of_nonneg_right ht1 hδ.le
  linarith

end Asymptotics

end
