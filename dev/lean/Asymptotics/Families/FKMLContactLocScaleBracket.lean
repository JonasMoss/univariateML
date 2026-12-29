module

public import Asymptotics.Families.FKMLContactLocScale
public import Asymptotics.Families.FKMLContactRegularLocScaleSlope
import Mathlib.Tactic

set_option linter.style.header false

/-! # Bracketing a profiled FKML scale by fixed trials, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Threshold
namespace Asymptotics.FKMLContact

section

variable {r : ℝ} (hr : r ∈ Ico (-1:ℝ) 1)

include hr in
theorem loc_scale_cdf {v : ℝ} (hv : v ∈ Ico (0:ℝ) 1) :
    cdfGap 1 r (gap 1 r v) = v := by
  rcases hv.1.eq_or_lt with h|h
  · subst v
    have he : gap 1 r 0 = 0 := by rw [← true_gap one_pos]; simp [physical,trueParam,tail]
    rw [he,cdfGap,measureReal_def,measure_eq_zero_iff_ae_notMem.mpr]
    · simp
    filter_upwards [gap_pos_ae one_pos ⟨hr.1,hr.2.le⟩] with x hx
    exact hx.not_ge
  exact gap_cdf_eq one_pos r ⟨h,hv.2⟩

private theorem gap_nonneg {v : ℝ} (hv : v ∈ Ico (0:ℝ) 1) (r : ℝ) : 0 ≤ gap 1 r v := by
  rcases hv.1.eq_or_lt with h|h
  · subst v
    rw [← true_gap one_pos]
    simp [physical,trueParam,tail]
  have hu := shifted_lt (r:=r) (d:=0) (show v ∈ Ioo (0:ℝ) 1 from ⟨h,hv.2⟩)
  rw [shifted_physical,zero_add] at hu
  exact hu.le

include hr in
private theorem compare_gap (hmono : StrictMonoOn (anchoredScore r) (Ico (0:ℝ) 1))
    {u v : ℝ} (hu : u ∈ Ico (0:ℝ) 1) (hv : v ∈ Ico (0:ℝ) 1) (h : gap 1 r u ≤ gap 1 r v) :
    anchoredScore r u ≤ anchoredScore r v := by
  apply hmono.monotoneOn hu hv
  rw [← loc_scale_cdf hr hu,← loc_scale_cdf hr hv]
  exact measureReal_mono (Iic_subset_Iic.mpr h)

private theorem clipped_mono {a b x y z : ℝ} (ha : 0 < a) (hb : 0 < b) (hab : a ≤ b) (hyz : y ≤ z) :
    max 0 ((x-z)/b) ≤ max 0 ((x-y)/a) := by
  refine max_le (le_max_left _ _) ?_
  by_cases h : x ≤ z
  · exact (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr h) hb.le).trans
      (le_max_left _ _)
  exact (div_le_div₀ (sub_nonneg.mpr (hyz.trans (le_of_not_ge h))) (sub_le_sub_left hyz x)
    ha hab).trans (le_max_right _ _)

end

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1:ℝ) 1) {n : ℕ} (hn : 0 < n) {w : Ω}
    {q : Chart} (hq : q ∈ holds r locScale) (hm : IsMaxOn (logTotal s r n w) (holds r locScale) q)
    {σ d : ℝ} (hσ : 0 < σ) {v : ℕ → ℝ}

theorem loc_scale_min_nonneg (s : IIDSample P unitLaw) (hr : r ∈ Ico (-1:ℝ) 1)
    (hn : 0 < n) : 0 ≤ sampleMin (leftGaps s 1 r) n w := by
  have hne := Finset.nonempty_range_iff.mpr hn.ne'
  rw [sampleMin,dite_eq_left hne,Finset.le_inf'_iff]
  intro j _
  exact (rpow_pos_of_pos (inside_mem (s.obs j w)).1 _).le.trans
    (power_le_gap one_pos ⟨hr.1,hr.2.le⟩ ⟨(inside_mem _).1.le,(inside_mem _).2⟩)

include hr hn hq hm in
private theorem loc_scale_fitted :
    ∃ u : ℕ → ℝ, (∀ j < n, u j ∈ Ico (0:ℝ) 1 ∧ gap 1 r (u j) =
      max 0 (((leftGaps s 1 r).obs j w - sampleMin (leftGaps s 1 r) n w)/q.1.2)) ∧
      ∑ j ∈ Finset.range n, anchoredScore r (u j) = 0 := by
  obtain ⟨hp,u,hu,hs⟩ := loc_scale_stationary s hr hn hq hm
  refine ⟨u,fun j hj ↦ ⟨(hu j hj).1,?_⟩,hs⟩
  have he : anchored r q.1.2 (q.1.1-q.1.2) = q := by
    simp [anchored,Prod.ext_iff,hq.2.2.2.1 rfl,hq.2.2.2.2 rfl]
  have hi := (hu j hj).2
  rw [← he,anchored_physical] at hi
  rw [← hp,← hi,add_sub_cancel_left,mul_div_cancel_left₀ _ hq.1.1.ne',
    max_eq_right (gap_nonneg (hu j hj).1 r)]

include hr hn hq hm hσ in
theorem loc_scale_lower (hd : sampleMin (leftGaps s 1 r) n w ≤ d)
    (hv : ∀ j < n, v j ∈ Ico (0:ℝ) 1 ∧
      gap 1 r (v j) = max 0 (((leftGaps s 1 r).obs j w - d)/σ))
    (hsum : 0 < ∑ j ∈ Finset.range n, anchoredScore r (v j)) : σ < q.1.2 := by
  obtain ⟨u,hu,hs⟩ := loc_scale_fitted s hr hn hq hm
  by_contra! he
  apply hsum.not_ge
  rw [← hs]
  refine Finset.sum_le_sum fun j hj ↦ ?_
  have hj' := Finset.mem_range.mp hj
  apply compare_gap hr (anchored_mono hr) (hv j hj').1 (hu j hj').1
  rw [(hv j hj').2,(hu j hj').2]
  exact clipped_mono hq.1.1 hσ he hd

include hr hn hq hm hσ in
theorem loc_scale_upper (hd : d ≤ sampleMin (leftGaps s 1 r) n w)
    (hv : ∀ j < n, v j ∈ Ico (0:ℝ) 1 ∧
      gap 1 r (v j) = max 0 (((leftGaps s 1 r).obs j w - d)/σ))
    (hsum : ∑ j ∈ Finset.range n, anchoredScore r (v j) < 0) : q.1.2 < σ := by
  obtain ⟨u,hu,hs⟩ := loc_scale_fitted s hr hn hq hm
  by_contra! he
  apply hsum.not_ge
  rw [← hs]
  refine Finset.sum_le_sum fun j hj ↦ ?_
  have hj' := Finset.mem_range.mp hj
  apply compare_gap hr (anchored_mono hr) (hu j hj').1 (hv j hj').1
  rw [(hv j hj').2,(hu j hj').2]
  exact clipped_mono hσ hq.1.1 he hd

end Asymptotics.FKMLContact
