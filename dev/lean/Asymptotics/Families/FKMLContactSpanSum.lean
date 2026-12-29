module

public import Asymptotics.Families.FKMLContactSpanError
import all Asymptotics.Families.FKMLContactProfileSum
import all Asymptotics.Families.FKMLContactLeftNoiseLimit
import Mathlib.Tactic

set_option linter.style.header false

/-! # The score for the opposite shift at a fixed contact shape -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t k : ℝ}

omit [IsProbabilityMeasure P] in
theorem span_observation {H a e : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1)
    {n : ℕ} {w : Ω} (hn : 0 < n) (hu : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (he : e = fixedEdge s t n w) (hf : openAt s t n w H)
    (ha : a ∈ Icc (1/2:ℝ) 1) (hs : 0 < spanScale t e H a) {j : ℕ} (hj : j < n) :
    ∃ v ∈ Ioo (0:ℝ) 1, spanScale t e H a * gap t a (1-v) = 1+H-t*(gap 1 t (s.obs j w)-1) ∧
      HasDerivAt (fun y ↦ log (density ((leftGaps s 1 t).obs j w) (spanChart t e y a)))
        (spanScore a t v/spanRatio t e H) H := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hmin : sampleMin (leftGaps s 1 t) n w ≤ (leftGaps s 1 t).obs j w := by
    rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne')]
    exact Finset.inf'_le _ (Finset.mem_range.mpr hj)
  have hx : e < (leftGaps s 1 t).obs j w :=
    he.trans_lt ((sub_lt_self _ (margin_mem hn).1).trans_le hmin)
  have hgap : (leftGaps s 1 t).obs j w = gap 1 t (s.obs j w) := by
    change gap 1 t (inside (s.obs j w)) = _
    rw [inside,ite_eq_left (hu j)]
  have hr : t*((leftGaps s 1 t).obs j w-1) < 1+H := by
    have h := contact_gap_complement ht0 (1-s.obs j w)
    rw [sub_sub_cancel] at h
    rw [hgap]
    linarith [hf j hj]
  obtain ⟨v,hv,_,_,hg,hd,_⟩ := span_deriv ⟨ht0,ht.2⟩ ⟨by linarith [ha.1],ha.2⟩ hs hx hr
  rw [hgap] at hg
  refine ⟨v,hv,hg,?_⟩
  rw [spanScore,spanRatio,div_div_div_cancel_right₀ (by positivity : (1:ℝ)+t ≠ 0)]
  exact hd

theorem span_sum (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) 1) :
    ∃ D > (0:ℝ), ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let e := fixedEdge s t n w
      ∀ a ∈ Icc (1/2:ℝ) 1, ∀ H, openAt s t n w H → spanDistance a e H ≤ δ →
      ∃ σ ∈ Icc (1/2:ℝ) 2, ∃ U : ℝ,
        HasDerivAt (fun y ↦ realTotal s t n w (spanChart t e y a)) (U/σ) H ∧
        |U - rawPole s t n w H - ∑ j ∈ Finset.range n, spanNoise t (s.obs j w)| ≤
          D*n*spanDistance a e H +
          k*(∑ j ∈ Finset.range n, |poleTerm t 1 (1-s.obs j w) H-basePole t 1 (1-s.obs j w)|) := by
  obtain ⟨B,hB,hw⟩ := weights s ht
  obtain ⟨C,hC,r,hr,hc⟩ := span_error ht hk
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  refine ⟨C*B,by positivity,min r (1/256),by positivity,?_⟩
  filter_upwards [hw,hp,highProbability_atTop P (eventually_gt_atTop 0)] with i hb hu hn
  intro n w e a ha H hf hs
  obtain ⟨hσ,_,hσ'⟩ := span_geometry ht ha le_rfl (le_min_iff.mp hs).2
  have hpos := lt_of_lt_of_le (by norm_num : (0:ℝ)<1/2) hσ.1
  have h (j : ℕ) (hj : j < n) := span_observation s ht hn hu (e:=e) rfl hf ha hpos hj
  choose! v hv hg hd using h
  refine ⟨_,hσ',∑ j ∈ Finset.range n, spanScore a t (v j),?_,?_⟩
  · rw [Finset.sum_div]
    exact HasDerivAt.fun_sum (fun j hj ↦ hd j (Finset.mem_range.mp hj))
  have hh := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun j hj ↦
    hc ha (le_min_iff.mp hs).1 (hu j) (hv j (Finset.mem_range.mp hj))
      (hg j (Finset.mem_range.mp hj)))
  rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,Finset.sum_add_distrib,
    ← Finset.sum_mul,← Finset.mul_sum,← Finset.mul_sum] at hh
  apply hh.trans
  have hd0 : 0 ≤ spanDistance a e H := by
    unfold spanDistance
    linarith [ha.2,abs_nonneg e,abs_nonneg H]
  apply add_le_add_left
  apply mul_le_mul_of_nonneg_right _ hd0
  rw [mul_assoc]
  apply mul_le_mul_of_nonneg_left _ hC.le
  refine le_trans (Finset.sum_le_sum fun j _ ↦ ?_) hb.1
  apply le_mul_of_one_le_left
  · rw [opposite_contact_gap]
    have hh' := sub_pos.mpr (hu j).2
    have ht' : 0 < t := by linarith [ht.1]
    positivity
  unfold W
  exact one_le_pow₀ (by linarith [abs_nonneg (log (s.obs j i.2)),abs_nonneg (log (1-s.obs j i.2))])

end Asymptotics.FKMLContact
