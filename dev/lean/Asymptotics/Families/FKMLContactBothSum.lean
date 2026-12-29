module

public import Asymptotics.Families.FKMLContactBothError
import all Asymptotics.Families.FKMLContactProfileSum
import all Asymptotics.Families.FKMLContactLeftNoiseLimit
import Mathlib.Tactic

set_option linter.style.header false

/-! # The score for the opposite shift at two free shapes -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t k : ℝ}

omit [IsProbabilityMeasure P] in
theorem both_observation {H a σ e : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1)
    {n : ℕ} {w : Ω} (hn : 0 < n) (hu : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1)
    (he : e = fixedEdge s t n w) (hf : openAt s t n w H)
    (ha : a ∈ Icc (1/2:ℝ) 1) (hs : 0 < σ)
    (hb : farShape t e H a σ ∈ Ioo (0:ℝ) 1) {j : ℕ} (hj : j < n) :
    let b := farShape t e H a σ
    ∃ v ∈ Ioo (0:ℝ) 1, t*σ/b*gap b a v = gap t 1 (1-s.obs j w)+H ∧
      HasDerivAt (fun y ↦ log (density ((leftGaps s 1 t).obs j w) (bothChart t e y a σ)))
        ((-b*leftScore b a v)/(t*σ/b)) H := by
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
  obtain ⟨v,hv,_,hg,hd⟩ := both_deriv ⟨ht0,ht.2⟩ ⟨by linarith [ha.1],ha.2⟩ hs hb hx hr
  rw [hgap] at hg
  have h := contact_gap_complement ht0 (1-s.obs j w)
  rw [sub_sub_cancel] at h
  exact ⟨v,hv,by linarith only [h,hg],hd⟩

theorem both_sum (ht : t ∈ Ico (1/2:ℝ) 1) (hk : k ∈ Ioc (0:ℝ) 1) :
    ∃ D > (0:ℝ), ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let e := fixedEdge s t n w
      ∀ a ∈ Icc (1/2:ℝ) 1, ∀ σ H, openAt s t n w H → bothDistance a σ e H ≤ δ →
      ∃ ρ ∈ Icc (1/2:ℝ) 2, ∃ U : ℝ,
        HasDerivAt (fun y ↦ realTotal s t n w (bothChart t e y a σ)) (U/ρ) H ∧
        |U - rawPole s t n w H - ∑ j ∈ Finset.range n, bothNoise t (1-s.obs j w)| ≤
          D*n*bothDistance a σ e H +
          k*(∑ j ∈ Finset.range n, |poleTerm t 1 (1-s.obs j w) H-basePole t 1 (1-s.obs j w)|) := by
  obtain ⟨V,hV,hI,r,hr,hc⟩ := both_error ht hk
  obtain ⟨u,hu,hu'⟩ := both_geometry ht
  let B := |∫ p, V p ∂unitLaw|+1
  have hw := (orientedRight s).empiricalMean_highProbability hV hI one_pos
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ sample_interior s)
  refine ⟨B,by unfold B; positivity,min r u,by positivity,?_⟩
  filter_upwards [hw,hp,highProbability_atTop P (eventually_gt_atTop 0),
    fixed_nonneg s (show t ∈ Ico (-1:ℝ) 1 from ⟨by linarith [ht.1],ht.2⟩)] with i hmean hp' hn he
  intro n w e a ha σ H hf hs
  obtain ⟨hb,hρ,_,_,_,hσ⟩ := hu' a σ e H (le_min_iff.mp hs).2
  have hpos := lt_of_lt_of_le (by norm_num : (0:ℝ)<1/2) hσ.1
  let b := farShape t e H a σ
  have h (j : ℕ) (hj : j < n) := both_observation s ht hn hp' (e:=e) rfl hf ha hpos
    (show b ∈ Ioo (0:ℝ) 1 from ⟨lt_trans (by norm_num) hb.1,hb.2⟩) hj
  choose! v hv hg hd using h
  refine ⟨_,hρ,∑ j ∈ Finset.range n, -b*leftScore b a (v j),?_,?_⟩
  · rw [Finset.sum_div]
    exact HasDerivAt.fun_sum (fun j hj ↦ hd j (Finset.mem_range.mp hj))
  have hh := (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun j hj ↦
    hc (le_min_iff.mp hs).1 he ha.2 ⟨sub_pos.mpr (hp' j).2,sub_lt_self _ (hp' j).1⟩
      (hv j (Finset.mem_range.mp hj)) (hg j (Finset.mem_range.mp hj)))
  rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,Finset.sum_add_distrib,
    ← Finset.sum_mul,← Finset.mul_sum _ _ k] at hh
  apply hh.trans
  apply add_le_add_left
  apply mul_le_mul_of_nonneg_right _ (by unfold bothDistance; positivity)
  have hB : empiricalMean (orientedRight s) V n w ≤ B := by
    unfold B
    linarith only [(abs_lt.mp hmean).2,le_abs_self (∫ p, V p ∂unitLaw)]
  rw [empiricalMean,smul_eq_mul,inv_mul_le_iff₀ (by positivity : (0:ℝ) < i.1),mul_comm (i.1:ℝ)] at hB
  refine le_trans (Finset.sum_le_sum fun j _ ↦ ?_) hB
  simp only [w,orientedRight,inside,ite_eq_left (hp' j),le_refl]

end Asymptotics.FKMLContact
