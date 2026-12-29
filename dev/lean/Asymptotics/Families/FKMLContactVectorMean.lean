module

public import Asymptotics.Families.FKMLContactTripleScaleMean
public import Asymptotics.Families.FKMLContactRegularVector
public import Asymptotics.Families.FKMLContactShiftFit
import Asymptotics.Families.FKMLContactScaleCore
import Asymptotics.Families.FKMLContactScaleMean
import Mathlib.Tactic

set_option linter.style.header false

/-! # Mean location score after pinning location

Issue #142. On each compact core the shifts are uniformly small.
The square-integrable score envelope controls both tails, including
observations at the fitted endpoint.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector
open Triple

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t R ε : ℝ}

set_option maxHeartbeats 900000 in
theorem location_mean_shift (ht : t ∈ Ico (-1:ℝ) (1/2)) (_hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ m ∈ Icc 0 (R/(n:ℝ)), ∀ u,
      Regular.ShiftSample (fun j ↦ s.obs j w) u t m n →
      |(∑ j ∈ Finset.range n, locationScore 1 t (u j)) - n/2| ≤ n*ε := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have he' : 0 < ε/3 := by positivity
  obtain ⟨S,hS,hi,hb⟩ := score_envelope ht
  let B := fun p ↦ 4*|S p|
  obtain ⟨d,hd,_,hT⟩ := tail_mean s (B:=B) (by unfold B; fun_prop)
    ((hi.integrable (by norm_num)).abs.const_mul 4) (fun p ↦ by unfold B; positivity) he'
  have hc : ContinuousOn (locationScore 1 t) (core (d/2)) := by
    intro p hp
    have hp₀ : 0 < p := (half_pos hd).trans_le hp.1
    have hp₁ : 0 < 1-p := by linarith [hp.2]
    refine ContinuousAt.continuousWithinAt ?_
    unfold locationScore contribution
    simp only [sub_self,rpow_zero,zero_mul,zero_div,sub_zero]
    fun_prop (disch := first | left; positivity | positivity)
  obtain ⟨δ,hδ,hc'⟩ := Metric.uniformContinuousOn_iff.mp
    (isCompact_Icc.uniformContinuousOn_of_continuous hc) (ε/3) he'
  have hm : Measurable (locationScore 1 t) := by
    unfold locationScore contribution
    fun_prop
  have hi₀ := (location_memLp ht.2).integrable (by norm_num)
  have hl := s.empiricalMean_tendsto_ae hm hi₀
  have hloc : ∫ p, locationScore 1 t p ∂unitLaw = 1/2 := by
    have ha := anchored_mean ht
    unfold anchoredScore at ha
    rw [integral_add hi₀ (scale_integrable ht'),scale_mean ht'] at ha
    linarith
  have hsmall := (tendsto_const_nhds (x:=R)).div_atTop
    (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [hT,hl] with w hw hlim
  rw [hloc] at hlim
  filter_upwards [hw,Metric.tendsto_nhds.mp hlim (ε/3) he',
    hsmall.eventually_lt_const (lt_min hδ (half_pos hd)),eventually_gt_atTop 0]
    with n hT' hmean hsmall' hn m hm' u hu
  have hn' : 0 < (n:ℝ) := by positivity
  have htail := hT' d le_rfl
  rw [empiricalMean,smul_eq_mul,inv_mul_lt_iff₀ hn'] at htail
  rw [Real.dist_eq,empiricalMean,smul_eq_mul] at hmean
  have hbase := mul_le_mul_of_nonneg_left hmean.le hn'.le
  rw [← abs_of_pos hn',← abs_mul,abs_of_pos hn',mul_sub,mul_inv_cancel_left₀ hn'.ne'] at hbase
  let f := locationScore 1 t
  have hlocal (i : ℕ) (hi : i < n) :
      |f (u i) - f (s.obs i w)| ≤ ε/3 + outside d B (s.obs i w) := by
    obtain ⟨hp,hi,_,hup,hpm⟩ := hu i hi
    obtain ⟨hδ',hd'⟩ := lt_min_iff.mp (hpm.trans_lt (hm'.2.trans_lt hsmall'))
    by_cases hpi : s.obs i w ∈ core d
    · rw [outside,indicator_of_notMem (notMem_compl_iff.mpr hpi),add_zero]
      have hu' : u i ∈ core (d/2) := ⟨by linarith [hpi.1],by linarith [hpi.2]⟩
      have hp' : s.obs i w ∈ core (d/2) := ⟨by linarith [hpi.1],by linarith [hpi.2]⟩
      simpa [Real.dist_eq,f] using (hc' _ hu' _ hp' (by
        rw [Real.dist_eq,abs_sub_comm,abs_of_nonneg (sub_nonneg.mpr hup)]
        exact hδ')).le
    rw [outside,indicator_of_mem (mem_compl hpi)]
    have h₁ := (hb _ hp _ hi hup)
    have h₂ := (hb _ hp _ ⟨hp.1.le,hp.2⟩ le_rfl)
    apply (abs_sub _ _).trans
    unfold f B
    have aux (x : ℝ) (ha : |anchoredScore t x| ≤ S (s.obs i w) ∧
        |scaleScore 1 t x| ≤ S (s.obs i w)) :
        |locationScore 1 t x| ≤ S (s.obs i w) + S (s.obs i w) := by
      simpa [anchoredScore] using (abs_sub (anchoredScore t x) (scaleScore 1 t x)).trans
        (add_le_add ha.1 ha.2)
    linarith [le_abs_self (S (s.obs i w)),aux _ h₁,aux _ h₂]
  have hsum := (Finset.abs_sum_le_sum_abs _ (Finset.range n)).trans
    (Finset.sum_le_sum (fun i hi ↦ hlocal i (Finset.mem_range.mp hi)))
  rw [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,
    nsmul_eq_mul] at hsum
  unfold f at hsum
  rw [abs_le] at hsum hbase ⊢
  constructor <;> linarith

end Asymptotics.FKMLContact.Vector
