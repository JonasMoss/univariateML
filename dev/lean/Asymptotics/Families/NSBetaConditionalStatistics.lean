module

public import Asymptotics.Families.SupportConditionalLog
public import Asymptotics.Families.NSBetaConditionalFit
import all Asymptotics.Families.Beta

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.NSBetaConditionalStatistics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem no_ties {a b : ℝ} (s : IIDSample P (betaMeasure a b)) :
    ∀ᵐ w ∂P,Function.Injective (fun i ↦ s.obs i w) := by
  let ν := betaMeasure a b
  have hpair (i j : ℕ) (hij : i≠j) : ∀ᵐ w ∂P,s.obs i w≠s.obs j w := by
    let D := {z : ℝ × ℝ | z.1=z.2}
    have hD : MeasurableSet D := (isClosed_eq continuous_fst continuous_snd).measurableSet
    have hnull : (ν.prod ν) D=0 := by
      apply Measure.measure_prod_null_of_ae_null hD
      apply ae_of_all
      intro x
      have he : Prod.mk x ⁻¹' D={x} := by ext y; simp [D,eq_comm]
      change ν (Prod.mk x ⁻¹' D)=0
      rw [he]
      exact withDensity_absolutelyContinuous _ _ (measure_singleton x)
    have hi := (s.independent.indepFun hij).map_prod_eq_prod_map_map
      (s.law i).aemeasurable (s.law j).aemeasurable
    rw [(s.law i).map_eq,(s.law j).map_eq] at hi
    rw [ae_iff]
    simp only [not_not]
    rw [← hnull,← hi,Measure.map_apply_of_aemeasurable
      ((s.law i).aemeasurable.prodMk (s.law j).aemeasurable) hD]
    rfl
  have hall : ∀ᵐ w ∂P,∀ i j : ℕ,i≠j → s.obs i w≠s.obs j w := by
    apply ae_all_iff.mpr
    intro i
    apply ae_all_iff.mpr
    intro j
    by_cases h : i=j
    · exact ae_of_all _ fun _ hh ↦ False.elim (hh h)
    · exact (hpair i j h).mono fun _ hw _ ↦ hw
  exact hall.mono fun w hw i j h ↦ by by_contra h'; exact hw i j h' h

/-- Finite-sample left gap sum after shifting to the minimum and deleting
it. Real.log 0 = 0 permits an index-free measurable implementation. -/
noncomputable def leftSum {a b : ℝ} (s : IIDSample P (betaMeasure a b)) (n : ℕ) (w : Ω) :=
  (∑ i : Fin n,log (s.obs i w-Threshold.sampleMin s n w))-
    ((n:ℝ)-1)*log (1-Threshold.sampleMin s n w)

noncomputable def rightSum {a b : ℝ} (s : IIDSample P (betaMeasure a b)) :=
  NSBetaConditionalScore.conditionalSum s

theorem leftSum_measurable {a b : ℝ} (s : IIDSample P (betaMeasure a b)) (n : ℕ) :
    AEMeasurable (leftSum s n) P := by
  have hm := Threshold.aemeasurable_sampleMin s n
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ ((s.law (i:Fin n)).aemeasurable.sub hm).log).sub
    ((hm.const_sub 1).log.const_mul _)

theorem rightSum_measurable {a b : ℝ} (s : IIDSample P (betaMeasure a b)) (n : ℕ) :
    AEMeasurable (rightSum s n) P :=
  (Finset.aemeasurable_fun_sum _ fun i _ ↦ ((s.law i).aemeasurable.const_sub 1).log).sub
    (((Threshold.aemeasurable_sampleMin s n).const_sub 1).log.const_mul _)

theorem leftSum_eq {n : ℕ} (d : Fin n→ℝ) (j : Fin n) {m : ℝ}
    (hj : d j=m) (hm : m<1) (hd : ∀ i,i≠j → m<d i) :
    (∑ i ∈ Finset.univ.erase j,log ((d i-m)/(1-m))) =
      (∑ i,log (d i-m))-((n:ℝ)-1)*log (1-m) := by
  have hW := sub_pos.mpr hm
  have he (i : Fin n) (hi : i∈Finset.univ.erase j) :
      log ((d i-m)/(1-m))=log (d i-m)-log (1-m) :=
    Real.log_div (sub_pos.mpr (hd i (Finset.mem_erase.mp hi).1)).ne' hW.ne'
  rw [Finset.sum_congr rfl he,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_erase_of_mem (Finset.mem_univ j),Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    Nat.cast_sub (show 1≤n from Nat.succ_le_of_lt (Nat.zero_lt_of_lt j.isLt))]
  have hs := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i ↦ log (d i-m)) (Finset.mem_univ j)
  rw [hj,sub_self,log_zero,add_zero] at hs
  rw [hs]
  norm_num

/-- Convergence in measure of a sum of two vanishing real errors. -/
theorem add_zero_limit {X Y : ℕ→Ω→ℝ}
    (hX : TendstoInMeasure P X atTop (fun _ ↦ 0))
    (hY : TendstoInMeasure P Y atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n w ↦ X n w+Y n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at hX hY ⊢
  intro ε hε
  have H := (hX (ε/2) (by positivity)).add (hY (ε/2) (by positivity))
  rw [zero_add] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds H (fun _ ↦ bot_le)
  intro n
  apply (measure_mono ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra h
  have h1 : ‖X n w-0‖<ε/2 := lt_of_not_ge (fun h' ↦ h (Or.inl h'))
  have h2 : ‖Y n w-0‖<ε/2 := lt_of_not_ge (fun h' ↦ h (Or.inr h'))
  change ε≤‖X n w+Y n w-0‖ at hw
  simp only [sub_zero] at h1 h2 hw
  linarith [norm_add_le (X n w) (Y n w)]

theorem neg_zero_limit {X : ℕ→Ω→ℝ} (hX : TendstoInMeasure P X atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n w ↦ -X n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at hX ⊢
  simpa only [sub_zero,norm_neg] using hX

theorem leftShift_negligible {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha1 : a<2)
    (s : IIDSample P (betaMeasure a b)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*
      ((∑ i : Fin n,log (s.obs i w-Threshold.sampleMin s n w))-
        (∑ i : Fin n,log (s.obs i w))+log (Threshold.sampleMin s n w))) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasureBeta ha hb
  have he := NSBetaEdge.edge ha hb
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have H := SupportConditionalLog.deleted_change_negligible he.1 he.2 ha1 s (no_ties s) ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono_ae
  filter_upwards [NSBetaConditionalFit.beta_sample_good s hn] with w hw
  intro herr
  obtain ⟨j,hj,_,_⟩ := hw
  refine ⟨j,hj,?_⟩
  have hsum := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ log (s.obs i w-Threshold.sampleMin s n w)) (Finset.mem_univ j)
  rw [hj,sub_self,log_zero,add_zero] at hsum
  have hsum' := Finset.sum_erase_add (s:=Finset.univ) (f:=fun i : Fin n ↦ log (s.obs i w)) (Finset.mem_univ j)
  rw [hj] at hsum'
  rw [Finset.sum_sub_distrib,hsum]
  change ε≤‖(sqrt (n:ℝ))⁻¹*((∑ i : Fin n,log (s.obs i w-Threshold.sampleMin s n w))-
    (∑ i : Fin n,log (s.obs i w))+log (Threshold.sampleMin s n w))-0‖ at herr
  rw [sub_zero,Real.norm_eq_abs,← hsum'] at herr
  convert herr using 2 <;> ring

/-- Both sufficient statistic errors vanish at the regular scale; no
first inverse moment and no held-edge-shape restriction is used. -/
theorem left_error {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha1 : a≤1)
    (s : IIDSample P (betaMeasure a b)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*
      (leftSum s n w-∑ i : Fin n,log (s.obs i w))) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasureBeta ha hb
  have he := NSBetaEdge.edge ha hb
  have hbnd : ∀ᵐ x ∂betaMeasure a b,x≤1 := (Beta.beta_ae_interior a b).mono fun _ h ↦ h.2.le
  have hmin := SupportConditionalLog.deleted_min_log_negligible he.1 s hbnd
  have hwidth := NSBetaConditionalScore.widthLog_negligible ha hb (by linarith) s
  have hwidth' : TendstoInMeasure P (fun (n : ℕ) w ↦
      (sqrt (n:ℝ))⁻¹*((n:ℝ)-1)*log (1-Threshold.sampleMin s n w)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm] at hwidth ⊢
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hwidth ε hε)
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    intro w hw
    change ε≤‖sqrt (n:ℝ)*log (1-Threshold.sampleMin s n w)-0‖
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    have hn' : (1:ℝ)≤n := by exact_mod_cast hn
    have hc : 0≤(sqrt (n:ℝ))⁻¹*((n:ℝ)-1) := by positivity
    have hc' : (sqrt (n:ℝ))⁻¹*((n:ℝ)-1)≤sqrt (n:ℝ) := by
      rw [inv_mul_eq_div]
      apply (div_le_iff₀ hs).mpr
      rw [← pow_two,sq_sqrt (Nat.cast_nonneg n)]
      linarith
    change ε≤‖(sqrt (n:ℝ))⁻¹*((n:ℝ)-1)*log (1-Threshold.sampleMin s n w)-0‖ at hw
    rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_nonneg hc] at hw
    rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_nonneg hs.le]
    exact hw.trans (mul_le_mul_of_nonneg_right hc' (abs_nonneg _))
  have H := add_zero_limit (add_zero_limit (leftShift_negligible ha hb (by linarith) s)
    (neg_zero_limit hmin)) (neg_zero_limit hwidth')
  apply H.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) EventuallyEq.rfl
  unfold leftSum
  ring

theorem right_error {a b : ℝ} (ha : 0<a) (hb : 0<b) (ha2 : a<2)
    (s : IIDSample P (betaMeasure a b)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*
      (rightSum s n w-∑ i : Fin n,log (1-s.obs i w))) atTop (fun _ ↦ 0) := by
  have H := neg_zero_limit (NSBetaConditionalScore.widthLog_negligible ha hb ha2 s)
  apply H.congr' _ EventuallyEq.rfl
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply ae_of_all
  intro w
  unfold rightSum NSBetaConditionalScore.conditionalSum NSBetaConditionalScore.statistic
  dsimp only
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ log (1-s.obs i w))]
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  field_simp [hs.ne']
  ring_nf
  rw [sq_sqrt (Nat.cast_nonneg n)]
  ring

end Asymptotics.NSBetaConditionalStatistics
