module

public import Asymptotics.Families.ParetoClanUnitNegativeScore
public import Asymptotics.Families.ParetoClanConditionalUnitFit
import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.ParetoClanUnitRetainedScore
open ParetoClanMixed ParetoClanCriticalJoint ParetoClanEdgeScore ParetoClanConditionalUnitContrast
open ParetoClanUnitNegativeScore
local notation "V" => GB2.Parameter
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def allScore (q : V) (x : ℝ) := GB2.score (log x) q

noncomputable def retainedScore (q : V) {n : ℕ} (d : Fin n→ℝ) (j : Fin n) (t : ℝ) :=
  (sqrt (n:ℝ))⁻¹•∑ i∈Finset.univ.erase j,GB2.score (log (d i+t)) q

set_option maxHeartbeats 400000 in
theorem mean_score_bound {p : V} (hp : p∈GB2.domain)
    (s : IIDSample P (GB2.law p)) (n : ℕ) (w : Ω) {r δ : ℝ}
    (hr : 0<r) (hD : Metric.closedBall p r⊆GB2.domain)
    (H : ∀ q∈Metric.closedBall p r,
      ‖empiricalMean s (fun x ↦ GB2.hessian x q) n w+op (GB2.information p)‖≤δ)
    {q : V} (hq : q∈Metric.closedBall p r) :
    ‖empiricalMean s (fun x ↦ GB2.score x q) n w-empiricalMean s (fun x ↦ GB2.score x p) n w+
      op (GB2.information p) (q-p)‖≤δ*‖q-p‖ := by
  let J := op (GB2.information p)
  let R (q : V) := empiricalMean s (fun x ↦ GB2.score x q) n w-
    empiricalMean s (fun x ↦ GB2.score x p) n w+J (q-p)
  have hd (q : V) (hq : q∈Metric.closedBall p r) :
      HasFDerivAt R (empiricalMean s (fun x ↦ GB2.hessian x q) n w+J) q := by
    unfold R empiricalMean
    have H' : HasFDerivAt (fun q : V ↦ ∑ i∈Finset.range n,GB2.score (s.obs i w) q)
        (∑ i∈Finset.range n,GB2.hessian (s.obs i w) q) q :=
      HasFDerivAt.fun_sum fun i _ ↦ GB2.hasFDerivAt_score (hD hq) _
    have hj : HasFDerivAt (fun v : V ↦ J (v-p)) J q := by
      have HJ := J.hasFDerivAt (x:=q-p)
      have Hq := (hasFDerivAt_id (𝕜:=ℝ) q).sub_const p
      simpa only [ContinuousLinearMap.comp_id,Function.comp_def,id_eq] using HJ.comp q Hq
    exact ((H'.const_smul ((n:ℝ)⁻¹)).sub_const _).add hj
  have H' := (convex_closedBall p r).norm_image_sub_le_of_norm_fderiv_le
    (𝕜:=ℝ) (f:=R) (C:=δ)
    (fun q hq ↦ (hd q hq).differentiableAt) (fun q hq ↦ by rw [(hd q hq).fderiv]; exact H q hq)
    (Metric.mem_closedBall_self hr.le) hq
  rw [show R p=0 by simp [R],sub_zero] at H'
  exact H'

/-- Uniform first-order score expansion on the whole bounded nuisance chart. -/
theorem regular_score_linearization {p : V} (hp : p∈GB2.domain)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) {M ε : ℝ}
    (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ v : F,‖v‖≤M ∧
      ε≤‖normalizedScore s (allScore (scaledNuisance p e n v)) n w-
        normalizedScore s (allScore p) n w+op (GB2.information p) (Held.includeCoordinates e v)‖})
      atTop (𝓝 0) := by
  let ss := logSample p s
  let δ := ε/(2*M)
  have hδ : 0<δ := by positivity
  obtain ⟨r,hr,hrh,hH⟩ := (GB2.localLikelihood hp).uniform_hessian_near_truth ss
    (op (GB2.information p)) (GB2.mean_hessian hp) hδ
  have hN := scaled_near hp e hr M 1 zero_lt_one
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hH
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hN,eventually_gt_atTop (0:ℕ)] with n hnN hn
  apply measure_mono
  rintro w ⟨v,hv,herr⟩
  by_contra hbad
  have H (q : V) (hq : q∈Metric.closedBall p r) :
      ‖empiricalMean ss (fun x ↦ GB2.hessian x q) n w+op (GB2.information p)‖≤δ :=
    le_of_not_gt fun h ↦ hbad ⟨q,hq,h.le⟩
  let q := scaledNuisance p e n v
  have h := mean_score_bound hp ss n w hr
    (fun q hq ↦ (GB2.localLikelihood hp).ball_subset (Metric.closedBall_subset_closedBall hrh hq)) H (hnN v hv).1
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hEq (q : V) : sqrt (n:ℝ)•empiricalMean ss (fun x ↦ GB2.score x q) n w =
      normalizedScore s (allScore q) n w := by
    unfold empiricalMean normalizedScore allScore
    simp_rw [show ∀ i : ℕ, ss.obs i w=log (s.obs i w) from fun i ↦ logSample_obs p s i w]
    rw [smul_smul,show sqrt (n:ℝ)*(n:ℝ)⁻¹=(sqrt (n:ℝ))⁻¹ by
      field_simp [hs.ne']; exact sq_sqrt (Nat.cast_nonneg n)]
  have H' := mul_le_mul_of_nonneg_left h hs.le
  rw [← norm_smul_of_nonneg hs.le,smul_add,smul_sub,hEq,hEq] at H'
  have hQ : sqrt (n:ℝ)•(op (GB2.information p) (q-p))=
      op (GB2.information p) (Held.includeCoordinates e v) := by
    rw [← map_smul]
    unfold q scaledNuisance
    rw [add_sub_cancel_left,smul_smul,mul_inv_cancel₀ hs.ne',one_smul]
  rw [hQ,scaled_norm p e hn] at H'
  have H'' := mul_le_mul_of_nonneg_right hv hδ.le
  have hδM : δ*M=ε/2 := by dsimp [δ]; field_simp [hM.ne']
  have hsc : sqrt (n:ℝ)*(δ*(‖v‖/sqrt (n:ℝ)))=δ*‖v‖ := by field_simp [hs.ne']
  rw [hsc] at H'
  linarith

theorem norm_le_two {v : V} {C : ℝ} (hC : 0≤C) (h : ∀ i,|v i|≤C) :
    ‖v‖≤2*C := by
  rw [PiLp.norm_eq_of_L2]
  apply (Real.sqrt_le_iff).mpr
  refine ⟨by positivity,?_⟩
  have H := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦
    pow_le_pow_left₀ (norm_nonneg _) (show ‖v i‖≤C by simpa [Real.norm_eq_abs] using h i) 2)
  simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at H
  norm_num at H
  simp only [Real.norm_eq_abs,sq_abs]; nlinarith only [H]

theorem shift_score_bound {K : Set V} {C : ℝ} (hC : 0≤C)
    (H : ∀ i q,q∈K → ∀ x y : ℝ,|GB2.score (log x) q i-GB2.score (log y) q i|≤C*|log x-log y|)
    {q : V} (hq : q∈K) {n : ℕ} (x : Fin n→ℝ) (j : Fin n) {m t : ℝ}
    (hm : 0<m) (hj : x j=m) (hstrict : ∀ i,i≠j→m<x i)
    (ht : 0≤t) (htm : t≤m) :
    ‖(∑ i∈Finset.univ.erase j,GB2.score (log (x i-m+t)) q)-
      ∑ i∈Finset.univ.erase j,GB2.score (log (x i)) q‖≤
      2*C*(∑ i∈Finset.univ.erase j,(log (x i)-log (x i-m))) := by
  rw [← Finset.sum_sub_distrib]
  have H' (i : Fin n) (hi : i∈Finset.univ.erase j) :
      ‖GB2.score (log (x i-m+t)) q-GB2.score (log (x i)) q‖≤
        2*C*(log (x i)-log (x i-m)) := by
    have hgap := sub_pos.mpr (hstrict i (Finset.mem_erase.mp hi).1)
    have hlog : 0≤log (x i)-log (x i-m) := sub_nonneg.mpr (log_le_log hgap (by linarith))
    have hlog' : |log (x i-m+t)-log (x i)|≤log (x i)-log (x i-m) := by
      rw [abs_of_nonpos (sub_nonpos.mpr (log_le_log (by linarith) (by linarith)))]
      linarith [log_le_log hgap (show x i-m≤x i-m+t by linarith)]
    have hB : ‖GB2.score (log (x i-m+t)) q-GB2.score (log (x i)) q‖≤
        2*(C*(log (x i)-log (x i-m))) :=
      norm_le_two (mul_nonneg hC hlog) (fun l ↦ (H l q hq _ _).trans
        (mul_le_mul_of_nonneg_left hlog' hC))
    linarith
  exact (norm_sum_le _ _).trans (by rw [Finset.mul_sum]; exact Finset.sum_le_sum H')

/-- The retained nuisance score, at every feasible inward clearance up to
the sample minimum, has the ordinary root-n linearization uniformly. -/
theorem retained_score_linearization {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) {M ε : ℝ}
    (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      (∀ i : Fin n,i≠j→Threshold.sampleMin s n w<s.obs i w) ∧
      0<Threshold.sampleMin s n w ∧ Threshold.sampleMin s n w≤1 ∧
      ∃ v : F,‖v‖≤M ∧ ∃ t∈Icc 0 (Threshold.sampleMin s n w),
      ε≤‖retainedScore (scaledNuisance p e n v)
        (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) j t-
        normalizedScore s (allScore p) n w+op (GB2.information p) (Held.includeCoordinates e v)‖})
      atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (GB2.isOpen_domain.mem_nhds hp)
  let K := Metric.closedBall p (r/2)
  have hKD : K⊆GB2.domain := fun q hq ↦ hball (Metric.mem_ball.mpr
    ((Metric.mem_closedBall.mp hq).trans_lt (by linarith)))
  obtain ⟨C,hC,hLip⟩ := ParetoClanConditionalScore.score_log_lipschitz (isCompact_closedBall p (r/2)) hKD
  obtain ⟨D,hD,hRem⟩ := left_score_remainder (isCompact_closedBall p (r/2)) hKD
  let B := p 0+p 1+r
  have hB : 0<B := by dsimp [B]; linarith [hp.1,hp.2.1]
  have hGrad (q : V) (hq : q∈K) : ‖exponentGradient q‖≤B := by
    have H (i : Fin 4) : |q i-p i|≤r/2 := by
      have hh := (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
      simpa [Real.norm_eq_abs] using hh
    have hq0 : q 0≤p 0+r/2 := by linarith [H 0,le_abs_self (q 0-p 0)]
    have hq1 : q 1≤p 1+r/2 := by linarith [H 1,le_abs_self (q 1-p 1)]
    rw [PiLp.norm_eq_of_L2,Fin.sum_univ_four]
    simp only [exponentGradient,WithLp.ofLp_toLp,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,Matrix.cons_val_three,
      Real.norm_eq_abs,abs_zero,zero_pow (by norm_num : (2:ℕ)≠0),add_zero]
    apply (Real.sqrt_le_iff).mpr
    rw [abs_of_pos (hKD hq).1,abs_of_pos (hKD hq).2.1]
    refine ⟨hB.le,?_⟩
    change q 1^2+q 0^2+|(0:ℝ)|^2+|(0:ℝ)|^2≤B^2
    norm_num
    nlinarith [mul_nonneg (hKD hq).1.le (hKD hq).2.1.le,
      mul_nonneg (sub_nonneg.mpr (show q 0+q 1≤B by dsimp [B]; linarith))
        (show 0≤B+q 0+q 1 by positivity [(hKD hq).1,(hKD hq).2.1])]
  let δ := ε/(8*(C+B+1))
  have hδ : 0<δ := by dsimp [δ]; positivity
  have hReg := regular_score_linearization hp e s hM (show 0<ε/2 by positivity)
  have hShift := SupportConditionalLog.deleted_change_negligible
    (ParetoClanFractionalScore.edge_law hp) (ParetoClanFractionalScore.edge_density hp)
    (show ParetoClanFractionalScore.exponent p<2 from ha.le.trans_lt one_lt_two) s (no_ties s) δ hδ
  have hLog := tendstoInMeasure_iff_norm.mp
    (SupportConditionalLog.deleted_min_log_negligible_unbounded
      (ParetoClanFractionalScore.edge_law hp) (by simp [ParetoClanFractionalScore.exponent,ha]) s) δ hδ
  have hT := hReg.add (hShift.add hLog)
  simp only [zero_add] at hT
  have hN := scaled_near hp e (r:=r/2) (half_pos hr) M 1 zero_lt_one
  have hDsmall : Tendsto (fun n : ℕ ↦ D*(sqrt (n:ℝ))⁻¹) atTop (𝓝 0) := by
    have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    simpa only [mul_zero,Pi.inv_apply] using hs.inv_tendsto_atTop.const_mul D
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hT
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hN,hDsmall.eventually (Iio_mem_nhds (show 0<ε/8 by positivity)),
    eventually_gt_atTop (0:ℕ)] with n hnN hDs hn
  apply le_trans (measure_mono ?_) ((measure_union_le _ _).trans
    (add_le_add (le_refl _) (measure_union_le _ _)))
  intro w hw
  by_contra hbad
  obtain ⟨j,hj,hstrict,hm,hm1,v,hv,t,ht,herr⟩ := hw
  let q := scaledNuisance p e n v
  let m := Threshold.sampleMin s n w
  let d (i : Fin n) := s.obs i w-m
  have hqK : q∈K := (hnN v hv).1
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  let S := ∑ i∈Finset.univ.erase j,(log (s.obs i w)-log (s.obs i w-m))
  have hS : 0≤S := Finset.sum_nonneg fun i hi ↦ sub_nonneg.mpr
    (log_le_log (sub_pos.mpr (hstrict i (Finset.mem_erase.mp hi).1)) (by linarith))
  have hshift : (sqrt (n:ℝ))⁻¹*S<δ := by
    by_contra! hh
    apply hbad
    right
    left
    refine ⟨j,hj,?_⟩
    have he : (∑ i∈Finset.univ.erase j,(log (s.obs i w-m)-log (s.obs i w)))= -S := by
      rw [← Finset.sum_neg_distrib]
      apply Finset.sum_congr rfl
      intro i hi
      ring
    change δ≤|(sqrt (n:ℝ))⁻¹*(∑ i∈Finset.univ.erase j,(log (s.obs i w-m)-log (s.obs i w)))|
    rw [he,mul_neg,abs_neg,abs_of_nonneg (mul_nonneg (inv_nonneg.mpr hs.le) hS)]
    exact hh
  have hlog : (sqrt (n:ℝ))⁻¹*|log m|<δ := by
    by_contra! hh
    apply hbad
    right
    right
    change δ≤‖(sqrt (n:ℝ))⁻¹*log m-0‖
    rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_pos (inv_pos.mpr hs)]
    exact hh
  have H := shift_score_bound hC hLip hqK (fun i : Fin n ↦ s.obs i w) j hm hj hstrict ht.1 ht.2
  have Hmin : ‖GB2.score (log m) q‖≤D+B*|log m| := by
    have H' := hRem q hqK (log m) (log_nonpos hm.le hm1)
    calc
      _ = ‖(GB2.score (log m) q-log m•exponentGradient q)+log m•exponentGradient q‖ := by rw [sub_add_cancel]
      _ ≤ ‖GB2.score (log m) q-log m•exponentGradient q‖+‖log m•exponentGradient q‖ := norm_add_le _ _
      _ ≤ _ := by rw [norm_smul,Real.norm_eq_abs]; exact add_le_add H' (by rw [mul_comm]; gcongr; exact hGrad q hqK)
  have heq : retainedScore q d j t-normalizedScore s (allScore q) n w=
      (sqrt (n:ℝ))⁻¹•((∑ i∈Finset.univ.erase j,GB2.score (log (d i+t)) q)-
        (∑ i∈Finset.univ.erase j,GB2.score (log (s.obs i w)) q)-GB2.score (log m) q) := by
    unfold retainedScore normalizedScore allScore
    rw [← Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ GB2.score (log (s.obs i w)) q) n]
    have H := Finset.sum_erase_add (s:=Finset.univ)
      (f:=fun i : Fin n ↦ GB2.score (log (s.obs i w)) q) (Finset.mem_univ j)
    rw [← H,hj,smul_sub]
    module
  have hRet : ‖retainedScore q d j t-normalizedScore s (allScore q) n w‖<ε/2 := by
    rw [heq,norm_smul,Real.norm_eq_abs,abs_of_pos (inv_pos.mpr hs)]
    have HR := (norm_sub_le _ _).trans (add_le_add H Hmin)
    have HH := mul_le_mul_of_nonneg_left HR (inv_nonneg.mpr hs.le)
    have h₁ := mul_le_mul_of_nonneg_left hshift.le (show 0≤2*C by positivity)
    have h₂ := mul_le_mul_of_nonneg_left hlog.le hB.le
    have hδeq : δ*(8*(C+B+1))=ε := by dsimp [δ]; field_simp
    have hδsum : (2*C+B)*δ≤ε/4 := by
      nlinarith only [hδeq,mul_nonneg hB.le hδ.le,mul_nonneg hδ.le zero_le_one]
    linarith only [HH,h₁,h₂,hDs,hδsum,hε,
      show (sqrt (n:ℝ))⁻¹*(2*C*S+(D+B*|log m|))=
        2*C*((sqrt (n:ℝ))⁻¹*S)+D*(sqrt (n:ℝ))⁻¹+B*((sqrt (n:ℝ))⁻¹*|log m|) by ring]
  have hR : ‖normalizedScore s (allScore q) n w-normalizedScore s (allScore p) n w+
      op (GB2.information p) (Held.includeCoordinates e v)‖<ε/2 :=
    lt_of_not_ge fun h ↦ hbad (Or.inl ⟨v,hv,h⟩)
  have H' := norm_add_le (retainedScore q d j t-normalizedScore s (allScore q) n w)
    (normalizedScore s (allScore q) n w-normalizedScore s (allScore p) n w+
      op (GB2.information p) (Held.includeCoordinates e v))
  rw [show retainedScore q d j t-normalizedScore s (allScore q) n w+
      (normalizedScore s (allScore q) n w-normalizedScore s (allScore p) n w+
        op (GB2.information p) (Held.includeCoordinates e v))=
      retainedScore q d j t-normalizedScore s (allScore p) n w+
        op (GB2.information p) (Held.includeCoordinates e v) by abel] at H'
  linarith

end Asymptotics.ParetoClanUnitRetainedScore
