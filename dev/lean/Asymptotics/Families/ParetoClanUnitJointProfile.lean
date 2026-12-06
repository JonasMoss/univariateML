module

public import Asymptotics.Families.ParetoClanUnitJointBounds
public import Asymptotics.Families.ParetoClanUnitExponentLimit

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open scoped ENNReal InnerProductSpace
namespace Asymptotics.ParetoClanUnitJointProfile
open ParetoClanUnitJointContrast ParetoClanUnitJointBounds
open ParetoClanMixed ParetoClanCriticalJoint ParetoClanConditionalUnitContrast ParetoClanEdgeScore
local notation "V" => GB2.Parameter
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

theorem physicalLog_chart (q : V) {d : ℝ} (hd : 0<d) :
    physicalLog q d=GB2.logDensity (log d) q-log d := by
  unfold physicalLog ParetoClanMoving.density
  rw [ite_eq_left hd,sub_zero,log_exp]; rfl

theorem retained_difference {p q : V} {n : ℕ} (s : IIDSample P (distanceLaw p))
    (e : Fin k ↪ Fin 4) (w : Ω) (v : F)
    (hq : q=scaledNuisance p e n v) (j : Fin n)
    (hj : s.obs j w=Threshold.sampleMin s n w)
    (hd : ∀ i : Fin n,i≠j→Threshold.sampleMin s n w<s.obs i w) :
    retained q (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) j-
      retained p (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) j=
      conditionalContrast p e s n w v := by
  subst q
  unfold retained conditionalContrast kernel
  dsimp only
  rw [← Finset.sum_sub_distrib]
  have H := Finset.sum_erase_add (s:=Finset.univ)
    (f:=fun i : Fin n ↦ GB2.logDensity (log (s.obs i w-Threshold.sampleMin s n w)) (scaledNuisance p e n v)-
      GB2.logDensity (log (s.obs i w-Threshold.sampleMin s n w)) p) (Finset.mem_univ j)
  rw [← H,hj,sub_self,log_zero,add_sub_cancel_right]
  apply Finset.sum_congr rfl
  intro i hi
  have hh := sub_pos.mpr (hd i (Finset.mem_erase.mp hi).1)
  rw [physicalLog_chart _ hh,physicalLog_chart _ hh]
  ring

theorem edgeConst_continuousAt {p : V} (hp : p∈GB2.domain) : ContinuousAt edgeConst p := by
  unfold edgeConst ParetoClanEdge.coefficient
  simp only [log_exp]
  have h (i : Fin 4) : ContinuousAt (fun q : V ↦ q i) p := (PiLp.continuous_apply 2 _ i).continuousAt
  exact (((h 0).log hp.1.ne').sub (GB2.continuousOn_logBeta.continuousAt
    (GB2.isOpen_domain.mem_nhds hp))).sub (((h 1).mul (h 0)).mul ((h 3).log hp.2.2.2.ne'))

/-- The root-n bounded chart controls the exponent uniformly. -/
theorem scaled_delta_bound {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (M : ℝ) (hM : 0<M) :
    ∃ C>0,∀ᶠ n : ℕ in atTop,∀ v : F,‖v‖≤M →
      |edgeDelta (scaledNuisance p e n v)|≤C/(sqrt (n:ℝ)) := by
  let C := M*(p 0+p 1+M)
  have hC : 0<C := by dsimp [C]; positivity [hp.1,hp.2.1]
  refine ⟨C,hC,?_⟩
  filter_upwards [eventually_ge_atTop 1] with n hn
  intro v hv
  let q := scaledNuisance p e n v
  have hn' : 0<n := by omega
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn')
  have hs1 : 1≤sqrt (n:ℝ) := by
    rw [← sqrt_one]; exact sqrt_le_sqrt (by exact_mod_cast hn)
  have H (i : Fin 4) : |q i-p i|≤M/sqrt (n:ℝ) := by
    have h := PiLp.norm_apply_le (q-p) i
    rw [scaled_norm p e hn'] at h
    exact (by simpa [Real.norm_eq_abs] using h : |q i-p i|≤‖v‖/sqrt (n:ℝ)).trans (div_le_div_of_nonneg_right hv hs.le)
  have hM' : M/sqrt (n:ℝ)≤M := (div_le_iff₀ hs).mpr (by nlinarith)
  have hq : |q 0|≤p 0+M := by
    calc
      _ = |(q 0-p 0)+p 0| := by ring_nf
      _ ≤ |q 0-p 0|+|p 0| := abs_add_le _ _
      _ ≤ _ := by rw [abs_of_pos hp.1]; linarith [H 0]
  change |q 0*q 1-1|≤_
  rw [← ha,show q 0*q 1-p 0*p 1=q 0*(q 1-p 1)+p 1*(q 0-p 0) by ring]
  calc
    _ ≤ |q 0*(q 1-p 1)|+|p 1*(q 0-p 0)| := abs_add_le _ _
    _ = |q 0| * |q 1-p 1|+p 1* |q 0-p 0| := by rw [abs_mul,abs_mul,abs_of_pos hp.2.1]
    _ ≤ (p 0+M)*(M/sqrt (n:ℝ))+p 1*(M/sqrt (n:ℝ)) :=
      add_le_add (mul_le_mul hq (H 1) (abs_nonneg _) (by positivity [hp.1]))
        (mul_le_mul_of_nonneg_left (H 0) hp.2.1.le)
    _ = C/sqrt (n:ℝ) := by dsimp [C]; ring

/-- Positive-branch upper profile approximation in probability on every
bounded root-n nuisance window, all the way down to contact.
It is one-sided because the contact singularity is negative. -/
theorem upper_profile_negligible {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) {M ε : ℝ}
    (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
      0<Threshold.sampleMin s n w ∧ Threshold.sampleMin s n w≤1 ∧
      ∃ v : F,‖v‖≤M ∧ 0≤edgeDelta (scaledNuisance p e n v) ∧
      ∃ t∈Ioc 0 (Threshold.sampleMin s n w),
        ε≤full (scaledNuisance p e n v)
          (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) t-
          retained (scaledNuisance p e n v)
          (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) j-
          edgeConst (scaledNuisance p e n v)}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  obtain ⟨C,hC,hB⟩ := scaled_delta_bound hp ha e M hM
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (GB2.isOpen_domain.mem_nhds hp)
  have hD := scaled_near hp e (r:=r/2) (by positivity) M 1 zero_lt_one
  have hT := SupportConditionalLog.deleted_change_negligible
    (ParetoClanFractionalScore.edge_law hp) (ParetoClanFractionalScore.edge_density hp)
    (show ParetoClanFractionalScore.exponent p≤1 from ha.le) s (no_ties s)
    (ε/C) (div_pos hε hC)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hT
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hB,hD,eventually_gt_atTop (0:ℕ)] with n hnB hnD hn
  apply measure_mono
  rintro w ⟨j,hj,hstrict,hm,hm1,v,hv,hδ,t,ht,herr⟩
  let q := scaledNuisance p e n v
  let m := Threshold.sampleMin s n w
  let d (i : Fin n) := s.obs i w-m
  have hq : q∈GB2.domain := hball (Metric.mem_ball.mpr
    ((Metric.mem_closedBall.mp (hnD v hv).1).trans_lt (by linarith)))
  have hj0 : d j=0 := sub_eq_zero.mpr hj
  have hd (i : Fin n) (hi : i≠j) : 0<d i := sub_pos.mpr (hstrict i hi)
  have H := full_upper hq hδ d j hj0 hd ht.1 ht.2 hm1
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  let S := ∑ i∈Finset.univ.erase j,(log (d i+m)-log (d i))
  have hS : 0≤S := Finset.sum_nonneg fun i hi ↦
    sub_nonneg.mpr (log_le_log (hd i (Finset.mem_erase.mp hi).1) (by linarith))
  have hδB : edgeDelta q≤C/sqrt (n:ℝ) := (le_abs_self _).trans (hnB v hv)
  have hR : ε≤(C/sqrt (n:ℝ))*S := by
    have H' := mul_le_mul_of_nonneg_right hδB hS
    linarith
  refine ⟨j,hj,?_⟩
  have hEq : (∑ i∈Finset.univ.erase j,(log (s.obs i w-m)-log (s.obs i w))) = -S := by
    rw [← Finset.sum_neg_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    have he : d i+m=s.obs i w := by dsimp [d]; ring
    rw [he]
    change log (s.obs i w-m)-log (s.obs i w)=-(log (s.obs i w)-log (s.obs i w-m))
    ring
  change ε/C≤|(sqrt (n:ℝ))⁻¹*(∑ i∈Finset.univ.erase j,(log (s.obs i w-m)-log (s.obs i w)))|
  rw [hEq,mul_neg,abs_neg,abs_of_nonneg (mul_nonneg (inv_nonneg.mpr hs.le) hS)]
  apply (div_le_iff₀ hC).mpr
  linarith [show (C/sqrt (n:ℝ))*S=(sqrt (n:ℝ))⁻¹*S*C by ring]

theorem smooth_joint_zero {p : V} (hp : p∈GB2.domain) :
    Tendsto (fun z : V×ℝ ↦ smooth z.1 z.2) (𝓝 (p,0)) (𝓝 0) := by
  have hP (i : Fin 4) : ContinuousAt (fun z : V×ℝ ↦ z.1 i) (p,0) :=
    ((PiLp.continuous_apply 2 _ i).comp continuous_fst).continuousAt
  have h1 : ContinuousAt (fun z : V×ℝ ↦ (z.1 3)^(-(z.1 0))) (p,0) :=
    (Real.continuousAt_rpow _ (Or.inl hp.2.2.2.ne')).comp₂ (hP 3) (hP 0).neg
  have h2 : ContinuousAt (fun z : V×ℝ ↦ z.2^(z.1 0)) (p,0) :=
    (Real.continuousAt_rpow _ (Or.inr hp.1)).comp₂ continuous_snd.continuousAt (hP 0)
  have H := (continuousAt_const.add (h1.mul h2)).log (by
    change 1+(p 3)^(-(p 0))*(0:ℝ)^(p 0)≠0
    rw [zero_rpow hp.1.ne',mul_zero,add_zero]
    exact one_ne_zero)
  change Tendsto (fun z : V×ℝ ↦ smooth z.1 z.2) (𝓝 (p,0)) (𝓝 (smooth p 0)) at H
  have hzero : smooth p 0=0 := by unfold smooth; rw [zero_rpow hp.1.ne',mul_zero,add_zero,log_one]
  rwa [hzero] at H

/-- A single explicit tiny-clearance trial supplies the lower profile
comparison uniformly over the whole positive root-n nuisance branch. -/
theorem lower_trial_negligible {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) {M ε : ℝ}
    (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
      0<Threshold.sampleMin s n w ∧ Threshold.sampleMin s n w≤1 ∧
      ∃ v : F,‖v‖≤M ∧ 0≤edgeDelta (scaledNuisance p e n v) ∧
      ε≤retained (scaledNuisance p e n v)
          (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) j+
          edgeConst (scaledNuisance p e n v)-
          full (scaledNuisance p e n v)
          (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w)
          (Threshold.sampleMin s n w/(n:ℝ)^2)}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  obtain ⟨C,hC,hB⟩ := scaled_delta_bound hp ha e M hM
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (GB2.isOpen_domain.mem_nhds hp)
  let R := min (r/2) 1
  have hR : 0<R := lt_min (half_pos hr) zero_lt_one
  have hD := scaled_near hp e hR M 1 zero_lt_one
  let A := p 0+1
  let B := p 1+p 2+2
  have hA : 0<A := by dsimp [A]; linarith [hp.1]
  have hB0 : 0<B := by dsimp [B]; linarith [hp.2.1,hp.2.2.1]
  obtain ⟨ρ,hρ,hρsub⟩ := Metric.mem_nhds_iff.mp ((smooth_joint_zero hp).eventually
    (Iio_mem_nhds (show 0<ε/(4*B) by positivity)))
  have hNear := scaled_near hp e (r:=ρ/2) (half_pos hρ) M 1 zero_lt_one
  have hN : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
    tendsto_natCast_atTop_atTop.inv_tendsto_atTop
  have hPow : Tendsto (fun n : ℕ ↦ log (n:ℝ)/sqrt (n:ℝ)) atTop (𝓝 0) := by
    rw [show (fun n : ℕ ↦ log (n:ℝ)/sqrt (n:ℝ)) =
      (fun x : ℝ ↦ log x/x^(1/2:ℝ)) ∘ (fun n : ℕ ↦ (n:ℝ)) by ext n; rw [Function.comp_apply,Real.sqrt_eq_rpow]]
    exact (isLittleO_log_rpow_atTop (by norm_num : (0:ℝ)<1/2)).tendsto_div_nhds_zero.comp tendsto_natCast_atTop_atTop
  have hLog := tendstoInMeasure_iff_norm.mp
    (SupportConditionalLog.deleted_min_log_negligible_unbounded
      (ParetoClanFractionalScore.edge_law hp) (by simpa [ParetoClanFractionalScore.exponent,ha]) s)
    (ε/(4*C)) (by positivity)
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨η',hη',hη''⟩ : ∃ η' : ℝ,0<η' ∧ ENNReal.ofReal η'+ENNReal.ofReal η'<η := by
    by_cases h : η=⊤
    · exact ⟨1,one_pos,by simp [h]⟩
    · refine ⟨η.toReal/3,by positivity [ENNReal.toReal_pos hη.ne' h],?_⟩
      rw [← ENNReal.ofReal_add (by positivity) (by positivity)]
      calc
        _ < ENNReal.ofReal η.toReal := (ENNReal.ofReal_lt_ofReal_iff (ENNReal.toReal_pos hη.ne' h)).mpr (by linarith [ENNReal.toReal_pos hη.ne' h])
        _ = η := ENNReal.ofReal_toReal h
  obtain ⟨W,hW,hclear⟩ := SupportEdgeSpacing.relative_clearance
    (ParetoClanFractionalScore.edge_law hp) (ParetoClanFractionalScore.edge_density hp)
    (show ParetoClanFractionalScore.exponent p≤1 from ha.le) s (no_ties s) η' hη'
  have hW0 : 0<W := by linarith
  filter_upwards [hB,hD,hNear,hclear,hLog.eventually (Iio_mem_nhds (ENNReal.ofReal_pos.mpr hη')),
    hN.eventually (Iio_mem_nhds (show 0<ρ/2 by positivity)),
    ((by simpa only [mul_zero] using hN.const_mul (B*A*W) : Tendsto (fun n : ℕ ↦ (B*A*W)*(n:ℝ)⁻¹) atTop (𝓝 0))).eventually (Iio_mem_nhds (show 0<ε/4 by positivity)),
    ((by simpa only [mul_zero] using hPow.const_mul (2*C) : Tendsto (fun n : ℕ ↦ (2*C)*(log (n:ℝ)/sqrt (n:ℝ))) atTop (𝓝 0))).eventually (Iio_mem_nhds (show 0<ε/4 by positivity)),
    eventually_ge_atTop 1] with n hBn hDn hNn hCl hLogn hInv hInv' hPow' hn
  let E := {w | ¬∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
    ∀ i : Fin n,i≠j→s.obs i w/W≤s.obs i w-Threshold.sampleMin s n w}
  let L := {w | ε/(4*C)≤‖(sqrt (n:ℝ))⁻¹*log (Threshold.sampleMin s n w)-0‖}
  have hE : P E<ENNReal.ofReal η' :=
    (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mp
      (by rw [ENNReal.toReal_ofReal hη'.le]; exact hCl)
  have hL : P L<ENNReal.ofReal η' := hLogn
  have hsub : {w | ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
      0<Threshold.sampleMin s n w ∧ Threshold.sampleMin s n w≤1 ∧
      ∃ v : F,‖v‖≤M ∧ 0≤edgeDelta (scaledNuisance p e n v) ∧
      ε≤retained (scaledNuisance p e n v)
          (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) j+
          edgeConst (scaledNuisance p e n v)-
          full (scaledNuisance p e n v)
          (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w)
          (Threshold.sampleMin s n w/(n:ℝ)^2)} ≤ᵐ[P] E∪L := by
    filter_upwards [no_ties s] with w hw
    rintro ⟨j,hj,hstrict,hm,hm1,v,hv,hδ,herr⟩
    by_contra hbad
    have hEw : w∉E := fun h ↦ hbad (Or.inl h)
    have hLw : w∉L := fun h ↦ hbad (Or.inr h)
    obtain ⟨j',hj',hclear'⟩ := not_not.mp hEw
    have hje : j'=j := Fin.ext (hw (hj'.trans hj.symm))
    subst j'
    let m := Threshold.sampleMin s n w
    let d (i : Fin n) := s.obs i w-m
    let q := scaledNuisance p e n v
    let t := m/(n:ℝ)^2
    have hn0 : 0<n := by omega
    have hnreal : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
    have hn1 : (1:ℝ)≤n := by exact_mod_cast hn
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnreal
    have ht : 0<t := div_pos hm (by positivity)
    have hq : q∈GB2.domain := hball (Metric.mem_ball.mpr
      ((Metric.mem_closedBall.mp (hDn v hv).1).trans_lt (by dsimp [R]; linarith [min_le_left (r/2:ℝ) 1])))
    have hNorm : ‖q-p‖≤1 := (Metric.mem_closedBall.mp (hDn v hv).1).trans (min_le_right _ _)
    have hcoord (i : Fin 4) : q i≤p i+1 := by
      have H := (PiLp.norm_apply_le (q-p) i).trans hNorm
      change ‖q i-p i‖≤1 at H
      rw [Real.norm_eq_abs] at H
      linarith [le_abs_self (q i-p i)]
    have hqa : q 0≤A := hcoord 0
    have hqb : q 1+q 2≤B := by dsimp [B]; linarith [hcoord 1,hcoord 2]
    have hd (i : Fin n) (hi : i≠j) : 0<d i := sub_pos.mpr (hstrict i hi)
    have hg (i : Fin n) (hi : i≠j) : m/W≤d i := by
      exact (div_le_div_of_nonneg_right (hstrict i hi).le hW0.le).trans (hclear' i hi)
    have htrial : (∑ i∈Finset.univ.erase j,(log (d i+t)-log (d i)))≤W/n :=
      tiny_trial_bound d j hn0 hm hW0 hg
    have htN : t≤(n:ℝ)⁻¹ := by
      dsimp [t]
      apply (div_le_iff₀ (show 0<(n:ℝ)^2 by positivity)).mpr
      rw [pow_two,← mul_assoc,inv_mul_cancel₀ hnreal.ne',one_mul]
      linarith
    have hsm : smooth q t<ε/(4*B) := by
      exact hρsub (a:=(q,t)) (by
        rw [Metric.mem_ball,Prod.dist_eq,max_lt_iff,Real.dist_eq,sub_zero,abs_of_pos ht]
        exact ⟨(Metric.mem_closedBall.mp (hNn v hv).1).trans_lt (by linarith),
        htN.trans_lt (show (n:ℝ)⁻¹<ρ from lt_trans hInv (by linarith))⟩)
    have hΔ : edgeDelta q≤C/sqrt (n:ℝ) := (le_abs_self _).trans (hBn v hv)
    have hlog : -(log m)/sqrt (n:ℝ)<ε/(4*C) := by
      have H : ‖(sqrt (n:ℝ))⁻¹*log m-0‖<ε/(4*C) := lt_of_not_ge hLw
      rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_pos (inv_pos.mpr hs),abs_of_nonpos (log_nonpos hm.le hm1)] at H
      simpa [div_eq_mul_inv,mul_comm] using H
    have hlogt : -edgeDelta q*log t<ε/2 := by
      have hlogt' : -log t=-log m+2*log (n:ℝ) := by
        dsimp [t]
        rw [log_div hm.ne' (pow_ne_zero _ hnreal.ne'),log_pow]
        ring
      have hlogtn : 0≤-log t := neg_nonneg.mpr (log_nonpos ht.le
        (htN.trans ((inv_le_one₀ hnreal).mpr hn1)))
      have H := mul_le_mul_of_nonneg_right hΔ hlogtn
      have HH := (lt_div_iff₀ (show 0<4*C by positivity)).mp hlog
      linarith only [H,HH,hPow',congrArg (fun x : ℝ ↦ (C/sqrt (n:ℝ))*x) hlogt',
        show C/sqrt (n:ℝ)*(-log m+2*log (n:ℝ)) =
          (-log m/sqrt (n:ℝ))*C+(2*C)*(log (n:ℝ)/sqrt (n:ℝ)) by ring,
        show edgeDelta q*(-log t)= -edgeDelta q*log t by ring]
    have hS0 : 0≤∑ i∈Finset.univ.erase j,(log (d i+t)-log (d i)) :=
      Finset.sum_nonneg fun i hi ↦ sub_nonneg.mpr (log_le_log (hd i (Finset.mem_erase.mp hi).1) (by linarith))
    have hLoss : (q 1+q 2)*(smooth q t+q 0*(∑ i∈Finset.univ.erase j,(log (d i+t)-log (d i))))<ε/2 := by
      have H := mul_le_mul hqa htrial hS0 hA.le
      have HH := mul_le_mul_of_nonneg_left H hB0.le
      have Hs := mul_lt_mul_of_pos_left hsm hB0
      have hnon : 0≤smooth q t+q 0*(∑ i∈Finset.univ.erase j,(log (d i+t)-log (d i))) :=
        add_nonneg (smooth_nonneg hq ht.le) (mul_nonneg hq.1.le hS0)
      have Hn := mul_le_mul hqb (add_le_add_right H (smooth q t)) hnon hB0.le
      have Ht := (lt_div_iff₀ (show 0<4*B by positivity)).mp hsm
      linarith only [Hn,Ht,hInv',
        show B*(smooth q t+A*(W/n))=B*smooth q t+(B*A*W)*(n:ℝ)⁻¹ by ring]
    have H := full_lower hq hδ d j (sub_eq_zero.mpr hj) hd ht
    linarith
  exact ((measure_mono_ae hsub).trans (measure_union_le _ _)).trans_lt
    ((add_le_add hE.le hL.le).trans_lt hη'')

end Asymptotics.ParetoClanUnitJointProfile
