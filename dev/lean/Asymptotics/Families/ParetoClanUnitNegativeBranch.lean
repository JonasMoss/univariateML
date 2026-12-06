module

public import Asymptotics.Families.ParetoClanUnitRetainedScore
public import Asymptotics.Families.ParetoClanUnitJointProbability

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace
namespace Asymptotics.ParetoClanUnitNegativeBranch
open ParetoClanMixed ParetoClanCriticalJoint ParetoClanEdgeScore ParetoClanUnitJointContrast
open ParetoClanUnitJointProfile ParetoClanUnitNegativeScore ParetoClanUnitRetainedScore
open ParetoClanConditionalUnitFit (oracle)
open ParetoClanUnitExponentLimit
local notation "V" => GB2.Parameter
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def direction (p : V) (e : Fin k ↪ Fin 4) : F :=
  op (freeInformation p e)⁻¹ (gradient p e)

theorem direction_inner {p : V} (hp : p∈GB2.domain) (e : Fin k ↪ Fin 4) (v : F) :
    ⟪op (GB2.information p) (Held.includeCoordinates e v),Held.includeCoordinates e (direction p e)⟫=
      ⟪gradient p e,v⟫ := by
  let A := Held.includeCoordinates e
  let J := op (freeInformation p e)
  have hI := (freeMoments hp e).posDef
  have hJ : J (direction p e)=gradient p e := by
    unfold direction J
    rw [← mul_apply_eq_comp,← map_mul,
      Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit),map_one]
    rfl
  have he : op (freeInformation p e)=A.adjoint.comp ((op (GB2.information p)).comp A) := by
    rw [freeInformation,← Held.includeCoordinates_information, Held.information_operator]
  rw [← ContinuousLinearMap.adjoint_inner_left (Held.includeCoordinates e)]
  change ⟪A.adjoint (op (GB2.information p) (A v)),direction p e⟫=_
  rw [show A.adjoint (op (GB2.information p) (A v))=J v by rw [show J=op (freeInformation p e) from rfl,he]; rfl]
  rw [(Face.matrixInformation hI).symmetric v (direction p e),hJ]

theorem oracle_inner {p : V} (hp : p∈GB2.domain) (e : Fin k ↪ Fin 4)
    (s : IIDSample P (distanceLaw p)) (n : ℕ) (w : Ω) :
    ⟪normalizedScore s (allScore p) n w,Held.includeCoordinates e (direction p e)⟫=
      ⟪gradient p e,oracle p e s n w⟫ := by
  let A := Held.includeCoordinates e
  let J := op (freeInformation p e)
  have hI := (freeMoments hp e).posDef
  have hO : J (oracle p e s n w)=regularScore p e s n w := by
    have he : oracle p e s n w=op (freeInformation p e)⁻¹ (regularScore p e s n w) := by
      unfold oracle regularScore influence normalizedScore
      rw [map_smul,map_sum]
    rw [he]
    change op (freeInformation p e) (op (freeInformation p e)⁻¹ (regularScore p e s n w))=_
    rw [← mul_apply_eq_comp,← map_mul,
      Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit),map_one]
    rfl
  have he : A.adjoint (normalizedScore s (allScore p) n w)=regularScore p e s n w := by
    unfold normalizedScore regularScore freeScore allScore nuisanceScore
    rw [map_smul,map_sum]
    rfl
  rw [← ContinuousLinearMap.adjoint_inner_left (Held.includeCoordinates e),he,← hO]
  rw [(Face.matrixInformation hI).symmetric (oracle p e s n w) (direction p e)]
  have hJ : J (direction p e)=gradient p e := by
    unfold direction J
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp hI.isUnit),map_one]
    rfl
  rw [hJ]

theorem direction_gradient_pos {p : V} (hp : p∈GB2.domain) (e : Fin k ↪ Fin 4)
    (hfree : (0:Fin 4)∈range e ∨ (1:Fin 4)∈range e) :
    0<⟪exponentGradient p,Held.includeCoordinates e (direction p e)⟫ := by
  rw [← ContinuousLinearMap.adjoint_inner_left (Held.includeCoordinates e)]
  change 0<⟪gradient p e,direction p e⟫
  rw [real_inner_comm]
  exact variance_pos hp e hfree

theorem local_direction_zero {p : V} (e : Fin k ↪ Fin 4) {n : ℕ} (hn : 0<n)
    (d : Fin n→ℝ) (j : Fin n) (hj : d j=0) (hd : ∀ i,0≤d i)
    {v : F} {t : ℝ} (ht : 0<t) (hq : scaledNuisance p e n v∈GB2.domain)
    (hmax : IsLocalMax (fun z : F×ℝ ↦ full (scaledNuisance p e n z.1) d z.2) (v,t)) (u : F) :
    ⟪retainedScore (scaledNuisance p e n v) d j t,Held.includeCoordinates e u⟫+
      (sqrt (n:ℝ))⁻¹*⟪GB2.score (log t) (scaledNuisance p e n v),Held.includeCoordinates e u⟫=0 := by
  let q := scaledNuisance p e n v
  let A := Held.includeCoordinates e
  let L (x : ℝ) := (v+x•u,t)
  have hL : Continuous L := by unfold L; fun_prop
  have hL0 : L 0=(v,t) := by simp [L]
  have hlocal : IsLocalMax (fun x : ℝ ↦ full (scaledNuisance p e n (v+x•u)) d t) 0 := by
    have H := hL.continuousAt (x:=0)
    rw [ContinuousAt,hL0] at H
    have H' := H.eventually hmax
    change ∀ᶠ x in 𝓝 (0:ℝ), full (scaledNuisance p e n (v+x•u)) d t≤
      full (scaledNuisance p e n (v+(0:ℝ)•u)) d t
    simpa using H'
  have hq' : HasDerivAt (fun x : ℝ ↦ scaledNuisance p e n (v+x•u))
      ((sqrt (n:ℝ))⁻¹•A u) 0 := by
    have H := ((hasDerivAt_id (0:ℝ)).smul_const ((sqrt (n:ℝ))⁻¹•A u)).const_add q
    convert H using 1
    · funext x
      unfold q scaledNuisance
      rw [map_add,map_smul]
      simp only [id_eq]
      module
    · simp
  have hqd : scaledNuisance p e n (v+(0:ℝ)•u)=q := by simp [q]
  have H (i : Fin n) : HasDerivAt
      (fun x : ℝ ↦ physicalLog (scaledNuisance p e n (v+x•u)) (d i+t))
      ⟪GB2.score (log (d i+t)) q,(sqrt (n:ℝ))⁻¹•A u⟫ 0 := by
    have hqD : scaledNuisance p e n (v+(0:ℝ)•u)∈GB2.domain := hqd.symm ▸ hq
    have H := (GB2.hasFDerivAt_logDensity hqD (log (d i+t))).comp_hasDerivAt 0 hq'
    have H' : HasDerivAt (fun x : ℝ ↦ GB2.logDensity (log (d i+t)) (scaledNuisance p e n (v+x•u)))
        ⟪GB2.score (log (d i+t)) q,(sqrt (n:ℝ))⁻¹•A u⟫ 0 := by simpa [hqd,q,Function.comp_def,real_inner_smul_right] using H
    convert H'.sub_const (log (d i+t)) using 1
    funext x
    exact physicalLog_chart _ (add_pos_of_nonneg_of_pos (hd i) ht)
  have hD := HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ H i)
  have hZ := hlocal.hasDerivAt_eq_zero hD
  have he : (∑ i : Fin n,⟪GB2.score (log (d i+t)) q,(sqrt (n:ℝ))⁻¹•A u⟫)=
      ⟪retainedScore q d j t,A u⟫+(sqrt (n:ℝ))⁻¹*⟪GB2.score (log t) q,A u⟫ := by
    have H := Finset.sum_erase_add (s:=Finset.univ)
      (f:=fun i : Fin n ↦ ⟪GB2.score (log (d i+t)) q,(sqrt (n:ℝ))⁻¹•A u⟫) (Finset.mem_univ j)
    rw [← H,hj,zero_add]
    simp only [retainedScore,real_inner_smul_left,real_inner_smul_right,sum_inner,Finset.mul_sum]
  rwa [he] at hZ

/-- The negative oracle branch excludes every superunit local root in
a bounded root-n nuisance window with endpoint between truth and sample
contact. The original joint score, not the deleted maximizer's sign,
is used; the contact logarithm is allowed to be arbitrarily negative. -/
theorem no_superunit_root_on_negative_branch {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (hfree : (0:Fin 4)∈range e ∨ (1:Fin 4)∈range e)
    (s : IIDSample P (distanceLaw p)) {M a : ℝ} (hM : 0<M) (ha0 : 0<a) :
    Tendsto (fun n ↦ P {w | ⟪gradient p e,oracle p e s n w⟫≤ -a ∧
      ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
      (∀ i : Fin n,i≠j→Threshold.sampleMin s n w<s.obs i w) ∧
      0<Threshold.sampleMin s n w ∧ Threshold.sampleMin s n w≤1 ∧
      ∃ v : F,‖v‖≤M ∧ 1<scaledNuisance p e n v 0*scaledNuisance p e n v 1 ∧
      ∃ t∈Ioc 0 (Threshold.sampleMin s n w),
        IsLocalMax (fun z : F×ℝ ↦ full (scaledNuisance p e n z.1)
          (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) z.2) (v,t)})
      atTop (𝓝 0) := by
  let u := Held.includeCoordinates e (direction p e)
  have hu : 0<⟪exponentGradient p,u⟫ := direction_gradient_pos hp e hfree
  have hC : Continuous (fun q : V ↦ ⟪exponentGradient q,u⟫) := by
    unfold exponentGradient
    fun_prop
  have H : {q : V | q∈GB2.domain ∧ 0<⟪exponentGradient q,u⟫}∈𝓝 p :=
    (show ∀ᶠ q in 𝓝 p,q∈GB2.domain from GB2.isOpen_domain.mem_nhds hp).and
      (hC.continuousAt.tendsto (Ioi_mem_nhds hu))
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp H
  let K := Metric.closedBall p (r/2)
  have hKD : K⊆GB2.domain := fun q hq ↦ (hball (Metric.mem_ball.mpr
    ((Metric.mem_closedBall.mp hq).trans_lt (by linarith)))).1
  have hGrad (q : V) (hq : q∈K) : 0<⟪exponentGradient q,u⟫ :=
    (hball (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hq).trans_lt (by linarith)))).2
  obtain ⟨D,hD,hRem⟩ := left_score_remainder (isCompact_closedBall p (r/2)) hKD
  let δ := a/(8*(‖u‖+1))
  have hδ : 0<δ := by dsimp [δ]; positivity
  have hRet := retained_score_linearization hp ha e s hM hδ
  have hNear := ParetoClanConditionalUnitContrast.scaled_near hp e (r:=r/2) (half_pos hr) M 1 zero_lt_one
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hRet
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hNear,hs.eventually (eventually_gt_atTop (max (4*M^2/a) (8*D*‖u‖/a))),
    eventually_gt_atTop (0:ℕ)] with n hN hS hn
  apply measure_mono
  rintro w ⟨ho,j,hj,hstrict,hm,hm1,v,hv,hα,t,ht,hmax⟩
  let q := scaledNuisance p e n v
  let m := Threshold.sampleMin s n w
  let d (i : Fin n) := s.obs i w-m
  have hq : q∈K := (hN v hv).1
  have hqD := hKD hq
  have ht0 := ht.1
  have hs0 : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hd0 (i : Fin n) : 0≤d i := by
    by_cases h : i=j
    · simp [d,h,hj,m]
    · exact sub_nonneg.mpr (hstrict i h).le
  have hZ := local_direction_zero e hn d j (sub_eq_zero.mpr hj) hd0 ht0 hqD hmax (direction p e)
  by_contra hbad
  have hR : ‖retainedScore q d j t-normalizedScore s (allScore p) n w+
      op (GB2.information p) (Held.includeCoordinates e v)‖<δ := by
    apply lt_of_not_ge
    intro h
    exact hbad ⟨j,hj,hstrict,hm,hm1,v,hv,t,⟨ht.1.le,ht.2⟩,h⟩
  have hE : sqrt (n:ℝ)*edgeDelta q=⟪gradient p e,v⟫+
      (sqrt (n:ℝ))⁻¹*(Held.includeCoordinates e v 0*Held.includeCoordinates e v 1) := by
    rw [gradient_inner]
    unfold q edgeDelta scaledNuisance
    simp only [PiLp.add_apply,PiLp.smul_apply,smul_eq_mul]
    rw [← ha]
    field_simp [hs0.ne']
    ring
  have hprod : |Held.includeCoordinates e v 0*Held.includeCoordinates e v 1|≤M^2 := by
    rw [abs_mul]
    have H (i : Fin 4) : |Held.includeCoordinates e v i|≤M := by
      have H := PiLp.norm_apply_le (Held.includeCoordinates e v) i
      rw [(Held.includeCoordinates_isometry e).norm_map_of_map_zero (map_zero _)] at H
      exact (by simpa [Real.norm_eq_abs] using H : |Held.includeCoordinates e v i|≤‖v‖).trans hv
    exact (mul_le_mul (H 0) (H 1) (abs_nonneg _) hM.le).trans_eq (by ring)
  have hsmall : (sqrt (n:ℝ))⁻¹*M^2<a/4 := by
    have H := (le_max_left _ _).trans_lt hS
    have HH := (div_lt_iff₀ ha0).mp H
    rw [← div_eq_inv_mul]
    apply (div_lt_iff₀ hs0).mpr
    nlinarith
  have hG : -a/4≤⟪gradient p e,v⟫ := by
    have H := mul_pos hs0 (sub_pos.mpr hα)
    change 0<sqrt (n:ℝ)*edgeDelta q at H
    rw [hE] at H
    have HH := mul_le_mul_of_nonneg_left ((le_abs_self _).trans hprod) (inv_nonneg.mpr hs0.le)
    linarith
  have hErr := norm_inner_le_norm (𝕜:=ℝ)
    (retainedScore q d j t-normalizedScore s (allScore p) n w+
      op (GB2.information p) (Held.includeCoordinates e v)) u
  rw [Real.norm_eq_abs,inner_add_left,inner_sub_left,oracle_inner hp e s n w,
    direction_inner hp e v] at hErr
  have hErr' := mul_le_mul_of_nonneg_right hR.le (norm_nonneg u)
  have hδeq : δ*(8*(‖u‖+1))=a := by dsimp [δ]; field_simp
  have hδu : δ*‖u‖≤a/8 := by nlinarith only [hδeq,hδ.le]
  have hRetDot : ⟪retainedScore q d j t,u⟫≤ -a/2 := by
    linarith [le_abs_self (⟪retainedScore q d j t,u⟫-⟪gradient p e,oracle p e s n w⟫+⟪gradient p e,v⟫)]
  have hlog : log t≤0 := log_nonpos ht0.le (ht.2.trans hm1)
  have hBound := hRem q hq (log t) hlog
  have hDot := norm_inner_le_norm (𝕜:=ℝ)
    (GB2.score (log t) q-log t•exponentGradient q) u
  rw [Real.norm_eq_abs,inner_sub_left,real_inner_smul_left] at hDot
  have hDot' := mul_le_mul_of_nonneg_right hBound (norm_nonneg u)
  have hCdot : ⟪GB2.score (log t) q,u⟫≤D*‖u‖ := by
    linarith [le_abs_self (⟪GB2.score (log t) q,u⟫-log t*⟪exponentGradient q,u⟫),
      mul_nonpos_of_nonpos_of_nonneg hlog (hGrad q hq).le]
  have hSmall : (sqrt (n:ℝ))⁻¹*(D*‖u‖)<a/8 := by
    have H := (le_max_right _ _).trans_lt hS
    have HH := (div_lt_iff₀ ha0).mp H
    rw [← div_eq_inv_mul]
    exact (div_lt_iff₀ hs0).mpr (by linarith)
  have hCdot' := mul_le_mul_of_nonneg_left hCdot (inv_nonneg.mpr hs0.le)
  change ⟪retainedScore q d j t,u⟫+(sqrt (n:ℝ))⁻¹*⟪GB2.score (log t) q,u⟫=0 at hZ
  linarith

end Asymptotics.ParetoClanUnitNegativeBranch
