module

public import Asymptotics.Families.ParetoClanUnitJointEvent
public import Asymptotics.Families.GenBetaSuperunitShape

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.ParetoClanUnitJointProbability
open ParetoClanUnitJointContrast ParetoClanUnitJointProfile ParetoClanUnitJointEvent
open ParetoClanMixed ParetoClanCriticalJoint ParetoClanEdgeScore
open ParetoClanConditionalUnitFit (oracle)
open ParetoClanUnitExponentLimit
local notation "V" => GB2.Parameter
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

theorem distance_window_positive {p : V} (hp : p∈GB2.domain) {a b : ℝ} (ha : 0<a) (hab : a<b) :
    0<distanceLaw p (Ioo a b) := by
  by_contra! h
  have hz : distanceLaw p (Ioo a b)=0 := le_antisymm h bot_le
  rw [distanceLaw,ParetoClanMoving.law,withDensity_apply _ measurableSet_Ioo] at hz
  have H := (lintegral_eq_zero_iff' ((ParetoClanMoving.density_measurable 0 (p 3) (p 0) (p 1) (p 2)).ennreal_ofReal.aemeasurable)).mp hz
  have HH : ∀ᵐ x ∂volume.restrict (Ioo a b),False := by
    filter_upwards [H,ae_restrict_mem (μ:=volume) measurableSet_Ioo] with x hx hx'
    exact (ENNReal.ofReal_pos.mpr (ParetoClanMoving.density_pos (ha.trans hx'.1))).ne' hx
  have hz' : volume (Ioo a b)=0 := by
    have H0 := ae_iff.mp HH
    simpa [Measure.restrict_apply_univ] using H0
  rw [Real.volume_Ioo] at hz'
  exact (ENNReal.ofReal_pos.mpr (sub_pos.mpr hab)).ne' hz'

/-- The superunit branch occurs with probability bounded away from zero.
Thus absence of an interior local maximum with probability tending to
one is not a valid unit-edge conclusion when the exponent is free. -/
theorem positive_probability_joint_root {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    (e : Fin k ↪ Fin 4) (hfree : (0:Fin 4)∈range e ∨ (1:Fin 4)∈range e)
    (s : IIDSample P (distanceLaw p)) :
    ∃ M>0,∀ᶠ n : ℕ in atTop,
      (1/8:ℝ≥0∞)≤P {w | ∃ v : F,‖v‖≤M ∧
        ∃ t∈Ioo 0 (Threshold.sampleMin s n w),
          IsLocalMax (fun z : F×ℝ ↦ full (scaledNuisance p e n z.1)
            (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) z.2) (v,t)} := by
  let : IsProbabilityMeasure (distanceLaw p) := ParetoClanMoving.law_probability 0 (s:=p 3) hp.1 hp.2.1 hp.2.2.1
  let σ := (variance p e).toNNReal
  have hσ : σ≠0 := (Real.toNNReal_pos.mpr (variance_pos hp e hfree)).ne'
  let : NullSingletonClass (gaussianReal 0 σ) := nullSingletonClass_gaussianReal hσ
  let Z (n : ℕ) (w : Ω) := sqrt (n:ℝ)*edgeDelta (scaledNuisance p e n (oracle p e s n w))
  have hO : TendstoInDistribution (oracle p e s) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (freeInformation p e)⁻¹) := influence_clt hp e s
  have hZ : TendstoInDistribution Z atTop id (fun _ ↦ P) (gaussianReal 0 σ) :=
    exponent_limit hp ha e s _ hO
  have h0 : cdf (gaussianReal 0 σ) 0=(1/2:ℝ) := by
    rw [cdf_eq_real,Measure.real,Face.gaussian_half_nonpositive σ hσ]
    norm_num
  have hcont := (gaussianReal 0 σ).continuous_cdf_of_noAtoms.continuousAt (x:=0)
  have hN := hcont.tendsto (Iio_mem_nhds (show cdf (gaussianReal 0 σ) 0< (3/4:ℝ) by rw [h0]; norm_num))
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp hN
  let a := r/2
  have ha0 : 0<a := half_pos hr
  have haCDF : cdf (gaussianReal 0 σ) a<(3/4:ℝ) :=
    hsub (show a∈Metric.ball (0:ℝ) r by rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos ha0]; dsimp [a]; linarith)
  have hLim : Tendsto (fun n ↦ P {w | Z n w≤a}) atTop (𝓝 (gaussianReal 0 σ (Iic a))) := by
    have hnull : (gaussianReal 0 σ).map id (frontier (Iic a))=0 := by rw [Measure.map_id,frontier_Iic,measure_singleton]
    have H := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hZ.tendsto hnull
    change Tendsto (fun n ↦ (P.map (Z n)) (Iic a)) atTop (𝓝 ((gaussianReal 0 σ).map id (Iic a))) at H
    rw [Measure.map_id] at H
    apply H.congr
    intro n
    rw [Measure.map_apply_of_aemeasurable (hZ.forall_aemeasurable n) measurableSet_Iic]
    rfl
  have hMass : gaussianReal 0 σ (Iic a)<(3/4:ℝ≥0∞) := by
    rw [cdf_eq_real,Measure.real] at haCDF
    apply (ENNReal.toReal_lt_toReal (measure_ne_top _ _) (ENNReal.div_ne_top (by norm_num) (by norm_num))).mp
    simpa using haCDF
  obtain ⟨M₀,hM₀,hMO₀⟩ := boundedInProbability_of_limit hO (1/64) (by norm_num)
  let M := M₀+1
  have hM : 0<M := by dsimp [M]; linarith
  have hMO : ∀ᶠ n in atTop,P {w | M<‖oracle p e s n w‖}<(1/64:ℝ≥0∞) := by
    filter_upwards [hMO₀] with n hn
    exact (measure_mono (fun w hw ↦ show M₀<‖oracle p e s n w‖ from by
      have H : M<‖oracle p e s n w‖ := hw
      dsimp [M] at H
      linarith)).trans_lt hn
  let he := ParetoClanFractionalScore.edge_law hp
  let b := (1/128:ℝ)/ParetoClanFractionalScore.cdfCoefficient p
  have hb : 0<b := div_pos (by norm_num) he.coefficient_pos
  have hmin : ∀ᶠ n : ℕ in atTop,P {w | (n:ℝ)*Threshold.sampleMin s n w<b}<(1/64:ℝ≥0∞) := by
    have hsmall := (Edge.scaled_tail he (1/128) (by norm_num)).eventually
      (Iio_mem_nhds (show (1/128:ℝ)^(ParetoClanFractionalScore.exponent p)<1/64 by
        rw [show ParetoClanFractionalScore.exponent p=1 from ha,rpow_one]; norm_num))
    filter_upwards [SupportEdgeSpacing.small_minimum_bound he s (show (0:ℝ)<1/128 by norm_num),hsmall,
      eventually_gt_atTop (0:ℕ)] with n hn hs hn0
    have hsub : {w | (n:ℝ)*Threshold.sampleMin s n w<b}⊆
        {w | Edge.scale (ParetoClanFractionalScore.cdfCoefficient p) (ParetoClanFractionalScore.exponent p) n*
          Threshold.sampleMin s n w≤1/128} := by
      intro w hw
      change (n:ℝ)*Threshold.sampleMin s n w<b at hw
      rw [Edge.scale,show ParetoClanFractionalScore.exponent p=1 from ha,inv_one,rpow_one]
      change ParetoClanFractionalScore.cdfCoefficient p*(n:ℝ)*Threshold.sampleMin s n w≤1/128
      have H := (lt_div_iff₀ he.coefficient_pos).mp hw
      nlinarith
    have H := (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono hsub)).trans (hn.trans hs.le)
    apply (ENNReal.toReal_lt_toReal (measure_ne_top _ _) (by norm_num : (1/64:ℝ≥0∞)≠⊤)).mp
    have HH := (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono hsub)).trans_lt (hn.trans_lt hs)
    simpa [Measure.real] using HH
  let := Threshold.weibullExtremeLaw_probability (α:=ParetoClanFractionalScore.exponent p) he.coefficient_pos
  have hMinLim := SupportEdge.minimum_limit he s
  obtain ⟨D,hD,hTail⟩ := boundedInProbability_of_limit hMinLim (1/64) (by norm_num)
  have hsmallMin : ∀ᶠ n : ℕ in atTop,P {w | 1/2<Threshold.sampleMin s n w}<(1/64:ℝ≥0∞) := by
    filter_upwards [hTail,(tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_gt_atTop (2*D))] with n hT hn
    apply (measure_mono ?_).trans_lt hT
    intro w hw
    change 1/2<Threshold.sampleMin s n w at hw
    change D<‖(n:ℝ)^(ParetoClanFractionalScore.exponent p)⁻¹*Threshold.sampleMin s n w‖
    rw [show ParetoClanFractionalScore.exponent p=1 from ha,inv_one,rpow_one,Real.norm_eq_abs,abs_of_nonneg (by positivity [hw.le])]
    nlinarith [mul_pos (show 0<(n:ℝ) by linarith) (show 0<Threshold.sampleMin s n w-1/2 by linarith)]
  let f := BurrSeamConfine.window 1 2
  have hfm : Measurable f := BurrSeamConfine.window_measurable _ _
  have hfi : Integrable f (distanceLaw p) := (integrable_const _).indicator measurableSet_Ioo
  have hf : 0<∫ x,f x ∂distanceLaw p := by
    change 0<∫ x,(Ioo (1:ℝ) 2).indicator (1:ℝ→ℝ) x ∂distanceLaw p
    rw [integral_indicator_one measurableSet_Ioo,Measure.real]
    exact ENNReal.toReal_pos (distance_window_positive hp (by norm_num) (by norm_num)).ne' (measure_ne_top _ _)
  let η := (∫ x,f x ∂distanceLaw p)/2
  have hη : 0<η := half_pos hf
  have hcount : Tendsto (fun n ↦ P {w | empiricalMean s f n w<η}) atTop (𝓝 0) := by
    have H : Tendsto (fun n ↦ P ({w | η≤empiricalMean s f n w}ᶜ)) atTop (𝓝 0) := by
      apply nullEvent_failure
      · intro n
        apply nullMeasurableSet_le aemeasurable_const
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hfm.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      · filter_upwards [s.empiricalMean_tendsto_ae hfm hfi] with w hw
        exact (hw.eventually (Ioi_mem_nhds (half_lt_self hf))).mono fun _ h ↦ h.le
    simpa only [compl_setOf,not_le] using H
  obtain ⟨r',hr',hRoot⟩ := joint_on_positive_branch hp ha e s hM ha0 hb hη
  refine ⟨M+r',by positivity,?_⟩
  filter_upwards [hLim.eventually (Iio_mem_nhds hMass),hMO,hmin,hsmallMin,
    hcount.eventually (Iio_mem_nhds (show (0:ℝ≥0∞)<1/64 by norm_num)),
    hRoot.eventually (Iio_mem_nhds (show (0:ℝ≥0∞)<1/64 by norm_num))] with n hZb hOb hmb hms hc hR
  let E := {w | ∃ v : F,‖v‖≤M+r' ∧ ∃ t∈Ioo 0 (Threshold.sampleMin s n w),
    IsLocalMax (fun z : F×ℝ ↦ full (scaledNuisance p e n z.1)
      (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) z.2) (v,t)}
  let A := {w | Z n w≤a}
  let B := {w | M<‖oracle p e s n w‖}
  let C := {w | (n:ℝ)*Threshold.sampleMin s n w<b}
  let D' := {w | 1/2<Threshold.sampleMin s n w}
  let H := {w | empiricalMean s f n w<η}
  let J := {w | ‖oracle p e s n w‖≤M ∧ a≤Z n w ∧
    b≤(n:ℝ)*Threshold.sampleMin s n w ∧ Threshold.sampleMin s n w≤1/2 ∧
    η≤empiricalMean s f n w ∧
    ¬∃ v∈Metric.ball (oracle p e s n w) r',∃ t∈Ioo 0 (Threshold.sampleMin s n w),
      IsLocalMax (fun z : F×ℝ ↦ full (scaledNuisance p e n z.1)
        (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) z.2) (v,t)}
  have hAll : univ⊆E∪(A∪(B∪(C∪(D'∪(H∪J))))) := by
    intro w _
    by_contra h
    have hE : w∉E := fun hh ↦ h (Or.inl hh)
    have hA : Z n w>a := lt_of_not_ge (fun hh ↦ h (Or.inr (Or.inl hh)))
    have hB : ‖oracle p e s n w‖≤M := le_of_not_gt (fun hh ↦ h (Or.inr (Or.inr (Or.inl hh))))
    have hC : b≤(n:ℝ)*Threshold.sampleMin s n w := le_of_not_gt (fun hh ↦ h (Or.inr (Or.inr (Or.inr (Or.inl hh)))))
    have hD : Threshold.sampleMin s n w≤1/2 := le_of_not_gt (fun hh ↦ h (Or.inr (Or.inr (Or.inr (Or.inr (Or.inl hh))))))
    have hH : η≤empiricalMean s f n w := le_of_not_gt (fun hh ↦ h (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inl hh)))))))
    have hJ : w∉J := fun hh ↦ h (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr (Or.inr hh))))))
    have hJ' : ∃ v∈Metric.ball (oracle p e s n w) r',∃ t∈Ioo 0 (Threshold.sampleMin s n w),
      IsLocalMax (fun z : F×ℝ ↦ full (scaledNuisance p e n z.1)
        (fun i : Fin n ↦ s.obs i w-Threshold.sampleMin s n w) z.2) (v,t) :=
      not_not.mp (fun hh ↦ hJ ⟨hB,hA.le,hC,hD,hH,hh⟩)
    obtain ⟨v,hv,t,ht,hmax⟩ := hJ'
    apply hE
    refine ⟨v,?_,t,ht,hmax⟩
    have hv' := Metric.mem_ball.mp hv
    rw [dist_eq_norm] at hv'
    calc
      _ = ‖(v-oracle p e s n w)+oracle p e s n w‖ := by rw [sub_add_cancel]
      _ ≤ ‖v-oracle p e s n w‖+‖oracle p e s n w‖ := norm_add_le _ _
      _ ≤ _ := by linarith
  have Hbound : 1≤P E+(P A+(P B+(P C+(P D'+(P H+P J))))) := by
    calc
      1 = P univ := measure_univ.symm
      _ ≤ P (E∪(A∪(B∪(C∪(D'∪(H∪J)))))) := measure_mono hAll
      _ ≤ P E+(P A+(P B+(P C+(P D'+(P H+P J))))) :=
        (measure_union_le _ _).trans (add_le_add (le_refl _)
          ((measure_union_le _ _).trans (add_le_add (le_refl _)
            ((measure_union_le _ _).trans (add_le_add (le_refl _)
              ((measure_union_le _ _).trans (add_le_add (le_refl _)
                ((measure_union_le _ _).trans (add_le_add (le_refl _) (measure_union_le _ _))))))))))
  by_contra! h
  have H' := add_le_add h.le (add_le_add hZb.le (add_le_add hOb.le
    (add_le_add hmb.le (add_le_add hms.le (add_le_add hc.le hR.le)))))
  have HH := Hbound.trans H'
  have hfin : (1/8+(3/4+(1/64+(1/64+(1/64+(1/64+1/64))))):ℝ≥0∞)≠⊤ := by
    simp [ENNReal.add_ne_top,ENNReal.div_ne_top]
  have Hreal := ENNReal.toReal_mono hfin HH
  norm_num [ENNReal.toReal_add,ENNReal.toReal_div,ENNReal.div_ne_top] at Hreal

end Asymptotics.ParetoClanUnitJointProbability
