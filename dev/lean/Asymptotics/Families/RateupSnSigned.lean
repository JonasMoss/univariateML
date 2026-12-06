module

public import Asymptotics.Families.RateupSnOddExpansion
import all Asymptotics.Families.RateupSnOddExpansion
import all Asymptotics.Families.RateupSnHeldMagnitude
import all Asymptotics.Families.SkewNormalHeldScaleRate
public import Asymptotics.Families.RateupMixedCLT
public import Asymptotics.Families.CuspRateTransfer
import all Asymptotics.Singular.SkewNormalMoments
import all Asymptotics.Singular.SkewNormalLimit
import all Asymptotics.Singular.SkewNormalTaylor

set_option linter.style.header false
set_option linter.unusedSectionVars false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Matrix
open scoped ENNReal NNReal
namespace Asymptotics.RateupSnSigned
open Singular.SkewNormal SkewNormalHeldScaleRate RateupSnHeldMagnitude RateupSnOddExpansion
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "W" => EuclideanSpace ℝ (Fin 2)
local notation "N0" => gaussianReal 0 1
local notation "Q" => multivariateGaussian (0 : V) (information 1)⁻¹
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem oddScore_measurable (sample : IIDSample P N0) (m : EstimatorSequence Ω V) (n : ℕ) :
    AEMeasurable (oddScore sample m n) P := by
  unfold oddScore
  have hobs (i : ℕ) := (sample.law i).aemeasurable
  have hm := m.measurable_estimate n
  have ht : Measurable tOfGamma := by unfold tOfGamma; fun_prop
  have hc : Measurable (fun z : ℝ×ℝ ↦ correction z.1 z.2) := by
    have hΦ := UnivariateML.SkewLSGaussian.cdf_continuous.measurable
    unfold correction uAux zAux alphaOfT
    fun_prop
  have hscore : AEMeasurable (normalizedScore sample score n) P := by
    unfold normalizedScore
    exact (Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦ score_continuous.measurable.comp_aemeasurable (hobs i)).const_smul (sqrt (n:ℝ))⁻¹
  let t (w : Ω) := tOfGamma (m.estimate n w 2)
  have htm : Measurable t := ht.comp ((PiLp.continuous_apply 2 _ 2).measurable.comp hm)
  let F (w : Ω) := 2*k*(normalizedScore sample score n w) 2
  let G (w : Ω) := (sqrt (n:ℝ))⁻¹*∑ i ∈ Finset.range n,
    (correction ((sample.obs i w-m.estimate n w 0)/m.estimate n w 1) (t w)-
      correction ((sample.obs i w-m.estimate n w 0)/m.estimate n w 1) (-t w))/(t w)^3
  have hF : AEMeasurable F P := ((PiLp.continuous_apply 2 _ 2).measurable.comp_aemeasurable hscore).const_mul _
  have hG : AEMeasurable G P := by
    unfold G
    apply AEMeasurable.const_mul
    apply Finset.aemeasurable_fun_sum
    intro i _
    have hy : AEMeasurable (fun w ↦ (sample.obs i w-m.estimate n w 0)/m.estimate n w 1) P :=
      ((hobs i).sub ((PiLp.continuous_apply 2 _ 0).measurable.comp hm).aemeasurable).div
        ((PiLp.continuous_apply 2 _ 1).measurable.comp hm).aemeasurable
    exact ((hc.comp_aemeasurable (hy.prodMk htm.aemeasurable)).sub
      (hc.comp_aemeasurable (hy.prodMk htm.neg.aemeasurable))).div (htm.aemeasurable.pow_const 3)
  let A : Set Ω := t ⁻¹' {0}
  have hA : MeasurableSet A := htm (measurableSet_singleton _)
  classical
  refine ⟨A.piecewise (hF.mk F) (hG.mk G), (hF.measurable_mk).piecewise hA hG.measurable_mk,?_⟩
  filter_upwards [hF.ae_eq_mk,hG.ae_eq_mk] with w hw₁ hw₂
  change (if t w=0 then F w else G w)=_
  by_cases hh : t w=0 <;> simp [A,hh,hw₁,hw₂]

theorem skew_null : Q {z : V | z 2=0}=0 := by
  have h := measurePreserving_eval_multivariateGaussian (μ := (0 : V))
    (Matrix.posDef_inv_iff.mpr (information_posDef one_pos)).posSemidef (i := (2 : Fin 3))
  have he : Measure.map (fun z : V ↦ z 2) Q = gaussianReal 0 6 := by
    rw [information_inverse 1 one_pos] at h ⊢
    simpa using h.map_eq
  let := nullSingletonClass_gaussianReal (μ:=0) (v:=6) (by norm_num)
  have hs := congrArg (fun μ : Measure ℝ ↦ μ {0}) he
  rw [Measure.map_apply (by fun_prop) (measurableSet_singleton 0),measure_singleton] at hs
  exact hs

theorem joint_scale_odd (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    TendstoInDistribution (fun n w ↦ (WithLp.toLp 2 ![(rootNError m.estimate truth n w) 1,
      oddScore sample m n w] : W)) atTop
      (fun z : V ↦ (WithLp.toLp 2 ![min 0 (z 1), k*z 2/3] : W)) (fun _ ↦ P) Q := by
  let I := Matrix.toEuclideanCLM (𝕜:=ℝ) (information 1)
  have h := (scoreMoments.inverse_information_clt sample).continuous_comp I.continuous
  have he (v : V) : I (Matrix.toEuclideanCLM (𝕜:=ℝ) (information 1)⁻¹ v)=v := by
    dsimp [I]
    rw [← mul_apply_eq_comp,← map_mul,
      Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp (information_posDef one_pos).isUnit),map_one]
    rfl
  let f (u : V) : W := WithLp.toLp 2 ![min 0 (u 1/2),2*k*u 2]
  have hf : Continuous f := by
    unfold f
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_const.min ((PiLp.continuous_apply 2 _ 1).div_const _)
    · exact continuous_const.mul (PiLp.continuous_apply 2 _ 2)
  have h' := (h.congr (fun n ↦ ae_of_all _ fun w ↦ he _) (ae_of_all _ fun _ ↦ rfl)).continuous_comp hf
  have H : TendstoInDistribution (fun n w ↦ f (normalizedScore sample score n w)) atTop
      (fun z : V ↦ (WithLp.toLp 2 ![min 0 (z 1),k*z 2/3] : W)) (fun _ ↦ P) Q := by
    refine h'.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun z ↦ ?_)
    have hi : I z=WithLp.toLp 2 ![z 0,2*z 1,z 2/6] := by
      ext i; fin_cases i <;> simp [I,information,Matrix.mulVec_diagonal]; ring
    change f (I z)=_
    rw [hi]
    ext i; fin_cases i <;> simp [f] <;> ring
  have e := held_regular_projection sample m hm
  have ea : TendstoInMeasure P (fun n w ↦ (rootNError m.estimate truth n w) 1-
      min 0 ((normalizedScore sample score n w) 1/2)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm] at e ⊢
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (e ε hε)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hw
    change ε≤‖(rootNError m.estimate truth n w) 1-min 0 ((normalizedScore sample score n w) 1/2)-0‖ at hw
    rw [sub_zero] at hw
    exact hw.trans (by simpa [projected] using PiLp.norm_apply_le (rootNError m.estimate truth n w-
      projected (normalizedScore sample score n w)) 1)
  have eb := odd_score_linearization sample m hm
  have ep := RateupMixedCLT.pair_error_small _ _ ea eb
  apply limit_of_sub_tendstoInMeasure H
  · intro n
    apply (MeasurableEquiv.toLp 2 (Fin 2 → ℝ)).measurable.comp_aemeasurable
    apply AEMeasurable.of_eval
    intro i
    fin_cases i
    · exact ((PiLp.continuous_apply 2 _ 1).measurable.comp
        (((m.measurable_estimate n).sub_const truth).const_smul (sqrt (n:ℝ)))).aemeasurable
    · exact oddScore_measurable sample m n
  · have heq : (fun n w ↦ (WithLp.toLp 2 ![(rootNError m.estimate truth n w) 1, oddScore sample m n w] : W)-f (normalizedScore sample score n w)) = (fun n w ↦ (WithLp.toLp 2 ![(rootNError m.estimate truth n w) 1-min 0 ((normalizedScore sample score n w) 1/2),oddScore sample m n w-2*k*(normalizedScore sample score n w) 2] : W)) := by
      funext n w
      ext i
      fin_cases i <;> simp [f]
    rw [heq]
    exact ep

theorem joint_magnitude_odd (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (WithLp.toLp 2 ![sqrt (sqrt (n:ℝ))*|toDirect (m.estimate n w) 2|,
      oddScore sample m n w] : W)) atTop
      (fun z : V ↦ (WithLp.toLp 2 ![sqrt (-(min 0 (z 1))*(2/b^2)),k*z 2/3] : W)) (fun _ ↦ P) Q := by
  let a (n : ℕ) (w : Ω) := (rootNError m.estimate truth n w) 1
  let s (n : ℕ) (w : Ω) := m.estimate n w 1
  let φ (x : ℝ) := (1+x)/(x^2-c)
  have hφ : ContinuousAt φ 1 := by
    apply (continuous_const.add continuous_id).continuousAt.div ((continuous_id.pow 2).sub continuous_const).continuousAt
    change (1:ℝ)^2-c≠0
    unfold c
    nlinarith [sq_pos_of_pos b_pos]
  have hφ1 : φ 1=2/b^2 := by unfold φ c; norm_num
  have hcons := competitive_consistent sample m (held_competitive sample m hm)
  have hs : TendstoInMeasure P s atTop (fun _ ↦ 1) := by
    exact consistent_map hcons (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousAt
  have hratio := consistent_map hs hφ
  rw [hφ1] at hratio
  let g (x : W×ℝ) : W := WithLp.toLp 2 ![sqrt (-(x.1 0)*x.2),x.1 1]
  have hg : Continuous g := by
    unfold g
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_sqrt.comp ((((PiLp.continuous_apply 2 _ 0).comp continuous_fst).neg).mul continuous_snd)
    · exact (PiLp.continuous_apply 2 _ 1).comp continuous_fst
  have H := TendstoInDistribution.continuous_comp_prodMk_of_tendstoInMeasure_const hg
    (joint_scale_odd sample m hm) hratio (fun n : ℕ ↦ (show Measurable φ by unfold φ; fun_prop).comp
      ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).measurable.comp (m.measurable_estimate n)) |>.aemeasurable)
  have herror : TendstoInMeasure P (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*|toDirect (m.estimate n w) 2|-
      sqrt (-a n w*φ (s n w))) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    have hc : 0<1-c := by unfold c; nlinarith [sq_pos_of_pos b_pos]
    have hclose : Tendsto (fun n ↦ P {w | (1-c)/4≤dist (s n w) 1}) atTop (𝓝 0) :=
      tendstoInMeasure_iff_dist.mp hs _ (by positivity)
    have h := hm.add hclose
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using h)
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    refine (measure_mono (t:={w | ¬ (m.estimate n w∈heldDomain 1 ∧ IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w))} ∪
      {w | (1-c)/4≤dist (s n w) 1}) ?_).trans (by simpa only [not_and] using (measure_union_le
        (μ:=P) {w | ¬ (m.estimate n w∈heldDomain 1 ∧ IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w))}
        {w | (1-c)/4≤dist (s n w) 1}))
    intro w hw
    by_contra hh
    have hfit : m.estimate n w∈heldDomain 1 ∧ IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w) :=
      not_not.mp (fun h ↦ hh (Or.inl h))
    have hnear : dist (s n w) 1<(1-c)/4 := not_le.mp (fun h ↦ hh (Or.inr h))
    rw [Real.dist_eq] at hnear
    have hp : c<(s n w)^2 := by
      nlinarith [(abs_lt.mp hnear).1,sq_nonneg (s n w-1)]
    have hsq := held_shape_square hfit.1 hp
    have hEq : sqrt (sqrt (n:ℝ))*|toDirect (m.estimate n w) 2|=sqrt (-a n w*φ (s n w)) := by
      have hsq' : (sqrt (sqrt (n:ℝ))*|toDirect (m.estimate n w) 2|)^2=-a n w*φ (s n w) := by
        rw [mul_pow,sq_sqrt (sqrt_nonneg _),sq_abs,hsq]
        change sqrt (n:ℝ)*((1-(s n w)^2)/((s n w)^2-c))= -(sqrt (n:ℝ)*(s n w-1))*((1+s n w)/((s n w)^2-c))
        field_simp; ring
      rw [← hsq',sqrt_sq (by positivity)]
    exact hε.not_ge (by simpa [hEq] using hw)
  have HH : TendstoInDistribution
      (fun n w ↦ (WithLp.toLp 2 ![sqrt (-a n w*φ (s n w)),oddScore sample m n w] : W)) atTop
      (fun z : V ↦ (WithLp.toLp 2 ![sqrt (-(min 0 (z 1))*(2/b^2)),k*z 2/3] : W)) (fun _ ↦ P) Q := H
  have ez : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0:ℝ)) atTop (fun _ ↦ 0) := by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [not_le.mpr hε]
  have e := RateupMixedCLT.pair_error_small _ _ herror ez
  apply limit_of_sub_tendstoInMeasure HH
  · intro n
    apply (MeasurableEquiv.toLp 2 (Fin 2 → ℝ)).measurable.comp_aemeasurable
    apply AEMeasurable.of_eval
    intro i
    fin_cases i
    · exact (continuous_abs.measurable.comp ((PiLp.continuous_apply 2 _ 2).measurable.comp
        (toDirect_measurable.comp (m.measurable_estimate n)))).const_mul _ |>.aemeasurable
    · exact oddScore_measurable sample m n
  · have heq : (fun (n : ℕ) w ↦ (WithLp.toLp 2 ![sqrt (sqrt (n:ℝ))*|toDirect (m.estimate n w) 2|,oddScore sample m n w] : W)-
        (WithLp.toLp 2 ![sqrt (-a n w*φ (s n w)),oddScore sample m n w] : W)) =
        (fun (n : ℕ) w ↦ (WithLp.toLp 2 ![sqrt (sqrt (n:ℝ))*|toDirect (m.estimate n w) 2|-sqrt (-a n w*φ (s n w)),0] : W)) := by
      funext n w
      ext i
      fin_cases i <;> simp
    rw [heq]
    exact e

/-- Actual shape has the same weak sign as the observed odd contrast. -/
theorem fitted_sign (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (n : ℕ) (w : Ω) (hn : 0<n) (hp : m.estimate n w∈heldDomain 1)
    (hm : IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w)) :
    (sqrt (sqrt (n:ℝ))*toDirect (m.estimate n w) 2)*oddScore sample m n w≥0 := by
  have h := reflected_maximum_sign sample m n w hn hp hm
  change 0≤(sqrt (sqrt (n:ℝ))*alphaOfT (tOfGamma (m.estimate n w 2)))*oddScore sample m n w
  unfold alphaOfT
  rw [mul_assoc,div_mul_eq_mul_div]
  positivity

theorem held_shape_signed_limit (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*toDirect (m.estimate n w) 2) atTop
      (fun z : V ↦ if z 2<0 then -sqrt (-(min 0 (z 1))*(2/b^2)) else sqrt (-(min 0 (z 1))*(2/b^2)))
      (fun _ ↦ P) Q := by
  let X (n : ℕ) (w : Ω) := sqrt (sqrt (n:ℝ))*toDirect (m.estimate n w) 2
  let Y (n : ℕ) (w : Ω) : W := WithLp.toLp 2 ![|X n w|,oddScore sample m n w]
  let L (z : V) : W := WithLp.toLp 2 ![sqrt (-(min 0 (z 1))*(2/b^2)),k*z 2/3]
  let B (z : V) := if z 2<0 then -(L z 0) else L z 0
  have hY : TendstoInDistribution Y atTop L (fun _ ↦ P) Q := by
    have h := joint_magnitude_odd sample m hm
    refine h.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    dsimp [Y,X]
    rw [abs_mul,abs_of_nonneg (sqrt_nonneg _)]
  have hX (n : ℕ) : AEMeasurable (X n) P :=
    ((PiLp.continuous_apply 2 _ 2).measurable.comp (toDirect_measurable.comp (m.measurable_estimate n))).const_mul _ |>.aemeasurable
  have hB : AEMeasurable B Q := by
    have hL : Measurable (fun z : V ↦ L z 0) := by
      change Measurable (fun z : V ↦ sqrt (-(min 0 (z 1))*(2/b^2)))
      fun_prop
    exact (hL.neg.piecewise (isOpen_lt (PiLp.continuous_apply 2 _ 2) continuous_const).measurableSet hL).aemeasurable
  refine ⟨hX,hB,?_⟩
  apply tendsto_of_forall_isClosed_limsup_le'
  intro C hC
  let A : Set W := ({v | 0≤v 1}∩(fun v : W ↦ v 0) ⁻¹' C) ∪ ({v | v 1≤0}∩(fun v : W ↦ -(v 0)) ⁻¹' C)
  have hA : IsClosed A := ( (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (hC.preimage (PiLp.continuous_apply 2 _ 0))).union ((isClosed_le (PiLp.continuous_apply 2 _ 1) continuous_const).inter
      (hC.preimage (PiLp.continuous_apply 2 _ 0).neg))
  have hlim : (Measure.map L Q) A≤(Measure.map B Q) C := by
    rw [Measure.map_apply_of_aemeasurable hY.aemeasurable_limit hA.measurableSet,Measure.map_apply_of_aemeasurable hB hC.measurableSet]
    apply measure_mono_ae
    have hnull : ∀ᵐ z ∂Q, z 2≠0 := by
      rw [ae_iff]
      simpa using skew_null
    filter_upwards [hnull] with z hz
    intro h
    change L z∈A at h
    change B z∈C
    rcases lt_or_gt_of_ne hz with hn|hp
    · have hs : L z 1<0 := by change k*z 2/3<0; exact div_neg_of_neg_of_pos (mul_neg_of_pos_of_neg k_pos hn) (by norm_num)
      rcases h with h|h
      · exact (not_le.mpr hs h.1).elim
      · simpa [B,hn] using h.2
    · have hs : 0<L z 1 := by change 0<k*z 2/3; exact div_pos (mul_pos k_pos hp) (by norm_num)
      rcases h with h|h
      · simpa [B,not_lt.mpr hp.le] using h.2
      · exact (not_le.mpr hs h.1).elim
  let E (n : ℕ) := {w | ¬ (m.estimate n w∈heldDomain 1 ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w))}
  have hineq : ∀ᶠ n in atTop, (P.map (X n)) C≤(P.map (Y n)) A+P (E n) := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    rw [Measure.map_apply_of_aemeasurable (hX n) hC.measurableSet,Measure.map_apply_of_aemeasurable (hY.forall_aemeasurable n) hA.measurableSet]
    refine (measure_mono (t:=Y n ⁻¹' A ∪ E n) ?_).trans (measure_union_le _ _)
    intro w hw
    by_cases hh : m.estimate n w∈heldDomain 1 ∧ IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w)
    · left
      have h := fitted_sign sample m n w hn hh.1 hh.2
      change X n w∈C at hw
      change Y n w∈A
      rcases lt_trichotomy (X n w) 0 with hp|he|hp
      · right
        have hs : oddScore sample m n w≤0 := nonpos_of_mul_nonneg_right h hp
        exact ⟨hs,by simpa [Y,abs_of_neg hp] using hw⟩
      · rcases le_total 0 (oddScore sample m n w) with hs|hs
        · left; exact ⟨hs,by simpa [Y,he] using hw⟩
        · right; exact ⟨hs,by simpa [Y,he] using hw⟩
      · left
        have hs : 0≤oddScore sample m n w := nonneg_of_mul_nonneg_right h hp
        exact ⟨hs,by simpa [Y,abs_of_pos hp] using hw⟩
    · exact Or.inr hh
  have h := limsup_le_limsup (f:=atTop) hineq
  change _ ≤ limsup ((fun n ↦ (P.map (Y n)) A)+(fun n ↦ P (E n))) atTop at h
  rw [ENNReal.limsup_add_of_right_tendsto_zero (show Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) from hm)] at h
  exact h.trans ((ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hY.tendsto hA).trans hlim)

theorem held_signed_limit_affine {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain ω) m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*(toDirect (m.estimate n w) 2)) atTop
      (fun z : V ↦ if z 2<0 then -sqrt (-(min 0 (z 1))*(2/b^2)) else sqrt (-(min 0 (z 1))*(2/b^2)))
      (fun _ ↦ P) Q := by
  have hf : MaximizesInProbability (normalizeSample hω sample) logDensity (heldDomain 1)
      (normalizeEstimate ξ ω m) := by
    unfold MaximizesInProbability at *
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hfit
    apply hw
    have hp : normalizeParam ξ ω (m.estimate n w) ∈ heldDomain 1 := by
      apply (affine_held_mem ξ hω _).mp
      rw [affineParam_normalizeParam ξ hω]
      exact hfit.1
    refine ⟨hp,?_⟩
    intro q hq
    have h := hfit.2 ((affine_held_mem ξ hω q).mpr hq)
    change sampleLogLikelihood sample logDensity n w (affineParam ξ ω q) ≤
      sampleLogLikelihood sample logDensity n w (m.estimate n w) at h
    rw [← affineParam_normalizeParam ξ hω (m.estimate n w),
      normalized_sampleLog hω sample n w hq.1,normalized_sampleLog hω sample n w hp.1] at h
    change sampleLogLikelihood (normalizeSample hω sample) logDensity n w q ≤
      sampleLogLikelihood (normalizeSample hω sample) logDensity n w (normalizeParam ξ ω (m.estimate n w))
    linarith only [h]
  have ht := held_shape_signed_limit (normalizeSample hω sample) (normalizeEstimate ξ ω m) hf
  have he (n : ℕ) (w : Ω) : toDirect (m.estimate n w) 2 =
      toDirect ((normalizeEstimate ξ ω m).estimate n w) 2 := by
    change _ = toDirect (normalizeParam ξ ω (m.estimate n w)) 2
    conv_lhs => rw [← affineParam_normalizeParam ξ hω (m.estimate n w),toDirect_affine]
    rfl
  simpa only [he] using ht

theorem held_signed_limit_reported {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample directLogDensity {q : V | q 1=ω} m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*m.estimate n w 2) atTop
      (fun z : V ↦ if z 2<0 then -sqrt (-(min 0 (z 1))*(2/b^2)) else sqrt (-(min 0 (z 1))*(2/b^2)))
      (fun _ ↦ P) Q := by
  let mc : EstimatorSequence Ω V :=
    ⟨fun n w ↦ toCentered (m.estimate n w),
      fun n ↦ continuous_toCentered.measurable.comp (m.measurable_estimate n)⟩
  have hf : MaximizesInProbability sample logDensity (heldDomain ω) mc := by
    unfold MaximizesInProbability at *
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hfit
    apply hw
    have hd : m.estimate n w ∈ directDomain := by
      change 0 < m.estimate n w 1
      exact hfit.1 ▸ hω
    refine ⟨⟨toCentered_mem hd,?_⟩,?_⟩
    · change toDirect (toCentered (m.estimate n w)) 1=ω
      rw [toDirect_toCentered]
      exact hfit.1
    · intro q hq
      have he := hfit.2 (show toDirect q ∈ {q : V | q 1=ω} from hq.2)
      simpa [sampleLogLikelihood,logDensity,mc,toDirect_toCentered] using he
  simpa [mc,toDirect_toCentered] using held_signed_limit_affine hω sample mc hf

/-- Signed shape oracle as a function of the inverse-information
Gaussian score. -/
noncomputable def signedOracle (z : V) : ℝ :=
  if z 2<0 then -sqrt (-(min 0 (z 1))*(2/b^2)) else sqrt (-(min 0 (z 1))*(2/b^2))

/-- The two free reported coordinates have one common signed
quarter-root limit. The centered mean has the faster root-n rate. -/
theorem held_joint_signed_limit (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain 1) m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (sqrt (sqrt (n:ℝ))*toDirect (m.estimate n w) 0,
        sqrt (sqrt (n:ℝ))*toDirect (m.estimate n w) 2)) atTop
      (fun z : V ↦ (-b*signedOracle z,signedOracle z)) (fun _ ↦ P) Q := by
  let X (n : ℕ) (w : Ω) := sqrt (sqrt (n:ℝ))*toDirect (m.estimate n w) 2
  let R (p : V) := p 1*sqrt (b^2-c*(tOfGamma (p 2))^2)
  have hX : TendstoInDistribution X atTop signedOracle (fun _ ↦ P) Q := held_shape_signed_limit sample m hm
  have hR : Continuous R := by
    unfold R
    exact (PiLp.continuous_apply 2 _ 1).mul
      (continuous_sqrt.comp (continuous_const.sub
        (continuous_const.mul ((continuous_tOfGamma.comp (PiLp.continuous_apply 2 _ 2)).pow 2))))
  have hcons := competitive_consistent sample m (held_competitive sample m hm)
  have hRc : TendstoInMeasure P (fun n w ↦ R (m.estimate n w)) atTop (fun _ ↦ b) := by
    have H := consistent_map hcons hR.continuousAt
    have he : R truth=b := by simp [R,truth,tOfGamma_zero,sqrt_sq b_pos.le]
    rwa [he] at H
  have H := TendstoInDistribution.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g:=fun z : ℝ×ℝ ↦ (-z.2*z.1,z.1))
    ((continuous_snd.neg.mul continuous_fst).prodMk continuous_fst) hX hRc
    (fun n ↦ (hR.measurable.comp (m.measurable_estimate n)).aemeasurable)
  let Y (n : ℕ) (w : Ω) := sqrt (sqrt (n:ℝ))*m.estimate n w 0
  have hY : TendstoInMeasure P Y atTop (fun _ ↦ 0) := by
    have h := (held_projected_limit sample m hm).continuous_comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0)
    have ht := boundedInProbability_of_limit h
    have hn : Tendsto (fun (n : ℕ) ↦ (sqrt (sqrt (n:ℝ)))⁻¹) atTop (𝓝 0) :=
      (tendsto_sqrt_atTop.comp (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).inv_tendsto_atTop
    have hh := Cusp.bounded_mul_vanishing ht hn
    apply hh.congr
    · intro n
      exact ae_of_all _ fun w ↦ by
        change (sqrt (sqrt (n:ℝ)))⁻¹*(rootNError m.estimate truth n w) 0=Y n w
        by_cases hn : n=0
        · subst n; simp [rootNError,Y]
        · have hpos : 0<sqrt (sqrt (n:ℝ)) := sqrt_pos.2 (sqrt_pos.2 (Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)))
          change (sqrt (sqrt (n:ℝ)))⁻¹*(sqrt (n:ℝ)*(m.estimate n w 0-0))=_
          rw [sub_zero,← sq_sqrt (sqrt_nonneg (n:ℝ))]
          unfold Y
          rw [sq_sqrt (sqrt_nonneg (n:ℝ))]
          field_simp [hpos.ne']
          rw [sq_sqrt (sqrt_nonneg (n:ℝ))]
    · exact ae_of_all _ fun _ ↦ rfl
  apply limit_of_sub_tendstoInMeasure H
  · intro n
    exact ((((PiLp.continuous_apply 2 _ 0).measurable.comp (toDirect_measurable.comp (m.measurable_estimate n))).const_mul _).prodMk
      (((PiLp.continuous_apply 2 _ 2).measurable.comp (toDirect_measurable.comp (m.measurable_estimate n))).const_mul _)).aemeasurable
  · rw [tendstoInMeasure_iff_norm] at hY ⊢
    intro ε hε
    have H := hm.add (hY ε hε)
    simp only [add_zero] at H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    refine (measure_mono (t:={w | ¬ (m.estimate n w∈heldDomain 1 ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w))} ∪ {w | ε≤‖Y n w-0‖}) ?_).trans (measure_union_le _ _)
    intro w hw
    by_cases hf : m.estimate n w∈heldDomain 1 ∧ IsMaxOn (sampleLogLikelihood sample logDensity n w) (heldDomain 1) (m.estimate n w)
    · right
      let p := m.estimate n w
      let t := tOfGamma (p 2)
      have hpos : 0<b^2-c*t^2 := (gamma_valid_iff (p 2)).mpr hf.1.1.2
      have he : sqrt (sqrt (n:ℝ))*toDirect p 0-(-R p*X n w)=Y n w := by
        change sqrt (sqrt (n:ℝ))*(p 0-p 1*t)-
          (-(p 1*sqrt (b^2-c*t^2))*(sqrt (sqrt (n:ℝ))*(t/sqrt (b^2-c*t^2))))=sqrt (sqrt (n:ℝ))*p 0
        have hT : sqrt (b^2-c*t^2)*(t/sqrt (b^2-c*t^2))=t := by field_simp [(sqrt_pos.2 hpos).ne']
        calc
          _ = sqrt (sqrt (n:ℝ))*(p 0-p 1*t)+sqrt (sqrt (n:ℝ))*p 1*(sqrt (b^2-c*t^2)*(t/sqrt (b^2-c*t^2))) := by ring
          _ = _ := by rw [hT]; ring
      change ε≤‖((sqrt (sqrt (n:ℝ))*toDirect p 0-(-R p*X n w)),X n w-X n w)-0‖ at hw
      rw [he] at hw
      simpa [Prod.norm_def,Real.norm_eq_abs] using hw
    · exact Or.inl hf


theorem held_joint_signed_affine {ξ ω : ℝ} (hω : 0<ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity (heldDomain ω) m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (sqrt (sqrt (n:ℝ))*(toDirect (m.estimate n w) 0-ξ),
      sqrt (sqrt (n:ℝ))*toDirect (m.estimate n w) 2)) atTop
      (fun z : V ↦ (-ω*b*signedOracle z,signedOracle z)) (fun _ ↦ P) Q := by
  have hf : MaximizesInProbability (normalizeSample hω sample) logDensity (heldDomain 1)
      (normalizeEstimate ξ ω m) := by
    unfold MaximizesInProbability at *
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hfit
    apply hw
    have hp : normalizeParam ξ ω (m.estimate n w) ∈ heldDomain 1 := by
      apply (affine_held_mem ξ hω _).mp
      rw [affineParam_normalizeParam ξ hω]
      exact hfit.1
    refine ⟨hp,?_⟩
    intro q hq
    have h := hfit.2 ((affine_held_mem ξ hω q).mpr hq)
    change sampleLogLikelihood sample logDensity n w (affineParam ξ ω q) ≤
      sampleLogLikelihood sample logDensity n w (m.estimate n w) at h
    rw [← affineParam_normalizeParam ξ hω (m.estimate n w),
      normalized_sampleLog hω sample n w hq.1,normalized_sampleLog hω sample n w hp.1] at h
    change sampleLogLikelihood (normalizeSample hω sample) logDensity n w q ≤
      sampleLogLikelihood (normalizeSample hω sample) logDensity n w (normalizeParam ξ ω (m.estimate n w))
    linarith only [h]
  have H := (held_joint_signed_limit (normalizeSample hω sample) (normalizeEstimate ξ ω m) hf).continuous_comp
    (g:=fun z : ℝ×ℝ ↦ (ω*z.1,z.2)) ((continuous_const.mul continuous_fst).prodMk continuous_snd)
  refine H.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun z ↦ ?_)
  · have he := toDirect_affine ξ ω (normalizeParam ξ ω (m.estimate n w))
    rw [affineParam_normalizeParam ξ hω] at he
    have h0 := congrArg (fun v : V ↦ v 0) he
    have h2 := congrArg (fun v : V ↦ v 2) he
    change toDirect (m.estimate n w) 0=ξ+ω*toDirect (normalizeParam ξ ω (m.estimate n w)) 0 at h0
    change toDirect (m.estimate n w) 2=toDirect (normalizeParam ξ ω (m.estimate n w)) 2 at h2
    apply Prod.ext
    · change ω*(sqrt (sqrt (n:ℝ))*toDirect (normalizeParam ξ ω (m.estimate n w)) 0)=
        sqrt (sqrt (n:ℝ))*(toDirect (m.estimate n w) 0-ξ)
      rw [h0]
      ring
    · change sqrt (sqrt (n:ℝ))*toDirect (normalizeParam ξ ω (m.estimate n w)) 2=sqrt (sqrt (n:ℝ))*toDirect (m.estimate n w) 2
      rw [h2]
  · apply Prod.ext
    · change ω*(-b*signedOracle z)=-ω*b*signedOracle z
      ring
    · rfl

/-- Full signed joint limit in the direct reported location and shape
at a normal truth, with direct scale held fixed. -/
theorem held_joint_signed_reported {ξ ω : ℝ} (hω : 0<ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample directLogDensity {q : V | q 1=ω} m) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (sqrt (sqrt (n:ℝ))*(m.estimate n w 0-ξ),
      sqrt (sqrt (n:ℝ))*m.estimate n w 2)) atTop
      (fun z : V ↦ (-ω*b*signedOracle z,signedOracle z)) (fun _ ↦ P) Q := by
  let mc : EstimatorSequence Ω V :=
    ⟨fun n w ↦ toCentered (m.estimate n w),
      fun n ↦ continuous_toCentered.measurable.comp (m.measurable_estimate n)⟩
  have hf : MaximizesInProbability sample logDensity (heldDomain ω) mc := by
    unfold MaximizesInProbability at *
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hfit
    apply hw
    have hd : m.estimate n w ∈ directDomain := by
      change 0 < m.estimate n w 1
      exact hfit.1 ▸ hω
    refine ⟨⟨toCentered_mem hd,?_⟩,?_⟩
    · change toDirect (toCentered (m.estimate n w)) 1=ω
      rw [toDirect_toCentered]
      exact hfit.1
    · intro q hq
      have he := hfit.2 (show toDirect q ∈ {q : V | q 1=ω} from hq.2)
      simpa [sampleLogLikelihood,logDensity,mc,toDirect_toCentered] using he
  simpa [mc,toDirect_toCentered] using held_joint_signed_affine hω sample mc hf


end Asymptotics.RateupSnSigned
end
