module

public import Asymptotics.Singular.SkewNormalConsistency
public import Mathlib.Topology.UniformSpace.HeineCantor
public import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.Chaining Asymptotics
open scoped ENNReal NNReal

namespace Asymptotics.Singular.SkewNormal

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "N0" => gaussianReal 0 1

@[expose] noncomputable def truthAt (ξ ω : ℝ) : V := WithLp.toLp 2 ![ξ,ω,0]
theorem truthAt_mem (ξ ω : ℝ) (hω : 0 < ω) : truthAt ξ ω ∈ centeredDomain := by
  simp [truthAt,centeredDomain,hω,gstar_pos]
theorem toDirect_truthAt (ξ ω : ℝ) : toDirect (truthAt ξ ω) = truthAt ξ ω := by
  ext i
  fin_cases i <;> simp [truthAt,toDirect,tOfGamma_zero,alphaOfT]

@[expose] noncomputable def sixthScale (n : ℕ) : ℝ := (n:ℝ)^(1/6:ℝ)

theorem sixthScale_pos {n : ℕ} (hn : 0 < n) : 0 < sixthScale n :=
  rpow_pos_of_pos (by exact_mod_cast hn) _

theorem sixthScale_cube (n : ℕ) : (sixthScale n)^3 = sqrt (n:ℝ) := by
  unfold sixthScale
  rw [← Real.rpow_natCast,← Real.rpow_mul (Nat.cast_nonneg n),sqrt_eq_rpow]
  norm_num

theorem sixthScale_square (n : ℕ) : (sixthScale n)^2 = (n:ℝ)^(1/3:ℝ) := by
  unfold sixthScale
  rw [← Real.rpow_natCast,← Real.rpow_mul (Nat.cast_nonneg n)]
  norm_num

theorem sixthScale_inv_tendsto : Tendsto (fun n : ℕ ↦ (sixthScale n)⁻¹) atTop (𝓝 0) :=
  tendsto_inv_atTop_zero.comp ((tendsto_rpow_atTop (by norm_num : (0:ℝ) < 1/6)).comp
    tendsto_natCast_atTop_atTop)

theorem tOfGamma_smul_cube (a g : ℝ) : tOfGamma (a^3*g) = a*tOfGamma g := by
  apply (show Odd (3:ℕ) by decide).strictMono_pow.injective
  change (tOfGamma (a^3*g))^3 = (a*tOfGamma g)^3
  rw [tOfGamma_cube,mul_pow,tOfGamma_cube]
  ring

/-- Coordinatewise sixth-, third-, sixth-root direct scaling. -/
@[expose] noncomputable def directScale (n : ℕ) (v : V) : V :=
  WithLp.toLp 2 ![sixthScale n*v 0,(sixthScale n)^2*v 1,sixthScale n*v 2]

theorem directScale_continuous (n : ℕ) : Continuous (directScale n) := by
  unfold directScale
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp <;>
    exact continuous_const.mul (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) _)

@[expose] noncomputable def Tshape (v : V) : ℝ := tOfGamma (v 2)
theorem Tshape_continuous : Continuous Tshape :=
  continuous_tOfGamma.comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)

/-- Limit map in the actual direct coordinates. -/
@[expose] noncomputable def directLimitMap (ω : ℝ) (v : V) : V :=
  let T := Tshape v
  WithLp.toLp 2 ![-ω*T,ω*T^2/2,T/b]

theorem directLimitMap_continuous (ω : ℝ) : Continuous (directLimitMap ω) := by
  unfold directLimitMap
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp
  · exact continuous_const.mul Tshape_continuous
  · exact (continuous_const.mul (Tshape_continuous.pow 2)).div_const _
  · exact Tshape_continuous.div_const _

/-- After rationalizing the scale square root, the rescaled inverse
chart is an ordinary continuous function of (lam,v) at lam=0. -/
@[expose] noncomputable def rescaledInverse (ω : ℝ) (q : ℝ × V) : V :=
  let lam := q.1
  let v := q.2
  let T := Tshape v
  let t := lam*T
  let s := sqrt (1+t^2)
  WithLp.toLp 2 ![lam^2*v 0-(ω+lam^3*v 1)*T,
    lam*v 1*s+ω*T^2/(1+s), T/sqrt (b^2-c*t^2)]

theorem rescaledInverse_zero (ω : ℝ) (v : V) :
    rescaledInverse ω (0,v) = directLimitMap ω v := by
  ext i
  fin_cases i <;> norm_num [rescaledInverse,directLimitMap,sqrt_sq b_pos.le]

theorem rescaledInverse_continuousOn (ω : ℝ) :
    ContinuousOn (rescaledInverse ω) {q : ℝ × V | q.1*Tshape q.2 ∈ tDomain} := by
  let U : Set (ℝ × V) := {q | q.1*Tshape q.2 ∈ tDomain}
  have hT : Continuous (fun q : ℝ × V ↦ Tshape q.2) := Tshape_continuous.comp continuous_snd
  have ht : Continuous (fun q : ℝ × V ↦ q.1*Tshape q.2) := continuous_fst.mul hT
  have hs : Continuous (fun q : ℝ × V ↦ sqrt (1+(q.1*Tshape q.2)^2)) :=
    (continuous_const.add (ht.pow 2)).sqrt
  have hv (i : Fin 3) : Continuous (fun q : ℝ × V ↦ q.2 i) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).comp continuous_snd
  unfold rescaledInverse
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  fin_cases i <;> dsimp
  · exact (((continuous_fst.pow 2).mul (hv 0)).sub
      ((continuous_const.add ((continuous_fst.pow 3).mul (hv 1))).mul hT)).continuousOn
  · apply ((continuous_fst.mul (hv 1)).mul hs).continuousOn.add
    exact ((continuous_const.mul (hT.pow 2)).div
      (continuous_const.add hs) (fun q ↦ (add_pos_of_pos_of_nonneg one_pos (sqrt_nonneg _)).ne')).continuousOn
  · apply hT.continuousOn.div
      (continuous_const.sub (continuous_const.mul (ht.pow 2))).sqrt.continuousOn
    intro q hq
    exact (sqrt_pos.mpr hq).ne'

@[expose] noncomputable def inverseTriangular (ω : ℝ) (n : ℕ) (v : V) : V :=
  if n = 0 then 0 else rescaledInverse ω ((sixthScale n)⁻¹,v)

/-- Uniform convergence on every bounded ball, via uniform continuity
on a fixed compact product neighbourhood of {0} × ball. -/
theorem inverseTriangular_uniform (ω : ℝ) :
    ∀ R ε : ℝ, 0 < ε → ∀ᶠ n in atTop,
      ∀ v : V, ‖v‖ ≤ R → ‖inverseTriangular ω n v - directLimitMap ω v‖ < ε := by
  intro R ε he
  let K := Metric.closedBall (0:V) R
  have hK : IsCompact K := isCompact_closedBall _ _
  obtain ⟨A,hA⟩ := hK.bddAbove_image Tshape_continuous.abs.continuousOn
  let B := max 1 A
  have hB : 0 < B := zero_lt_one.trans_le (le_max_left _ _)
  let δ := τ/B
  have hδ : 0 < δ := div_pos τ_pos hB
  let U := Icc (-δ) δ ×ˢ K
  have hU : IsCompact U := isCompact_Icc.prod hK
  have hUc : U ⊆ {q : ℝ × V | q.1*Tshape q.2 ∈ tDomain} := by
    intro q hq
    have hlam : |q.1| ≤ δ := abs_le.mpr hq.1
    have hT : |Tshape q.2| ≤ B := (hA (mem_image_of_mem _ hq.2)).trans (le_max_right _ _)
    apply τ_inside
    rw [abs_mul]
    calc
      _ ≤ δ*B := mul_le_mul hlam hT (abs_nonneg _) hδ.le
      _ = τ := by dsimp [δ]; field_simp [hB.ne']
  have hu := hU.uniformContinuousOn_of_continuous ((rescaledInverse_continuousOn ω).mono hUc)
  obtain ⟨s,hs,huniform⟩ := Metric.uniformContinuousOn_iff.mp hu ε he
  have hev : ∀ᶠ n in atTop, |(sixthScale n)⁻¹| < min δ s :=
    sixthScale_inv_tendsto.abs.eventually (Iio_mem_nhds (by simpa using lt_min hδ hs))
  filter_upwards [hev,eventually_gt_atTop (0:ℕ)] with n hn hn0 v hv
  have hvK : v ∈ K := by simpa [K,Metric.mem_closedBall] using hv
  have h1 : ((sixthScale n)⁻¹,v) ∈ U :=
    ⟨abs_le.mp (hn.le.trans (min_le_left _ _)),hvK⟩
  have h0 : ((0:ℝ),v) ∈ U := ⟨by simp [hδ.le],hvK⟩
  have hd : dist ((sixthScale n)⁻¹,v) ((0:ℝ),v) < s := by
    rw [Prod.dist_eq,dist_self,Real.dist_eq,sub_zero,max_eq_left (abs_nonneg _)]
    exact hn.trans_le (min_le_right _ _)
  have h := huniform _ h1 _ h0 hd
  rw [rescaledInverse_zero,dist_eq_norm] at h
  simpa [inverseTriangular,hn0.ne'] using h


/-- Exact agreement between the triangular map and the rescaled
inverse chart, at every rescaled point of the centred domain. -/
theorem inverseTriangular_agree (ξ ω : ℝ) (n : ℕ) (p : V) :
    inverseTriangular ω n (sqrt (n:ℝ) • (p-truthAt ξ ω)) =
      directScale n (toDirect p-truthAt ξ ω) := by
  by_cases hn : n = 0
  · subst n
    ext i
    fin_cases i <;> norm_num [inverseTriangular,directScale,sixthScale,zero_rpow (by norm_num : (1/6:ℝ) ≠ 0)]
  have hn' : 0 < n := Nat.pos_of_ne_zero hn
  let a := sixthScale n
  let t := tOfGamma (p 2)
  let v := sqrt (n:ℝ) • (p-truthAt ξ ω)
  have ha : 0 < a := sixthScale_pos hn'
  have hcube : a^3 = sqrt (n:ℝ) := sixthScale_cube n
  have hv0 : v 0 = a^3*(p 0-ξ) := by simp [v,truthAt,hcube]
  have hv1 : v 1 = a^3*(p 1-ω) := by simp [v,truthAt,hcube]
  have hv2 : v 2 = a^3*p 2 := by simp [v,truthAt,hcube]
  have hT : Tshape v = a*t := by
    change tOfGamma (v 2) = a*tOfGamma (p 2)
    rw [hv2,tOfGamma_smul_cube]
  have ht : a⁻¹*Tshape v = t := by rw [hT]; field_simp [ha.ne']
  change inverseTriangular ω n v = directScale n (toDirect p-truthAt ξ ω)
  rw [inverseTriangular,ite_eq_right hn]
  change rescaledInverse ω (a⁻¹,v) = _
  ext i
  fin_cases i
  · change (a⁻¹)^2*v 0-(ω+(a⁻¹)^3*v 1)*Tshape v =
      a*(p 0-p 1*t-ξ)
    rw [hv0,hv1,hT]
    field_simp [ha.ne']
    ring
  · let s := sqrt (1+t^2)
    have hs : 0 ≤ s := sqrt_nonneg _
    have hs2 : s^2 = 1+t^2 := sq_sqrt (by positivity)
    have he : t^2/(1+s) = s-1 := by
      apply (div_eq_iff (by linarith : 1+s ≠ 0)).mpr
      nlinarith
    change a⁻¹*v 1*sqrt (1+(a⁻¹*Tshape v)^2)+
      ω*(Tshape v)^2/(1+sqrt (1+(a⁻¹*Tshape v)^2)) =
      a^2*(p 1*sqrt (1+t^2)-ω)
    rw [ht,hv1,hT]
    change a⁻¹*(a^3*(p 1-ω))*s+ω*(a*t)^2/(1+s) = _
    rw [show ω*(a*t)^2/(1+s) = ω*a^2*(t^2/(1+s)) by ring,he]
    change _ = a^2*(p 1*s-ω)
    field_simp [ha.ne']
    ring
  · change Tshape v/sqrt (b^2-c*(a⁻¹*Tshape v)^2) = a*(alphaOfT t-0)
    rw [ht,hT]
    unfold alphaOfT
    ring

/-- Joint non-Gaussian direct-coordinate limit from any centred
root-n limit. The map is continuous in the signed cubic-root
coordinate; no derivative of the inverse chart at symmetry is used. -/
theorem direct_limit_of_centered {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {ξ ω : ℝ} (hω : 0 < ω)
    (m : ℕ → Ω → centeredDomain) (hm : ∀ n, Measurable (m n)) {Z : Ω' → V}
    (h : TendstoInDistribution (rootNError (fun n w ↦ (m n w : V)) (truthAt ξ ω))
      atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution
      (fun n w ↦ directScale n (toDirect (m n w)-truthAt ξ ω))
      atTop (directLimitMap ω ∘ Z) (fun _ ↦ P) Q := by
  let x : centeredDomain := ⟨truthAt ξ ω,truthAt_mem ξ ω hω⟩
  have hgx : (chart.symm x : V) = truthAt ξ ω := by
    rw [chart_symm_apply_coe]
    exact toDirect_truthAt ξ ω
  have hh := scaled_homeomorph_limit chart.symm (x := x) (m := m)
    directScale (inverseTriangular ω) (directLimitMap ω) h
    (directLimitMap_continuous ω)
    (fun n u ↦ by rw [hgx,chart_symm_apply_coe]; exact inverseTriangular_agree ξ ω n u)
    (fun n ↦ by
      have hcont : Continuous (fun u : centeredDomain ↦
          directScale n ((chart.symm u : V)-(chart.symm x : V))) :=
        (directScale_continuous n).comp
          ((continuous_subtype_val.comp chart.symm.continuous).sub continuous_const)
      exact (hcont.measurable.comp (hm n)).aemeasurable)
    (inverseTriangular_uniform ω)
  simpa only [hgx,chart_symm_apply_coe] using hh


theorem toDirect_measurable : Measurable toDirect := by
  unfold toDirect
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).measurable.comp
  apply measurable_pi_lambda
  intro i
  have ht := continuous_tOfGamma.measurable.comp
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).measurable
  have ha : Measurable alphaOfT := by unfold alphaOfT; fun_prop
  fin_cases i <;> dsimp
  · exact ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).measurable.sub
      ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).measurable.mul ht))
  · exact ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).measurable.mul
      ((continuous_sqrt.measurable.comp ((measurable_const.add (ht.pow_const 2))))))
  · exact ha.comp ht

/-- The same inverse-chart transfer for ambient measurable estimators.
The exact agreement in this model in fact holds on the entire
ambient space, so no valid-parameter fallback is needed here. -/
theorem direct_limit_of_centered_ambient {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {ξ ω : ℝ} (m : EstimatorSequence Ω V) {Z : Ω' → V}
    (h : TendstoInDistribution (rootNError m.estimate (truthAt ξ ω)) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ directScale n (toDirect (m.estimate n w)-truthAt ξ ω))
      atTop (directLimitMap ω ∘ Z) (fun _ ↦ P) Q := by
  have he (n : ℕ) : inverseTriangular ω n ∘ rootNError m.estimate (truthAt ξ ω) n =
      fun w ↦ directScale n (toDirect (m.estimate n w)-truthAt ξ ω) :=
    funext fun w ↦ inverseTriangular_agree ξ ω n (m.estimate n w)
  refine (scaled_map_limit h (directLimitMap_continuous ω) (fun n ↦ ?_)
    (inverseTriangular_uniform ω)).congr (fun n ↦ ae_of_all _ fun w ↦ congrFun (he n) w)
    (ae_of_all _ fun _ ↦ rfl)
  rw [he]
  exact ((directScale_continuous n).measurable.comp
    ((toDirect_measurable.comp (m.measurable_estimate n)).sub_const _)).aemeasurable

theorem truthAt_standard : truthAt 0 1 = truth := rfl

theorem information_inverse (ω : ℝ) (hω : 0 < ω) :
    (information ω)⁻¹ = Matrix.diagonal ![ω^2,ω^2/2,6] := by
  let A := information ω
  let B := Matrix.diagonal ![ω^2,ω^2/2,6]
  have hAB : A*B = 1 := by
    unfold A B information
    rw [Matrix.diagonal_mul_diagonal,← Matrix.diagonal_one]
    congr 1
    funext i
    fin_cases i <;> norm_num [Pi.mul_apply]
    all_goals field_simp [hω.ne']
  have hd := (Matrix.isUnit_iff_isUnit_det _).mp (information_posDef hω).isUnit
  change A⁻¹ = B
  calc
    _ = A⁻¹ * 1 := by simp
    _ = A⁻¹*(A*B) := by rw [hAB]
    _ = B := Matrix.nonsing_inv_mul_cancel_left A B hd

/-- The joint sixth-, third-, sixth-root non-Gaussian limit at the
standard normal truth for every measurable maximizing sequence. -/
theorem mle_direct_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    TendstoInDistribution (fun n w ↦ directScale n (toDirect (m.estimate n w)-truth))
      atTop (directLimitMap 1) (fun _ ↦ P)
      (multivariateGaussian (0:V) (Matrix.diagonal ![1,1/2,6])) := by
  have h := (mle_limit sample m hmax).2.2.2
  change TendstoInDistribution (rootNError m.estimate truth) atTop id (fun _ ↦ P)
    (multivariateGaussian (0:V) (information 1)⁻¹) at h
  rw [information_inverse 1 one_pos] at h
  norm_num at h
  simpa only [truthAt_standard,Function.comp_id] using
    direct_limit_of_centered_ambient (ξ := 0) (ω := 1) m h


/-- Affine changes of observations act identically on the two charts:
location and scale transform, signed skewness (or shape) does not. -/
@[expose] noncomputable def affineParam (ξ ω : ℝ) (p : V) : V :=
  WithLp.toLp 2 ![ξ+ω*p 0,ω*p 1,p 2]
@[expose] noncomputable def normalizeParam (ξ ω : ℝ) (p : V) : V :=
  WithLp.toLp 2 ![(p 0-ξ)/ω,p 1/ω,p 2]

theorem affineParam_normalizeParam (ξ : ℝ) {ω : ℝ} (hω : 0 < ω) (p : V) :
    affineParam ξ ω (normalizeParam ξ ω p) = p := by
  ext i
  fin_cases i <;> simp [affineParam,normalizeParam]
  all_goals field_simp [hω.ne'] <;> ring

theorem normalizeParam_affineParam (ξ : ℝ) {ω : ℝ} (hω : 0 < ω) (p : V) :
    normalizeParam ξ ω (affineParam ξ ω p) = p := by
  ext i
  fin_cases i <;> simp [affineParam,normalizeParam]
  all_goals field_simp [hω.ne']

theorem affineParam_mem (ξ : ℝ) {ω : ℝ} (hω : 0 < ω) (p : V) :
    affineParam ξ ω p ∈ centeredDomain ↔ p ∈ centeredDomain := by
  change (0 < ω*p 1 ∧ |p 2| < gstar) ↔ _
  rw [mul_pos_iff_of_pos_left hω]
  rfl

theorem normalizeParam_mem (ξ : ℝ) {ω : ℝ} (hω : 0 < ω) (p : V) :
    normalizeParam ξ ω p ∈ centeredDomain ↔ p ∈ centeredDomain := by
  rw [← affineParam_mem ξ hω,affineParam_normalizeParam ξ hω]

theorem normalizeParam_continuous (ξ ω : ℝ) : Continuous (normalizeParam ξ ω) := by
  unfold normalizeParam
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp
  · exact ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).sub continuous_const).div_const _
  · exact (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).div_const _
  · exact PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2

theorem toDirect_affine (ξ ω : ℝ) (p : V) :
    toDirect (affineParam ξ ω p) = affineParam ξ ω (toDirect p) := by
  ext i
  fin_cases i <;> simp [toDirect,affineParam] <;> ring

theorem logDensity_affine (ξ : ℝ) {ω : ℝ} (hω : 0 < ω) (x : ℝ)
    {p : V} (hp : p ∈ centeredDomain) :
    logDensity (ξ+ω*x) (affineParam ξ ω p) = logDensity x p-log ω := by
  rw [logDensity,toDirect_affine,directLogDensity]
  have he := density_affine x ξ ω hω (toDirect p)
  change density (ξ+ω*x) (affineParam ξ ω (toDirect p)) = density x (toDirect p)/ω at he
  rw [he,log_div (density_pos _ (toDirect_mem hp)).ne' hω.ne']
  rfl

/-- Normal truth with arbitrary location and positive scale. -/
@[expose] noncomputable def normalTruthLaw (ξ ω : ℝ) : Measure ℝ :=
  gaussianReal ξ ⟨ω^2,sq_nonneg ω⟩

instance (ξ ω : ℝ) : IsProbabilityMeasure (normalTruthLaw ξ ω) := by
  exact instIsProbabilityMeasureGaussianReal ξ ⟨ω^2,sq_nonneg ω⟩

noncomputable def normalizeSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ξ ω : ℝ} (hω : 0 < ω) (sample : IIDSample P (normalTruthLaw ξ ω)) :
    IIDSample P N0 where
  obs i w := (sample.obs i w-ξ)/ω
  independent := sample.independent.comp (fun _ x ↦ (x-ξ)/ω) (fun _ ↦ by fun_prop)
  law i := by
    have h := gaussianReal_div_const (gaussianReal_sub_const (sample.law i) ξ) ω
    have hv : (⟨ω^2,sq_nonneg ω⟩ : ℝ≥0) ≠ 0 := by
      intro hn
      have hh : ω^2 = 0 := congrArg NNReal.toReal hn
      nlinarith [sq_pos_of_pos hω]
    let v : ℝ≥0 := ⟨ω^2,sq_nonneg ω⟩
    change v ≠ 0 at hv
    change HasLaw (fun w ↦ (sample.obs i w-ξ)/ω)
      (gaussianReal ((ξ-ξ)/ω) (v/v)) P at h
    rw [sub_self,zero_div,div_self hv] at h
    exact h

noncomputable def normalizeEstimate {Ω : Type*} [MeasurableSpace Ω]
    (ξ ω : ℝ) (m : EstimatorSequence Ω V) : EstimatorSequence Ω V where
  estimate n w := normalizeParam ξ ω (m.estimate n w)
  measurable_estimate n := (normalizeParam_continuous ξ ω).measurable.comp (m.measurable_estimate n)

theorem normalized_sampleLog {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ξ ω : ℝ} (hω : 0 < ω) (sample : IIDSample P (normalTruthLaw ξ ω))
    (n : ℕ) (w : Ω) {p : V} (hp : p ∈ centeredDomain) :
    sampleLogLikelihood sample logDensity n w (affineParam ξ ω p) =
      sampleLogLikelihood (normalizeSample hω sample) logDensity n w p-(n:ℝ)*log ω := by
  have he (i : ℕ) : logDensity (sample.obs i w) (affineParam ξ ω p) =
      logDensity ((normalizeSample hω sample).obs i w) p-log ω := by
    have hx : sample.obs i w = ξ+ω*((normalizeSample hω sample).obs i w) := by
      change sample.obs i w = ξ+ω*((sample.obs i w-ξ)/ω)
      field_simp [hω.ne']
      ring
    rw [hx]
    exact logDensity_affine ξ hω _ hp
  simp only [sampleLogLikelihood,he,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul]

theorem normalizeEstimate_maximizes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ξ ω : ℝ} (hω : 0 < ω) (sample : IIDSample P (normalTruthLaw ξ ω))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    MaximizesInProbability (normalizeSample hω sample) logDensity centeredDomain
      (normalizeEstimate ξ ω m) := by
  unfold MaximizesInProbability at *
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw hfit
  apply hw
  have hp : normalizeParam ξ ω (m.estimate n w) ∈ centeredDomain :=
    (normalizeParam_mem ξ hω _).mpr hfit.1
  refine ⟨hp,?_⟩
  intro q hq
  have h := hfit.2 ((affineParam_mem ξ hω q).mpr hq)
  change sampleLogLikelihood sample logDensity n w (affineParam ξ ω q) ≤
    sampleLogLikelihood sample logDensity n w (m.estimate n w) at h
  rw [← affineParam_normalizeParam ξ hω (m.estimate n w),
    normalized_sampleLog hω sample n w hq,normalized_sampleLog hω sample n w hp] at h
  change sampleLogLikelihood (normalizeSample hω sample) logDensity n w q ≤
    sampleLogLikelihood (normalizeSample hω sample) logDensity n w (normalizeParam ξ ω (m.estimate n w))
  linarith only [h]

/-- Linear transport of centred errors (and of the direct scaled
errors) under a positive affine observation change. -/
@[expose] noncomputable def affineDelta (ω : ℝ) : V →L[ℝ] V :=
  Matrix.toEuclideanCLM (𝕜 := ℝ) (Matrix.diagonal ![ω,ω,1])

theorem affineDelta_formula (ω : ℝ) (v : V) :
    affineDelta ω v = WithLp.toLp 2 ![ω*v 0,ω*v 1,v 2] := by
  ext i
  change (Matrix.mulVec (Matrix.diagonal ![ω,ω,1]) (WithLp.ofLp v)) i = _
  fin_cases i <;> simp [Matrix.mulVec_diagonal]

theorem affineParam_error (ξ ω : ℝ) (p : V) :
    affineParam ξ ω p-truthAt ξ ω = affineDelta ω (p-truth) := by
  rw [affineDelta_formula]
  ext i
  fin_cases i <;> simp [affineParam,truthAt,truth] <;> ring

theorem rootN_affine {Ω : Type*} [MeasurableSpace Ω] (ξ : ℝ) {ω : ℝ} (hω : 0 < ω)
    (m : EstimatorSequence Ω V) (n : ℕ) (w : Ω) :
    rootNError m.estimate (truthAt ξ ω) n w =
      affineDelta ω (rootNError (normalizeEstimate ξ ω m).estimate truth n w) := by
  unfold rootNError
  rw [← affineParam_normalizeParam ξ hω (m.estimate n w),affineParam_error,map_smul]
  rfl

theorem directScale_affineDelta (ω : ℝ) (n : ℕ) (v : V) :
    directScale n (affineDelta ω v) = affineDelta ω (directScale n v) := by
  rw [affineDelta_formula,affineDelta_formula]
  ext i
  fin_cases i <;> simp [directScale] <;> ring

theorem directLimitMap_affine (ω : ℝ) (v : V) :
    affineDelta ω (directLimitMap 1 v) = directLimitMap ω v := by
  rw [affineDelta_formula]
  ext i
  fin_cases i <;> simp [directLimitMap] <;> ring

/-- The actual direct joint limit at arbitrary normal truth, obtained
from the standardized theorem by proved affine equivariance. -/
theorem mle_direct_limit_affine {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    TendstoInDistribution (fun n w ↦ directScale n (toDirect (m.estimate n w)-truthAt ξ ω))
      atTop (directLimitMap ω) (fun _ ↦ P)
      (multivariateGaussian (0:V) (Matrix.diagonal ![1,1/2,6])) := by
  have h := mle_direct_limit (normalizeSample hω sample) (normalizeEstimate ξ ω m)
    (normalizeEstimate_maximizes hω sample m hmax)
  have hc := h.continuous_comp (affineDelta ω).continuous
  refine hc.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun v ↦ directLimitMap_affine ω v)
  change affineDelta ω (directScale n (toDirect (normalizeParam ξ ω (m.estimate n w))-truth)) = _
  rw [← directScale_affineDelta,← affineParam_error,← toDirect_affine,
    affineParam_normalizeParam ξ hω]


theorem affineDelta_gaussian_map {ω : ℝ} (hω : 0 < ω) :
    (multivariateGaussian (0:V) (Matrix.diagonal ![1,1/2,6])).map (affineDelta ω) =
      multivariateGaussian (0:V) (Matrix.diagonal ![ω^2,ω^2/2,6]) := by
  let I : Matrix (Fin 3) (Fin 3) ℝ := Matrix.diagonal ![1,1/2,6]
  let J : Matrix (Fin 3) (Fin 3) ℝ := Matrix.diagonal ![ω^2,ω^2/2,6]
  let Q := multivariateGaussian (0:V) I
  let R := multivariateGaussian (0:V) J
  have hI : I.PosSemidef := by
    have h := (Matrix.posDef_inv_iff.mpr (information_posDef one_pos)).posSemidef
    rw [information_inverse 1 one_pos] at h
    simpa [I] using h
  have hJ : J.PosSemidef := by
    have h := (Matrix.posDef_inv_iff.mpr (information_posDef hω)).posSemidef
    rw [information_inverse ω hω] at h
    exact h
  have hAdj : (affineDelta ω).adjoint = affineDelta ω := by
    unfold affineDelta
    rw [← ContinuousLinearMap.star_eq_adjoint,← map_star]
    congr 1
    exact (Matrix.isHermitian_diagonal (![ω,ω,1] : Fin 3 → ℝ)).eq
  change Q.map (affineDelta ω) = R
  apply IsGaussian.ext
  · change (∫ x, x ∂(Q.map (affineDelta ω))) = ∫ x, x ∂R
    rw [ContinuousLinearMap.integral_id_map (IsGaussian.integrable_id (μ := Q))]
    change affineDelta ω (∫ x, x ∂Q) = ∫ x, x ∂R
    simp [Q,R]
  · apply ContinuousLinearMap.ext
    intro x
    apply ContinuousLinearMap.ext
    intro y
    rw [covarianceBilin_map IsGaussian.memLp_two_id, hAdj]
    change covarianceBilin Q (affineDelta ω x) (affineDelta ω y) = covarianceBilin R x y
    rw [covarianceBilin_multivariateGaussian hI,covarianceBilin_multivariateGaussian hJ,
      affineDelta_formula,affineDelta_formula]
    simp [I,J,Matrix.mulVec_diagonal,dotProduct,Fin.sum_univ_three]
    ring

/-- The transported centred Gaussian law at any normal location-scale
truth has covariance exactly diag(ω², ω²/2, 6). -/
theorem mle_centered_limit_affine {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    Consistent P m.estimate (truthAt ξ ω) ∧ Efficient P m.estimate (truthAt ξ ω) (information ω) := by
  have h := (mle_limit (normalizeSample hω sample) (normalizeEstimate ξ ω m)
    (normalizeEstimate_maximizes hω sample m hmax)).2.2.2
  change TendstoInDistribution (rootNError (normalizeEstimate ξ ω m).estimate truth)
    atTop id (fun _ ↦ P) (multivariateGaussian (0:V) (information 1)⁻¹) at h
  rw [information_inverse 1 one_pos] at h
  norm_num at h
  have hc := h.continuous_comp (affineDelta ω).continuous
  have hh := hc.congr (fun n ↦ ae_of_all _ fun w ↦ (rootN_affine ξ hω m n w).symm)
    (ae_of_all _ fun v ↦ rfl)
  have hlim : TendstoInDistribution (rootNError m.estimate (truthAt ξ ω)) atTop id
      (fun _ ↦ P) (multivariateGaussian (0:V) (information ω)⁻¹) := by
    refine ⟨hh.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
    rw [information_inverse ω hω]
    convert hh.tendsto using 1
    congr 2
    simp only [Measure.map_id,Function.comp_id]
    exact (affineDelta_gaussian_map hω).symm
  exact ⟨consistent_of_rootN_limit (m := m) hlim,information_posDef hω,hlim⟩

end Asymptotics.Singular.SkewNormal
end
