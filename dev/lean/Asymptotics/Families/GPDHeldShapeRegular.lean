module

public import Asymptotics.Families.GPDRegularHeld
public import Asymptotics.Families.LomaxHeld
public import Asymptotics.ExpFamily.DataTransform
import Mathlib.MeasureTheory.Group.MeasurableEquiv
import all Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Endpoint.GPDHeld
import all Asymptotics.Families.LomaxConfine
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real Matrix
open scoped ENNReal NNReal

namespace Asymptotics.Endpoint.GPDJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Scale-only maximizing sequences on the physical GPD fit domain. -/
def ScaleFits {ν : Measure ℝ} (s : IIDSample P ν) (ξ : ℝ) (m : EstimatorSequence Ω ℝ) : Prop :=
  ∀ n > 0, ∀ᵐ ω ∂P, 0 < m.estimate n ω ∧
    ∀ t > 0, fitLikelihood (fun i : Fin n ↦ s.obs i ω) (t,ξ) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i ω) (m.estimate n ω,ξ)

theorem positive_logDensity_eq {σ ξ x : ℝ} (hs : 0 < σ) (hξ : 0 < ξ) (hx : 0 < x) :
    log (density x σ ξ) = Lomax.logDensity x (1/ξ, ξ/σ) := by
  have hf : 0 < 1+ξ*x/σ := by positivity
  rw [density,ite_eq_left ⟨hs,hx.le,by linarith⟩,ite_eq_right hξ.ne',ite_eq_left hf]
  rw [log_div (rpow_pos_of_pos hf _).ne' hs.ne',log_rpow hf]
  unfold Lomax.logDensity UnivariateML.Lomax.logDensity
  rw [log_div one_ne_zero hξ.ne',log_one,log_div hξ.ne' hs.ne']
  rw [show 1+ξ/σ*x = 1+ξ*x/σ by ring]
  ring

theorem positive_density_pos {σ ξ x : ℝ} (hs : 0 < σ) (hξ : 0 < ξ) (hx : 0 < x) :
    0 < density x σ ξ := by
  rw [density,ite_eq_left ⟨hs,hx.le,by linarith⟩,ite_eq_right hξ.ne',
    ite_eq_left (show 0 < 1+ξ*x/σ by positivity)]
  positivity

/-- Positive GPD shape is exactly Lomax with shape 1/xi and rate xi/sigma. -/
noncomputable def positiveLaw (σ ξ : ℝ) : Measure ℝ := Lomax.law (1/ξ,ξ/σ)

theorem positiveLaw_density {σ ξ : ℝ} (hs : 0 < σ) (hξ : 0 < ξ) :
    positiveLaw σ ξ = volume.withDensity (fun x ↦ ENNReal.ofReal (density x σ ξ)) := by
  unfold positiveLaw Lomax.law
  apply withDensity_congr_ae
  filter_upwards [volume.ae_ne (0:ℝ)] with x hx
  by_cases hx' : 0 < x
  · rw [ite_eq_left hx',← positive_logDensity_eq hs hξ hx',exp_log (positive_density_pos hs hξ hx')]
  · rw [ite_eq_right hx',density,ite_eq_right (fun h ↦ (lt_of_le_of_ne (le_of_not_gt hx') hx).not_ge h.2.1)]
    simp

local notation "U" => EuclideanSpace ℝ (Fin 1)

private theorem rate_chart (p : Lomax.Parameter) (z : U) :
    Held.chart (Held.coordinate 1) p (Held.scalar (p 1)) z = Lomax.report (p 0,z 0) := by
  ext i
  fin_cases i <;> simp [Held.chart,Held.coordinate,Held.line_apply,Held.scalar,Lomax.report,
    PiLp.single_apply] <;> ring

private noncomputable def rateEstimator (ξ : ℝ) (m : EstimatorSequence Ω ℝ) : EstimatorSequence Ω U :=
  ⟨fun n ω ↦ Held.scalar (ξ/m.estimate n ω),
    fun n ↦ Held.measurable_scalar.comp (measurable_const.div (m.measurable_estimate n))⟩

private theorem positive_fit_transfer {σ ξ : ℝ} (hs : 0 < σ) (hξ : 0 < ξ)
    (s : IIDSample P (positiveLaw σ ξ)) (m : EstimatorSequence Ω ℝ) (hm : ScaleFits s ξ m) :
    let p := Lomax.report (1/ξ,ξ/σ)
    let hp : p ∈ Lomax.reportedDomain := ⟨one_div_pos.mpr hξ,div_pos hξ hs⟩
    MaximizesInProbability s
      (fun x z ↦ Lomax.reportedLogDensity x (Held.chart (Held.coordinate 1) p (Held.scalar (p 1)) z))
      (Held.point (Held.coordinate 1) (Lomax.Held.sliceInterior p hp) (Held.scalar (p 1))).domain
      (rateEstimator ξ m) := by
  dsimp only
  let p := Lomax.report (1/ξ,ξ/σ)
  let hp : p ∈ Lomax.reportedDomain := ⟨one_div_pos.mpr hξ,div_pos hξ hs⟩
  let D := (Held.point (Held.coordinate 1) (Lomax.Held.sliceInterior p hp) (Held.scalar (p 1))).domain
  have hdom (z : U) : z ∈ D ↔ 0 < z 0 := by
    change Held.chart (Held.coordinate 1) p (Held.scalar (p 1)) z ∈ Lomax.reportedDomain ↔ _
    rw [rate_chart]
    change (0 < 1/ξ ∧ 0 < z 0) ↔ _
    exact ⟨fun h ↦ h.2,fun h ↦ ⟨one_div_pos.mpr hξ,h⟩⟩
  have hpos : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := Lomax.sample_positive_ae s
  have hfit (n : ℕ) (hn : 0 < n) : ∀ᵐ ω ∂P,
      (rateEstimator ξ m).estimate n ω ∈ D ∧
      IsMaxOn (sampleLogLikelihood s
        (fun x z ↦ Lomax.reportedLogDensity x (Held.chart (Held.coordinate 1) p (Held.scalar (p 1)) z)) n ω)
        D ((rateEstimator ξ m).estimate n ω) := by
    filter_upwards [hpos,hm n hn] with ω hw hfit
    let t := m.estimate n ω
    let z := (rateEstimator ξ m).estimate n ω
    have hz : z 0=ξ/t := rfl
    have hz0 : 0 < z 0 := by rw [hz]; exact div_pos hξ hfit.1
    refine ⟨(hdom z).mpr hz0,fun u hu ↦ ?_⟩
    have hu0 := (hdom u).mp hu
    have hcompare := hfit.2 (ξ/u 0) (div_pos hξ hu0)
    have hpositive (v : ℝ) (hv : 0 < v) :
        0 < fitLikelihood (fun i : Fin n ↦ s.obs i ω) (v,ξ) :=
      Finset.prod_pos fun i _ ↦ positive_density_pos hv hξ (hw i)
    have hlog := log_le_log (hpositive _ (div_pos hξ hu0)) hcompare
    change log (∏ i : Fin n, density (s.obs i ω) (ξ/u 0) ξ) ≤
      log (∏ i : Fin n, density (s.obs i ω) t ξ) at hlog
    rw [log_prod (fun (i : Fin n) _ ↦ (positive_density_pos (div_pos hξ hu0) hξ (hw i)).ne'),
      log_prod (fun (i : Fin n) _ ↦ (positive_density_pos (show 0 < t from hfit.1) hξ (hw i)).ne')] at hlog
    simp_rw [positive_logDensity_eq (div_pos hξ hu0) hξ (hw _),
      positive_logDensity_eq (show 0 < t from hfit.1) hξ (hw _)] at hlog
    have he : ξ/(ξ/u 0) = u 0 := by field_simp
    rw [he] at hlog
    change sampleLogLikelihood s _ n ω u ≤ sampleLogLikelihood s _ n ω z
    simp only [sampleLogLikelihood,rate_chart,Lomax.reportedLogDensity,Lomax.toPair_report,
      Lomax.safeLogDensity,Lomax.positiveObs,ite_eq_left (hw _)]
    rw [← Fin.sum_univ_eq_sum_range,← Fin.sum_univ_eq_sum_range]
    change (∑ i : Fin n, Lomax.logDensity (s.obs i ω) (1/ξ,u 0)) ≤
      (∑ i : Fin n, Lomax.logDensity (s.obs i ω) (1/ξ,z 0))
    rw [hz]
    exact hlog
  unfold MaximizesInProbability
  have he : ∀ᶠ n in atTop, P {ω | ¬ ((rateEstimator ξ m).estimate n ω ∈ D ∧
      IsMaxOn (sampleLogLikelihood s
        (fun x z ↦ Lomax.reportedLogDensity x (Held.chart (Held.coordinate 1) p (Held.scalar (p 1)) z)) n ω)
        D ((rateEstimator ξ m).estimate n ω))} = 0 := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact mem_ae_iff.mp (hfit n hn)
  exact tendsto_const_nhds.congr' (he.mono fun n hn ↦ hn.symm)

private theorem limit_of_gaussian_map {T : Type*} [MeasurableSpace T] {Q : Measure T}
    [IsProbabilityMeasure Q] {X : ℕ → Ω → ℝ} {Z : T → ℝ} {v : ℝ≥0}
    (h : TendstoInDistribution X atTop Z (fun _ ↦ P) Q)
    (he : Q.map Z = gaussianReal 0 v) :
    TendstoInDistribution X atTop id (fun _ ↦ P) (gaussianReal 0 v) := by
  refine ⟨h.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  have hh := h.tendsto
  convert hh using 2
  congr 1
  apply Subtype.ext
  simpa using he.symm

theorem heldShape_positive_scale {σ ξ : ℝ} (hs : 0 < σ) (hξ : 0 < ξ)
    (s : IIDSample P (positiveLaw σ ξ)) (m : EstimatorSequence Ω ℝ) (hm : ScaleFits s ξ m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2*(1+2*ξ)).toNNReal) := by
  let p := Lomax.report (1/ξ,ξ/σ)
  have hp : p ∈ Lomax.reportedDomain := ⟨one_div_pos.mpr hξ,div_pos hξ hs⟩
  let b := rateEstimator ξ m
  have h := Lomax.Held.mle_limit 1 hp s b (positive_fit_transfer hs hξ s m hm)
  let J := (Lomax.information p).submatrix (fun _ : Fin 1 ↦ (1:Fin 2)) (fun _ : Fin 1 ↦ (1:Fin 2))
  let v := Held.scalar (p 1)
  have hj : J.PosDef := h.2.1
  have hnorm : AsymptoticallyNormal P b.estimate v J⁻¹ := h.2.2
  have hj00 : J 0 0 = (1/ξ)/((ξ/σ)^2*(1/ξ+2)) := rfl
  have hj0 : 0 < J 0 0 := by rw [hj00]; positivity
  have hjinv : J⁻¹ 0 0 = (J 0 0)⁻¹ := by
    have hh := congrArg (fun K : Matrix (Fin 1) (Fin 1) ℝ ↦ K 0 0)
      (Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det J).mp hj.isUnit))
    simp only [Matrix.mul_apply,Fin.sum_univ_one,Matrix.one_apply_eq] at hh
    calc
      J⁻¹ 0 0 = 1/(J 0 0) := (eq_div_iff hj0.ne').mpr (by linarith only [hh])
      _ = _ := one_div _
  let φ (z : U) := ξ/(z 0)
  let c : ℝ := -ξ/(ξ/σ)^2
  let D : U →L[ℝ] ℝ := c • PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 1 ↦ ℝ) 0
  have hd : HasFDerivAt φ D v := by
    have hr : 0 < ξ/σ := div_pos hξ hs
    have hh := ((hasDerivAt_inv hr.ne').const_mul ξ).comp_hasFDerivAt v
      ((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 1 ↦ ℝ) 0).hasFDerivAt (x := v))
    convert hh using 1
    · funext z; simp [φ,div_eq_mul_inv]
    · dsimp [D,c]
      congr 1
      ring
  have hφ : Measurable φ := by dsimp [φ]; fun_prop
  have hδ := Reparam.delta_method hd hφ hnorm
  have ht : φ v = σ := by dsimp [φ,v,p,Held.scalar,Lomax.report]; field_simp
  have hm' : (fun n ↦ φ ∘ b.estimate n) = m.estimate := by
    funext n ω
    change ξ/(ξ/m.estimate n ω) = m.estimate n ω
    by_cases he : m.estimate n ω=0
    · simp [he]
    · field_simp
  rw [hm',ht] at hδ
  have hmap : (multivariateGaussian (0:U) J⁻¹).map (D ∘ id) =
      gaussianReal 0 (σ^2*(1+2*ξ)).toNNReal := by
    have hev := measurePreserving_eval_multivariateGaussian (μ := (0:U))
      (Matrix.posDef_inv_iff.mpr hj).posSemidef (i := (0:Fin 1))
    have he : D ∘ id = (fun x : ℝ ↦ c*x) ∘ (fun z : U ↦ z 0) := rfl
    rw [he,← Measure.map_map (by fun_prop) (by fun_prop),hev.map_eq,
      gaussianReal_map_const_mul]
    rw [PiLp.zero_apply,mul_zero]
    congr 1
    apply NNReal.eq
    simp only [NNReal.coe_mul,NNReal.coe_mk,Real.coe_toNNReal']
    have hpos : 0 ≤ J⁻¹ 0 0 := by rw [hjinv]; positivity
    rw [max_eq_left hpos,max_eq_left (by positivity : 0 ≤ σ^2*(1+2*ξ)),hjinv,hj00]
    dsimp [c]
    field_simp
    <;> ring
  have hl := limit_of_gaussian_map hδ hmap
  exact ⟨consistent_of_rootN_limit hl,hl⟩

theorem zeroShapeLaw_density {σ : ℝ} (hs : 0 < σ) :
    expMeasure (1/σ) = volume.withDensity (fun x ↦ ENNReal.ofReal (density x σ 0)) := by
  rw [expMeasure,gammaMeasure]
  apply withDensity_congr_ae
  refine ae_of_all _ fun x ↦ ?_
  change exponentialPDF (1/σ) x = ENNReal.ofReal (density x σ 0)
  by_cases hx : 0 ≤ x
  · rw [exponentialPDF_of_nonneg hx,density,ite_eq_left ⟨hs,hx,by norm_num⟩,ite_eq_left rfl]
    congr 1
    rw [show -(1/σ*x) = -x/σ by ring]
    ring
  · rw [exponentialPDF_of_neg (lt_of_not_ge hx),density,ite_eq_right (fun h ↦ hx h.2.1)]
    simp

private theorem zeroShape_support {σ : ℝ} (hs : 0 < σ) :
    ∀ᵐ x ∂expMeasure (1/σ), 0 < x := by
  letI := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
  have h := cdf_expMeasure_eq (one_div_pos.mpr hs) 0
  rw [cdf_eq_real] at h
  simp only [le_refl,ite_true,mul_zero,neg_zero,exp_zero,sub_self] at h
  have hz : expMeasure (1/σ) (Iic 0) = 0 :=
    (measureReal_eq_zero_iff (measure_ne_top _ _)).mp h
  rw [ae_iff]
  change expMeasure (1/σ) {x | ¬ 0 < x} = 0
  rw [show {x : ℝ | ¬ 0 < x} = Iic 0 by ext x; simp]
  exact hz

private theorem zeroShape_log_eq {σ x : ℝ} (hs : 0 < σ) (hx : 0 < x) :
    log (density x σ 0) = -log σ-x/σ := by
  rw [density,ite_eq_left ⟨hs,hx.le,by norm_num⟩,ite_eq_left rfl,
    log_div (exp_ne_zero _) hs.ne',log_exp]
  ring

private theorem zeroShape_pos {σ x : ℝ} (hs : 0 < σ) (hx : 0 < x) :
    0 < density x σ 0 := by
  rw [density,ite_eq_left ⟨hs,hx.le,by norm_num⟩,ite_eq_left rfl]
  positivity

theorem heldShape_zero_scale {σ : ℝ} (hs : 0 < σ)
    (s : IIDSample P (expMeasure (1/σ))) (m : EstimatorSequence Ω ℝ)
    (hm : ScaleFits s 0 m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2).toNNReal) := by
  have hpos : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (p := fun x : ℝ ↦ 0<x) (by fun_prop)).mpr (zeroShape_support hs)
  have hmean (n : ℕ) (hn : 0 < n) : ∀ᵐ ω ∂P, m.estimate n ω = empiricalMean s id n ω := by
    filter_upwards [hpos,hm n hn] with ω hw hfit
    let t := m.estimate n ω
    let S := ∑ i : Fin n, s.obs i ω
    have ht : 0 < t := hfit.1
    have hsum (u : ℝ) (hu : 0 < u) :
        log (fitLikelihood (fun i : Fin n ↦ s.obs i ω) (u,0)) = -(n:ℝ)*log u-S/u := by
      change log (∏ i : Fin n, density (s.obs i ω) u 0) = _
      rw [log_prod (fun (i : Fin n) _ ↦ (zeroShape_pos hu (hw i)).ne')]
      have he (i : Fin n) := zeroShape_log_eq hu (hw i)
      simp_rw [he,Finset.sum_sub_distrib,← Finset.sum_div]
      simp [S]
    have hloc : IsLocalMax (fun u : ℝ ↦ -(n:ℝ)*log u-S/u) t := by
      filter_upwards [Ioi_mem_nhds ht] with u hu
      have hu' : 0 < u := hu
      have h := log_le_log (show 0 < fitLikelihood (fun i : Fin n ↦ s.obs i ω) (u,0) from
        Finset.prod_pos fun i _ ↦ zeroShape_pos hu' (hw i)) (hfit.2 u hu')
      rwa [hsum u hu',hsum t ht] at h
    have hd : HasDerivAt (fun u : ℝ ↦ -(n:ℝ)*log u-S/u) (-(n:ℝ)/t+S/t^2) t := by
      convert ((hasDerivAt_log ht.ne').const_mul (-(n:ℝ))).sub
        ((hasDerivAt_inv ht.ne').const_mul S) using 1
      · funext u; simp [div_eq_mul_inv]
      · simp [div_eq_mul_inv]
    have h := hloc.hasDerivAt_eq_zero hd
    have hnt : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
    change t = (n:ℝ)⁻¹ * ∑ i ∈ Finset.range n, s.obs i ω
    rw [← Fin.sum_univ_eq_sum_range]
    change t = (n:ℝ)⁻¹*S
    field_simp [hnt.ne']
    field_simp [ht.ne'] at h
    nlinarith
  have hl := Threshold.exponential_mean_limit (one_div_pos.mpr hs) s
  have he : ((1/σ:ℝ)⁻¹) = σ := by field_simp
  have he2 : ((1/σ:ℝ)^2)⁻¹ = σ^2 := by field_simp
  rw [he,he2] at hl
  have hd : TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2).toNNReal) := by
    refine hl.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
    by_cases hn : n=0
    · exact ae_of_all _ fun ω ↦ by simp [rootNError,hn]
    · filter_upwards [hmean n (Nat.pos_of_ne_zero hn)] with ω h
      simp [rootNError,h]
  exact ⟨consistent_of_rootN_limit hd,hd⟩

/-- Negative-shape law, in the existing scaled endpoint chart. -/
noncomputable def negativeLaw (σ ξ : ℝ) : Measure ℝ :=
  scaledTruthLaw (-σ/ξ) (-1/ξ)

theorem heldShape_negative_scale {σ ξ : ℝ} (hs : 0 < σ) (hξ : ξ < 0) (hreg : -1/2 < ξ)
    (s : IIDSample P (negativeLaw σ ξ)) (m : EstimatorSequence Ω ℝ) (hm : ScaleFits s ξ m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2*(1+2*ξ)).toNNReal) := by
  let α := -1/ξ
  let c := -σ/ξ
  have hα : 2 < α := by
    dsimp [α]
    apply (lt_div_iff_of_neg hξ).mpr
    linarith
  have hc : 0 < c := div_pos_of_neg_of_neg (neg_neg_of_pos hs) hξ
  have heξ : -1/α=ξ := by dsimp [α]; field_simp [hξ.ne]
  have heσ : c/α=σ := by dsimp [c,α]; field_simp [hξ.ne]
  let B : EstimatorSequence Ω ℝ :=
    ⟨fun n ω ↦ α*m.estimate n ω,fun n ↦ measurable_const.mul (m.measurable_estimate n)⟩
  have hfits : ScaledHeldShapeFits s B := by
    unfold ScaledHeldShapeFits
    intro n hn
    filter_upwards [hm n hn] with ω hw
    have hα0 : 0 < α := by linarith
    refine ⟨mul_pos hα0 hw.1,fun t ht ↦ ?_⟩
    have h := hw.2 (t/α) (div_pos ht hα0)
    change fitLikelihood _ (t/α,-1/α) ≤ fitLikelihood _ (α*m.estimate n ω/α,-1/α)
    rw [heξ, mul_div_cancel_left₀ _ hα0.ne']
    exact h
  have hl := heldShape_regular_scale hc hα s B hfits
  have he (n : ℕ) (ω : Ω) : B.estimate n ω / α=m.estimate n ω := by
    change α*m.estimate n ω/α=_
    field_simp
  have hd := hl.2
  simp_rw [he,heσ] at hd
  have hmap : (gaussianReal 0 ((α-2)/α).toNNReal).map (fun z : ℝ ↦ (c/α)*z) =
      gaussianReal 0 (σ^2*(1+2*ξ)).toNNReal := by
    rw [gaussianReal_map_const_mul,heσ,mul_zero]
    congr 1
    apply NNReal.eq
    simp only [NNReal.coe_mul,NNReal.coe_mk,Real.coe_toNNReal']
    have hα0 : 0 < α := by linarith
    have hξ0 : 0 ≤ 1+2*ξ := by linarith
    rw [max_eq_left (by positivity : 0 ≤ (α-2)/α),max_eq_left (by positivity : 0 ≤ σ^2*(1+2*ξ))]
    have hh : (α-2)/α=1+2*ξ := by dsimp [α]; field_simp [hξ.ne]; ring
    rw [hh]
  rw [heσ] at hmap
  have hn := limit_of_gaussian_map hd hmap
  exact ⟨consistent_of_rootN_limit hn,hn⟩

theorem scaledTruthLaw_density {c α : ℝ} (hc : 0 < c) (hα : 1 < α) :
    scaledTruthLaw c α = volume.withDensity (fun x ↦ ENNReal.ofReal (density x (c/α) (-1/α))) := by
  let e : ℝ ≃ᵐ ℝ := MeasurableEquiv.subLeft c
  have he : scaledTruthLaw c α = (scaledDistanceLaw α c).map e := by
    unfold scaledTruthLaw scaledDistanceLaw powerBetaLaw
    rw [Measure.map_map (by fun_prop) (by fun_prop),Measure.map_map e.measurable (by fun_prop)]
    congr 1
    funext d
    change c*(1-d) = c-c*d
    ring
  rw [he,scaledDistanceLaw_density hα hc,← withDensity_indicator measurableSet_Ioc]
  rw [IIDSample.map_withDensity_equiv e ((show Measurable (fun y : ℝ ↦ ENNReal.ofReal (α*y^(α-1)/c^α)) from by fun_prop).indicator measurableSet_Ioc)]
  have hem : volume.map e = (volume : Measure ℝ) :=
    (volume.measurePreserving_sub_left c).map_eq
  rw [hem]
  apply withDensity_congr_ae
  refine ae_of_all _ fun x ↦ ?_
  have hex : e.symm x = c-x := by
    apply e.injective
    rw [e.apply_symm_apply]
    change x = c-(c-x)
    ring
  simp only [Function.comp_apply,hex]
  change (Ioc 0 c).indicator (fun y ↦ ENNReal.ofReal (α*y^(α-1)/c^α)) (c-x) =
    ENNReal.ofReal (density x (c/α) (-1/α))
  by_cases hx : c-x ∈ Ioc 0 c
  · rw [indicator_of_mem hx,density_chart hc hα (by linarith [hx.2]) (by linarith [hx.1])]
    congr 1
    have hcd : 0 ≤ c-x := hx.1.le
    have hcPow : c^α=c^(α-1)*c := by
      calc
        c^α = c^(α-1+1) := by congr 1; ring
        _ = c^(α-1)*c^((1:ℝ)) := Real.rpow_add hc _ _
        _ = _ := by rw [Real.rpow_one]
    rw [Real.div_rpow hcd hc.le,hcPow]
    ring
  · rw [indicator_of_notMem hx]
    by_cases hx0 : 0 ≤ x
    · have hbad : c ≤ x := by
        by_contra! h
        exact hx ⟨by linarith,by linarith⟩
      rw [density_zero_of_contact hc hα hx0 hbad,ENNReal.ofReal_zero]
    · rw [density,ite_eq_right (fun hh ↦ hx0 hh.2.1),ENNReal.ofReal_zero]

theorem negativeLaw_density {σ ξ : ℝ} (hs : 0 < σ) (hξ : ξ < 0) (hreg : -1 < ξ) :
    negativeLaw σ ξ = volume.withDensity (fun x ↦ ENNReal.ofReal (density x σ ξ)) := by
  unfold negativeLaw
  have hα : 1 < -1/ξ := by
    apply (lt_div_iff_of_neg hξ).mpr
    linarith
  rw [scaledTruthLaw_density (div_pos_of_neg_of_neg (neg_neg_of_pos hs) hξ) hα]
  have he : (-σ/ξ)/(-1/ξ)=σ := by field_simp [hξ.ne]
  have he' : -1/(-1/ξ)=ξ := by field_simp [hξ.ne]
  rw [he,he']

/-- Positive, exponential and negative shape laws in common physical-excess
units. The negative branch is the exact scaled power-beta chart. -/
noncomputable def heldShapeLaw (σ ξ : ℝ) : Measure ℝ :=
  if ξ<0 then negativeLaw σ ξ else if ξ=0 then expMeasure (1/σ) else positiveLaw σ ξ

theorem heldShapeLaw_density {σ ξ : ℝ} (hs : 0 < σ) (hreg : -1 < ξ) :
    heldShapeLaw σ ξ = volume.withDensity (fun x ↦ ENNReal.ofReal (density x σ ξ)) := by
  unfold heldShapeLaw
  split
  · exact negativeLaw_density hs ‹ξ<0› hreg
  · split
    · subst ξ; exact zeroShapeLaw_density hs
    · exact positiveLaw_density hs (lt_of_le_of_ne (le_of_not_gt ‹¬ξ<0›) (Ne.symm ‹ξ≠0›))

/-- Regular held-shape scale limit on the whole regular stratum, in the
reported scale coefficient. The threshold is already subtracted from the
observations. -/
theorem heldShape_scale_limit {σ ξ : ℝ} (hs : 0 < σ) (hreg : -1/2 < ξ)
    (s : IIDSample P (heldShapeLaw σ ξ)) (m : EstimatorSequence Ω ℝ)
    (hm : ScaleFits s ξ m) :
    Consistent P m.estimate σ ∧
    TendstoInDistribution (rootNError m.estimate σ) atTop id (fun _ ↦ P)
      (gaussianReal 0 (σ^2*(1+2*ξ)).toNNReal) := by
  by_cases hξ : ξ<0
  · have he : heldShapeLaw σ ξ = negativeLaw σ ξ := by simp [heldShapeLaw,hξ]
    let s' : IIDSample P (negativeLaw σ ξ) := ⟨s.obs,s.independent,fun i ↦ he ▸ s.law i⟩
    exact heldShape_negative_scale hs hξ hreg s' m hm
  · by_cases hz : ξ=0
    · have he : heldShapeLaw σ ξ = expMeasure (1/σ) := by simp [heldShapeLaw,hξ,hz]
      let s' : IIDSample P (expMeasure (1/σ)) := ⟨s.obs,s.independent,fun i ↦ he ▸ s.law i⟩
      have hm' : ScaleFits s' 0 m := by rw [← hz]; exact hm
      rw [hz]
      simpa only [mul_zero,add_zero,mul_one] using heldShape_zero_scale hs s' m hm'
    · have hh : 0<ξ := lt_of_le_of_ne (le_of_not_gt hξ) (Ne.symm hz)
      have he : heldShapeLaw σ ξ = positiveLaw σ ξ := by simp [heldShapeLaw,hξ,hz]
      let s' : IIDSample P (positiveLaw σ ξ) := ⟨s.obs,s.independent,fun i ↦ he ▸ s.law i⟩
      exact heldShape_positive_scale hs hh s' m hm

end Asymptotics.Endpoint.GPDJoint
