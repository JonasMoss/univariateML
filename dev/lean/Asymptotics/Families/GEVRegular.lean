module

public import Asymptotics.Endpoint.GEVModel
public import Asymptotics.Local.MovingSupport
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.SpecialFunctions.ExpDeriv

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GEVRegular

abbrev Param := Endpoint.GEV.Param

/-- Standardized support argument, in the reflected-data convention of
the endpoint library. -/
@[expose] noncomputable def supportArg (d : ℝ) (p : Param) : ℝ :=
  1+p.2.2*((-d-p.1)/p.2.1)

/-- The ordinary finite log density on strict support, away from the
zero-shape seam. -/
@[expose] noncomputable def finiteLog (d : ℝ) (p : Param) : ℝ :=
  -Real.log p.2.1+(-1-1/p.2.2)*Real.log (supportArg d p)-
    Real.exp (Real.log (supportArg d p)*(-1/p.2.2))

theorem finiteLog_eq {d : ℝ} {p : Param} (hp : p ∈ Endpoint.GEV.fitDomain)
    (hξ : p.2.2 ≠ 0) (hs : 0 < supportArg d p) :
    Endpoint.GEV.logDensity d p = (finiteLog d p : EReal) := by
  have hscale : 0 < p.2.1 := hp.1
  have hd : Endpoint.GEV.density d p =
      (supportArg d p)^(-1-1/p.2.2)*Real.exp (-(supportArg d p)^(-1/p.2.2))/p.2.1 := by
    unfold Endpoint.GEV.density
    dsimp only
    rw [ite_eq_right hξ,ite_eq_left (show 0<1+p.2.2*((-d-p.1)/p.2.1) from hs)]
    rfl
  rw [Endpoint.GEV.logDensity,hd,ite_eq_left (by positivity)]
  congr 1
  rw [Real.log_div (mul_pos (Real.rpow_pos_of_pos hs _) (Real.exp_pos _)).ne' hscale.ne',
    Real.log_mul (Real.rpow_pos_of_pos hs _).ne' (Real.exp_pos _).ne',Real.log_rpow hs,
    Real.log_exp,finiteLog,Real.rpow_def_of_pos hs]
  ring

theorem finiteLog_contDiffAt {d : ℝ} {p : Param} (hp : p ∈ Endpoint.GEV.fitDomain)
    (hξ : p.2.2 ≠ 0) (hs : 0 < supportArg d p) :
    ContDiffAt ℝ 2 (finiteLog d) p := by
  have hscale : p.2.1 ≠ 0 := hp.1.ne'
  have harg : supportArg d p ≠ 0 := hs.ne'
  unfold finiteLog
  have hA : ContDiffAt ℝ 2 (supportArg d) p := by
    unfold supportArg
    fun_prop (disch := assumption)
  fun_prop (disch := assumption)

/-- The scalar log-power seam has its correct continuous extension at
zero shape. This is a pointwise limit only, not uniform over moving support. -/
theorem logPower_zero (z : ℝ) :
    Tendsto (fun ξ : ℝ ↦ Real.log (1+ξ*z)/ξ) (𝓝[≠] 0) (𝓝 z) := by
  have hd : HasDerivAt (fun ξ : ℝ ↦ Real.log (1+ξ*z)) z 0 := by
    simpa using (((hasDerivAt_id (0:ℝ)).mul_const z).const_add 1).log
      (by simp : 1+id (0:ℝ)*z ≠ 0)
  have h := hd.tendsto_slope
  apply h.congr'
  apply Eventually.of_forall
  intro ξ
  rw [slope_def_field]
  simp

/-- The reflected observation law and finite endpoint. -/
@[expose] noncomputable def law (p : Param) : Measure ℝ :=
  (expMeasure 1).map (Endpoint.GEV.transformedDistance p)

@[expose] noncomputable def endpoint (p : Param) : ℝ := -p.1+p.2.1/p.2.2

/-- Polynomial-edge probability at negative shape (lower endpoint
in reflected coordinates). -/
theorem negative_edge_probability {p : Param} (hp : p ∈ Endpoint.GEV.fitDomain)
    (hξ : p.2.2 < 0) {t : ℝ} (ht : 0 < t) :
    (law p).real (Iic (endpoint p+t)) =
      1-Real.exp (-((t/(-p.2.1/p.2.2))^(-p.2.2⁻¹))) := by
  have ha : 0 < -p.2.1/p.2.2 := div_pos_of_neg_of_neg (neg_neg_of_pos hp.1) hξ
  let v := (t/(-p.2.1/p.2.2))^(-p.2.2⁻¹)
  have hv : 0 < v := Real.rpow_pos_of_pos (div_pos ht ha) _
  have he : v^(-p.2.2) = t/(-p.2.1/p.2.2) := by
    dsimp [v]
    rw [← Real.rpow_mul (div_pos ht ha).le,show -p.2.2⁻¹ * -p.2.2 = 1 by
      field_simp [hξ.ne],Real.rpow_one]
  have htr : Endpoint.GEV.transformedDistance p v = endpoint p+t := by
    rw [Endpoint.GEV.transformedDistance,ite_eq_right hξ.ne,he]
    unfold endpoint
    field_simp [hp.1.ne',hξ.ne]
    <;> ring
  have hc := Endpoint.GEV.transformedDistance_cdf hp hv
  rwa [htr] at hc

theorem negative_edge_bound {p : Param} (hp : p ∈ Endpoint.GEV.fitDomain)
    (hξ : p.2.2 < 0) {t : ℝ} (ht : 0 < t) :
    (law p).real (Iic (endpoint p+t)) ≤ (t/(-p.2.1/p.2.2))^(-p.2.2⁻¹) := by
  rw [negative_edge_probability hp hξ ht]
  linarith [Real.add_one_le_exp (-((t/(-p.2.1/p.2.2))^(-p.2.2⁻¹)))]

/-- Light-edge probability at positive shape (upper endpoint
in reflected coordinates). -/
theorem positive_edge_probability {p : Param} (hp : p ∈ Endpoint.GEV.fitDomain)
    (hξ : 0 < p.2.2) {t : ℝ} (ht : 0 < t) :
    (law p).real (Ioi (endpoint p-t)) =
      Real.exp (-((t/(p.2.1/p.2.2))^(-p.2.2⁻¹))) := by
  have ha : 0 < p.2.1/p.2.2 := div_pos hp.1 hξ
  let v := (t/(p.2.1/p.2.2))^(-p.2.2⁻¹)
  have hv : 0 < v := Real.rpow_pos_of_pos (div_pos ht ha) _
  have he : v^(-p.2.2) = t/(p.2.1/p.2.2) := by
    dsimp [v]
    rw [← Real.rpow_mul (div_pos ht ha).le,show -p.2.2⁻¹ * -p.2.2 = 1 by
      field_simp,Real.rpow_one]
  have htr : Endpoint.GEV.transformedDistance p v = endpoint p-t := by
    rw [Endpoint.GEV.transformedDistance,ite_eq_right hξ.ne',he]
    unfold endpoint
    field_simp [hp.1.ne',hξ.ne']
    <;> ring
  have hc := Endpoint.GEV.transformedDistance_cdf hp hv
  rw [htr] at hc
  let := isProbabilityMeasure_expMeasure (r:=1) one_pos
  have hme : Measurable (Endpoint.GEV.transformedDistance p) := by
    unfold Endpoint.GEV.transformedDistance
    split <;> fun_prop
  let : IsProbabilityMeasure (law p) := (Measure.isProbabilityMeasure_map_iff hme.aemeasurable).mpr inferInstance
  change (law p).real (Iic (endpoint p-t)) = 1-Real.exp (-v) at hc
  rw [← compl_Iic,measureReal_compl measurableSet_Iic,probReal_univ,hc]
  ring

/-- Probability law for reflected observations. -/
theorem law_probability (p : Param) : IsProbabilityMeasure (law p) := by
  let := isProbabilityMeasure_expMeasure (r:=1) one_pos
  have hme : Measurable (Endpoint.GEV.transformedDistance p) := by
    unfold Endpoint.GEV.transformedDistance
    split <;> fun_prop
  exact (Measure.isProbabilityMeasure_map_iff hme.aemeasurable).mpr inferInstance

/-- For regular negative shape there exists a polynomial exclusion window
with exponent strictly below 1/2 but above the inverse edge index. -/
@[expose] noncomputable def polynomialClearance (p : Param) (β : ℝ) (n : ℕ) : ℝ :=
  (-p.2.1/p.2.2)*((n:ℝ)+1)^(-β)

theorem polynomial_clearance_failure {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {p : Param} (hp : p ∈ Endpoint.GEV.fitDomain)
    (hξ : p.2.2 < 0) {β : ℝ} (hβ : -p.2.2 < β)
    (s : IIDSample P (law p)) :
    Tendsto (fun n ↦ P {w | ∃ i : Fin n,
      s.obs i w ≤ endpoint p+polynomialClearance p β n}) atTop (𝓝 0) := by
  let := law_probability p
  let α := -p.2.2⁻¹
  have ha : 0 < -p.2.1/p.2.2 := div_pos_of_neg_of_neg (neg_neg_of_pos hp.1) hξ
  have hα : 0 < α := neg_pos.mpr (inv_lt_zero.mpr hξ)
  have hαβ : 1 < β*α := by
    have h := mul_lt_mul_of_pos_right hβ hα
    have he : -p.2.2*α=1 := by dsimp [α]; field_simp [hξ.ne]
    rwa [he] at h
  have hn : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop :=
    tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop
  have hlim : Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)^(-(β*α-1))) atTop (𝓝 0) :=
    (tendsto_rpow_neg_atTop (sub_pos.mpr hαβ)).comp hn
  have H : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (((n:ℝ)+1)^(-(β*α-1)))) atTop (𝓝 0) := by
    simpa [Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp hlim
  apply MovingSupport.clearance_failure_tendsto s
    (fun n ↦ Iic (endpoint p+polynomialClearance p β n))
    (fun _ ↦ measurableSet_Iic)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ ?_
  have hn' : 0 < (n:ℝ)+1 := by positivity
  have hpos : 0 < polynomialClearance p β n :=
    mul_pos ha (Real.rpow_pos_of_pos hn' _)
  have h := negative_edge_bound hp hξ hpos
  unfold polynomialClearance at h
  rw [mul_div_cancel_left₀ _ ha.ne',← Real.rpow_mul hn'.le] at h
  rw [← ENNReal.ofReal_toReal (measure_ne_top _ _),← measureReal_def,
    ← ENNReal.ofReal_natCast n,← ENNReal.ofReal_mul (Nat.cast_nonneg n)]
  apply ENNReal.ofReal_le_ofReal
  calc
    _ ≤ (n:ℝ)*((n:ℝ)+1)^(-β*α) := mul_le_mul_of_nonneg_left h (Nat.cast_nonneg n)
    _ ≤ ((n:ℝ)+1)*((n:ℝ)+1)^(-β*α) :=
      mul_le_mul_of_nonneg_right (by linarith) (Real.rpow_nonneg hn'.le _)
    _ = _ := by
      nth_rw 1 [← Real.rpow_one ((n:ℝ)+1)]
      rw [← Real.rpow_add hn']
      congr 1
      ring

end Asymptotics.GEVRegular

end
