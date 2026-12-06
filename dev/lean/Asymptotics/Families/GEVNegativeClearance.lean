module

public import Asymptotics.Families.GEVNegativeVector
public import Asymptotics.Families.GEVRegular

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GEVRegular.Negative

@[expose] noncomputable def clearance (a β : ℝ) (n : ℕ) : ℝ :=
  a*((n:ℝ)+1)^(-β)

theorem clearance_pos {a : ℝ} (ha : 0<a) (β : ℝ) (n : ℕ) :
    0<clearance a β n := mul_pos ha (Real.rpow_pos_of_pos (by positivity) _)

theorem clearance_failure {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {a k β : ℝ} (ha : 0<a) (hk : k< -2)
    (hβ : 1/(-k)<β) (s : IIDSample P (Endpoint.GEV.distanceLaw a (-k))) :
    Tendsto (fun n ↦ P {w | ∃ i : Fin n, s.obs i w≤clearance a β n}) atTop (𝓝 0) := by
  let := Endpoint.GEV.distanceLaw_probability (α:= -k) ha
  have hαβ : 1<β*(-k) := (div_lt_iff₀ (by linarith : 0< -k)).mp hβ
  have hn : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop :=
    tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop
  have hlim : Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)^(-(β*(-k)-1))) atTop (𝓝 0) :=
    (tendsto_rpow_neg_atTop (sub_pos.mpr hαβ)).comp hn
  have H : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (((n:ℝ)+1)^(-(β*(-k)-1)))) atTop (𝓝 0) := by
    simpa [Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp hlim
  apply MovingSupport.clearance_failure_tendsto s (fun n ↦ Iic (clearance a β n))
    (fun _ ↦ measurableSet_Iic)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ ?_
  have hn' : 0<(n:ℝ)+1 := by positivity
  have hpos := clearance_pos ha β n
  have h : (Endpoint.GEV.distanceLaw a (-k)).real (Iic (clearance a β n))≤
      ((n:ℝ)+1)^(-β*(-k)) := by
    rw [Endpoint.GEV.distance_cdf ha (by linarith) _,ite_eq_left hpos.le]
    have he : a⁻¹*clearance a β n=((n:ℝ)+1)^(-β) := by
      unfold clearance
      rw [← mul_assoc,inv_mul_cancel₀ ha.ne',one_mul]
    rw [he,← Real.rpow_mul hn'.le]
    linarith [Real.add_one_le_exp (-(((n:ℝ)+1)^(-β*(-k))))]
  rw [← ENNReal.ofReal_toReal (measure_ne_top _ _),← measureReal_def,
    ← ENNReal.ofReal_natCast n,← ENNReal.ofReal_mul (Nat.cast_nonneg n)]
  apply ENNReal.ofReal_le_ofReal
  calc
    _ ≤ (n:ℝ)*((n:ℝ)+1)^(-β*(-k)) := mul_le_mul_of_nonneg_left h (Nat.cast_nonneg n)
    _ ≤ ((n:ℝ)+1)*((n:ℝ)+1)^(-β*(-k)) :=
      mul_le_mul_of_nonneg_right (by linarith) (Real.rpow_nonneg hn'.le _)
    _ = _ := by
      nth_rw 1 [← Real.rpow_one ((n:ℝ)+1)]
      rw [← Real.rpow_add hn']
      congr 1
      ring

theorem clearance_tendsto_zero {a β : ℝ} (hβ : 0<β) :
    Tendsto (clearance a β) atTop (𝓝 0) := by
  have hn : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop :=
    tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop
  change Tendsto (fun n : ℕ ↦ a*((n:ℝ)+1)^(-β)) atTop (𝓝 0)
  simpa [clearance,Function.comp_def] using ((tendsto_rpow_neg_atTop hβ).comp hn).const_mul a

theorem rootN_clearance_tendsto {a β : ℝ} (ha : 0<a) (hβ : β<1/2) :
    Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*(clearance a β n/2)) atTop atTop := by
  have hn : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop :=
    tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop
  have H := ((tendsto_rpow_atTop (by linarith : 0<(1/2:ℝ)-β)).comp hn).const_mul_atTop
    (show 0<a/4 by positivity)
  refine tendsto_atTop_mono' _ ?_ H
  filter_upwards [eventually_ge_atTop (1:ℕ)] with n hn
  have hn' : 0<(n:ℝ)+1 := by positivity
  have hn'' : (1:ℝ)≤n := by exact_mod_cast hn
  have hsq : (1/2:ℝ)*Real.sqrt ((n:ℝ)+1)≤Real.sqrt (n:ℝ) := by
    apply (sq_le_sq₀ (by positivity) (Real.sqrt_nonneg _)).mp
    rw [mul_pow,Real.sq_sqrt hn'.le,Real.sq_sqrt (Nat.cast_nonneg _)]
    nlinarith
  change a/4*((n:ℝ)+1)^(1/2-β)≤Real.sqrt (n:ℝ)*(clearance a β n/2)
  rw [show (1/2:ℝ)-β=(1/2:ℝ)+ -β by ring,Real.rpow_add hn',← Real.sqrt_eq_rpow]
  unfold clearance
  have h := mul_le_mul_of_nonneg_right hsq (show 0≤a*((n:ℝ)+1)^(-β)/2 by positivity)
  nlinarith only [h]

end Asymptotics.GEVRegular.Negative
end
