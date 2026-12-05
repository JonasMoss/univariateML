module

public import Asymptotics.Families.FrechetClearance
public import Asymptotics.Local.MovingSupport
public import Asymptotics.Families.FrechetMajorantMoments
import Mathlib.MeasureTheory.Integral.Lebesgue.Markov

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GEVRegular

@[expose] noncomputable def tailWindow (n : ℕ) : ℝ := ((n:ℝ)+1)^(1/8:ℝ)

theorem tailWindow_pos (n : ℕ) : 0<tailWindow n := Real.rpow_pos_of_pos (by positivity) _

theorem tailWindow_failure {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P Frechet.standardLaw) :
    Tendsto (fun n ↦ P {w | ∃ i : Fin n, tailWindow n≤|s.obs i w|}) atTop (𝓝 0) := by
  let := Frechet.standardLaw_probability
  let ν := Frechet.standardLaw
  let f (x : ℝ) := |x|^(16:ℕ)
  have hi : Integrable f ν := by
    simpa [f] using Frechet.standard_weight_integrable 16 (r:=0) le_rfl
  let M := ∫ x,f x ∂ν
  have hM : 0≤M := integral_nonneg fun x ↦ by unfold f; positivity
  have hm : Measurable (fun x ↦ ENNReal.ofReal (f x)) := by unfold f; fun_prop
  have hn : Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)⁻¹) atTop (𝓝 0) :=
    (tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have hlim : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (M*((n:ℝ)+1)⁻¹)) atTop (𝓝 0) := by
    simpa [Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp (hn.const_mul M)
  apply MovingSupport.clearance_failure_tendsto s (fun n ↦ {x | tailWindow n≤|x|})
    (fun _ ↦ measurableSet_le measurable_const (by fun_prop))
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ ?_
  have hp : 0<(n:ℝ)+1 := by positivity
  have hpow : tailWindow n^16=((n:ℝ)+1)^2 := by
    unfold tailWindow
    rw [← Real.rpow_natCast,← Real.rpow_mul hp.le]
    norm_num
  have hsub : {x : ℝ | tailWindow n≤|x|} ⊆
      {x | ENNReal.ofReal (((n:ℝ)+1)^2)≤ENNReal.ofReal (f x)} := by
    intro x hx
    apply ENNReal.ofReal_le_ofReal
    rw [← hpow]
    exact pow_le_pow_left₀ (tailWindow_pos n).le hx _
  have hmark := meas_ge_le_lintegral_div (μ:=ν) hm.aemeasurable
    (ε:=ENNReal.ofReal (((n:ℝ)+1)^2)) (by positivity) ENNReal.ofReal_ne_top
  rw [← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun x ↦ by unfold f; positivity)] at hmark
  have hbound := (measure_mono hsub).trans hmark
  refine (show (n:ℝ≥0∞)*ν {x | tailWindow n≤|x|} ≤ (n:ℝ≥0∞)*(ENNReal.ofReal M / ENNReal.ofReal (((n:ℝ)+1)^2)) by gcongr).trans ?_
  change (n:ℝ≥0∞)*(ENNReal.ofReal M / ENNReal.ofReal (((n:ℝ)+1)^2))≤_
  rw [← ENNReal.ofReal_div_of_pos (by positivity : 0<((n:ℝ)+1)^2),
    ← ENNReal.ofReal_natCast n,← ENNReal.ofReal_mul (Nat.cast_nonneg n)]
  apply ENNReal.ofReal_le_ofReal
  have hn' : (n:ℝ)≤(n:ℝ)+1 := by norm_num
  calc
    _ ≤ ((n:ℝ)+1)*(M/((n:ℝ)+1)^2) :=
      mul_le_mul_of_nonneg_right hn' (by positivity)
    _ = M*((n:ℝ)+1)⁻¹ := by field_simp

theorem window_tail_tendsto :
    Tendsto (fun n ↦ Frechet.window n*(tailWindow n+1)) atTop (𝓝 0) := by
  have hn : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop :=
    tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop
  have H := (tendsto_rpow_neg_atTop (by norm_num : (0:ℝ)<1/8)).comp hn
  have HE : (fun n ↦ Frechet.window n*(tailWindow n+1)) =
      fun n : ℕ ↦ ((n:ℝ)+1)^(-(1/8:ℝ))+Frechet.window n := by
    funext n
    unfold Frechet.window tailWindow
    rw [mul_add,mul_one,← Real.rpow_add (by positivity : 0<(n:ℝ)+1)]
    norm_num
  rw [HE]
  simpa using H.add Frechet.window_tendsto_zero

end Asymptotics.GEVRegular
end
