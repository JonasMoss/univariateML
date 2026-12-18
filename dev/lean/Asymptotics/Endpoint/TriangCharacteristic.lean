module

public import Asymptotics.Edge.Joint

set_option linter.style.header false

/-! # Characteristic functions of scalar row sums

The generic characteristic-factor estimates live in `Edge/Joint`; their
names are exported here for the triangular-law files. -/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators

namespace Asymptotics.Endpoint.Triang

export Edge.Joint (phase phase_add norm_phase phase_bound phase_measurable phase_integrable
  phase_cov_bound crossMoment phase_mean_norm_le pow_close iid_phase_power rowSum)

variable {ν : Measure ℝ} [IsProbabilityMeasure ν]

theorem phase_triple_bound {f g h : ℝ → ℝ}
    (hf : Measurable f) (hg : Measurable g) (hh : Measurable h)
    (hfi : Integrable f ν) (hgi : Integrable g ν) (hhi : Integrable h ν)
    (hfg : Integrable (fun x ↦ |f x| * |g x|) ν)
    (hfh : Integrable (fun x ↦ |f x| * |h x|) ν)
    (hgh : Integrable (fun x ↦ |g x| * |h x|) ν)
    (u v w : ℝ) :
    ‖(∫ x, phase (u*f x+v*g x+w*h x) ∂ν) -
      (∫ x, phase (u*f x) ∂ν)*(∫ x, phase (v*g x) ∂ν)*(∫ x, phase (w*h x) ∂ν)‖ ≤
      |u| * |v| * crossMoment ν f g +
      |u| * |w| * crossMoment ν f h +
      |v| * |w| * crossMoment ν g h := by
  let k := fun x ↦ u*f x+v*g x
  have hk : Measurable k := (hf.const_mul _).add (hg.const_mul _)
  have hki : Integrable k ν := (hfi.const_mul _).add (hgi.const_mul _)
  have hkabs (x : ℝ) : |k x| ≤ |u| * |f x|+|v| * |g x| := by
    unfold k
    simpa only [abs_mul] using abs_add_le (u*f x) (v*g x)
  have hkhbound (x : ℝ) : |k x| * |h x| ≤
      |u| *(|f x| * |h x|)+|v| *(|g x| * |h x|) := by
    calc
      _ ≤ (|u| * |f x|+|v| * |g x|)* |h x| :=
        mul_le_mul_of_nonneg_right (hkabs x) (abs_nonneg _)
      _ = _ := by ring
  have hK := (hfh.const_mul |u|).add (hgh.const_mul |v|)
  have hkh : Integrable (fun x ↦ |k x| * |h x|) ν := by
    apply hK.mono_nonneg (((continuous_abs.measurable.comp hk).mul (continuous_abs.measurable.comp hh)).aestronglyMeasurable)
      (ae_of_all _ fun x ↦ mul_nonneg (abs_nonneg _) (abs_nonneg _))
    exact ae_of_all _ hkhbound
  have hkm : (∫ x, |k x| ∂ν) ≤ |u| *(∫ x, |f x| ∂ν)+|v| *(∫ x, |g x| ∂ν) := by
    rw [← integral_const_mul, ← integral_const_mul,
      ← integral_add (hfi.abs.const_mul _) (hgi.abs.const_mul _)]
    exact integral_mono hki.abs ((hfi.abs.const_mul _).add (hgi.abs.const_mul _)) hkabs
  have hkH : (∫ x, |k x| * |h x| ∂ν) ≤
      |u| *(∫ x, |f x| * |h x| ∂ν)+|v| *(∫ x, |g x| * |h x| ∂ν) := by
    rw [← integral_const_mul, ← integral_const_mul,
      ← integral_add (hfh.const_mul _) (hgh.const_mul _)]
    exact integral_mono hkh hK hkhbound
  let A := ∫ x, phase (u*f x) ∂ν
  let B := ∫ x, phase (v*g x) ∂ν
  let C := ∫ x, phase (w*h x) ∂ν
  let D := ∫ x, phase (k x) ∂ν
  let E := ∫ x, phase (k x+w*h x) ∂ν
  have hD : ‖D-A*B‖ ≤ |u| * |v| * crossMoment ν f g :=
    phase_cov_bound hf hg hfi hgi hfg u v
  have hE : ‖E-D*C‖ ≤ |w| * crossMoment ν k h := by
    have he := phase_cov_bound hk hh hki hhi hkh 1 w
    simpa only [one_mul,abs_one,crossMoment,E,D,C] using he
  have hC : ‖C‖ ≤ 1 := phase_mean_norm_le (hh.const_mul _)
  have hCross : crossMoment ν k h ≤ |u| *crossMoment ν f h+|v| *crossMoment ν g h := by
    unfold crossMoment
    have hm := mul_le_mul_of_nonneg_right hkm (integral_nonneg (μ := ν) fun x ↦ abs_nonneg (h x))
    nlinarith
  change ‖E-A*B*C‖ ≤ _
  rw [show E-A*B*C = (E-D*C)+(D-A*B)*C by ring]
  calc
    _ ≤ ‖E-D*C‖+‖(D-A*B)*C‖ := norm_add_le _ _
    _ ≤ |w| * crossMoment ν k h + |u| * |v| * crossMoment ν f g := by
      rw [norm_mul]
      exact add_le_add hE ((mul_le_of_le_one_right (norm_nonneg _) hC).trans hD)
    _ ≤ _ := by
      have hm := mul_le_mul_of_nonneg_left hCross (abs_nonneg w)
      nlinarith


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem rowSum_aemeasurable (s : IIDSample P ν) {f : ℝ → ℝ} (hf : Measurable f)
    (u : ℕ → ℝ) (n : ℕ) : AEMeasurable (rowSum s f u n) P := by
  unfold rowSum
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable (s.law i).aemeasurable).const_mul _

theorem rowSum_char (s : IIDSample P ν) {f : ℝ → ℝ} (hf : Measurable f)
    (u : ℕ → ℝ) (n : ℕ) (t : ℝ) :
    charFun (P.map (rowSum s f u n)) t = (∫ x,phase ((t*u n)*f x) ∂ν)^n := by
  rw [charFun_apply_real,integral_map (rowSum_aemeasurable s hf u n) (by fun_prop)]
  rw [← iid_phase_power s (hf.const_mul (t*u n)) n]
  apply integral_congr_ae
  exact ae_of_all _ fun ω ↦ by
    unfold phase rowSum
    dsimp only
    rw [← Finset.mul_sum]
    push_cast
    congr 1
    ring


/-- Three sums of the same observations have the independent product
limit if marginal laws converge and the mixed per-observation covariance
bounds vanish at the chosen scales. Finite *cross* moments suffice. -/
theorem joint_rowSum_of_cross (s : IIDSample P ν) {f g h : ℝ → ℝ}
    (hf : Measurable f) (hg : Measurable g) (hh : Measurable h)
    (hfi : Integrable f ν) (hgi : Integrable g ν) (hhi : Integrable h ν)
    (hfg : Integrable (fun x ↦ |f x| * |g x|) ν)
    (hfh : Integrable (fun x ↦ |f x| * |h x|) ν)
    (hgh : Integrable (fun x ↦ |g x| * |h x|) ν)
    (u v w : ℕ → ℝ)
    (huv : Tendsto (fun (n : ℕ) ↦ (n:ℝ)* (|u n| * |v n|)) atTop (𝓝 0))
    (huw : Tendsto (fun (n : ℕ) ↦ (n:ℝ)* (|u n| * |w n|)) atTop (𝓝 0))
    (hvw : Tendsto (fun (n : ℕ) ↦ (n:ℝ)* (|v n| * |w n|)) atTop (𝓝 0))
    {Q R T : Measure ℝ} [IsProbabilityMeasure Q] [IsProbabilityMeasure R] [IsProbabilityMeasure T]
    (hF : TendstoInDistribution (rowSum s f u) atTop id (fun _ ↦ P) Q)
    (hG : TendstoInDistribution (rowSum s g v) atTop id (fun _ ↦ P) R)
    (hH : TendstoInDistribution (rowSum s h w) atTop id (fun _ ↦ P) T) :
    TendstoInDistribution (fun n ω ↦
      (rowSum s f u n ω,rowSum s g v n ω,rowSum s h w n ω))
      atTop id (fun _ ↦ P) (Q.prod (R.prod T)) := by
  have he (k : ℝ → ℝ) (r : ℕ → ℝ) : rowSum s k r = Edge.Joint.rows s (fun n x ↦ r n * k x) := by
    funext n ω
    simp only [rowSum, Edge.Joint.rows, Finset.mul_sum]
  have hm {k : ℝ → ℝ} (hk : Measurable k) (r : ℕ → ℝ) (n : ℕ) :
      Measurable (fun x ↦ r n * k x) := hk.const_mul _
  have hb (k : ℝ → ℝ) (r : ℕ → ℝ) (n : ℕ) : ∀ᵐ x ∂ν, ‖r n * k x‖ ≤ |r n| * |k x| :=
    ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs, abs_mul]
  rw [he f u] at hF ⊢
  rw [he g v] at hG ⊢
  rw [he h w] at hH ⊢
  exact Edge.Joint.two_endpoints_score s (hm hf u) (hm hg v) (hm hh w)
    (Edge.Joint.Separated.of_bound (hm hf u) (hm hg v) hfi hgi hfg (hb f u) (hb g v) huv)
    (Edge.Joint.Separated.of_bound (hm hf u) (hm hh w) hfi hhi hfh (hb f u) (hb h w) huw)
    (Edge.Joint.Separated.of_bound (hm hg v) (hm hh w) hgi hhi hgh (hb g v) (hb h w) hvw) hF hG hH

end Asymptotics.Endpoint.Triang
end
