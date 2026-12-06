module

public import Asymptotics.Families.PGWLocalTail

set_option linter.style.header false
public section
open Set Filter Topology RealInnerProductSpace Real
open scoped InnerProductSpace

namespace Asymptotics.PGW
open UnivariateML.PGWEnvelope (softplus logistic)
local notation "V" => EuclideanSpace ℝ (Fin 3)

theorem softplus_atBot : Tendsto softplus atBot (𝓝 0) := by
  have H := tendsto_exp_atBot.const_add 1
  simp only [add_zero] at H
  have h := (continuousAt_log one_ne_zero).tendsto.comp H
  change Tendsto (fun z : ℝ ↦ log (1+exp z)) atBot (𝓝 0)
  simpa [Function.comp_def] using h

theorem logistic_atBot : Tendsto logistic atBot (𝓝 0) := by
  have H := tendsto_exp_atBot.const_add 1
  simp only [add_zero] at H
  change Tendsto (fun z : ℝ ↦ exp z/(1+exp z)) atBot (𝓝 0)
  convert tendsto_exp_atBot.div H one_ne_zero using 1
  simp

theorem softplus_atTop : Tendsto softplus atTop atTop :=
  tendsto_atTop_mono (fun z ↦ softplus_ge z) tendsto_id

theorem logistic_atTop : Tendsto logistic atTop (𝓝 1) := by
  have h := tendsto_inv_atTop_zero.comp (tendsto_atTop_add_const_left atTop (1:ℝ) tendsto_exp_atTop)
  have H := h.const_sub 1
  simp only [sub_zero] at H
  refine H.congr (fun z ↦ ?_)
  unfold logistic
  dsimp only [Function.comp_apply]
  field_simp (disch := positivity)
  <;> ring

theorem A_atBot (c : ℝ) : Tendsto (A c) atBot (𝓝 1) := by
  have H := continuous_exp.continuousAt.tendsto.comp (softplus_atBot.const_mul c)
  simp only [mul_zero,exp_zero,Function.comp_apply] at H
  have h := (logistic_atBot.const_sub 1).add ((logistic_atBot.const_mul c).mul (H.const_sub 1))
  change Tendsto (fun z ↦ 1-logistic z+c*logistic z*(1-exp (c*softplus z))) atBot (𝓝 1)
  simpa [Function.comp_def] using h

theorem B_atBot (c : ℝ) : Tendsto (B c) atBot (𝓝 0) := by
  have H := continuous_exp.continuousAt.tendsto.comp (softplus_atBot.const_mul c)
  simp only [mul_zero,exp_zero,Function.comp_apply] at H
  change Tendsto (fun z ↦ softplus z*(1-exp (c*softplus z))) atBot (𝓝 0)
  simpa [Function.comp_def] using softplus_atBot.mul (H.const_sub 1)

theorem expCore_atTop {c : ℝ} (hc : 0<c) : Tendsto (fun z ↦ exp (c*softplus z)) atTop atTop :=
  tendsto_exp_atTop.comp (softplus_atTop.const_mul_atTop hc)

theorem A_scaled_atTop {c : ℝ} (hc : 0<c) :
    Tendsto (fun z ↦ A c z/exp (c*softplus z)) atTop (𝓝 (-c)) := by
  have hE := expCore_atTop hc
  have h := ((logistic_atTop.const_sub 1).div_atTop hE).add
    ((logistic_atTop.const_mul c).mul ((tendsto_inv_atTop_zero.comp hE).sub_const 1))
  simp only [sub_self,sub_zero,mul_one,zero_add,zero_sub,mul_neg,mul_one] at h
  refine h.congr (fun z ↦ ?_)
  unfold A
  simp only [Function.comp_apply]
  field_simp [exp_ne_zero] <;> ring

theorem B_scaled_atTop {c : ℝ} (hc : 0<c) :
    Tendsto (fun z ↦ B c z/(softplus z*exp (c*softplus z))) atTop (𝓝 (-1)) := by
  have h := (tendsto_inv_atTop_zero.comp (expCore_atTop hc)).sub_const 1
  simp only [zero_sub] at h
  refine h.congr (fun z ↦ ?_)
  unfold B
  have hS : 0<softplus z := log_pos (by linarith [exp_pos z])
  simp only [Function.comp_apply]
  field_simp [hS.ne',exp_ne_zero]

/-- Independence modulo constants by three different tail growth rates.
This argument does not compute a determinant. -/
theorem core_independent {c α β γ K : ℝ} (hc : 0<c)
    (h : ∀ z : ℝ, α*z*A c z+β*A c z+γ*B c z=K) :
    α=0 ∧ β=0 ∧ γ=0 := by
  have hzinv : Tendsto (fun z : ℝ ↦ z⁻¹) atBot (𝓝 0) := tendsto_inv_atBot_zero
  have hh := (((A_atBot c).const_mul α).add
    (((A_atBot c).const_mul β).mul hzinv)).add (((B_atBot c).const_mul γ).mul hzinv)
  simp only [mul_one,mul_zero,add_zero] at hh
  have he : Tendsto (fun z : ℝ ↦ K*z⁻¹) atBot (𝓝 α) := by
    refine hh.congr' ?_
    filter_upwards [eventually_lt_atBot (0:ℝ)] with z hz
    have H := congrArg (fun v : ℝ ↦ v*z⁻¹) (h z)
    field_simp [hz.ne] at H ⊢
    nlinarith
  have hα : α=0 := by simpa using tendsto_nhds_unique he (hzinv.const_mul K)
  have hE := expCore_atTop hc
  have hS := softplus_atTop
  have hA := (A_scaled_atTop hc).div_atTop hS
  have hB := B_scaled_atTop hc
  have hK := (hS.atTop_mul_atTop₀ hE).const_div_atTop K
  have hh' := (hA.const_mul β).add (hB.const_mul γ)
  simp only [mul_zero,zero_add,mul_neg,mul_one] at hh'
  have he' : Tendsto (fun z ↦ K/(softplus z*exp (c*softplus z))) atTop (𝓝 (-γ)) := by
    refine hh'.congr (fun z ↦ ?_)
    have H := h z
    rw [hα,zero_mul,zero_mul,zero_add] at H
    have hS' : 0<softplus z := log_pos (by linarith [exp_pos z])
    field_simp [hS'.ne',exp_ne_zero]
    nlinarith
  have hγ : γ=0 := by linarith [tendsto_nhds_unique he' hK]
  have hh'' : Tendsto (fun z ↦ K/exp (c*softplus z)) atTop (𝓝 (β * -c)) := by
    refine ((A_scaled_atTop hc).const_mul β).congr (fun z ↦ ?_)
    have H := h z
    rw [hα,hγ,zero_mul,zero_mul,zero_add,zero_mul,add_zero] at H
    rw [← H]
    ring
  have hβ : β=0 := by
    have H := tendsto_nhds_unique hh'' (hE.const_div_atTop K)
    exact (mul_eq_zero.mp H).resolve_right (neg_ne_zero.mpr hc.ne')
  exact ⟨hα,hβ,hγ⟩

theorem score_independent {p : V} (hp : p∈vectorDomain) (v : V)
    (h : ∃ C : ℝ,∀ y,⟪score y p,v⟫_ℝ=C) : v=0 := by
  obtain ⟨C,hC⟩ := h
  let α := v 0/p 0
  let β := -(p 0/p 1)*v 1
  let γ := v 2
  have he (t : ℝ) : α*t*A (p 2) t+β*A (p 2) t+γ*B (p 2) t =
      C-(p 0)⁻¹*v 0-(p 2)⁻¹*v 2 := by
    let y := t/p 0+log (p 1)
    have hz : z y p=t := by unfold z y; field_simp [hp.1.ne']; ring
    have H := hC y
    simp [score,zDir,inner_add_left,inner_sub_left,real_inner_smul_left,inner_e,hz,α,β,γ,y] at H ⊢
    linear_combination H
  obtain ⟨h0,h1,h2⟩ := core_independent hp.2.2 he
  have hv0 : v 0=0 := (div_eq_zero_iff.mp h0).resolve_right hp.1.ne'
  have hv1 : v 1=0 := (mul_eq_zero.mp h1).resolve_left
    (neg_ne_zero.mpr (div_ne_zero hp.1.ne' hp.2.1.ne'))
  ext i
  fin_cases i <;> simp [hv0,hv1,show v 2=0 from h2]

end Asymptotics.PGW
end
