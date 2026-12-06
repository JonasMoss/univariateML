module
public import Asymptotics.Families.ExpWeibullLocalEnvelope
set_option linter.style.header false
public section
open Set Filter Topology RealInnerProductSpace Real
open scoped InnerProductSpace
namespace Asymptotics.ExpWeibull
local notation "V" => EuclideanSpace ℝ (Fin 3)

theorem A_scaled_atTop (c : ℝ) :
    Tendsto (fun z ↦ A c z/exp z) atTop (𝓝 (-1)) := by
  have hI : Tendsto (fun z : ℝ ↦ (exp z)⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero.comp tendsto_exp_atTop
  have hR : Tendsto (fun z ↦ R z/exp z) atTop (𝓝 0) := by
    apply squeeze_zero (g:=fun z : ℝ ↦ (exp z)⁻¹) (fun z ↦ div_nonneg (R_bounds z).1 (exp_pos z).le)
      (fun z ↦ by change R z/exp z ≤ (exp z)⁻¹; rw [← one_div]; exact div_le_div_of_nonneg_right (R_bounds z).2 (exp_pos z).le)
    exact hI
  have H := (hI.sub_const 1).add (hR.const_mul (c-1))
  simp only [zero_sub,mul_zero,add_zero] at H
  refine H.congr (fun z ↦ ?_)
  unfold A
  field_simp [exp_ne_zero]
  <;> ring

theorem core_independent {c α β γ K : ℝ} (hc : 0<c)
    (h : ∀ z : ℝ, α*z*A c z+β*A c z+γ*B c z=K) :
    α=0 ∧ β=0 ∧ γ=0 := by
  have hA := A_scaled_atTop c
  have hB : Tendsto (B c) atTop (𝓝 0) := logcdfZ_atTop
  have hE := tendsto_exp_atTop
  have hz : Tendsto (fun z : ℝ ↦ z) atTop atTop := tendsto_id
  have hzE := hz.atTop_mul_atTop₀ hE
  have H := ((hA.const_mul α).add ((hA.div_atTop hz).const_mul β)).add
      ((hB.div_atTop hzE).const_mul γ)
  simp only [mul_zero,add_zero,mul_neg,mul_one] at H
  have H' : Tendsto (fun z : ℝ ↦ K/(z*exp z)) atTop (𝓝 (-α)) := by
    refine H.congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℝ)] with z hz
    have hh := h z
    field_simp [hz.ne',exp_ne_zero]
    nlinarith only [hh]
  have hα : α=0 := by linarith [tendsto_nhds_unique H' (hzE.const_div_atTop K)]
  have H₂ := (hA.const_mul β).add ((hB.div_atTop hE).const_mul γ)
  simp only [mul_zero,add_zero,mul_neg,mul_one] at H₂
  have H₂' : Tendsto (fun z : ℝ ↦ K/exp z) atTop (𝓝 (-β)) := by
    refine H₂.congr fun z ↦ ?_
    have hh := h z
    rw [hα,zero_mul,zero_mul,zero_add] at hh
    field_simp [exp_ne_zero]
    linarith
  have hβ : β=0 := by linarith [tendsto_nhds_unique H₂' (hE.const_div_atTop K)]
  have H₃ : ∀ z,γ*B c z=K := by intro z; simpa [hα,hβ] using h z
  have hK : K=0 := by
    have H := (hB.const_mul γ).congr H₃
    simp only [mul_zero] at H
    exact tendsto_nhds_unique tendsto_const_nhds H
  have hB0 : B c 0≠0 := by
    unfold B logcdfZ
    exact (log_neg (cdfZ_pos 0) (by linarith [exp_pos (-exp 0)])).ne
  have hγ := (mul_eq_zero.mp ((H₃ 0).trans hK)).resolve_right hB0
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

end Asymptotics.ExpWeibull
end
