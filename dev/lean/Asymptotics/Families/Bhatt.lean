module

public import UnivariateML.Family.SkewLSBhatt
import Mathlib.Analysis.Calculus.ContDiff.Deriv

set_option linter.style.header false

public section

open Set UnivariateML.SkewLSGaussian

namespace Asymptotics.Bhatt

abbrev Param := ℝ × ℝ × ℝ

@[expose] def domain : Set Param := {p | 0 < p.1 ∧ 0 < p.2.2}

@[expose] noncomputable def density (x : ℝ) (p : Param) : ℝ :=
  (Φ ((x-p.2.1+p.1)/p.2.2)-Φ ((x-p.2.1-p.1)/p.2.2))/(2*p.1)

@[expose] noncomputable def logDensity (x : ℝ) (p : Param) : ℝ :=
  Real.log (density x p)

theorem density_pos {p : Param} (hp : p ∈ domain) (x : ℝ) : 0 < density x p := by
  unfold density
  apply div_pos _ (mul_pos two_pos hp.1)
  apply sub_pos.mpr (cdf_strictMono ((div_lt_div_iff_of_pos_right hp.2).mpr _))
  linarith [hp.1]

/-- No moving support at positive half-width and Gaussian scale. -/
theorem logDensity_contDiffAt {p : Param} (hp : p ∈ domain) (x : ℝ) :
    ContDiffAt ℝ 2 (logDensity x) p := by
  have hφ : ContDiff ℝ 1 φ := by
    have he : φ = fun z ↦ (1 / Real.sqrt (2*Real.pi))*Real.exp (-(z^2/2)) := funext phi_formula
    rw [he]
    fun_prop
  have hΦ : ContDiff ℝ 2 Φ := by
    change ContDiff ℝ (1+1) Φ
    rw [contDiff_succ_iff_deriv,
      show deriv Φ = φ from funext fun z ↦ (cdf_hasDerivAt z).deriv]
    exact ⟨fun z ↦ (cdf_hasDerivAt z).differentiableAt,by simp,hφ⟩
  have h1 : ContDiffAt ℝ 2 (fun q : Param ↦ (x-q.2.1+q.1)/q.2.2) p := by
    fun_prop (disch := exact hp.2.ne')
  have h2 : ContDiffAt ℝ 2 (fun q : Param ↦ (x-q.2.1-q.1)/q.2.2) p := by
    fun_prop (disch := exact hp.2.ne')
  have h3 := (hΦ.contDiffAt.comp p h1).sub (hΦ.contDiffAt.comp p h2)
  have h4 : ContDiffAt ℝ 2 (fun q : Param ↦ 2*q.1) p := by fun_prop
  exact (h3.div h4 (mul_ne_zero two_ne_zero hp.1.ne')).log (density_pos hp x).ne'

/-- Pointwise envelope for diverging half-width. -/
theorem density_width_bound {p : Param} (hp : p ∈ domain) (x : ℝ) :
    density x p ≤ 1/(2*p.1) := by
  unfold density
  apply div_le_div_of_nonneg_right _ (mul_nonneg zero_le_two hp.1.le)
  linarith [cdf_lt_one ((x-p.2.1+p.1)/p.2.2),cdf_pos ((x-p.2.1-p.1)/p.2.2)]

theorem likelihood_eq {n : ℕ} (x : Fin n → ℝ) {p : Param} (hp : p ∈ domain) :
    UnivariateML.SkewLSBhatt.likelihood x p.1 p.2.1 p.2.2 = ∏ i, density (x i) p := by
  unfold UnivariateML.SkewLSBhatt.likelihood density
  simp [hp.1.ne']

end Asymptotics.Bhatt

end
