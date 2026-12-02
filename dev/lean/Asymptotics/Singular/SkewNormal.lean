module

public import Asymptotics.Chaining.Homeomorphism
public import UnivariateML.Family.SkewLSGaussian
public import Mathlib.Analysis.Real.Pi.Bounds

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Chaining
open UnivariateML.SkewLSGaussian (φ Φ phi_pos cdf_pos cdf_zero)
open scoped NNReal

namespace Asymptotics.Singular.SkewNormal

local notation "V" => EuclideanSpace ℝ (Fin 3)

@[expose] noncomputable def b : ℝ := sqrt (2/π)
@[expose] noncomputable def c : ℝ := 1-b^2
@[expose] noncomputable def k : ℝ := (4-π)/2

theorem b_pos : 0 < b := sqrt_pos.mpr (by positivity)
theorem b_sq : b^2 = 2/π := sq_sqrt (by positivity)
theorem c_pos : 0 < c := by
  rw [c,b_sq]
  have h : 2/π < 1 := (div_lt_iff₀ pi_pos).mpr (by linarith [pi_gt_three])
  linarith
theorem k_pos : 0 < k := by unfold k; linarith [pi_lt_four]

@[expose] noncomputable def tOfAlpha (a : ℝ) : ℝ := b*a/sqrt (1+c*a^2)
@[expose] noncomputable def alphaOfT (t : ℝ) : ℝ := t/sqrt (b^2-c*t^2)
@[expose] noncomputable def tOfGamma (g : ℝ) : ℝ := cubeRootHomeomorph (g/k)
@[expose] noncomputable def gammaOfT (t : ℝ) : ℝ := k*t^3
@[expose] noncomputable def gstar : ℝ := k*(b/sqrt c)^3

theorem tOfGamma_cube (g : ℝ) : (tOfGamma g)^3 = g/k :=
  cubeRootHomeomorph_cube _
theorem tOfGamma_gammaOfT (t : ℝ) : tOfGamma (gammaOfT t) = t := by
  apply (show Odd (3:ℕ) by decide).strictMono_pow.injective
  change (tOfGamma (gammaOfT t))^3 = t^3
  rw [tOfGamma_cube, gammaOfT]
  field_simp [k_pos.ne']
theorem gammaOfT_tOfGamma (g : ℝ) : gammaOfT (tOfGamma g) = g := by
  rw [gammaOfT, tOfGamma_cube]
  field_simp [k_pos.ne']

theorem alphaDen_pos (a : ℝ) : 0 < 1+c*a^2 := by positivity [c_pos]
theorem tOfAlpha_sq (a : ℝ) : (tOfAlpha a)^2 = b^2*a^2/(1+c*a^2) := by
  rw [tOfAlpha, div_pow, mul_pow, sq_sqrt (alphaDen_pos a).le]
theorem tOfAlpha_den (a : ℝ) : b^2-c*(tOfAlpha a)^2 = b^2/(1+c*a^2) := by
  rw [tOfAlpha_sq]
  field_simp [(alphaDen_pos a).ne']
  ring
theorem tOfAlpha_valid (a : ℝ) : 0 < b^2-c*(tOfAlpha a)^2 := by
  rw [tOfAlpha_den]
  positivity [b_pos, alphaDen_pos a]

theorem alphaOfT_tOfAlpha (a : ℝ) : alphaOfT (tOfAlpha a) = a := by
  rw [alphaOfT,tOfAlpha_den, sqrt_div (sq_nonneg b), sqrt_sq b_pos.le, tOfAlpha]
  have hh := sqrt_pos.mpr (alphaDen_pos a)
  field_simp [b_pos.ne',hh.ne']
  exact mul_div_cancel_right₀ a (sqrt_pos.mpr (by nlinarith [mul_nonneg c_pos.le (sq_nonneg a)] : 0 < 1+a^2*c)).ne'

theorem alphaOfT_sq {t : ℝ} (ht : 0 < b^2-c*t^2) :
    (alphaOfT t)^2 = t^2/(b^2-c*t^2) := by
  rw [alphaOfT,div_pow,sq_sqrt ht.le]

theorem alphaOfT_den {t : ℝ} (ht : 0 < b^2-c*t^2) :
    1+c*(alphaOfT t)^2 = b^2/(b^2-c*t^2) := by
  rw [alphaOfT_sq ht]
  field_simp [ht.ne']
  ring

theorem tOfAlpha_alphaOfT {t : ℝ} (ht : 0 < b^2-c*t^2) :
    tOfAlpha (alphaOfT t) = t := by
  rw [tOfAlpha,alphaOfT_den ht,sqrt_div (sq_nonneg b),sqrt_sq b_pos.le,alphaOfT]
  have hh := sqrt_pos.mpr ht
  field_simp [b_pos.ne',hh.ne']
  exact mul_div_cancel_right₀ t (sqrt_pos.mpr (by linarith [ht] : 0 < b^2-t^2*c)).ne'

theorem t_valid_iff (t : ℝ) : 0 < b^2-c*t^2 ↔ |t| < b/sqrt c := by
  have hc := sqrt_pos.mpr c_pos
  have hb := b_pos
  have hc2 : (sqrt c)^2 = c := sq_sqrt c_pos.le
  rw [lt_div_iff₀ hc]
  have hs : (|t| * sqrt c)^2 = c*t^2 := by rw [mul_pow,sq_abs,hc2]; ring
  constructor
  · intro h
    by_contra hn
    have hh := pow_le_pow_left₀ hb.le (le_of_not_gt hn) 2
    linarith
  · intro h
    have hh := pow_lt_pow_left₀ h (by positivity : 0 ≤ |t| * sqrt c) (by decide : (2:ℕ) ≠ 0)
    linarith

theorem gamma_valid_iff (g : ℝ) :
    0 < b^2-c*(tOfGamma g)^2 ↔ |g| < gstar := by
  rw [t_valid_iff, gstar]
  have h : |g| = k * |tOfGamma g| ^ 3 := by
    rw [← abs_pow, tOfGamma_cube, abs_div, abs_of_pos k_pos]
    field_simp [k_pos.ne']
  rw [h, mul_lt_mul_iff_right₀ k_pos]
  exact (show Odd (3:ℕ) by decide).strictMono_pow.lt_iff_lt.symm

@[expose] def directDomain : Set V := {p | 0 < p 1}
@[expose] noncomputable def centeredDomain : Set V := {p | 0 < p 1 ∧ |p 2| < gstar}

/-- The exact chart, written with σ=ω/√(1+t²) and μ=ξ+σt. -/
@[expose] noncomputable def toCentered (p : V) : V :=
  let t := tOfAlpha (p 2)
  let σ := p 1 / sqrt (1+t^2)
  WithLp.toLp 2 ![p 0 + σ*t, σ, gammaOfT t]

@[expose] noncomputable def toDirect (p : V) : V :=
  let t := tOfGamma (p 2)
  WithLp.toLp 2 ![p 0-p 1*t, p 1*sqrt (1+t^2), alphaOfT t]

theorem directDomain_open : IsOpen directDomain := by
  exact isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1)

theorem centeredDomain_open : IsOpen centeredDomain := by
  exact (isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1)).inter
    (isOpen_lt (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).abs continuous_const)

theorem toCentered_mem {p : V} (hp : p ∈ directDomain) : toCentered p ∈ centeredDomain := by
  change 0 < p 1 at hp
  change 0 < p 1 / sqrt (1+(tOfAlpha (p 2))^2) ∧ |gammaOfT (tOfAlpha (p 2))| < gstar
  refine ⟨by positivity, ?_⟩
  rw [← gamma_valid_iff, tOfGamma_gammaOfT]
  exact tOfAlpha_valid _
theorem toDirect_mem {p : V} (hp : p ∈ centeredDomain) : toDirect p ∈ directDomain := by
  change 0 < p 1 ∧ |p 2| < gstar at hp
  change 0 < p 1 * sqrt (1+(tOfGamma (p 2))^2)
  exact mul_pos hp.1 (sqrt_pos.mpr (by positivity))

theorem toDirect_toCentered (p : V) : toDirect (toCentered p) = p := by
  ext i
  fin_cases i <;> simp [toCentered,toDirect,tOfGamma_gammaOfT,alphaOfT_tOfAlpha]
  have h : 0 < sqrt (1+(tOfAlpha (p 2))^2) := by positivity
  field_simp [h.ne']

theorem toCentered_toDirect {p : V} (hp : p ∈ centeredDomain) :
    toCentered (toDirect p) = p := by
  have ht := (gamma_valid_iff (p 2)).mpr hp.2
  ext i
  fin_cases i <;> simp [toCentered,toDirect,tOfAlpha_alphaOfT ht,gammaOfT_tOfGamma]
  all_goals
    have h : 0 < sqrt (1+(tOfGamma (p 2))^2) := by positivity
    field_simp [h.ne']
    <;> ring

theorem continuous_tOfAlpha : Continuous tOfAlpha := by
  unfold tOfAlpha
  exact (continuous_const.mul continuous_id).div
    (continuous_const.add (continuous_const.mul (continuous_pow 2))).sqrt
    (fun a ↦ (sqrt_pos.mpr (alphaDen_pos a)).ne')

theorem continuous_tOfGamma : Continuous tOfGamma :=
  cubeRootHomeomorph.continuous.comp (continuous_id.div_const k)

theorem continuous_toCentered : Continuous toCentered := by
  unfold toCentered
  apply (EuclideanSpace.equiv (𝕜 := ℝ) (ι := Fin 3)).symm.continuous.comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp
  · apply (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).add
    apply Continuous.mul
    · exact (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).div
        (continuous_const.add ((continuous_tOfAlpha.comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)).pow 2)).sqrt
        (fun p ↦ by positivity)
    · exact continuous_tOfAlpha.comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)
  · exact (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).div
        (continuous_const.add ((continuous_tOfAlpha.comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)).pow 2)).sqrt
        (fun p ↦ by positivity)
  · unfold gammaOfT
    exact continuous_const.mul ((continuous_tOfAlpha.comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)).pow 3)

theorem continuousOn_toDirect : ContinuousOn toDirect centeredDomain := by
  unfold toDirect
  apply (EuclideanSpace.equiv (𝕜 := ℝ) (ι := Fin 3)).symm.continuous.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  fin_cases i <;> simp
  · exact ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).sub
      ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).mul
        (continuous_tOfGamma.comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)))).continuousOn
  · exact ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).mul
      (continuous_const.add ((continuous_tOfGamma.comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)).pow 2)).sqrt).continuousOn
  · unfold alphaOfT
    apply (continuous_tOfGamma.comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)).continuousOn.div
      (continuous_const.sub (continuous_const.mul
        ((continuous_tOfGamma.comp (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)).pow 2))).sqrt.continuousOn
    intro p hp
    exact (sqrt_pos.mpr ((gamma_valid_iff (p 2)).mpr hp.2)).ne'

/-- The actual signed-skewness chart is a homeomorphism, not a
diffeomorphism at the symmetry plane. -/
@[expose] noncomputable def chart : directDomain ≃ₜ centeredDomain where
  toFun p := ⟨toCentered p, toCentered_mem p.property⟩
  invFun p := ⟨toDirect p, toDirect_mem p.property⟩
  left_inv p := Subtype.ext (toDirect_toCentered p)
  right_inv p := Subtype.ext (toCentered_toDirect p.property)
  continuous_toFun := (continuous_toCentered.comp continuous_subtype_val).subtype_mk _
  continuous_invFun := (continuousOn_toDirect.comp_continuous continuous_subtype_val
    (fun p ↦ p.property)).subtype_mk _

theorem chart_apply_coe (p : directDomain) : (chart p : V) = toCentered p := rfl

theorem chart_symm_apply_coe (p : centeredDomain) : (chart.symm p : V) = toDirect p := rfl

/-- Direct density and actual centred likelihood. -/
@[expose] noncomputable def density (x : ℝ) (p : V) : ℝ :=
  let z := (x-p 0)/p 1
  2 / p 1 * φ z * Φ (p 2*z)
@[expose] noncomputable def directLogDensity (x : ℝ) (p : V) : ℝ := log (density x p)
@[expose] noncomputable def logDensity (x : ℝ) (p : V) : ℝ := directLogDensity x (toDirect p)

theorem density_pos (x : ℝ) {p : V} (hp : p ∈ directDomain) : 0 < density x p := by
  change 0 < p 1 at hp
  unfold density
  exact mul_pos (mul_pos (div_pos two_pos hp) (phi_pos _)) (cdf_pos _)

/-- Affine equivariance at arbitrary location and positive scale, in the
direct chart. This identity does not presume standardization of truth. -/
theorem density_affine (x a s : ℝ) (hs : 0 < s) (p : V) :
    density (a+s*x) (WithLp.toLp 2 ![a+s*p 0,s*p 1,p 2]) = density x p / s := by
  by_cases hp : p 1 = 0
  · simp [density,hp]
  have hz : (a+s*x-(a+s*p 0))/(s*p 1) = (x-p 0)/p 1 := by
    field_simp [hs.ne',hp]
    ring
  simp [density,hz]
  field_simp [hs.ne',hp]

end Asymptotics.Singular.SkewNormal
end
