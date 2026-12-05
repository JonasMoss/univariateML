module

public import Asymptotics.Families.GedUniformSoftEdge
public import Asymptotics.Threshold.Uniform
import all Asymptotics.Threshold.Uniform
import all UnivariateML.Family.TwoPiece2GED
import all UnivariateML.Family.MC3GED

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GedUniformHeldMoments


/-- The first-order normalizer gain cancels when SD is held. -/
noncomputable def gain (t : ℝ) := (log (Gamma (1+3*t))-3*log (Gamma (1+t)))/2

theorem gain_zero : gain 0=0 := by simp [gain]

theorem gain_derivative : HasDerivAt gain 0 0 := by
  have h (k : ℝ) : HasDerivAt (fun t : ℝ ↦ log (Gamma (1+k*t))) (-eulerMascheroniConstant*k) 0 := by
    have hG : HasDerivAt (fun t : ℝ ↦ log (Gamma t)) (-eulerMascheroniConstant) (1+k*(0:ℝ)) := by
      simpa using hasDerivAt_Gamma_one.log (by simp)
    have hh := hG.comp 0 (((hasDerivAt_id (0:ℝ)).const_mul k).const_add 1)
    simpa [Function.comp_def] using hh
  convert ((h 3).sub ((h 1).const_mul 3)).div_const 2 using 1
  · funext t
    simp [gain,Pi.sub_apply]
  · ring

theorem gain_local_limit (τ : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*gain (τ/n)) atTop (𝓝 0) := by
  by_cases hτ : τ=0
  · simp [hτ,gain_zero]
  let a (n : ℕ) := τ/(n:ℝ)
  have ha : Tendsto a atTop (𝓝 0) := by
    simpa [a,div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul τ
  have hne : ∀ᶠ n in atTop, a n≠0 := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact div_ne_zero hτ (Nat.cast_ne_zero.mpr hn.ne')
  have hat : Tendsto a atTop (𝓝[≠] (0:ℝ)) :=
    tendsto_nhdsWithin_iff.mpr ⟨ha,hne.mono (fun n hn ↦ by simpa using hn)⟩
  have h := (gain_derivative.tendsto_slope_zero.comp hat).const_mul τ
  apply (show Tendsto (fun n : ℕ ↦ τ*((a n)⁻¹*(gain (0+a n)-gain 0))) atTop
      (𝓝 0) by simpa [smul_eq_mul] using h).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [zero_add,gain_zero,sub_zero]
  dsimp [a]
  field_simp [hτ,Nat.cast_ne_zero.mpr hn.ne']

/-- A uniform observation is strictly inside the true interval almost
surely. The finite-shape witness from the existence library therefore
strictly improves on the pure uniform trace at the held mean and SD. -/
theorem finite_witness_ae {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ)
    (sample : IIDSample P (Threshold.uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ)))
    {n : ℕ} (hn : 0<n) :
    ∀ᵐ w ∂P, ∃ v∈Ici (1:ℝ),
      -(n:ℝ)*log (2*(sqrt 3*σ)) <
        UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (μ,σ) := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  have hs : ∀ᵐ w ∂P, ∀ i : ℕ, sample.obs i w∈Ioo (μ-ρ) (μ+ρ) := by
    apply ae_all_iff.mpr
    intro i
    have hz : Threshold.uniformLaw (μ-ρ) (μ+ρ) (Ioo (μ-ρ) (μ+ρ))ᶜ=0 := by
      rw [Threshold.uniformLaw,Measure.smul_apply,Measure.restrict_apply measurableSet_Ioo.compl,
        compl_inter_self,measure_empty,smul_zero]
    rw [ae_iff]
    rw [← (sample.law i).map_eq,Measure.map_apply_of_aemeasurable (sample.law i).aemeasurable measurableSet_Ioo.compl] at hz
    exact hz
  filter_upwards [hs] with w hw
  apply UnivariateML.MC3GED.inside_strict hn _ hσ
  intro i
  exact abs_lt.mpr ⟨by linarith [(hw i).1],by linarith [(hw i).2]⟩


noncomputable def widthLog (t : ℝ) := (log (Gamma (1+t))-log (Gamma (1+3*t)))/2

theorem held_contrast {n : ℕ} {v σ : ℝ} (hv : 0<v) (hσ : 0<σ) (x : Fin n → ℝ) (μ : ℝ) :
    UnivariateML.Ged.logLik v x (μ,σ)+(n:ℝ)*log (2*(sqrt 3*σ)) =
      (n:ℝ)*gain v⁻¹ -
        exp (-(v*widthLog v⁻¹))*∑ i,(|x i-μ|/(sqrt 3*σ))^v := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  have h := UnivariateML.TwoPiece2GED.heldSd_logLik_eq hv hσ x μ
  change UnivariateML.Ged.logLik v x (μ,σ)=
    -(n:ℝ)*log (2*(ρ*exp (widthLog v⁻¹))*Gamma (1+v⁻¹)) -
      ∑ i,exp (-(v*widthLog v⁻¹))*(|x i-μ|/ρ)^v at h
  rw [h,← Finset.mul_sum,log_mul (by positivity) (Gamma_pos_of_pos (by positivity)).ne',
    log_mul (by norm_num) (mul_pos hρ (exp_pos _)).ne',log_mul hρ.ne' (exp_pos _).ne',
    log_exp,log_mul (by norm_num) hρ.ne']
  unfold gain widthLog
  ring

theorem widthLog_derivative : HasDerivAt widthLog eulerMascheroniConstant 0 := by
  exact UnivariateML.TwoPiece2GED.logGammaWidth_deriv

theorem widthLog_local_limit {τ : ℝ} (hτ : 0<τ) :
    Tendsto (fun n : ℕ ↦ exp (-((n:ℝ)/τ*widthLog (τ/n)))) atTop
      (𝓝 (exp (-eulerMascheroniConstant))) := by
  let a (n : ℕ) := τ/(n:ℝ)
  have ha : Tendsto a atTop (𝓝 0) := by
    simpa [a,div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp
      (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul τ
  have hne : ∀ᶠ n in atTop, a n≠0 := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact div_ne_zero hτ.ne' (Nat.cast_ne_zero.mpr hn.ne')
  have hat : Tendsto a atTop (𝓝[≠] (0:ℝ)) :=
    tendsto_nhdsWithin_iff.mpr ⟨ha,hne.mono (fun n hn ↦ by simpa using hn)⟩
  have h := continuous_exp.continuousAt.tendsto.comp (widthLog_derivative.tendsto_slope_zero.comp hat).neg
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  simp only [Function.comp_apply,zero_add,smul_eq_mul]
  rw [show widthLog 0=0 by simp [widthLog],sub_zero]
  congr 2
  dsimp [a]
  field_simp [hτ.ne',Nat.cast_ne_zero.mpr hn.ne']

end Asymptotics.GedUniformHeldMoments
