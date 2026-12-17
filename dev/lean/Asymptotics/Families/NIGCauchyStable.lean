module

public import Asymptotics.Families.NIGCauchySum
public import Asymptotics.Families.NIGCauchySample
import Asymptotics.Families.LeftEMGEdgeWindow
import Mathlib.Analysis.Fourier.Inversion
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Probability.Independence.CharacteristicFunction
import Mathlib.Probability.Independence.InfinitePi
import Mathlib.Tactic

set_option linter.style.header false

/-! # The Cauchy law of the signed Poisson sum

Fourier inversion of the two-sided exponential gives the standard
Cauchy characteristic function. Exact stability of every positive
row mean then identifies the law of the signed Poisson limit and
discharges the Cauchy hypothesis in the arcsine calculation.

## Deviations

We work in standard Cauchy coordinates. The arcsine result is the
distribution of the limiting free-tilt ratio on its open support.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped FourierTransform
namespace Asymptotics.NIGCauchy

private noncomputable def kernel (x : ℝ) := Complex.exp (↑(-2 * π * |x| : ℝ))

private theorem fourier_kernel (t : ℝ) : 𝓕 kernel t = (cauchyPDFReal 0 1 t : ℂ) := by
  let a : ℂ := 2 * π - 2 * π * t * Complex.I
  let b : ℂ := -2 * π - 2 * π * t * Complex.I
  have ha : 0 < a.re := by simpa [a] using (show 0 < 2 * π by positivity)
  have hb : b.re < 0 := by simp [b]; linarith [pi_pos]
  let f (x : ℝ) := Complex.exp (↑(-2 * π * x * t : ℝ) * Complex.I) • kernel x
  have h₁ : EqOn f (fun x : ℝ ↦ Complex.exp (a * x)) (Iic 0) := by
    intro x hx
    unfold f kernel a
    rw [abs_of_nonpos hx, smul_eq_mul, ← Complex.exp_add]
    congr 1
    push_cast
    ring
  have h₂ : EqOn f (fun x : ℝ ↦ Complex.exp (b * x)) (Ioi 0) := by
    intro x hx
    unfold f kernel b
    rw [abs_of_pos hx, smul_eq_mul, ← Complex.exp_add]
    congr 1
    push_cast
    ring
  rw [fourier_real_eq_integral_exp_smul, ← intervalIntegral.integral_Iic_add_Ioi
    ((integrableOn_exp_mul_complex_Iic ha 0).congr_fun h₁.symm measurableSet_Iic)
    ((integrableOn_exp_mul_complex_Ioi hb 0).congr_fun h₂.symm measurableSet_Ioi),
    setIntegral_congr_fun measurableSet_Iic h₁, setIntegral_congr_fun measurableSet_Ioi h₂,
    integral_exp_mul_complex_Iic ha, integral_exp_mul_complex_Ioi hb]
  simp only [Complex.ofReal_zero, mul_zero, Complex.exp_zero, cauchyPDFReal_def,
    NNReal.coe_one, sub_zero, one_pow, mul_one, Complex.ofReal_mul,
    Complex.ofReal_inv, Complex.ofReal_add, Complex.ofReal_pow, Complex.ofReal_one]
  have ha' : a ≠ 0 := by intro h; rw [h, Complex.zero_re] at ha; exact ha.false
  have hb' : b ≠ 0 := by intro h; rw [h, Complex.zero_re] at hb; exact hb.false
  have hp : (π : ℂ) ≠ 0 := Complex.ofReal_ne_zero.mpr pi_ne_zero
  have ht : (t : ℂ) ^ 2 + 1 ≠ 0 := by
    exact_mod_cast (by positivity : t ^ 2 + 1 ≠ 0)
  field_simp
  unfold a b
  ring_nf
  simp only [Complex.I_sq]
  ring

/-- Characteristic function of the standard Cauchy distribution. -/
theorem cauchy_charFun (t : ℝ) : charFun (cauchyMeasure 0 1) t = Complex.exp (-↑|t|) := by
  have hf : Integrable kernel := by
    apply Integrable.of_integral_ne_zero
    have h := fourier_kernel 0
    simp only [fourier_real_eq_integral_exp_smul, mul_zero, Complex.ofReal_zero, zero_mul,
      Complex.exp_zero, one_smul] at h
    exact h.trans_ne (Complex.ofReal_ne_zero.mpr (cauchyPDF_pos _ one_ne_zero _).ne')
  have hi : Integrable (𝓕 kernel) := by
    rw [funext fourier_kernel]
    exact (integrable_cauchyPDFReal 0).ofReal
  have hc : Continuous kernel := by unfold kernel; fun_prop
  have h := hf.fourierInv_fourier_eq hi (hc.continuousAt (x := t / (2*π)))
  have hk : kernel (t / (2*π)) = Complex.exp (-↑|t|) := by
    unfold kernel
    rw [abs_div, abs_of_pos (by positivity : 0 < 2 * π),
      show -2 * π * (|t| / (2*π)) = -|t| by field_simp, Complex.ofReal_neg]
  rw [← hk, ← h, fourierInv_eq', charFun_apply_real,
    cauchyMeasure_of_scale_ne_zero _ one_ne_zero,
    integral_withDensity_eq_integral_toReal_smul (measurable_cauchyPDF _ _)
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  refine integral_congr_ae (ae_of_all _ fun x ↦ ?_)
  simp only [fourier_kernel, cauchyPDF_def,
    ENNReal.toReal_ofReal (cauchyPDF_pos _ one_ne_zero x).le, Complex.real_smul, smul_eq_mul,
    RCLike.inner_apply, conj_trivial]
  rw [mul_comm]
  congr 2
  push_cast
  field_simp

/-- Exact Cauchy stability for the average of any positive sample size. -/
theorem cauchy_mean_law {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P (cauchyMeasure 0 1)) {n : ℕ} (hn : 0 < n) :
    P.map (fun ω ↦ (∑ i : Fin n, s.obs i.val ω) / n) = cauchyMeasure 0 1 := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hsum : AEMeasurable (fun ω ↦ ∑ i : Fin n, s.obs i.val ω) P :=
    Finset.aemeasurable_fun_sum _ fun i _ ↦ (s.law i.val).aemeasurable
  have hInd := s.independent.precomp (g := fun i : Fin n ↦ i.val) Fin.val_injective
  apply Measure.ext_of_charFun
  funext t
  simp only [div_eq_inv_mul]
  rw [charFun_map_mul_comp hsum, hInd.charFun_map_fun_sum_eq_prod
    (fun i : Fin n ↦ (s.law i.val).aemeasurable)]
  simp only [fun i ↦ (s.law i).map_eq, Finset.prod_const, Finset.card_univ, Fintype.card_fin,
    Pi.pow_apply, cauchy_charFun, ← Complex.exp_nat_mul]
  congr 1
  rw [abs_mul, abs_inv, abs_of_pos hn']
  push_cast
  field_simp [show (n : ℂ) ≠ 0 by exact_mod_cast hn.ne']

theorem row_mean_law {n : ℕ} (hn : 0 < n) :
    BhattRace.law.map (fun p ↦ (∑ i, obs n p i) / n) = cauchyMeasure 0 1 := by
  let P := Measure.infinitePi fun _ : ℕ ↦ cauchyMeasure 0 1
  let s : IIDSample P (cauchyMeasure 0 1) := {
    obs := fun i ω ↦ ω i
    independent := iIndepFun_infinitePi (X := fun _ x ↦ x) (fun _ ↦ measurable_id)
    law := fun i ↦ (measurePreserving_eval_infinitePi (fun _ ↦ cauchyMeasure 0 1) i).hasLaw }
  have h := iid_law s hn (f := fun y ↦ (∑ i, y i) / n) (by fun_prop) (by
    intro σ y
    rw [show ∑ i, (y ∘ σ) i = ∑ i, y i from Equiv.sum_comp σ y])
  exact h.symm.trans (cauchy_mean_law s hn)

/-- The signed Poisson sum has the standard Cauchy law. -/
theorem signedSum_law : HasLaw signedSum (cauchyMeasure 0 1) BhattRace.law := by
  refine ⟨signedSum_measurable.aemeasurable, Measure.ext_of_charFun ?_⟩
  have ht := mean_limit.tendstoInDistribution (fun n ↦
    ((Finset.measurable_fun_sum _ fun i _ ↦
      (measurable_pi_apply i).comp (obs_measurable n)).div_const _).aemeasurable)
  funext t
  apply tendsto_nhds_unique (ht.tendsto_charFun t)
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  rw [row_mean_law hn]

/-- The free-tilt ratio has the arcsine distribution. -/
theorem signedSum_arcsine {z : ℝ} (hz : z ∈ Ioo (-1 : ℝ) 1) :
    BhattRace.law {p | (winner false (p.2, signedSum p)).2 /
      (winner false (p.2, signedSum p)).1 ≤ z} =
      ENNReal.ofReal (1/2 + arcsin z / π) := by
  apply arcsine (X := Prod.snd) _ signedSum_law hz
  exact (Measure.quasiMeasurePreserving_snd (μ := BhattRace.signs)).ae
    (LeftEMGEdgeUnique.good_ae LeftEMGEdgeWindow.gap_upper_ae)

end Asymptotics.NIGCauchy
