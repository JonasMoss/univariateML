module

public import Asymptotics.LocScale.Moments
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # Maximum Gumbel location-scale asymptotics -/

public section

open Set Filter Topology MeasureTheory Real RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.Gumbel

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

@[expose] noncomputable def loss (z : ℝ) : ℝ := z + exp (-z)
local notation "d" => LocScale.baseDensity loss

theorem contDiff_loss : ContDiff ℝ 2 loss := by unfold loss; fun_prop

private theorem hasDerivAt_loss (z : ℝ) : HasDerivAt loss (1 - exp (-z)) z := by
  convert (hasDerivAt_id z).add (hasDerivAt_id z).neg.exp using 1
  · rfl
  · simp [sub_eq_add_neg]

private theorem deriv_loss (z : ℝ) : deriv loss z = 1 - exp (-z) :=
  (hasDerivAt_loss z).deriv

private theorem second_deriv (z : ℝ) : deriv (deriv loss) z = exp (-z) := by
  rw [show deriv loss = _ from funext deriv_loss]
  simpa using (((hasDerivAt_id z).neg.exp).const_sub 1).deriv

theorem convex_loss : ConvexOn ℝ univ loss := by
  apply convexOn_of_deriv2_nonneg' convex_univ
    (contDiff_loss.differentiable (by norm_num)).differentiableOn
    contDiff_loss.differentiable_deriv_two.differentiableOn
  intro z _
  change 0 ≤ deriv (deriv loss) z
  rw [second_deriv]
  exact (exp_pos _).le

private theorem integrable_abs_pow_exp_neg_abs (k : ℕ) :
    Integrable (fun z : ℝ ↦ |z| ^ k * exp (-|z|)) := by
  have hp : IntegrableOn (fun z : ℝ ↦ z ^ k * exp (-z)) (Ioi 0) := by
    simpa only [rpow_natCast, rpow_one] using
      (integrableOn_rpow_mul_exp_neg_rpow (p := 1) (s := (k : ℝ))
        (by linarith [Nat.cast_nonneg (α := ℝ) k]) one_pos)
  let F (z : ℝ) := |z| ^ k * exp (-|z|)
  have hplus : IntegrableOn F (Ioi 0) :=
    hp.congr_fun (fun z hz ↦ by simp [F, abs_of_pos (show 0 < z from hz)]) measurableSet_Ioi
  have hminus : IntegrableOn F (Iic 0) := by
    have h : IntegrableOn (fun z : ℝ ↦ F (-z)) (Iic 0) :=
      IntegrableOn.comp_neg_Iic (by
        simp only [neg_zero]
        exact Iff.mpr integrableOn_Ici_iff_integrableOn_Ioi hplus)
    exact h.congr_fun (fun z _ ↦ by simp [F]) measurableSet_Iic
  rw [← integrableOn_univ, ← Iic_union_Ioi (a := (0 : ℝ))]
  exact hminus.union hplus

/-- Polynomial moments remain finite after any nonnegative exponential tilt
towards the doubly exponential tail. -/
theorem integrable_weight (k : ℕ) {r : ℝ} (hr : 0 ≤ r) :
    Integrable (fun z ↦ |z| ^ k * d z * exp (-(r * z))) := by
  let l := r + 2
  let C := l * (|log l| + 1)
  have hl : 0 < l := by dsimp [l]; linarith
  have hC : 0 ≤ C := by unfold C; positivity
  have hcont : Continuous (fun z ↦ |z| ^ k * d z * exp (-(r * z))) := by
    have hd : Continuous d := continuous_exp.comp contDiff_loss.continuous.neg
    fun_prop
  refine ((integrable_abs_pow_exp_neg_abs k).const_mul (exp C)).mono'
    hcont.aestronglyMeasurable (ae_of_all _ fun z ↦ ?_)
  have hd (z : ℝ) : 0 < d z := exp_pos _
  rw [norm_of_nonneg (mul_nonneg (mul_nonneg (pow_nonneg (abs_nonneg _) _) (hd z).le)
    (exp_pos _).le)]
  have hbound : d z * exp (-(r * z)) ≤ exp (C - |z|) := by
    unfold LocScale.baseDensity loss
    rw [← exp_add]
    apply exp_le_exp.mpr
    rcases le_or_gt 0 z with hz | hz
    · rw [abs_of_nonneg hz]
      have := mul_nonneg hr hz
      linarith [exp_pos (-z)]
    · rw [abs_of_neg hz]
      have h := mul_le_mul_of_nonneg_left (add_one_le_exp (-z - log l)) hl.le
      have h' : l * exp (-z - log l) = exp (-z) := by
        rw [exp_sub, exp_log hl]
        field_simp
      rw [h'] at h
      have hlog := mul_le_mul_of_nonneg_left (le_abs_self (log l)) hl.le
      dsimp [C, l] at *
      nlinarith
  calc
    _ = |z| ^ k * (d z * exp (-(r * z))) := by ring
    _ ≤ |z| ^ k * exp (C - |z|) := mul_le_mul_of_nonneg_left hbound
      (pow_nonneg (abs_nonneg _) _)
    _ = _ := by rw [sub_eq_add_neg, exp_add]; ring

private theorem integrable_density : Integrable d := by
  simpa using integrable_weight 0 (r := 0) le_rfl

private theorem integral_density : (∫ z, d z) = 1 := by
  let F (z : ℝ) := exp (-exp (-z))
  have hF (z : ℝ) : HasDerivAt F (d z) z := by
    have h := ((hasDerivAt_id z).neg.exp.neg.exp)
    convert h using 1
    · rfl
    unfold LocScale.baseDensity loss
    rw [show -(z + exp (-z)) = -z + -exp (-z) by ring, exp_add]
    change exp (-z) * exp (-exp (-z)) = exp (-exp (-z)) * (-(exp (-z) * -1))
    ring
  have hleft : Tendsto F atBot (𝓝 0) :=
    tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp
      (tendsto_exp_atTop.comp tendsto_neg_atBot_atTop))
  have hright : Tendsto F atTop (𝓝 1) := by
    have h : Tendsto (fun z ↦ -exp (-z)) atTop (𝓝 0) := by
      simpa using (tendsto_exp_atBot.comp tendsto_neg_atTop_atBot).neg
    change Tendsto (exp ∘ fun z ↦ -exp (-z)) atTop (𝓝 1)
    simpa only [exp_zero] using (continuous_exp.tendsto 0).comp h
  simpa using integral_of_hasDerivAt_of_tendsto hF integrable_density hleft hright

theorem isProbabilityMeasure_law {p : V} (hp : p ∈ LocScale.domain) :
    IsProbabilityMeasure (LocScale.law loss p) :=
  LocScale.isProbabilityMeasure_law hp contDiff_loss.continuous integrable_density integral_density

private theorem integrable_score_weight :
    Integrable (fun z ↦ d z * ((1 + z ^ 2) * (1 + deriv loss z ^ 2 + |deriv (deriv loss) z|))) := by
  have h0 : Integrable (fun z ↦ d z * (1 + z ^ 2)) := by
    have h₂ : Integrable (fun z ↦ z ^ 2 * d z) := by
      simpa [sq_abs] using integrable_weight 2 (r := 0) le_rfl
    convert integrable_density.add h₂ using 1
    funext z
    dsimp only [Pi.add_apply]
    ring
  have h2 : Integrable (fun z ↦ d z * ((1 + z ^ 2) * exp (-(2 * z)))) := by
    have h₀ := integrable_weight 0 (r := 2) (by norm_num)
    have h₂ := integrable_weight 2 (r := 2) (by norm_num)
    convert h₀.add h₂ using 1
    funext z
    simp only [Pi.add_apply, pow_zero, one_mul, sq_abs]
    ring
  have hd : Continuous d := continuous_exp.comp contDiff_loss.continuous.neg
  simp_rw [deriv_loss, second_deriv, abs_of_pos (exp_pos _)]
  refine ((h0.add h2).const_mul 3).mono' (by fun_prop) (ae_of_all _ fun z ↦ ?_)
  have hz := exp_pos (-z)
  rw [norm_of_nonneg (by unfold LocScale.baseDensity; positivity)]
  change _ ≤ 3 * (d z * (1 + z ^ 2) + d z * ((1 + z ^ 2) * exp (-(2 * z))))
  calc
    _ ≤ d z * ((1 + z ^ 2) * (3 * (1 + exp (-(2 * z))))) := by
      apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
      apply mul_le_mul_of_nonneg_left _ (by positivity)
      rw [show -(2 * z) = (2 : ℕ) * (-z) by push_cast; ring, exp_nat_mul]
      nlinarith [sq_nonneg (exp (-z))]
    _ = _ := by ring

private noncomputable def envelope (p v : V) (x : ℝ) : ℝ :=
  exp |v 0 * p 0 - v 1| * (1 + exp (-(2 * ((x - p 0) / p 1))))

private noncomputable def radius (p v : V) : ℝ := (1 + 2 * |v 0 * p 1|)⁻¹

private theorem segment_bound {p : V} (hp : p ∈ LocScale.domain)
    (v : V) (x t : ℝ) (ht : |t| ≤ radius p v)
    (z : ℝ) (hz : z ∈ uIoo ((LocScale.toSource p) 0 * x - (LocScale.toSource p) 1)
      ((LocScale.toSource p) 0 * x - (LocScale.toSource p) 1 + t * (v 0 * x - v 1))) :
    |deriv (deriv loss) z| ≤ envelope p v x := by
  let y := (x - p 0) / p 1
  let a := v 0 * p 1
  let b := v 0 * p 0 - v 1
  have hs : 0 < p 1 := hp
  have h₁ : (LocScale.toSource p) 0 * x - (LocScale.toSource p) 1 = y := by
    simp [LocScale.toSource, y, div_eq_mul_inv, sub_mul, mul_comm]
  have h₂ : v 0 * x - v 1 = a * y + b := by
    unfold a y b
    field_simp [hs.ne']
    ring
  rw [h₁, h₂] at hz
  have hden : 0 < 1 + 2 * |a| := by positivity
  have hh := (le_div_iff₀ hden).mp (show |t| ≤ 1 / (1 + 2 * |a|) by
    simpa only [one_div, radius, a] using ht)
  have ht₀ : |t| ≤ 1 := by nlinarith [mul_nonneg (abs_nonneg t) (abs_nonneg a)]
  have ht₁ : |t * a| ≤ 1 / 2 := by
    rw [abs_mul]
    linarith [abs_nonneg t]
  have htb : -|b| ≤ t * b := by
    have h := mul_le_mul_of_nonneg_right ht₀ (abs_nonneg b)
    rw [← abs_mul, one_mul] at h
    linarith [(abs_le.mp h).1]
  have hlow : -|b| + min 0 (2 * y) ≤ z := by
    apply le_trans _ (le_of_lt hz.1)
    apply le_min
    · have h := min_le_left (0 : ℝ) (2 * y)
      have h' := min_le_right (0 : ℝ) (2 * y)
      linarith [abs_nonneg b]
    · rcases le_or_gt 0 y with hy | hy
      · rw [min_eq_left (by linarith)]
        have h := mul_nonneg (show 0 ≤ 1 + t * a by linarith [(abs_le.mp ht₁).1]) hy
        linarith
      · rw [min_eq_right (by linarith)]
        have h := mul_nonneg (show 0 ≤ 2 - (1 + t * a) by
          linarith [(abs_le.mp ht₁).2]) (neg_nonneg.mpr hy.le)
        nlinarith
  rw [second_deriv, abs_of_pos (exp_pos _)]
  change exp (-z) ≤ exp |b| * (1 + exp (-(2 * y)))
  have h := exp_le_exp.mpr (show -z ≤ |b| - min 0 (2 * y) by linarith)
  rw [sub_eq_add_neg, exp_add] at h
  refine h.trans (mul_le_mul_of_nonneg_left ?_ (exp_pos _).le)
  rcases le_or_gt 0 (2 * y) with hy | hy
  · rw [min_eq_left hy, neg_zero, exp_zero]
    linarith [exp_pos (-(2 * y))]
  · rw [min_eq_right hy.le]
    linarith

private theorem envelope_memLp {p : V} (hp : p ∈ LocScale.domain) (v : V) :
    MemLp (fun x ↦ envelope p v x * (v 0 * x - v 1) ^ 2) 2 (LocScale.law loss p) := by
  let a := v 0 * p 1
  let b := v 0 * p 0 - v 1
  let F (z : ℝ) := exp |b| * (1 + exp (-(2 * z))) * (a * z + b) ^ 2
  have hF : Continuous F := by unfold F; fun_prop
  have hc : Continuous (fun x ↦ F ((x - p 0) / p 1)) := hF.comp (by fun_prop)
  have he (x : ℝ) : F ((x - p 0) / p 1) = envelope p v x * (v 0 * x - v 1) ^ 2 := by
    have hs : 0 < p 1 := hp
    have h : a * ((x - p 0) / p 1) + b = v 0 * x - v 1 := by
      unfold a b
      field_simp [hs.ne']
      ring
    unfold F envelope
    rw [h]
  simp_rw [← he]
  apply (memLp_two_iff_integrable_sq hc.aestronglyMeasurable).mpr
  apply LocScale.integrable_standardized_of_weighted hp contDiff_loss.continuous
    (F := fun z ↦ F z ^ 2)
  let C := 16 * (exp |b| * (a ^ 2 + b ^ 2)) ^ 2
  have hw (k : ℕ) (r : ℝ) (hr : 0 ≤ r) :
      Integrable (fun z ↦ |z| ^ k * d z * exp (-(r * z))) := integrable_weight k hr
  have hi := (((hw 0 0 le_rfl).add (hw 4 0 le_rfl)).add
    ((hw 0 4 (by norm_num)).add (hw 4 4 (by norm_num)))).const_mul C
  have hd : Continuous d := continuous_exp.comp contDiff_loss.continuous.neg
  refine hi.mono' (hd.mul (hF.pow 2)).aestronglyMeasurable (ae_of_all _ fun z ↦ ?_)
  have hd₀ : 0 ≤ d z := (exp_pos _).le
  have h₀ : (a * z + b) ^ 2 ≤ 2 * (a ^ 2 + b ^ 2) * (1 + z ^ 2) := by
    nlinarith [sq_nonneg (a * z - b), sq_nonneg a, mul_nonneg (sq_nonneg b) (sq_nonneg z)]
  have h₁ : (1 + z ^ 2) ^ 2 ≤ 2 * (1 + |z| ^ 4) := by
    rw [show |z| ^ 4 = (|z| ^ 2) ^ 2 by ring, sq_abs]
    nlinarith [sq_nonneg (z ^ 2 - 1)]
  have h₂ : (1 + exp (-(2 * z))) ^ 2 ≤ 2 * (1 + exp (-(4 * z))) := by
    rw [show -(4 * z) = (2 : ℕ) * (-(2 * z)) by push_cast; ring, exp_nat_mul]
    nlinarith [sq_nonneg (exp (-(2 * z)) - 1)]
  have h₃ : (a * z + b) ^ 4 ≤ 8 * (a ^ 2 + b ^ 2) ^ 2 * (1 + |z| ^ 4) :=
    calc
      _ ≤ (2 * (a ^ 2 + b ^ 2) * (1 + z ^ 2)) ^ 2 := by
        rw [show (a * z + b) ^ 4 = ((a * z + b) ^ 2) ^ 2 by ring]
        exact pow_le_pow_left₀ (sq_nonneg _) h₀ 2
      _ = 4 * (a ^ 2 + b ^ 2) ^ 2 * (1 + z ^ 2) ^ 2 := by ring
      _ ≤ _ := by
        have h := mul_le_mul_of_nonneg_left h₁
          (show 0 ≤ 4 * (a ^ 2 + b ^ 2) ^ 2 by positivity)
        nlinarith [h]
  rw [norm_of_nonneg (mul_nonneg hd₀ (sq_nonneg _))]
  change d z * F z ^ 2 ≤ C * ((|z| ^ (0 : ℕ) * d z * exp (-((0 : ℝ) * z)) +
    |z| ^ 4 * d z * exp (-((0 : ℝ) * z))) +
    (|z| ^ (0 : ℕ) * d z * exp (-(4 * z)) + |z| ^ 4 * d z * exp (-(4 * z))))
  simp only [pow_zero, one_mul, zero_mul, neg_zero, exp_zero, mul_one]
  calc
    _ = (d z * (exp |b|) ^ 2) * ((1 + exp (-(2 * z))) ^ 2 * (a * z + b) ^ 4) := by
      unfold F
      ring
    _ ≤ (d z * (exp |b|) ^ 2) * ((2 * (1 + exp (-(4 * z)))) *
        (8 * (a ^ 2 + b ^ 2) ^ 2 * (1 + |z| ^ 4))) :=
      mul_le_mul_of_nonneg_left (mul_le_mul h₂ h₃ (by positivity) (by positivity))
        (mul_nonneg hd₀ (sq_nonneg _))
    _ = _ := by unfold C; ring

/-- The same local curvature and score bounds apply before choosing
which of location and scale to estimate. -/
theorem sourceRegular {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ LocScale.domain) (sample : IIDSample P (LocScale.law loss p)) :
    RegularConcaveLikelihood sample (LocScale.sourcePoint (LocScale.toSource p)
      (LocScale.toSource_mapsTo hp)) (LocScale.sourceLogDensity loss)
      (LocScale.sourceScore loss (LocScale.toSource p)) (LocScale.sourceInformation loss p) := by
  let := isProbabilityMeasure_law hp
  have h := LocScale.scoreMoments_and_curvature contDiff_loss hp integrable_score_weight
    (fun z ↦ by rw [second_deriv]; exact (exp_pos _).le)
    (by rw [second_deriv]; exact exp_pos _)
  exact LocScale.regular_of_local_second_deriv hp contDiff_loss convex_loss sample h.1
    (δ := radius p) (fun v ↦ by unfold radius; positivity) (envelope_memLp hp)
    (segment_bound hp) h.2

/-- The maximum Gumbel MLE in the dossier's `(mu, sigma)` coordinates. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ LocScale.domain) (sample : IIDSample P (LocScale.law loss p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (LocScale.logDensity loss) LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (LocScale.information loss p) :=
  LocScale.mle_limit_of_regular hp sample (sourceRegular hp sample) m hmax

end Asymptotics.Gumbel

end
