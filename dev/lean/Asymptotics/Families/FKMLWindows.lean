module

public import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
public import Mathlib.Probability.Independence.Basic
public import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-!
# FKML extreme spacings and the moving contact window

The uniform joint survival event is expressed without partial minimum operations.
The physical gap transfer uses the quantile formula in dev/research/fkml/transitions.md.

## Deviations
The two convergence steps are separate. The final transfers assume convergence of scaled
probability spacings on a coupled realization. The opposite-tail first-order
expansion is proved. Coupling and MLE convergence remain outside this formalization.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology Set

namespace Asymptotics.FKMLWindows

/-- Joint survival of the two scaled gaps for independent uniforms.
The interval hypothesis spells out the one-observation uniform law. -/
theorem joint_survival {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {U : ℕ → Ω → ℝ} (hi : iIndepFun U P)
    (hu : ∀ i (a b : ℝ), 0 ≤ a → a ≤ b → b ≤ 1 →
      P (U i ⁻¹' Ioo a b) = ENNReal.ofReal (b - a))
    {x y : ℝ} (hx : 0 ≤ x) (hy : 0 ≤ y) :
    Tendsto (fun n : ℕ ↦ P.real {ω | ∀ i < n, U i ω ∈ Ioo (x / n) (1 - y / n)})
      atTop (𝓝 (Real.exp (-x) * Real.exp (-y))) := by
  rw [← Real.exp_add]
  refine (Real.tendsto_one_add_div_pow_exp (-x + -y)).congr' ?_
  filter_upwards [(tendsto_natCast_atTop_atTop (R := ℝ)).eventually
    (eventually_gt_atTop (x + y))] with n hn
  change x + y < (n : ℝ) at hn
  have hn0 : 0 < (n : ℝ) := by linarith
  have hab : x / n ≤ 1 - y / n := by
    rw [le_sub_iff_add_le, ← add_div, div_le_iff₀ hn0]
    linarith
  let s := Ioo (x / n) (1 - y / n)
  have he : {ω | ∀ i < n, U i ω ∈ s} = ⋂ i ∈ Finset.range n, U i ⁻¹' s := by
    ext
    simp
  have hprob (i : ℕ) : P (U i ⁻¹' s) = ENNReal.ofReal (1 - y / n - x / n) :=
    hu i _ _ (div_nonneg hx hn0.le) hab (sub_le_self _ (div_nonneg hy hn0.le))
  rw [measureReal_def, he, hi.meas_biInter (fun i _ ↦ ⟨s, measurableSet_Ioo, rfl⟩)]
  simp only [hprob, Finset.prod_const, Finset.card_range, ENNReal.toReal_pow,
    ENNReal.toReal_ofReal (sub_nonneg.mpr hab)]
  rw [add_div, neg_div, neg_div]
  ring

/-- At a fixed subcontact shape the extra spacing term vanishes. -/
theorem subcontact {t : ℝ} (ht : t < 1) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) ^ (t - 1)) atTop (𝓝 0) := by
  exact (tendsto_rpow_neg_atTop (by linarith : 0 < 1 - t)).comp
    (tendsto_natCast_atTop_atTop (R := ℝ)) |>.congr (by simp)

/-- Pointwise transfer of the two-term gap formula in scale units. -/
theorem contact_gap {t p correction : ℕ → ℝ} {e c : ℝ}
    (he : 0 < e) (hp : Tendsto (fun n : ℕ ↦ (n : ℝ) * p n) atTop (𝓝 e))
    (hc : Tendsto (fun n : ℕ ↦ (n : ℝ) * correction n) atTop (𝓝 e))
    (ht : Tendsto t atTop (𝓝 1))
    (hw : Tendsto (fun n : ℕ ↦ (1 - t n) * Real.log n) atTop (𝓝 c)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * (p n ^ t n / t n + correction n))
      atTop (𝓝 ((1 + Real.exp c) * e)) := by
  have h := ((hw.rexp.mul (hp.rpow ht (Or.inl he.ne'))).div ht one_ne_zero).add hc
  rw [Real.rpow_one, div_one] at h
  rw [add_mul, one_mul, add_comm e]
  refine h.congr' ?_
  filter_upwards [hp.eventually (lt_mem_nhds he), eventually_gt_atTop 0] with n hnp hn
  have hn0 : 0 < (n : ℝ) := by exact_mod_cast hn
  have hp0 : 0 < p n := pos_of_mul_pos_right hnp hn0.le
  simp only [Pi.div_apply]
  rw [Real.mul_rpow hn0.le hp0.le, Real.rpow_def_of_pos hn0, ← mul_assoc,
    ← Real.exp_add, show (1 - t n) * Real.log n + Real.log n * t n = Real.log n by ring,
    Real.exp_log hn0]
  ring

/-- The opposite tail term, including its logarithmic continuation. -/
noncomputable def opposite (r p : ℝ) : ℝ :=
  if r = 0 then -Real.log (1 - p) else (1 - (1 - p) ^ r) / r

/-- The sharp envelope is uniform over the entire opposite-shape interval. -/
theorem opposite_bounds {r p : ℝ} (hr : -1 ≤ r) (hr' : r ≤ 1)
    (hp : 0 ≤ p) (hp' : p < 1) :
    p ≤ opposite r p ∧ opposite r p ≤ p / (1 - p) := by
  have hab : 1 - p ≤ 1 := by linarith
  have ha : 0 < 1 - p := by linarith
  have h0 : (0 : ℝ) ∉ uIcc (1-p) 1 := by
    rw [uIcc_of_le hab]
    exact fun h ↦ ha.not_ge h.1
  have integrable (d : ℝ) :
      IntervalIntegrable (fun x : ℝ ↦ x ^ d) volume (1-p) 1 := by
    apply ContinuousOn.intervalIntegrable
    intro x hx
    exact (Real.continuousAt_rpow_const x d (.inl (by rintro rfl; exact h0 hx))).continuousWithinAt
  have hmid : (∫ x : ℝ in (1-p)..1, x ^ (r-1)) = opposite r p := by
    unfold opposite
    split
    · next h =>
        subst r
        simp only [zero_sub, Real.rpow_neg_one]
        rw [integral_inv h0, one_div, Real.log_inv]
    · next h =>
        rw [integral_rpow (.inr ⟨by intro he; apply h; linarith, h0⟩), sub_add_cancel,
          Real.one_rpow]
  rw [← hmid]
  constructor
  · have h := intervalIntegral.integral_mono_on hab (integrable 0) (integrable (r-1))
      (fun x hx ↦ Real.rpow_le_rpow_of_exponent_ge (ha.trans_le hx.1) hx.2 (by linarith))
    simpa using h
  · refine (intervalIntegral.integral_mono_on hab (integrable (r-1)) (integrable (-2))
      (fun x hx ↦ Real.rpow_le_rpow_of_exponent_ge (ha.trans_le hx.1) hx.2 (by linarith))).trans ?_
    rw [integral_rpow (.inr ⟨by norm_num, h0⟩), show (-2 : ℝ) + 1 = -1 by norm_num,
      Real.one_rpow, Real.rpow_neg_one]
    apply le_of_eq
    field_simp
    ring

/-- The opposite tail has first-order coefficient one uniformly over
all shapes satisfying the two-sided envelope. -/
theorem correction_limit {p c : ℕ → ℝ} {e : ℝ}
    (hp : Tendsto (fun n : ℕ ↦ (n : ℝ) * p n) atTop (𝓝 e))
    (henv : ∀ᶠ n in atTop, p n ≤ c n ∧ c n ≤ p n / (1 - p n)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * c n) atTop (𝓝 e) := by
  have h0 : Tendsto p atTop (𝓝 0) := by
    refine (hp.div_atTop (tendsto_natCast_atTop_atTop (R := ℝ))).congr' ?_
    filter_upwards [eventually_gt_atTop 0] with n hn
    have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    simp [hn', mul_comm]
  have hu := hp.div (tendsto_const_nhds (x := (1 : ℝ)) |>.sub h0) (by simp)
  simp only [sub_zero, div_one] at hu
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hp hu ?_ ?_
  · filter_upwards [henv] with n hn
    exact mul_le_mul_of_nonneg_left hn.1 (Nat.cast_nonneg n)
  · filter_upwards [henv] with n hn
    simpa only [Pi.div_apply, Pi.sub_apply, mul_div_assoc] using
      mul_le_mul_of_nonneg_left hn.2 (Nat.cast_nonneg n : (0 : ℝ) ≤ n)

/-- Physical sample gap at a fixed positive shape below contact. -/
theorem fixed_gap {p c : ℕ → ℝ} {e t : ℝ}
    (he : 0 < e) (ht : t < 1)
    (hp : Tendsto (fun n : ℕ ↦ (n : ℝ) * p n) atTop (𝓝 e))
    (hc : Tendsto (fun n : ℕ ↦ (n : ℝ) * c n) atTop (𝓝 e)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) ^ t * (p n ^ t / t + c n))
      atTop (𝓝 (e ^ t / t)) := by
  have h := ((hp.rpow (tendsto_const_nhds (x := t)) (Or.inl he.ne')).div_const t).add
    ((subcontact ht).mul hc)
  rw [zero_mul, add_zero] at h
  refine h.congr' ?_
  filter_upwards [hp.eventually (lt_mem_nhds he), eventually_gt_atTop 0] with n hnp hn
  have hn0 : 0 < (n : ℝ) := by exact_mod_cast hn
  have hp0 : 0 < p n := pos_of_mul_pos_right hnp hn0.le
  rw [Real.mul_rpow hn0.le hp0.le, Real.rpow_sub hn0, Real.rpow_one,
    ← mul_assoc, div_mul_cancel₀ _ hn0.ne', mul_add, mul_div_assoc]

/-- Opposite shapes may vary arbitrarily inside the fitted square. -/
theorem opposite_limit {p r : ℕ → ℝ} {e : ℝ}
    (hp : Tendsto (fun n : ℕ ↦ (n : ℝ) * p n) atTop (𝓝 e))
    (h : ∀ᶠ n in atTop, p n ∈ Ico 0 1 ∧ r n ∈ Icc (-1) 1) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * opposite (r n) (p n)) atTop (𝓝 e) := by
  apply correction_limit hp
  filter_upwards [h] with n hn
  exact opposite_bounds hn.2.1 hn.2.2 hn.1.1 hn.1.2

/-- Moving contact window, assuming only convergence of the coupled uniform gap
and of the shape and its log-scaled offset. -/
theorem moving_gap {p r t : ℕ → ℝ} {e d : ℝ}
    (he : 0 < e) (hp : Tendsto (fun n : ℕ ↦ (n : ℝ) * p n) atTop (𝓝 e))
    (h : ∀ᶠ n in atTop, p n ∈ Ico 0 1 ∧ r n ∈ Icc (-1) 1)
    (ht : Tendsto t atTop (𝓝 1))
    (hw : Tendsto (fun n : ℕ ↦ (1 - t n) * Real.log n) atTop (𝓝 d)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * (p n ^ t n / t n + opposite (r n) (p n)))
      atTop (𝓝 ((1 + Real.exp d) * e)) :=
  contact_gap he hp (opposite_limit hp h) ht hw

/-- The fixed contact factor is two. -/
theorem fixed_contact {p r : ℕ → ℝ} {e : ℝ}
    (hp : Tendsto (fun n : ℕ ↦ (n : ℝ) * p n) atTop (𝓝 e))
    (h : ∀ᶠ n in atTop, p n ∈ Ico 0 1 ∧ r n ∈ Icc (-1) 1) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * (p n + opposite (r n) (p n))) atTop (𝓝 (2 * e)) := by
  simpa [two_mul, mul_add] using hp.add (opposite_limit hp h)

/-- Fixed finite endpoint away from contact, on the same scale as theory.md. -/
theorem fixed_positive {p r : ℕ → ℝ} {e t : ℝ}
    (he : 0 < e) (ht : t ∈ Ioo 0 1)
    (hp : Tendsto (fun n : ℕ ↦ (n : ℝ) * p n) atTop (𝓝 e))
    (h : ∀ᶠ n in atTop, p n ∈ Ico 0 1 ∧ r n ∈ Icc (-1) 1) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) ^ t * (p n ^ t / t + opposite (r n) (p n)))
      atTop (𝓝 (e ^ t / t)) :=
  fixed_gap he ht.2 hp (opposite_limit hp h)

end Asymptotics.FKMLWindows
