module
public import Mathlib.Probability.Distributions.Poisson.Basic
public import Mathlib.Probability.Distributions.Gaussian.Real
public import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open scoped NNReal ENNReal
/-! # Poisson-mixture likelihoods

## Deviations

The strict comparison assumes a positive mixing rate almost
surely and no atom at the sample mean. This covers both continuous mixtures.
-/

namespace UnivariateML.MixedPoisson

noncomputable def pmf (r : ℝ) (k : ℕ) : ℝ := Real.exp (-r) * r ^ k / k.factorial

theorem pmf_pos {r : ℝ} (hr : 0 < r) (k : ℕ) : 0 < pmf r k := by
  unfold pmf
  positivity

theorem pmf_le_one {r : ℝ} (hr : 0 ≤ r) (k : ℕ) : pmf r k ≤ 1 := by
  rw [pmf, mul_div_assoc, Real.exp_neg, inv_mul_le_iff₀ (Real.exp_pos _), mul_one]
  exact Real.pow_div_factorial_le_exp r hr k

theorem continuous_pmf (k : ℕ) : Continuous (fun r ↦ pmf r k) := by
  unfold pmf
  fun_prop

private theorem ratio_eq {u m : ℝ} (hm : 0 < m) (k : ℕ) :
    pmf u k / pmf m k = Real.exp (m-u) * (u/m)^k := by
  rw [Real.exp_sub, div_pow, pmf, pmf, Real.exp_neg, Real.exp_neg]
  have hf : 0 < (k.factorial : ℝ) := by positivity
  field_simp

private theorem power_lt {v : ℝ} (hv : 0 < v) (hne : v ≠ 1) {k : ℕ} (hk : 0 < k) :
    v ^ k < Real.exp (k * (v-1)) := by
  rw [Real.exp_nat_mul]
  exact pow_lt_pow_left₀ (by simpa using Real.add_one_lt_exp (sub_ne_zero.mpr hne))
    hv.le hk.ne'

private theorem tangent_scalar {u m : ℝ} {k : ℕ} (hu : 0 < u) (hm : 0 < m)
    (hne : u ≠ m) (hk : (k : ℝ) ≤ m) :
    Real.exp (m-u) * (u/m)^k * (1 + (m-k)*(u/m-1)) < 1 := by
  let v := u/m
  have hv : 0 < v := div_pos hu hm
  have hvn : v ≠ 1 := fun h ↦ hne ((div_eq_one_iff_eq hm.ne').mp h)
  rw [mul_assoc, ← lt_div_iff₀' (Real.exp_pos _), one_div, ← Real.exp_neg]
  have hid : -(m-u) = (k : ℝ)*(v-1) + (m-k)*(v-1) := by
    dsimp [v]
    field_simp
    ring
  rw [hid, Real.exp_add]
  rcases hk.eq_or_lt with he|he
  · have hkp : 0 < k := by exact_mod_cast (show 0 < (k : ℝ) by linarith)
    have hh := power_lt hv hvn hkp
    rw [show m-(k : ℝ) = 0 by linarith, zero_mul, Real.exp_zero, add_zero, mul_one, mul_one]
    exact hh
  · have h1 : 1 + (m-k)*(v-1) < Real.exp ((m-k)*(v-1)) := by
      rw [add_comm]
      exact Real.add_one_lt_exp (mul_ne_zero (sub_ne_zero.mpr he.ne') (sub_ne_zero.mpr hvn))
    have h2 : v ^ k ≤ Real.exp ((k : ℝ)*(v-1)) := by
      rw [Real.exp_nat_mul]
      exact pow_le_pow_left₀ hv.le (by simpa using Real.add_one_le_exp (v-1)) k
    exact (mul_lt_mul_of_pos_left h1 (pow_pos hv k)).trans_le
      (mul_le_mul_of_nonneg_right h2 (Real.exp_pos _).le)

/-- On adjacent data the directional derivative of the log likelihood,
from a point mass at the sample mean to a point mass at a different
mixing rate, is strictly negative. -/
theorem adjacent_tangent {n k : ℕ} (hn : 0 < n) {x : ℕ → ℕ}
    (hx : ∀ i < n, x i = k ∨ x i = k + 1)
    {m u : ℝ} (hm : 0 < m) (hmx : ∑ i ∈ Finset.range n, (x i : ℝ) = n * m)
    (hu : 0 < u) (hne : u ≠ m) :
    (∑ i ∈ Finset.range n, pmf u (x i) / pmf m (x i)) < (n:ℝ) := by
  have hn' : 0 < (n:ℝ) := by positivity
  have hk : (k : ℝ) ≤ m := by
    apply le_of_mul_le_mul_left _ hn'
    rw [← hmx]
    simpa using (Finset.sum_le_sum (s := Finset.range n) (f := fun _ ↦ (k : ℝ))
      (g := fun i ↦ (x i : ℝ)) fun i hi ↦ by
        rcases hx i (Finset.mem_range.mp hi) with h|h <;> simp [h])
  have hr (i : ℕ) (hi : i ∈ Finset.range n) :
      pmf u (x i) / pmf m (x i) =
      Real.exp (m-u) * (u/m)^k * (1 + ((x i:ℝ)-k)*(u/m-1)) := by
    rw [ratio_eq hm]
    rcases hx i (Finset.mem_range.mp hi) with h|h
    · simp [h]
    · rw [h, pow_succ, Nat.cast_succ]
      ring
  rw [Finset.sum_congr rfl hr, ← Finset.mul_sum, Finset.sum_add_distrib,
    ← Finset.sum_mul, Finset.sum_sub_distrib, hmx]
  simp only [Finset.sum_const, Finset.card_range, nsmul_eq_mul, mul_one]
  have h := mul_lt_mul_of_pos_left (tangent_scalar hu hm hne hk) hn'
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : Ω → ℝ}

noncomputable def mass (P : Measure Ω) (r : Ω → ℝ) (k : ℕ) : ℝ :=
  ∫ z, pmf (r z) k ∂P

theorem integrable_pmf (hr : Measurable r) (hrp : ∀ᵐ z ∂P, 0 < r z) (k : ℕ) :
    Integrable (fun z ↦ pmf (r z) k) P := by
  apply (integrable_const (1 : ℝ)).mono'
    (((continuous_pmf k).measurable.comp hr).aestronglyMeasurable)
  filter_upwards [hrp] with z hz
  rw [Function.comp_apply, Real.norm_eq_abs, abs_of_pos (pmf_pos hz k)]
  exact pmf_le_one hz.le k

theorem integral_strict {f g : Ω → ℝ} (hf : Integrable f P) (hg : Integrable g P)
    (h : ∀ᵐ z ∂P, f z < g z) : ∫ z, f z ∂P < ∫ z, g z ∂P := by
  rw [← sub_pos, ← integral_sub hg hf]
  have he : ∀ᵐ z ∂P, 0 < g z - f z := h.mono fun _ ↦ sub_pos.mpr
  rw [integral_pos_iff_support_of_nonneg_ae (he.mono fun _ hz ↦ hz.le) (hg.sub hf)]
  have hs : Function.support (fun z ↦ g z - f z) =ᵐ[P] (univ : Set Ω) := by
    filter_upwards [he] with z hz
    exact ⟨fun _ ↦ trivial, fun _ ↦ hz.ne'⟩
  rw [measure_congr hs, measure_univ]
  norm_num

theorem mass_pos (hr : Measurable r) (hrp : ∀ᵐ z ∂P, 0 < r z) (k : ℕ) :
    0 < mass P r k := by
  simpa [mass] using integral_strict (integrable_const (0:ℝ))
    (integrable_pmf hr hrp k) (hrp.mono fun _ hz ↦ pmf_pos hz k)


theorem normalized (hr : Measurable r) (hrp : ∀ᵐ z ∂P, 0 < r z) : HasSum (mass P r) 1 := by
  let g (k : ℕ) (z : Ω) := pmf (r z) k
  have hs : ∀ᵐ z ∂P, HasSum (fun k ↦ g k z) 1 :=
    hrp.mono fun z hz ↦ hasSum_one_poissonMeasure ⟨r z,hz.le⟩
  have h := hasSum_integral_of_dominated_convergence (μ := P) (F := g) (f := fun _ ↦ (1:ℝ))
    g (fun k ↦ (integrable_pmf hr hrp k).aestronglyMeasurable)
    (fun k ↦ hrp.mono fun z hz ↦ (Real.norm_of_nonneg (pmf_pos hz k).le).le)
    (hs.mono fun _ h ↦ h.summable)
    ((integrable_const (1:ℝ)).congr (hs.mono fun _ h ↦ h.tsum_eq.symm)) hs
  simp only [integral_const, probReal_univ, one_smul] at h
  exact h

noncomputable def law (P : Measure Ω) (r : Ω → ℝ) : Measure ℕ :=
  Measure.sum (fun k ↦ ENNReal.ofReal (mass P r k) • Measure.dirac k)

theorem isProbability (hr : Measurable r) (hrp : ∀ᵐ z ∂P, 0 < r z) :
    IsProbabilityMeasure (law P r) :=
  (normalized hr hrp).isProbabilityMeasure_sum_dirac (fun k ↦ (mass_pos hr hrp k).le)

theorem singleton (hr : Measurable r) (hrp : ∀ᵐ z ∂P, 0 < r z) (k : ℕ) :
    (law P r).real {k} = mass P r k := by
  rw [law, measureReal_def, Measure.sum_smul_dirac_singleton,
    ENNReal.toReal_ofReal (mass_pos hr hrp k).le]

theorem mass_le_one (hr : Measurable r) (hrp : ∀ᵐ z ∂P, 0 < r z) (k : ℕ) :
    mass P r k ≤ 1 := by
  simpa [mass] using integral_mono_ae (integrable_pmf hr hrp k)
    (integrable_const (1:ℝ)) (hrp.mono fun _ hz ↦ pmf_le_one hz.le k)

/-- Strict domination of any mixture without an atom at the sample mean. -/
theorem adjacent_logLikelihood {n k : ℕ} (hn : 0 < n) {x : ℕ → ℕ}
    (hx : ∀ i < n, x i = k ∨ x i = k + 1)
    {m : ℝ} (hm : 0 < m) (hmx : ∑ i ∈ Finset.range n, (x i : ℝ) = n * m)
    (hr : Measurable r) (hrp : ∀ᵐ z ∂P, 0 < r z) (hne : ∀ᵐ z ∂P, r z ≠ m) :
    (∑ i ∈ Finset.range n, Real.log (mass P r (x i))) <
    ∑ i ∈ Finset.range n, Real.log (pmf m (x i)) := by
  have hint (i : ℕ) (_hi : i ∈ Finset.range n) :
      Integrable (fun z ↦ pmf (r z) (x i) / pmf m (x i)) P :=
    (integrable_pmf hr hrp _).div_const _
  have h := integral_strict (integrable_finsetSum _ hint) (integrable_const (n:ℝ)) (by
    filter_upwards [hrp, hne] with z hz hz'
    exact adjacent_tangent hn hx hm hmx hz hz')
  rw [integral_finsetSum _ hint] at h
  simp only [integral_div, integral_const, probReal_univ, one_smul] at h
  rw [← sub_neg, ← Finset.sum_sub_distrib]
  apply lt_of_le_of_lt (b := ∑ i ∈ Finset.range n, (mass P r (x i) / pmf m (x i) - 1))
  · apply Finset.sum_le_sum
    intro i _
    have ha := mass_pos hr hrp (x i)
    have hb := pmf_pos hm (x i)
    rw [← Real.log_div ha.ne' hb.ne']
    exact Real.log_le_sub_one_of_pos (div_pos ha hb)
  · rw [Finset.sum_sub_distrib]
    simp only [Finset.sum_const, Finset.card_range, nsmul_eq_mul, mul_one, sub_neg]
    exact h

end UnivariateML.MixedPoisson
end
