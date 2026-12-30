module
public import UnivariateML.Generic.MixedPoisson
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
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

/-! # Sichel likelihood

The mixing distribution is a GIG law with real index λ and positive
coefficients χ and ψ. Its density is normalized on the positive
half-line. The count probabilities are actual Poisson integrals.

## Deviations

The normalizer is left as a positive integral. The boundary results
below do not assert global uniqueness for unrestricted samples.
-/

namespace UnivariateML.Sichel
open MixedPoisson

structure Parameter where
  index : ℝ
  chi : ℝ
  psi : ℝ

def domain : Set Parameter := {p | 0 < p.chi ∧ 0 < p.psi}

noncomputable def weight (p : Parameter) (w : ℝ) :=
  Real.exp ((p.index - 1) * Real.log w - p.psi * w / 2 - p.chi * w⁻¹ / 2)

noncomputable def base : Measure ℝ := volume.restrict (Ioi 0)

noncomputable def Z (p : Parameter) := ∫ w, weight p w ∂base

noncomputable def mix (p : Parameter) :=
  base.withDensity (fun w ↦ ENNReal.ofReal (weight p w / Z p))

noncomputable def mass (p : Parameter) := MixedPoisson.mass (mix p) id

noncomputable def law (p : Parameter) := MixedPoisson.law (mix p) id

theorem weight_pos (p : Parameter) (w : ℝ) : 0 < weight p w := Real.exp_pos _

theorem weight_measurable (p : Parameter) : Measurable (weight p) := by unfold weight; fun_prop

private theorem bound {p : Parameter} (hp : p ∈ domain) :
    ∃ C : ℝ, ∀ w : ℝ, 0 < w → (p.index - 1) * Real.log w -
      p.psi * w / 2 - p.chi * w⁻¹ / 2 ≤ C + (-p.psi / 4) * w := by
  let a := p.index - 1
  have hc := hp.1
  have hd := hp.2
  rcases lt_trichotomy a 0 with h|h|h
  · let b := p.chi / (-2*a)
    have hb : 0 < b := div_pos hc (by linarith)
    refine ⟨(-a)*(-1-Real.log b),fun w hw ↦ ?_⟩
    have hle := Real.log_le_sub_one_of_pos (mul_pos hb (inv_pos.mpr hw))
    rw [Real.log_mul hb.ne' (inv_pos.mpr hw).ne',Real.log_inv] at hle
    have h' := mul_le_mul_of_nonneg_left hle (neg_pos.mpr h).le
    have he : -a * b = p.chi / 2 := by unfold b; field_simp [h.ne]
    change a * Real.log w - _ - _ ≤ _
    linarith [congrArg (fun t ↦ t*w⁻¹) he, mul_pos hd hw]
  · refine ⟨0,fun w hw ↦ ?_⟩
    change a * Real.log w - _ - _ ≤ _
    rw [h]
    linarith [mul_pos hc (inv_pos.mpr hw), mul_pos hd hw]
  · let b := p.psi / (4*a)
    have hb : 0 < b := div_pos hd (by positivity)
    refine ⟨a*(-1-Real.log b),fun w hw ↦ ?_⟩
    have hle := Real.log_le_sub_one_of_pos (mul_pos hb hw)
    rw [Real.log_mul hb.ne' hw.ne'] at hle
    have h' := mul_le_mul_of_nonneg_left hle h.le
    have he : a*b = p.psi / 4 := by unfold b; field_simp
    change a * Real.log w - _ - _ ≤ _
    linarith [congrArg (fun t ↦ t*w) he, mul_pos hc (inv_pos.mpr hw)]

theorem integrable_weight {p : Parameter} (hp : p ∈ domain) : Integrable (weight p) base := by
  obtain ⟨C,hC⟩ := bound hp
  have h : Integrable (fun w ↦ Real.exp ((-p.psi / 4)*w)) base :=
    integrableOn_exp_mul_Ioi (by linarith [hp.2]) 0
  apply (h.const_mul (Real.exp C)).mono' (weight_measurable p).aestronglyMeasurable
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw
  rw [Real.norm_of_nonneg (weight_pos p w).le, ← Real.exp_add, weight, Real.exp_le_exp]
  exact hC w hw

theorem Z_pos {p : Parameter} (hp : p ∈ domain) : 0 < Z p := by
  rw [Z, integral_pos_iff_support_of_nonneg (fun w ↦ (weight_pos p w).le) (integrable_weight hp)]
  have hs : Function.support (weight p) = univ :=
    Set.eq_univ_of_forall fun w ↦ (weight_pos p w).ne'
  rw [hs,base,Measure.restrict_apply_univ]
  exact isOpen_Ioi.measure_pos volume (nonempty_Ioi)


theorem mix_probability {p : Parameter} (hp : p ∈ domain) : IsProbabilityMeasure (mix p) := by
  constructor
  rw [mix, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal ((integrable_weight hp).div_const _)
      (ae_of_all _ fun w ↦ (div_pos (weight_pos p w) (Z_pos hp)).le), integral_div]
  change ENNReal.ofReal (Z p / Z p) = 1
  rw [div_self (Z_pos hp).ne', ENNReal.ofReal_one]

theorem mix_ae_pos (p : Parameter) : ∀ᵐ w ∂mix p, 0 < id w := by
  exact (withDensity_absolutelyContinuous _ _) (ae_iff.mp (ae_restrict_mem measurableSet_Ioi))

theorem mix_ae_ne (p : Parameter) (m : ℝ) : ∀ᵐ w ∂mix p, id w ≠ m := by
  rw [ae_iff]
  simp only [id_eq,not_not,mix,base]
  exact (withDensity_absolutelyContinuous _ _) (measure_singleton m)

theorem mass_pos {p : Parameter} (hp : p ∈ domain) (k : ℕ) : 0 < mass p k := by
  let _ := mix_probability hp
  exact MixedPoisson.mass_pos measurable_id (mix_ae_pos p) k

theorem isProbability {p : Parameter} (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  let _ := mix_probability hp
  exact MixedPoisson.isProbability measurable_id (mix_ae_pos p)

theorem singleton {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    (law p).real {k} = mass p k := by
  let _ := mix_probability hp
  exact MixedPoisson.singleton measurable_id (mix_ae_pos p) k

theorem mass_eq {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    mass p k = (∫ w, weight p w * pmf w k ∂base) / Z p := by
  rw [mass, MixedPoisson.mass, mix, integral_withDensity_eq_integral_toReal_smul
    (((weight_measurable p).div_const _).ennreal_ofReal)
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top), ← integral_div]
  apply integral_congr_ae
  apply ae_of_all
  intro w
  dsimp only [id_eq]
  rw [ENNReal.toReal_ofReal (div_pos (weight_pos p w) (Z_pos hp)).le, smul_eq_mul]
  ring

noncomputable def logLikelihood (x : ℕ → ℕ) (n : ℕ) (p : Parameter) :=
  ∑ i ∈ Finset.range n, Real.log (mass p (x i))

theorem adjacent_strict {n k : ℕ} (hn : 0 < n) {x : ℕ → ℕ}
    (hx : ∀ i < n, x i = k ∨ x i = k + 1)
    {m : ℝ} (hm : 0 < m) (hmx : ∑ i ∈ Finset.range n, (x i : ℝ) = n * m)
    {p : Parameter} (hp : p ∈ domain) :
    logLikelihood x n p < ∑ i ∈ Finset.range n, Real.log (pmf m (x i)) := by
  let _ := mix_probability hp
  exact adjacent_logLikelihood hn hx hm hmx measurable_id (mix_ae_pos p) (mix_ae_ne p m)


theorem weighted_integrable {p : Parameter} (hp : p ∈ domain) (k : ℕ) :
    Integrable (fun w ↦ weight p w * pmf w k) base := by
  apply (integrable_weight hp).mono'
    ((weight_measurable p).mul (continuous_pmf k).measurable).aestronglyMeasurable
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with w hw
  have hw' : 0 < w := hw
  change ‖weight p w * pmf w k‖ ≤ weight p w
  rw [Real.norm_of_nonneg (mul_pos (weight_pos p w) (pmf_pos hw' k)).le]
  exact mul_le_of_le_one_right (weight_pos p w).le (pmf_le_one hw'.le k)

private noncomputable def centered (p : Parameter) (b w : ℝ) :=
  weight p w * (pmf w 0 - b)

private theorem centered_int {p : Parameter} (hp : p ∈ domain) (b : ℝ) :
    Integrable (centered p b) base := by
  unfold centered
  simp_rw [mul_sub]
  exact (weighted_integrable hp 0).sub ((integrable_weight hp).mul_const b)

private theorem centered_eq {p : Parameter} (hp : p ∈ domain) (b : ℝ) :
    ∫ w, centered p b w ∂base = Z p * (mass p 0 - b) := by
  simp only [centered, mul_sub]
  rw [integral_sub (weighted_integrable hp 0) ((integrable_weight hp).mul_const b),
    integral_mul_const, mass_eq hp, mul_div_cancel₀ _ (Z_pos hp).ne']
  rfl

/-- The zero probability increases strictly under a decreasing likelihood
ratio tilt of the mixing law. The crossing is at exp(-w) equal to the old
zero probability. -/
theorem zero_tilt {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain)
    (hm : StrictAntiOn (fun w ↦ weight q w / weight p w) (Ioi 0)) :
    mass p 0 < mass q 0 := by
  let b := mass p 0
  have hb : 0 < b := mass_pos hp 0
  have hb' : b < 1 := by
    let _ := mix_probability hp
    have h := integral_strict (integrable_pmf measurable_id (mix_ae_pos p) 0)
      (integrable_const (1:ℝ)) (by
        filter_upwards [mix_ae_pos p] with w hw
        simpa [pmf, Real.exp_lt_one_iff] using hw)
    simp only [integral_const, probReal_univ, one_smul] at h
    exact h
  let t := -Real.log b
  have ht : 0 < t := neg_pos.mpr (Real.log_neg hb hb')
  have htb : pmf t 0 = b := by simp [pmf,t,Real.exp_log hb]
  have hanti : StrictAnti (fun w ↦ pmf w 0) := by
    intro x y h
    simpa [pmf] using h
  let R := weight q t / weight p t
  let f (w : ℝ) := centered q b w - R * centered p b w
  have hint : Integrable f base := (centered_int hq b).sub ((centered_int hp b).const_mul _)
  have hne : ∀ᵐ w ∂base, w ≠ t := by
    rw [ae_iff]
    simp [base]
  have hpos : ∀ᵐ w ∂base, 0 < f w := by
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi,hne] with w hw hwt
    have he : f w = (weight q w - R * weight p w) * (pmf w 0 - b) := by
      dsimp [f,centered]
      ring
    rw [he]
    rcases hwt.lt_or_gt with h|h
    · have h' : R < weight q w / weight p w := hm hw ht h
      exact mul_pos (sub_pos.mpr ((lt_div_iff₀ (weight_pos p w)).mp h'))
        (sub_pos.mpr (htb.symm.trans_lt (hanti h)))
    · have h' : weight q w / weight p w < R := hm ht hw h
      exact mul_pos_of_neg_of_neg (sub_neg.mpr ((div_lt_iff₀ (weight_pos p w)).mp h'))
        (sub_neg.mpr ((hanti h).trans_eq htb))
  have hs : Function.support f =ᵐ[base] univ :=
    hpos.mono fun _ h ↦ ⟨fun _ ↦ trivial, fun _ ↦ h.ne'⟩
  have h : 0 < ∫ w, f w ∂base := by
    rw [integral_pos_iff_support_of_nonneg_ae (hpos.mono fun _ hz ↦ hz.le) hint,
      measure_congr hs, base, Measure.restrict_apply_univ]
    exact isOpen_Ioi.measure_pos volume nonempty_Ioi
  dsimp [f] at h
  rw [integral_sub (centered_int hq b) ((centered_int hp b).const_mul R),
    integral_const_mul, centered_eq hq, centered_eq hp] at h
  dsimp [b] at h
  rw [sub_self,mul_zero,mul_zero,sub_zero] at h
  exact sub_pos.mp (pos_of_mul_pos_right h (Z_pos hq).le)

/-- With any one or more coefficients free there is always a
strict improvement on an all-zero sample. -/
theorem zero_no_max {n : ℕ} (hn : 0 < n) {x : ℕ → ℕ} (hx : ∀ i < n, x i = 0)
    {D : Set Parameter} (hD : D ⊆ domain)
    (hfree : (∀ p ∈ D, { p with index := p.index - 1 } ∈ D) ∨
      (∀ p ∈ D, { p with chi := p.chi / 2 } ∈ D) ∨
      (∀ p ∈ D, { p with psi := p.psi + 1 } ∈ D)) :
    ¬ ∃ p ∈ D, IsMaxOn (logLikelihood x n) D p := by
  rintro ⟨p,hp,hmax⟩
  have hint {q : Parameter} (hq : q ∈ D)
      (hm : StrictAntiOn (fun w ↦ weight q w / weight p w) (Ioi 0)) : False := by
    apply (not_lt.mpr (hmax hq))
    apply Finset.sum_lt_sum_of_nonempty (Finset.nonempty_range_iff.mpr hn.ne')
    intro i hi
    rw [hx i (Finset.mem_range.mp hi)]
    exact Real.log_lt_log (mass_pos (hD hp) 0) (zero_tilt (hD hp) (hD hq) hm)
  rcases hfree with h|h|h
  · apply hint (h p hp)
    intro u hu v _ hv
    dsimp [weight]
    rw [← Real.exp_sub, ← Real.exp_sub, Real.exp_lt_exp]
    linarith [Real.log_lt_log (show 0 < u from hu) hv]
  · apply hint (h p hp)
    intro u hu v _ hv
    dsimp [weight]
    rw [← Real.exp_sub, ← Real.exp_sub, Real.exp_lt_exp]
    have hh := mul_lt_mul_of_pos_left (one_div_lt_one_div_of_lt (show 0 < u from hu) hv)
      (hD hp).1
    simp only [one_div] at hh
    linarith
  · apply hint (h p hp)
    intro u _ v _ hv
    dsimp [weight]
    rw [← Real.exp_sub, ← Real.exp_sub, Real.exp_lt_exp]
    linarith
end UnivariateML.Sichel
end
