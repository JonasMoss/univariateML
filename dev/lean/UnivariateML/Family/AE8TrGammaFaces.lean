module

public import UnivariateML.Family.AE3TrGamma
public import UnivariateML.Family.Shape3GenGamma
public import UnivariateML.Generic.AE8Heights

import Mathlib.Tactic

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! The lognormal face and the finite transformed-gamma chart cannot tie
as winning heights almost everywhere on three-level count strata.

## Deviations

This comparison concerns the lognormal face. The moving power
and Pareto cutoffs require their full endpoint derivatives. -/

@[expose] public section

open Set MeasureTheory Real

namespace UnivariateML.AE8TrGammaFaces

noncomputable section

/-- Positive lognormal scale and positive physical observation. -/
def normalSupport : Set ((ℝ × ℝ) × ℝ) := {z | 0 < z.1.2 ∧ 0 < z.2}

/-- Normal log density on the log axis, with its physical Jacobian. -/
def normalDensity (z : (ℝ × ℝ) × ℝ) : ℝ :=
  -log z.1.2 - log (2 * π) / 2 - log z.2 - ((log z.2 - z.1.1) / z.1.2)^2 / 2

private def normalScore (z : (ℝ × ℝ) × ℝ) : ℝ :=
  (z.1.1 / z.1.2^2 + (-1 / z.1.2^2) * log z.2 - 1) / z.2

private def finiteDensity (ε : ℝ) (z : AE3TrGamma.Parameters × ℝ) : ℝ :=
  AE3TrGamma.normalizer id z.1 + AE3TrGamma.kernel ε id z

private def finiteScore (ε : ℝ) (z : AE3TrGamma.Parameters × ℝ) : ℝ :=
  let v := ε * z.1.2.1
  (z.1.1 * v - exp (-v * log z.1.2.2) * v * exp (v * log z.2) - 1) / z.2

private theorem finite_hasDeriv (ε : ℝ) (p : AE3TrGamma.Parameters) (x : ℝ)
    (hx : 0 < x) :
    HasDerivAt (fun y ↦ finiteDensity ε (p, y)) (finiteScore ε (p, x)) x := by
  have hl := (hasDerivAt_id x).log hx.ne'
  have h := (hl.sub_const (log p.2.2)).const_mul (ε * p.2.1)
  have hh := (((h.const_mul p.1).sub h.exp).sub hl).const_add
    (AE3TrGamma.normalizer id p)
  convert hh using 1
  · rfl
  · simp only [finiteScore, id_eq, mul_sub, exp_sub, div_eq_mul_inv, ← exp_neg, neg_mul]
    ring

private theorem normal_hasDeriv (p : ℝ × ℝ) (x : ℝ)
    (hx : 0 < x) (hs : 0 < p.2) :
    HasDerivAt (fun y ↦ normalDensity (p, y)) (normalScore (p, x)) x := by
  have hl := (hasDerivAt_id x).log hx.ne'
  have h := (((hl.sub_const p.1).div_const p.2).pow 2).div_const 2
  have hh := (hl.const_sub (-log p.2 - log (2 * π) / 2)).sub h
  convert hh using 1
  · rfl
  · simp only [normalScore, id_eq, Nat.cast_ofNat, Nat.reduceSub, pow_one]
    field_simp [hs.ne', hx.ne']
    ring

/-- Both signed transformed-gamma charts separate from the lognormal face
on three-level count strata. The comparison uses their complete weighted
heights, including the Jacobian on the physical axis. -/
theorem finite_normal_height_ne {n : ℕ} (ε : ℝ) (hε : ε ≠ 0)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j k, x i < x j ∧ x j < x k) →
      ∀ p q,
        UniqueAE.Winner (AE3WeightedChart.domain (AE3TrGamma.support id))
          (AE3WeightedChart.likelihood (fun z ↦
            AE3TrGamma.normalizer id z.1 + AE3TrGamma.kernel ε id z) (fun _ ↦ 0) w) x p →
        UniqueAE.Winner (AE3WeightedChart.domain normalSupport)
          (AE3WeightedChart.likelihood normalDensity (fun _ ↦ 0) w) x q →
        AE3WeightedChart.likelihood (fun z ↦ AE3TrGamma.normalizer id z.1 +
          AE3TrGamma.kernel ε id z) (fun _ ↦ 0) w p x ≠
          AE3WeightedChart.likelihood normalDensity (fun _ ↦ 0) w q x := by
  have hS : IsOpen (AE3TrGamma.support id) := by
    have ho : IsOpen ((Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ))) ×ˢ Ioi (0 : ℝ)) :=
      (isOpen_Ioi.prod (isOpen_Ioi.prod isOpen_Ioi)).prod isOpen_Ioi
    convert ho using 1
    ext z
    simp [AE3TrGamma.support, and_assoc]
  have hT : IsOpen normalSupport := by
    have ho : IsOpen (((univ : Set ℝ) ×ˢ Ioi (0 : ℝ)) ×ˢ Ioi (0 : ℝ)) :=
      (isOpen_univ.prod isOpen_Ioi).prod isOpen_Ioi
    convert ho using 1
    ext z
    simp [normalSupport]
  have hf : ContinuousOn (finiteDensity ε) (AE3TrGamma.support id) := by
    intro z hz
    obtain ⟨hk, hp, ha, hx⟩ := hz
    have hproj : ContinuousAt (fun y : AE3TrGamma.Parameters × ℝ ↦ y.1.1) z := by fun_prop
    have hG : ContinuousAt (fun y : AE3TrGamma.Parameters × ℝ ↦ Gamma y.1.1) z :=
      (hasDerivAt_Gamma_of_pos (show 0 < z.1.1 from hk)).continuousAt.comp
        (g := Gamma) (x := z) hproj
    have hkG : 0 < Gamma z.1.1 := Gamma_pos_of_pos hk
    apply ContinuousAt.continuousWithinAt
    change ContinuousAt (fun y : AE3TrGamma.Parameters × ℝ ↦
      log y.1.2.1 - log (Gamma y.1.1) +
        (y.1.1 * ((ε * y.1.2.1) * (log y.2 - log y.1.2.2)) -
          exp ((ε * y.1.2.1) * (log y.2 - log y.1.2.2)) - log y.2)) z
    have hp0 : z.1.2.1 ≠ 0 := ne_of_gt hp
    have ha0 : z.1.2.2 ≠ 0 := ne_of_gt ha
    have hx0 : z.2 ≠ 0 := hx.ne'
    have hg0 : Gamma z.1.1 ≠ 0 := hkG.ne'
    fun_prop (disch := assumption)
  have hd : ContinuousOn (finiteScore ε) (AE3TrGamma.support id) := by
    intro z hz
    obtain ⟨hk, hp, ha, hx⟩ := hz
    apply ContinuousAt.continuousWithinAt
    unfold finiteScore
    have ha0 : z.1.2.2 ≠ 0 := ne_of_gt ha
    have hx0 : z.2 ≠ 0 := hx.ne'
    fun_prop (disch := assumption)
  have hg : ContinuousOn normalDensity normalSupport := by
    intro z hz
    obtain ⟨hs, hx⟩ := hz
    apply ContinuousAt.continuousWithinAt
    unfold normalDensity
    fun_prop (disch := first | assumption | positivity)
  have hs : ContinuousOn normalScore normalSupport := by
    intro z hz
    obtain ⟨hs, hx⟩ := hz
    apply ContinuousAt.continuousWithinAt
    unfold normalScore
    fun_prop (disch := first | assumption | positivity)
  apply AE8Heights.ae_weighted_cross hS hT hf hd hg hs
    (fun p x h ↦ finite_hasDeriv ε p x h.2.2.2)
    (fun p x h ↦ normal_hasDeriv p x h.2 h.1) w hw
  intro x hlevels p q h
  obtain ⟨i, j, k, hij, hjk⟩ := hlevels
  by_contra! he
  have hv : ε * p.2.1 ≠ 0 := mul_ne_zero hε (ne_of_gt (h i).1.2.1)
  refine Shape3GenGamma.signed_normal_score_separation
    (k := p.1) (c := q.1 / q.2^2) (m := -1 / q.2^2)
    hv (exp_pos (-(ε * p.2.1) * log p.2.2))
    (log_lt_log (h i).1.2.2.2 hij) (log_lt_log (h j).1.2.2.2 hjk) ?_
  have eq_at (i : Fin n) :
      p.1 * (ε * p.2.1) - exp (-(ε * p.2.1) * log p.2.2) *
        (ε * p.2.1) * exp ((ε * p.2.1) * log (x i)) =
        q.1 / q.2^2 + (-1 / q.2^2) * log (x i) := by
    have ht : 0 < x i := (h i).1.2.2.2
    have hh := he i
    dsimp [finiteScore, normalScore] at hh
    have heq := (div_left_inj₀ ht.ne').mp hh
    linarith only [heq]
  intro t ht
  simp only [mem_insert_iff, mem_singleton_iff] at ht
  rcases ht with rfl | rfl | rfl
  · exact eq_at i
  · exact eq_at j
  · exact eq_at k

end

end UnivariateML.AE8TrGammaFaces

end
