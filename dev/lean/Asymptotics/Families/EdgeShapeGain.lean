module

public import Asymptotics.Families.EdgeShapeKernel
public import Asymptotics.Families.EdgeJointApprox

set_option linter.style.header false

/-! # Free-shape likelihood gains in physical coordinates

The residual on each side of the join is measured in its own width.
Only one clipped residual is nonzero, so a single radial kernel gives
the product of the two likelihood factors.

## Deviations

The trial shape must be finite and positive. The equality with the
density ratio on the hard face requires sample admissibility.
-/

@[expose] public section

open Real

namespace Asymptotics.ThinEdge

noncomputable def shapeTrial (v c : ℝ) (n : ℕ) (D A : ℝ) (r : JointParam) : ShapeTrial :=
  (D / (n * c), A / n, exp (jointTrial v n r 0), (jointTrial v n r 1)⁻¹)

theorem shapeTrial_valid {m v c : ℝ} (hm : 0 < m) {n : ℕ} {D A : ℝ} {r : JointParam}
    (hA : 0 ≤ A) (hu : m ≤ jointTrial v n r 1) :
    ValidShape m (shapeTrial v c n D A r) := by
  have ha : 0 ≤ A / n := by positivity
  exact ⟨ha, (exp_pos _).le, add_pos_of_nonneg_of_pos ha (exp_pos _),
    (inv_pos.mpr (hm.trans_le hu)).le, inv_anti₀ hm hu⟩

private theorem thin_residual {c : ℝ} {n : ℕ} {A : ℝ}
    (hc : 0 < c) (hn : 0 < n) (ha : 0 ≤ A) (x D : ℝ) :
    max ((D - c * n * x) / A) 0 = c * (max (D / (n * c) - x) 0 / (A / n)) := by
  have hn' : 0 < (n : ℝ) := by positivity
  have he : D - c * n * x = (n * c) * (D / (n * c) - x) := by field_simp
  rw [he]
  rcases le_total (D / (n * c) - x) 0 with hdx | hdx
  · rw [max_eq_right hdx, zero_div, mul_zero,
      max_eq_right (div_nonpos_of_nonpos_of_nonneg
        (mul_nonpos_of_nonneg_of_nonpos (by positivity) hdx) ha)]
  rw [max_eq_left hdx, max_eq_left (div_nonneg (mul_nonneg (by positivity) hdx) ha)]
  simp only [div_eq_mul_inv, mul_inv, inv_inv]
  ring

private theorem split_residual {φ : ℝ → ℝ} (h : φ 0 = 0) (x d a b : ℝ) :
    φ (max (x - d) 0 / b + max (d - x) 0 / a) =
      φ (max (x - d) 0 / b) + φ (max (d - x) 0 / a) := by
  rcases le_total x d with hle | hle
  · rw [max_eq_right (sub_nonpos.mpr hle), zero_div, zero_add, h, zero_add]
  · rw [max_eq_right (sub_nonpos.mpr hle), zero_div, add_zero, h, add_zero]

theorem shape_gain {L φ K : ℝ → ℝ → ℝ} {C : ℝ → ℝ} {v c : ℝ}
    (hv : 0 < v) (hc : 0 < c) (hcv : C v = c) (hpos : ∀ u, 0 < u → 0 < C u)
    (hp : ∀ u, 0 < u → shapePeak K u⁻¹ = C u)
    (hk : ∀ u, 0 < u → ∀ x, K u⁻¹ x = exp (-φ u x))
    (hz : ∀ u, 0 < u → φ u 0 = 0)
    (hL : ∀ u, 0 < u → ∀ x, L u (c * x) = φ u x)
    {n : ℕ} {D A : ℝ} {r : JointParam} {x : Fin n → ℝ}
    (hn : 0 < n) (had : Admissible (fun i ↦ c * n * x i) D A) (hu : 0 < jointTrial v n r 1) :
    let z := shapeTrial v c n D A r
    (∀ i, 0 < shapeDensity K (x i) z) ∧
      freeGain L (fun u ↦ log (C u)) φ v c x D A r =
        ∑ i, log (shapeDensity K (x i) z / halfDensity (L v) c (x i)) := by
  intro z
  let u := jointTrial v n r 1
  let b := exp (jointTrial v n r 0)
  let d := D / (n * c)
  have hn' : 0 < (n : ℝ) := by positivity
  have hb : 0 < b := exp_pos _
  have ha := had.1
  have hden : 0 < A / n + b := by positivity
  have hpeak := hpos u hu
  have hd (i : Fin n) : shapeDensity K (x i) z =
      C u / (A / n + b) * exp (-(φ u (max (x i - d) 0 / b) + φ u (max (d - x i) 0 / (A / n)))) := by
    have had' : A / (n : ℝ) = 0 → d ≤ x i := by
      intro h
      have hA := (div_eq_zero_iff.mp h).resolve_right hn'.ne'
      exact (div_le_iff₀ (by positivity : 0 < (n : ℝ) * c)).mpr
        ((had.2 hA i).trans_eq (by ring))
    have hs : ¬ ((A / n = 0 ∧ x i < d) ∨ (b = 0 ∧ d < x i)) :=
      not_or.mpr ⟨fun e ↦ e.2.not_ge (had' e.1), fun e ↦ hb.ne' e.1⟩
    change (if (A / n = 0 ∧ x i < d) ∨ (b = 0 ∧ d < x i) then 0 else
      shapePeak K u⁻¹ / (A / n + b) * K u⁻¹
        (max (x i - d) 0 / b + max (d - x i) 0 / (A / n))) = _
    rw [ite_eq_right hs, hp u hu, hk u hu, split_residual (hz u hu)]
  have he : log (A / n + b) = jointTrial v n r 0 + log (1 + A / (n * b)) := by
    rw [show A / n + b = b * (1 + A / (n * b)) by field_simp; ring,
      log_mul hb.ne' (by positivity), show log b = _ from log_exp _]
  constructor
  · intro i
    rw [hd]
    positivity
  unfold freeGain sampleGain
  rw [show (n : ℝ) * log (1 + A / (n * b)) =
      ∑ _ : Fin n, log (1 + A / (n * b)) by simp,
    ← Finset.sum_sub_distrib, ← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  rw [jointGain, hd, halfDensity, hL v hv, thin_residual hc hn ha, hL u hu,
    log_div (by positivity) (by positivity), log_mul (by positivity) (by positivity),
    log_div hpeak.ne' hden.ne', log_mul hc.ne' (exp_pos _).ne', log_exp, log_exp, he, hcv]
  unfold b d u
  ring

end Asymptotics.ThinEdge
