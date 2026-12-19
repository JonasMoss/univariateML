module

public import Mathlib.Analysis.Convex.Function
public import Mathlib.Analysis.Normed.Module.Basic
import Mathlib.Tactic.Abel
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # From a local quadratic to a global concave profile

At a fixed power the two local coordinates have a quadratic
approximation on a box. Concavity extends the upper bound to the
whole feasible set and confines every competitor at least as good
as the quadratic optimum.

## Deviations

This is a deterministic comparison. The local quadratic error and
the room to fit the box in the feasible set are hypotheses.
-/

@[expose] public section
open Set
namespace Asymptotics.GenBetaRidge
noncomputable section

def box (R : ℝ) : Set (ℝ × ℝ) := Icc (-R) R ×ˢ Icc (-R) R

def quad (Z X v w : ℝ) := v * Z + w * X - (v ^ 2 + w ^ 2) / 2

theorem mem_box_iff {z : ℝ × ℝ} {R : ℝ} : z ∈ box R ↔ ‖z‖ ≤ R := by
  simp only [box, mem_prod, mem_Icc, Prod.norm_def, max_le_iff, Real.norm_eq_abs, abs_le]

theorem quad_eq (Z X v w : ℝ) :
    quad Z X v w = (Z ^ 2 + X ^ 2) / 2 - ((v - Z) ^ 2 + (w - X) ^ 2) / 2 := by
  unfold quad
  ring

private theorem norm_sq_bound (z p : ℝ × ℝ) :
    ‖z - p‖ ^ 2 ≤ (z.1 - p.1) ^ 2 + (z.2 - p.2) ^ 2 := by
  rw [Prod.norm_def, Prod.fst_sub, Prod.snd_sub, Real.norm_eq_abs, Real.norm_eq_abs]
  rcases le_total |z.1 - p.1| |z.2 - p.2| with h | h
  · rw [max_eq_right h, sq_abs]
    exact le_add_of_nonneg_left (sq_nonneg _)
  rw [max_eq_left h, sq_abs]
  exact le_add_of_nonneg_right (sq_nonneg _)

theorem profile_transfer {F : ℝ × ℝ → ℝ} {D : Set (ℝ × ℝ)} {R ε Z X : ℝ}
    (hc : ConcaveOn ℝ D F) (hd : box R ⊆ D)
    (hq : ∀ z ∈ box R, |F z - quad Z X z.1 z.2| ≤ ε)
    (hz : |Z| ≤ R / 2) (hx : |X| ≤ R / 2) (hr : 0 < R)
    (_he : 0 ≤ ε) (hs : 16 * ε < R ^ 2) :
    (∀ z ∈ D, F (Z, X) ≤ F z →
      z ∈ box R ∧ (z.1 - Z) ^ 2 + (z.2 - X) ^ 2 ≤ 4 * ε) ∧
    ∀ z ∈ D, F z ≤ (Z ^ 2 + X ^ 2) / 2 + ε := by
  let p : ℝ × ℝ := (Z, X)
  have hp : ‖p‖ ≤ R / 2 := by simpa [p, Prod.norm_def] using And.intro hz hx
  have hb : p ∈ box R := mem_box_iff.mpr (hp.trans (half_le_self hr.le))
  have hbasic (z : ℝ × ℝ) (hz : z ∈ box R) :
      F z + ((z.1 - Z) ^ 2 + (z.2 - X) ^ 2) / 2 ≤ (Z ^ 2 + X ^ 2) / 2 + ε := by
    have h := (abs_le.mp (hq z hz)).2
    rw [quad_eq] at h
    linarith only [h]
  have hl (z : ℝ × ℝ) (hz : z ∈ box R) (hf : F p ≤ F z) :
      (z.1 - Z) ^ 2 + (z.2 - X) ^ 2 ≤ 4 * ε := by
    have h := (abs_le.mp (hq p hb)).1
    rw [show quad Z X p.1 p.2 = (Z ^ 2 + X ^ 2) / 2 by simp [p, quad_eq]] at h
    linarith only [h, hf, hbasic z hz]
  have hbox (z : ℝ × ℝ) (hz : z ∈ D) (hf : F p ≤ F z) : z ∈ box R := by
    have hnear (y : ℝ × ℝ) (hy : ‖y - p‖ ≤ R / 2) : y ∈ box R := by
      apply mem_box_iff.mpr
      calc
        ‖y‖ ≤ ‖y - p‖ + ‖p‖ := norm_le_norm_sub_add _ _
        _ ≤ R := by linarith only [hy, hp]
    rcases le_total ‖z - p‖ (R / 2) with h | h
    · exact hnear z h
    let t := R / 2 / ‖z - p‖
    have hn : 0 < ‖z - p‖ := (half_pos hr).trans_le h
    have ht : 0 < t := div_pos (half_pos hr) hn
    have ht' : t ≤ 1 := (div_le_one hn).mpr h
    let y := (1 - t) • p + t • z
    have hy : ‖y - p‖ = R / 2 := by
      have hsub : y - p = t • (z - p) := by
        unfold y
        rw [sub_smul, one_smul, smul_sub]
        abel
      rw [hsub, norm_smul, Real.norm_of_nonneg ht.le]
      exact div_mul_cancel₀ _ hn.ne'
    have hfy : F p ≤ F y := by
      have h := hc.2 (hd hb) hz (sub_nonneg.mpr ht') ht.le (sub_add_cancel 1 t)
      change (1 - t) * F p + t * F z ≤ F y at h
      linarith only [h, mul_le_mul_of_nonneg_left hf ht.le]
    have hsmall : ‖y - p‖ ^ 2 ≤ 4 * ε :=
      (norm_sq_bound y p).trans (hl y (hnear y hy.le) hfy)
    rw [hy] at hsmall
    linarith only [hsmall, hs]
  refine ⟨fun z hz hf ↦ ⟨hbox z hz hf, hl z (hbox z hz hf) hf⟩, ?_⟩
  intro z hz
  rcases le_total (F p) (F z) with hf | hf
  · linarith only [hbasic z (hbox z hz hf), sq_nonneg (z.1 - Z), sq_nonneg (z.2 - X)]
  have h := hbasic p hb
  exact hf.trans (by simpa [p] using h)

end
end Asymptotics.GenBetaRidge
end
