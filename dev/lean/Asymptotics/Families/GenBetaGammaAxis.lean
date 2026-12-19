module

public import Asymptotics.Families.GenBetaGammaJoint

set_option linter.style.header false

/-! # Efficient axis for the generalized beta gamma face

Remove the information projection onto the nuisance space from a unit
increase in squared power. The resulting axis separates the two nested
Gaussian projections, whether the upper shape is held or free.

## Deviations

The axis construction assumes positive definite information. The formulas
describe the limiting quadratic problem.
-/

@[expose] public section
open Real Set RealInnerProductSpace
namespace Asymptotics.GenBetaGamma
noncomputable section

open GenBetaGammaScore (V information)
open Face

private theorem remove_axis {held : Bool} {w x : V} (hw : w 2 = 1)
    (hh : held = true → w 1 = 0) (hx : held = true → x 1 = 0) :
    x - x 2 • w ∈ cone held true := by
  refine ⟨by simp [hw], fun he ↦ by simp [hx he, hh he], fun _ ↦ by simp [hw]⟩

theorem efficient_axis (held : Bool) {A : V →L[ℝ] V} (H : Information A) :
    ∃ w : V, w 2 = 1 ∧ (held = true → w 1 = 0) ∧ 0 < ⟪A w, w⟫ ∧
      ∀ x : V, (held = true → x 1 = 0) → ⟪A w, x⟫ = ⟪A w, w⟫ * x 2 := by
  let e := EuclideanSpace.basisFun (Fin 3) ℝ 2
  obtain ⟨b, hb, hmin⟩ := exists_minimum (cone_closed held true) (by simp [cone]) H (A e)
  let w := e - b
  have hw : w 2 = 1 := by simp [w, e, hb.2.2 rfl]
  have hh (he : held = true) : w 1 = 0 := by simp [w, e, hb.2.1 he]
  have hn : w ≠ 0 := by intro h; simp [h] at hw
  refine ⟨w, hw, hh, (mul_pos H.positive (sq_pos_of_pos (norm_pos_iff.mpr hn))).trans_le
    (H.lower w), ?_⟩
  have hneg (v : V) (hv : v ∈ cone held true) : ⟪A w, v⟫ ≤ 0 := by
    have hm : b + v ∈ cone held true := by
      refine ⟨add_nonneg hb.1 hv.1, fun he ↦ by simp [hb.2.1 he, hv.2.1 he],
        fun _ ↦ by simp [hb.2.2 rfl, hv.2.2 rfl]⟩
    have hi := variational (cone_convex held true) H hb hm hmin
    rw [add_sub_cancel_left, ← map_sub, ← neg_sub e b, map_neg, inner_neg_left] at hi
    exact neg_nonneg.mp hi
  intro x hx
  let v := x - x 2 • w
  have hv : v ∈ cone held true := remove_axis hw hh hx
  have hm : -v ∈ cone held true := by
    refine ⟨by simp [hv.2.2 rfl], fun he ↦ by simp [hv.2.1 he], fun _ ↦ by simp [hv.2.2 rfl]⟩
  have hzero : ⟪A w, v⟫ = 0 := le_antisymm (hneg v hv)
    (by simpa using hneg (-v) hm)
  rw [show v = x - x 2 • w from rfl, inner_sub_right, real_inner_smul_right, mul_comm] at hzero
  exact sub_eq_zero.mp hzero

private theorem profile_square {d : ℝ} (hd : 0 < d) (a : ℝ) :
    let f (u : ℝ) := d * u ^ 2 / 2 - a * u
    let t := max 0 a / d
    (∀ u : ℝ, 0 ≤ u → f t ≤ f u) ∧ 2 * (0 - f t) = (max 0 a) ^ 2 / d := by
  dsimp only
  rcases le_total a 0 with ha | ha
  · rw [max_eq_left ha, zero_div]
    refine ⟨fun u hu ↦ ?_, by ring⟩
    nlinarith [mul_nonneg hd.le (sq_nonneg u), mul_nonpos_of_nonpos_of_nonneg ha hu]
  rw [max_eq_right ha]
  constructor
  · intro u _
    field_simp
    nlinarith [sq_nonneg (d * u - a)]
  field_simp
  ring

variable {q r : ℝ} {held : Bool}
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) (information q r)

theorem projection_formula (H : Information J) {w : V} (hw : w 2 = 1)
    (hh : held = true → w 1 = 0) (hj : 0 < ⟪J w, w⟫)
    (ho : ∀ x : V, (held = true → x 1 = 0) → ⟪J w, x⟫ = ⟪J w, w⟫ * x 2) (z : V) :
    projection held false H z =
      projection held true H z + (max 0 ⟪z, w⟫ / ⟪J w, w⟫) • w ∧
    2 * ((optimum held true H z).2 - (optimum held false H z).2) =
      (max 0 ⟪z, w⟫) ^ 2 / ⟪J w, w⟫ := by
  let b := projection held true H z
  let t := max 0 ⟪z, w⟫ / ⟪J w, w⟫
  let f (u : ℝ) := ⟪J w, w⟫ * u ^ 2 / 2 - ⟪z, w⟫ * u
  have hs (x : V) (hx : x ∈ cone held true) (u : ℝ) :
      criterion J z (x + u • w) = criterion J z x + f u := by
    have hzero : ⟪J w, x⟫ = 0 := by rw [ho x hx.2.1, hx.2.2 rfl, mul_zero]
    simp only [criterion, f, map_add, map_smul, inner_add_left, inner_add_right,
      real_inner_smul_left, real_inner_smul_right, H.symmetric x w, hzero]
    ring
  have hb : b ∈ cone held true ∧ IsMinOn (criterion J z) (cone held true) b :=
    argmax_spec (cone_closed held true) (by simp [cone]) H z
  have ht : b + t • w ∈ cone held false := by
    have ht0 : 0 ≤ t := div_nonneg (le_max_left _ _) hj.le
    refine ⟨by simp [hb.1.2.2 rfl, hw, ht0], fun he ↦ by simp [hb.1.2.1 he, hh he],
      by simp⟩
  obtain ⟨hf, hg⟩ := profile_square hj ⟪z, w⟫
  have hm : IsMinOn (criterion J z) (cone held false) (b + t • w) := by
    intro x hx
    have hy := remove_axis hw hh hx.2.1
    have he := hs _ hy (x 2)
    rw [sub_add_cancel] at he
    change criterion J z (b + t • w) ≤ criterion J z x
    rw [hs b hb.1 t, he]
    exact add_le_add (hb.2 hy) (hf _ hx.1)
  obtain ⟨hp, hmin⟩ := argmax_spec (cone_closed held false) (by simp [cone]) H z
  have he : projection held false H z = b + t • w :=
    argmax_unique (cone_convex held false) H hp ht hmin hm
  refine ⟨he, ?_⟩
  change 2 * (criterion J z b - criterion J z (projection held false H z)) = _
  rw [he, hs b hb.1 t, sub_add_cancel_left]
  simpa only [zero_sub] using hg

end
end Asymptotics.GenBetaGamma
end
