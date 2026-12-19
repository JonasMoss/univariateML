module

public import Asymptotics.Families.SkewTSymTaylorIntegral
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-! # Joint and conditional Student log increments

The same translated kernel estimate can start at either endpoint.
This keeps the polynomial in the natural variable for each endpoint.

## Deviations

All parameters and trial points belong to the local direct box.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory
namespace Asymptotics.SkewTSym
noncomputable section
open Twopiece3NormalDirect Supp3STDirectLip SkewStudentNormalCDF
open SkewTFace StudentConditionalTail Face.Lines
local notation "p₀" => Singular.SkewNormal.truth

open Singular.SkewNormal (directDomain)
variable {p : N} {q r : V}

def cond (x : ℝ) (r : V) (y : ℝ) :=
  kernelExt (dfArg r) y / ordinaryCDFExt (dfArg r) (cut x r)

def complete (x : ℝ) (r : V) (y : ℝ) := baseLog x r + log (kernelExt (dfArg r) y)

def shifted (x : ℝ) (q r : V) (y : ℝ) := y + (cut x r - cut x q)

theorem cond_pos (hp : p ∈ directDomain) (hq : q ∈ lineBox p) (x y : ℝ) :
    0 < cond x q y :=
  div_pos (exp_pos _) (Twopiece3StudentMills.mills_linear (df_mem hp hq) _).1

theorem cond_log (hp : p ∈ directDomain) (hq : q ∈ lineBox p) (x y : ℝ) :
    log (cond x q y) = complete x q y - ell x q := by
  rw [cond, log_div (show kernelExt _ y ≠ 0 from (exp_pos _).ne')
    (Twopiece3StudentMills.mills_linear (df_mem hp hq) _).1.ne', complete, decompose hp hq]
  ring

theorem direct_variation (hp : p ∈ directDomain) :
    ∃ C ≥ (0 : ℝ), ∀ x q r, q ∈ lineBox p → r ∈ lineBox p →
      |ell x q - ell x r| ≤ C * (1 + x ^ 2) ^ 13 * ‖q - r‖ := by
  have hA : 1 ≤ localBound p := by
    unfold localBound
    linarith [abs_nonneg (p 0), abs_nonneg (p 1), abs_nonneg (p 2)]
  obtain ⟨C, hc, H⟩ := polynomial_box_lipschitz (half_pos hp) hA
  refine ⟨C, hc, fun x q r hq hr ↦ ?_⟩
  obtain ⟨q1, _, q0, q2, q3⟩ := local_box hp hq.2
  obtain ⟨r1, _, r0, r2, r3⟩ := local_box hp hr.2
  exact H x q r hq.1 hr.1 q1 r1 q0 r0 q2 r2 (q3.trans (by norm_num)) (r3.trans (by norm_num))

theorem kernel_polynomial (hp : p ∈ directDomain) (w : V) :
    ∃ C ≥ (0 : ℝ), ∃ k : ℕ, ∀ q ∈ lineBox p, ∀ x y : ℝ, ∃ d A B : ℝ,
      A + B ^ 2 ≤ C * ((1 + x ^ 2) * (1 + y ^ 2)) ^ k ∧ 0 ≤ A ∧
      ∀ t : ℝ, q + t • w ∈ lineBox p →
        let r := q + t • w
        let z := shifted x q r y
        |complete x r z - complete x q y - d * t| ≤ A * t ^ 2 ∧
        |log (cond x r z) - log (cond x q y)| ≤ B * |t| := by
  obtain ⟨A, hA, ha⟩ := (base_jet hp w).add (latent_jet hp w)
  obtain ⟨D, hd, H⟩ := direct_variation hp
  let L := lines p w
  let B (i : Index p) := A i + D * ‖w‖ * L.weight i ^ 13
  have hB : L.Major B :=
    hA.add ((Major.const (mul_nonneg hd (norm_nonneg w))).mul ((Major.weight L).pow 13))
  obtain ⟨C, hc, k, h⟩ := (hA.add (hB.pow 2)).2
  refine ⟨C, hc, k, fun q hq x y ↦ ?_⟩
  let i : Index p := ⟨x, y, q, hq⟩
  obtain ⟨d, he⟩ := ha i
  refine ⟨d, A i, B i, h i, hA.1 i, fun t ht ↦ ?_⟩
  have hj := he t ht
  simp only [trial, latent, zero_smul, add_zero, sub_self] at hj
  dsimp only
  refine ⟨hj.2.2, ?_⟩
  rw [cond_log hp ht, cond_log hp hq, sub_sub_sub_comm]
  refine (abs_sub _ _).trans ((add_le_add hj.2.1 (H _ _ _ ht hq)).trans ?_)
  rw [add_sub_cancel_left, norm_smul, Real.norm_eq_abs]
  unfold B
  rw [add_mul]
  refine add_le_add le_rfl ?_
  have hW : 1 + x ^ 2 ≤ L.weight i :=
    le_mul_of_one_le_right (by positivity) (le_add_of_nonneg_right (sq_nonneg y))
  have hw := mul_le_mul_of_nonneg_left
    (pow_le_pow_left₀ (by positivity : 0 ≤ 1 + x ^ 2) hW 13) hd
  exact (mul_le_mul_of_nonneg_right hw (by positivity : 0 ≤ |t| * ‖w‖)).trans_eq (by ring)

theorem corrected_polynomial (hp : p ∈ directDomain) (w : V) :
    ∃ C ≥ (0 : ℝ), ∃ k : ℕ, ∀ q ∈ lineBox p, ∀ x y : ℝ, ∃ d : ℝ,
      ∀ t > 0, q + t • w ∈ lineBox p →
        let r := q + t • w
        let z := shifted x q r y
        |corrected (cond x q y) (cond x r z) (ell x r - ell x q) t - d| ≤
          (cond x q y * (C * ((1 + x ^ 2) * (1 + y ^ 2)) ^ k) +
           cond x r z * (C * ((1 + x ^ 2) * (1 + z ^ 2)) ^ k)) * t := by
  obtain ⟨C, hc, k, H⟩ := kernel_polynomial hp w
  refine ⟨C, hc, k, fun q hq x y ↦ ?_⟩
  obtain ⟨d, A, B, hB, _, h⟩ := H q hq x y
  refine ⟨cond x q y * d, fun t ht hr ↦ ?_⟩
  let r := q + t • w
  let z := shifted x q r y
  obtain ⟨_, A', B', hB', hA', h'⟩ := H r hr x z
  have heq : r + -t • w = q := by simp [r]
  have hk := (h' (-t) (by rwa [heq])).2
  have hy : shifted x r q z = y := by unfold z shifted; ring
  rw [heq, hy, abs_neg, abs_of_pos ht, abs_sub_comm] at hk
  obtain ⟨h₁, h₂⟩ := h t hr
  have he : log (cond x r z) - log (cond x q y) =
      complete x r z - complete x q y - (ell x r - ell x q) := by
    rw [cond_log hp hr, cond_log hp hq]
    ring
  rw [abs_of_pos ht, he] at h₂
  rw [he] at hk
  have h0 := cond_pos hp hq x y
  have h1 := cond_pos hp hr x z
  exact (corrected_bound h0 h1 ht he h₁ h₂ hk).trans
    (mul_le_mul_of_nonneg_right (add_le_add (mul_le_mul_of_nonneg_left hB h0.le)
      (mul_le_mul_of_nonneg_left ((le_add_of_nonneg_left hA').trans hB') h1.le)) ht.le)

end
end Asymptotics.SkewTSym
end
