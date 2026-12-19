module

public import Asymptotics.Families.HuberLaplaceLAN
public import Asymptotics.Families.HuberProfile
import Mathlib.Analysis.Convex.SpecificFunctions.Basic

set_option linter.style.header false

/-! # Confining every competitive location and scale pair

On the boundary of a root-n box a score quadratic is negative when
the score is small enough. Convexity of the loss propagates this
exclusion to every more distant pair, including arbitrarily small
positive scales. The interpolation weights are in inverse-scale
coordinates even though the box is in physical units.

## Deviations

Standardized truth. The quadratic bound assumes information at least
the identity in the chosen coordinates.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberFaceScore
noncomputable section

open HuberProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "Mat" => Matrix (Fin 2) (Fin 2) ℝ

theorem radial {g : ℝ → ℝ} (hg : ConvexOn ℝ univ g) (s : IIDSample P ν)
    (n : ℕ) (ω : Ω) {m σ t : ℝ} (hσ : 0 < σ) (ht : t ∈ Icc (0 : ℝ) 1)
    (hh : 0 ≤ sharpGain g s n ω m σ) :
    0 ≤ sharpGain g s n ω (t*m) (1 + t*(σ-1)) := by
  let d := 1 + t*(σ-1)
  have hd : 0 < d := by
    unfold d
    rcases eq_or_lt_of_le ht.1 with h|h
    · simp [← h]
    nlinarith [ht.2]
  let a := (1-t)/d
  let b := t*σ/d
  have ha : 0 ≤ a := div_nonneg (sub_nonneg.mpr ht.2) hd.le
  have hb : 0 ≤ b := div_nonneg (mul_nonneg ht.1 hσ.le) hd.le
  have hab : a+b = 1 := by unfold a b; rw [← add_div,div_eq_iff hd.ne']; unfold d; ring
  have hl := strictConcaveOn_log_Ioi.concaveOn.2 (mem_Ioi.mpr zero_lt_one)
    (mem_Ioi.mpr (inv_pos.mpr hσ)) ha hb hab
  simp only [smul_eq_mul,log_one,mul_zero,zero_add,mul_one,log_inv] at hl
  rw [show a+b*σ⁻¹ = d⁻¹ by unfold a b; field_simp; ring,log_inv] at hl
  refine (mul_nonneg hb hh).trans ?_
  unfold sharpGain
  rw [Finset.mul_sum]
  apply Finset.sum_le_sum
  intro i _
  let x := s.obs i ω
  have h := hg.2 (mem_univ x) (mem_univ ((x-m)/σ)) ha hb hab
  simp only [smul_eq_mul] at h
  rw [show a*x+b*((x-m)/σ) = (x-t*m)/d by unfold a b; field_simp; ring] at h
  change b * (-log σ - g ((x-m)/σ) + g x) ≤ -log d - g ((x-t*m)/d) + g x
  linarith only [hl,h,congrArg (fun y ↦ y*g x) hab]

def Dominates (J : Mat) :=
  ∀ h : V, ‖h‖ ^ 2 ≤ ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) J h,h⟫

theorem laplace_dominates : Dominates laplaceInfo := by
  intro h
  simp [laplaceInfo]

theorem normal_dominates : Dominates normalInfo := by
  intro h
  rw [real_inner_comm, Matrix.inner_toEuclideanCLM, ← real_inner_self_eq_norm_sq]
  simp only [inner_self_eq_norm_sq_to_K, EuclideanSpace.norm_eq, norm_eq_abs, sq_abs,
    Fin.sum_univ_two, Fin.isValue, RCLike.ofReal_real_eq_id, id_eq, dotProduct, Matrix.mulVec,
    normalInfo, Matrix.diagonal_apply_eq, Matrix.cons_val_zero, one_mul, ne_eq, zero_ne_one,
    not_false_eq_true, Matrix.diagonal_apply_ne, zero_mul, add_zero, one_ne_zero,
    Matrix.cons_val_one, Matrix.cons_val_fin_one, zero_add]
  rw [sq_sqrt (by positivity)]
  nlinarith [sq_nonneg (h 1)]

private theorem low {J : Mat} (hJ : Dominates J) {K : ℝ} (hk : 0 < K)
    {z v : V} (hz : ‖z‖ ≤ K) (hv : 2 * K + 2 ≤ ‖v‖) :
    quadratic J z v ≤ -1 := by
  have h := ((le_abs_self _).trans (abs_real_inner_le_norm z v)).trans
    (mul_le_mul_of_nonneg_right hz (norm_nonneg _))
  unfold quadratic
  nlinarith [hJ v,mul_le_mul_of_nonneg_right hv (norm_nonneg v)]

theorem outside {g : ℝ → ℝ} (hg : ConvexOn ℝ univ g) (s : IIDSample P ν)
    {J : Mat} (hJ : Dominates J) {K : ℝ} (hk : 0 < K)
    {z : V} (hz : ‖z‖ ≤ K) {n : ℕ} (hn : 0 < n) (ω : Ω)
    (he : ¬ ∃ m σ : ℝ, |m| ≤ (2*K+2) / sqrt n ∧ |σ-1| ≤ (2*K+2) / sqrt n ∧
      1 ≤ |sharpGain g s n ω m σ - quadratic J z (localParam n m σ)|)
    {m σ : ℝ} (hσ : 0 < σ) (hh : 0 ≤ sharpGain g s n ω m σ) :
    |m| ≤ (2*K+2) / sqrt n ∧ |σ-1| ≤ (2*K+2) / sqrt n := by
  have hs : 0 < sqrt n := by positivity
  let r := (2*K+2) / sqrt n
  let M := max |m| |σ-1|
  change |m| ≤ r ∧ |σ-1| ≤ r
  rw [← max_le_iff]
  by_contra! h
  have hM : 0 < M := lt_trans (show 0 < r by unfold r; positivity) h
  let t := r/M
  have ht : t ∈ Icc (0:ℝ) 1 :=
    ⟨by unfold t r; positivity,(div_le_one hM).mpr h.le⟩
  let d := 1 + t*(σ-1)
  have eq : max |t*m| |d-1| = r := by
    unfold d
    rw [add_sub_cancel_left,abs_mul,abs_mul,abs_of_nonneg ht.1,
      ← mul_max_of_nonneg _ _ ht.1]
    exact div_mul_cancel₀ _ hM.ne'
  have hv : 2*K+2 ≤ ‖localParam n (t*m) d‖ := by
    let v := localParam n (t*m) d
    have h0 := PiLp.norm_apply_le v 0
    have h1 := PiLp.norm_apply_le v 1
    simp only [v,localParam,WithLp.ofLp_toLp,Matrix.cons_val_zero,Matrix.cons_val_one,
      Matrix.cons_val_fin_one,norm_eq_abs,abs_mul,abs_of_pos hs] at h0 h1
    have hh' := max_le h0 h1
    rw [← mul_max_of_nonneg _ _ hs.le,← abs_mul,eq,show sqrt n * r = 2*K+2 by
      unfold r; field_simp] at hh'
    exact hh'
  obtain ⟨hm,hd⟩ := max_le_iff.mp eq.le
  apply he
  refine ⟨_,_,hm,hd,le_trans ?_ (le_abs_self _)⟩
  have hr : 0 ≤ sharpGain g s n ω (t*m) d := radial hg s n ω hσ ht hh
  linarith only [hr,low hJ hk hz hv]

end
end Asymptotics.HuberFaceScore
end
