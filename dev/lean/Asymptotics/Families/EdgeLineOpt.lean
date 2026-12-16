module

public import Asymptotics.Families.EdgeBoundFamilies

set_option linter.style.header false

/-! # Quadratic optimization along the free shape direction

The regular displacement is a scalar multiple of a tangent vector with
unit shape coordinate. At the lower shape bound the line becomes an
inward ray. The loss along positive increments distinguishes strict
contact from a tie.

## Deviations

These are deterministic statements about the limiting quadratic.
The interior test requires comparisons for every increment in [0, 1].
-/

@[expose] public section

open RealInnerProductSpace Set
namespace Asymptotics.ThinEdge

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "M" => Matrix (Fin 2) (Fin 2) ℝ

noncomputable def lineInfo (J : M) (q : JointParam) := ⟪op J q, q⟫

noncomputable def lineStep (v m : ℝ) (J : M) (q z : JointParam) : ℝ :=
  if v = m then max 0 (⟪z, q⟫ / lineInfo J q) else ⟪z, q⟫ / lineInfo J q

theorem continuous_lineStep (v m : ℝ) (J : M) (q : JointParam) :
    Continuous (lineStep v m J q) := by
  unfold lineStep
  by_cases h : v = m <;> simp only [h, ↓reduceIte] <;> fun_prop

theorem lineStep_feasible (v m : ℝ) (J : M) (q z : JointParam) :
    v = m → 0 ≤ lineStep v m J q z := by
  intro hv
  rw [lineStep, ite_eq_left hv]
  exact le_max_left _ _

theorem jointQuad_smul (J : M) (z q : JointParam) (t : ℝ) :
    jointQuad J z (t • q) = t * ⟪z, q⟫ - t ^ 2 * lineInfo J q / 2 := by
  rw [jointQuad, map_smul, real_inner_smul_left, real_inner_smul_right,
    real_inner_smul_right, lineInfo]
  ring

variable {v m t : ℝ} {J : M} {q z : JointParam}

theorem lineInfo_pos (hJ : J.PosDef) (hq : q 1 = 1) : 0 < lineInfo J q := by
  have hn : q ≠ 0 := by
    rintro rfl
    exact zero_ne_one hq
  exact (mul_pos (Face.matrixInformation hJ).positive
    (sq_pos_of_pos (norm_pos_iff.mpr hn))).trans_le ((Face.matrixInformation hJ).lower q)

theorem lineStep_zero (hJ : J.PosDef) (hq : q 1 = 1) (hv : v = m) :
    lineStep v m J q z = 0 ↔ ⟪z, q⟫ ≤ 0 := by
  rw [lineStep, ite_eq_left hv, max_eq_left_iff, div_le_iff₀ (lineInfo_pos hJ hq), zero_mul]

private theorem lineStep_cases (hJ : J.PosDef) (hq : q 1 = 1) :
    lineStep v m J q z * lineInfo J q = ⟪z, q⟫ ∨
      v = m ∧ lineStep v m J q z = 0 ∧ ⟪z, q⟫ ≤ 0 := by
  have hp := lineInfo_pos hJ hq
  by_cases hv : v = m
  · rcases le_total ⟪z, q⟫ 0 with h | h
    · exact Or.inr ⟨hv, (lineStep_zero hJ hq hv).mpr h, h⟩
    left
    rw [lineStep, ite_eq_left hv, max_eq_right (div_nonneg h hp.le), div_mul_cancel₀ _ hp.ne']
  left
  rw [lineStep, ite_eq_right hv, div_mul_cancel₀ _ hp.ne']

theorem lineStep_gain (hJ : J.PosDef) (hq : q 1 = 1) (v m : ℝ) (z : JointParam) :
    jointQuad J z (lineStep v m J q z • q) =
      lineStep v m J q z ^ 2 * lineInfo J q / 2 := by
  rw [jointQuad_smul]
  rcases lineStep_cases (v := v) (m := m) (z := z) hJ hq with he | ⟨_, he, _⟩
  · rw [← he]
    ring
  simp [he]

theorem lineStep_components (hJ : J.PosDef) (hq : q 1 = 1) (ht : v = m → 0 ≤ t)
    {a b : ℝ} (hab : a ≤ b)
    (hrev : b + jointQuad J z (lineStep v m J q z • q) ≤ a + jointQuad J z (t • q)) :
    b ≤ a ∧ t = lineStep v m J q z := by
  have he : t = lineStep v m J q z := by
    by_contra hn
    have hp := mul_pos (sq_pos_of_ne_zero (sub_ne_zero.mpr hn)) (lineInfo_pos hJ hq)
    rw [lineStep_gain hJ hq, jointQuad_smul] at hrev
    rcases lineStep_cases (v := v) (m := m) (z := z) hJ hq with he | ⟨hv, he, hz⟩
    · rw [← he] at hrev
      linarith only [hp, hab, hrev]
    rw [he] at hrev hp
    linarith only [hp, hab, hrev, mul_nonpos_of_nonneg_of_nonpos (ht hv) hz]
  rw [he] at hrev
  exact ⟨le_of_add_le_add_right hrev, he⟩

/-- Under a strictly negative score the loss from moving into the ray
has a linear term, contradicting any quadratic upper bound. -/
theorem lineStep_interior (hJ : J.PosDef) (hq : q 1 = 1) (hv : v = m) {C : ℝ}
    (h : ∀ u ∈ Icc (0 : ℝ) 1, jointQuad J z (lineStep v m J q z • q) - C * u ^ 2 ≤
      jointQuad J z ((lineStep v m J q z + u) • q)) :
    0 ≤ ⟪z, q⟫ := by
  by_contra! hn
  let d := C - lineInfo J q / 2
  let u := min 1 (-⟪z, q⟫ / (|d| + 1))
  have hu : 0 < u := lt_min one_pos (div_pos (neg_pos.mpr hn) (by positivity))
  have hle : u * (|d| + 1) ≤ -⟪z, q⟫ :=
    (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have hlt : u * d < -⟪z, q⟫ := by
    linarith only [hle, hu, mul_le_mul_of_nonneg_left (le_abs_self d) hu.le]
  have hh := h u ⟨hu.le, min_le_left _ _⟩
  rw [(lineStep_zero hJ hq hv).mpr hn.le, zero_add, jointQuad_smul, jointQuad_smul] at hh
  have hs := mul_lt_mul_of_pos_left hlt hu
  unfold d at hs
  linarith only [hs, hh]

end Asymptotics.ThinEdge
