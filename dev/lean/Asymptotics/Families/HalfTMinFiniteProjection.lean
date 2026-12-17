module

public import Asymptotics.Families.HalfTMinFinite
import Mathlib.LinearAlgebra.Matrix.PosDef

set_option linter.style.header false

/-!
# Stability of the two-coordinate finite half-t projection

Work in log scale and reciprocal degrees of freedom. At the Cauchy
bound the second displacement must be nonpositive. If the scale is
held its displacement is zero and there is no score residualization.

## Deviations

A deterministic perturbation theorem. The stochastic expansions and
the absence of mass at a zero efficient score require separate proofs.
-/

@[expose] public section
open Real
namespace Asymptotics.HalfTMin

local notation "E" => EuclideanSpace ℝ (Fin 2)
local notation "Mat" => Matrix (Fin 2) (Fin 2) ℝ

noncomputable def slope (hold : Bool) (I : Mat) : ℝ :=
  if hold then 0 else I 1 0 / I 0 0

noncomputable def efficient (hold : Bool) (I : Mat) (z : E) : ℝ :=
  z 1 - slope hold I * z 0

noncomputable def projected (hold active : Bool) (I : Mat) (z : E) : ℝ × ℝ :=
  let v := (if active then min 0 (efficient hold I z) else efficient hold I z) /
    (I 1 1 - slope hold I * I 0 1)
  (if hold then 0 else (z 0 - I 0 1 * v) / I 0 0, v)

theorem continuous_efficient (hold : Bool) (I : Mat) : Continuous (efficient hold I) :=
  (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).sub
    (continuous_const.mul (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0))

theorem continuous_projected (hold active : Bool) (I : Mat) :
    Continuous (projected hold active I) := by
  have he := continuous_efficient hold I
  have hz := PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0
  have hv : Continuous (fun z ↦
      (if active then min 0 (efficient hold I z) else efficient hold I z) /
      (I 1 1 - slope hold I * I 0 1)) := by
    apply Continuous.div_const
    cases active
    · exact he
    · exact continuous_const.min he
  apply Continuous.prodMk _ hv
  cases hold
  · exact (hz.sub (continuous_const.mul hv)).div_const _
  · exact continuous_const

/-- Residual information for the shape, equal to the Schur complement
when the scale is free. -/
theorem efficient_info_pos (hold : Bool) {I : Mat} (hI : I.PosDef) :
    0 < I 1 1 - slope hold I * I 0 1 := by
  cases hold
  · have ha : 0 < I 0 0 := hI.diag_pos
    have hd := hI.det_pos
    rw [Matrix.det_fin_two] at hd
    simp only [slope,Bool.false_eq_true,ite_false]
    field_simp
    linarith
  · simpa [slope] using (hI.diag_pos (i := 1))

/-- After eliminating the free coordinates only a one-dimensional
complementarity system remains. The decision is exact outside a band
whose width equals the residual bound. -/
theorem scalar_projection_bound (active : Bool) {d z v t η : ℝ} (hd : 0 < d)
    (ht : 0 ≤ t) (hf : active = false → t = 0)
    (hv : active = true → v ≤ 0) (hi : v < 0 → t = 0)
    (hr : |t - z + d * v| ≤ η) :
    |v - (if active then min 0 z else z) / d| ≤ η / d ∧
      (active = true → η < |z| → (v = 0 ↔ 0 ≤ z)) := by
  obtain ⟨hl,hu⟩ := abs_le.mp hr
  constructor
  · rw [le_div_iff₀ hd, ← abs_of_pos hd, ← abs_mul, abs_of_pos hd]
    rw [sub_mul,div_mul_cancel₀ _ hd.ne', mul_comm v d]
    apply abs_le.mpr
    cases active with
    | false =>
      simp only [Bool.false_eq_true,ite_false]
      specialize hf rfl
      constructor <;> linarith
    | true =>
      specialize hv rfl
      simp only [ite_true]
      rcases hv.eq_or_lt with h | h
      · rw [h,mul_zero] at hl hu ⊢
        rcases le_total 0 z with hz | hz
        · rw [min_eq_left hz]
          constructor <;> linarith
        · rw [min_eq_right hz]
          constructor <;> linarith
      · specialize hi h
        have hn := mul_neg_of_pos_of_neg hd h
        rcases le_total 0 z with hz | hz
        · rw [min_eq_left hz]
          constructor <;> linarith
        · rw [min_eq_right hz]
          constructor <;> linarith
  · intro ha hz
    specialize hv ha
    constructor
    · rintro rfl
      by_contra! hn
      rw [abs_of_neg hn] at hz
      linarith
    · intro hn
      rw [abs_of_nonneg hn] at hz
      by_contra h
      have hv' := lt_of_le_of_ne hv h
      linarith [hi hv',mul_neg_of_pos_of_neg hd hv']

private theorem reduced_error (hold : Bool) {I : Mat} (hI : I.PosDef)
    (z : E) (u v g t ε : ℝ) (hu : hold = true → u = 0) (hg : hold = false → g = 0)
    (hr₀ : |g - z 0 + (I 0 0 * u + I 0 1 * v)| ≤ ε)
    (hr₁ : |t - z 1 + (I 1 0 * u + I 1 1 * v)| ≤ ε) :
    |t - efficient hold I z + (I 1 1 - slope hold I * I 0 1) * v| ≤
      (1 + |slope hold I|) * ε := by
  have he : t - efficient hold I z + (I 1 1 - slope hold I * I 0 1) * v =
      t - z 1 + (I 1 0 * u + I 1 1 * v) -
      slope hold I * (g - z 0 + (I 0 0 * u + I 0 1 * v)) := by
    unfold efficient slope
    cases hold
    · have ha : 0 < I 0 0 := hI.diag_pos
      rw [hg rfl]
      simp only [Bool.false_eq_true,ite_false]
      field_simp
      ring
    · simp [hu rfl]
  rw [he,add_mul,one_mul]
  exact (abs_sub _ _).trans (add_le_add hr₁ (by
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_left hr₀ (abs_nonneg _)))

private theorem scale_error (hold : Bool) {I : Mat} (hI : I.PosDef)
    (z : E) (u v g ε w K : ℝ) (hε : 0 ≤ ε)
    (hu : hold = true → u = 0) (hg : hold = false → g = 0)
    (hr₀ : |g - z 0 + (I 0 0 * u + I 0 1 * v)| ≤ ε)
    (hK : 0 < K) (hw : |v - w| ≤ K * ε) :
    |u - (if hold then 0 else (z 0 - I 0 1 * w) / I 0 0)| ≤
      ((1 + |I 0 1| * K) / I 0 0) * ε := by
  have ha : 0 < I 0 0 := hI.diag_pos
  cases hold
  · simp only [Bool.false_eq_true,ite_false]
    rw [div_mul_eq_mul_div, le_div_iff₀ ha]
    have he : (u - (z 0 - I 0 1 * w) / I 0 0) * I 0 0 =
        (g - z 0 + (I 0 0 * u + I 0 1 * v)) - I 0 1 * (v - w) := by
      rw [hg rfl,sub_mul,div_mul_cancel₀ _ ha.ne']
      ring
    rw [← abs_of_pos ha, ← abs_mul,abs_of_pos ha,he,add_mul,one_mul,mul_assoc]
    exact (abs_sub _ _).trans (add_le_add hr₀ (by
      rw [abs_mul]
      exact mul_le_mul_of_nonneg_left hw (abs_nonneg _)))
  · simp only [ite_true,hu rfl, sub_zero,abs_zero]
    positivity

/-- Simultaneous Lipschitz control of both fitted coordinates and exact
identification of the active face away from the efficient-score strip.
The same constant works for all score vectors and residual sizes. -/
theorem finite_projection_bound (hold active : Bool) {I : Mat} (hI : I.PosDef) :
    ∃ C : ℝ, 0 < C ∧ ∀ (z : E) (u v g t ε : ℝ), 0 ≤ ε →
      (hold = true → u = 0) → (hold = false → g = 0) → 0 ≤ t →
      (active = false → t = 0) → (active = true → v ≤ 0) → (v < 0 → t = 0) →
      |g - z 0 + (I 0 0 * u + I 0 1 * v)| ≤ ε →
      |t - z 1 + (I 1 0 * u + I 1 1 * v)| ≤ ε →
      dist (u,v) (projected hold active I z) ≤ C * ε ∧
      (active = true → C * ε < |efficient hold I z| → (v = 0 ↔ 0 ≤ efficient hold I z)) := by
  let d := I 1 1 - slope hold I * I 0 1
  let B := 1 + |slope hold I|
  let K := B / d
  let J := (1 + |I 0 1| * K) / I 0 0
  let C := B + K + J
  have ha : 0 < I 0 0 := hI.diag_pos
  have hd : 0 < d := efficient_info_pos hold hI
  have hB : 0 < B := by unfold B; positivity
  have hK : 0 < K := div_pos hB hd
  have hJ : 0 < J := by unfold J; positivity
  refine ⟨C,by unfold C; positivity,?_⟩
  intro z u v g t ε hε hu hg ht hf hv hi hr₀ hr₁
  let w := (if active then min 0 (efficient hold I z) else efficient hold I z) / d
  have hr := reduced_error hold hI z u v g t ε hu hg hr₀ hr₁
  have hp := scalar_projection_bound active hd ht hf hv hi hr
  have hw : |v - w| ≤ K * ε := by
    unfold K
    rw [div_mul_eq_mul_div]
    exact hp.1
  have hx := scale_error hold hI z u v g ε w K hε hu hg hr₀ hK hw
  have hscale {a : ℝ} (h : a ≤ C) := mul_le_mul_of_nonneg_right h hε
  constructor
  · rw [Prod.dist_eq, Real.dist_eq, Real.dist_eq, max_le_iff]
    exact ⟨hx.trans (hscale (a := J) (by unfold C; linarith only [hB,hK])),
      hw.trans (hscale (a := K) (by unfold C; linarith only [hB,hJ]))⟩
  · intro hactive haway
    exact hp.2 hactive ((hscale (a := B) (by unfold C; linarith only [hK,hJ])).trans_lt haway)

#print axioms continuous_projected
#print axioms finite_projection_bound

end Asymptotics.HalfTMin
