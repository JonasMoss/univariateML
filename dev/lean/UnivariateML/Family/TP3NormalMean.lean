module

public import UnivariateML.Family.SG3MeanShape
public import UnivariateML.Generic.TP3Candidates
public import Mathlib.Analysis.SpecialFunctions.Gamma.Deligne
public import Mathlib.Analysis.Real.Pi.Bounds
public import Mathlib.Algebra.BigOperators.Group.Finset.Sigma
public import Mathlib.Data.Fintype.BigOperators

-- Unfold the public likelihood chart without naming implementation helpers.
import all UnivariateML.Family.SG3MeanShape

@[expose] public section

/-! At power two the fixed-mean skew GED chart is a two-piece normal,
with Gaussian side scales equal to the GED side widths divided by
`sqrt 2`. The variables are inverse total width and signed skew. -/

namespace UnivariateML.TP3NormalMean

open Set Filter Real
open scoped Topology

private theorem smooth {n : ℕ} (x : Fin n → ℝ) (μ : ℝ)
    {y : ℝ × ℝ} (hy : y.2 ∈ Ioo (-1 : ℝ) 1) :
    DifferentiableAt ℝ (SG3MeanShape.height x μ 2) y := by
  unfold SG3MeanShape.height
  change DifferentiableAt ℝ (fun a : ℝ × ℝ ↦
    (a.1 / Gamma (1 + 1 / (2 : ℝ))) ^ n *
      ∏ i : Fin n × Bool, SG3HalfTrace.side 2
        ((if i.2 then 1 else -1) * ((x i.1 - μ) * a.1 + TwoPieceSGED.halfMoment 2 * a.2))
        ((1 + (if i.2 then 1 else -1) * a.2) / 2)) y
  apply DifferentiableAt.fun_mul (by fun_prop)
  apply TP3Candidates.differentiableAt_finiteProduct
  rintro ⟨i,b⟩
  apply TP3Candidates.side_differentiableAt
  · fun_prop
  · fun_prop
  · rcases hy with ⟨hy₁, hy₂⟩
    cases b <;> simp <;> linarith

/-- Finite stationary heights are compared with all supported widths
on both half-normal faces. The set equality retains every winning point. -/
theorem criterion_maximizers {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    let F := SG3MeanShape.height x μ 2
    let D := Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
    let face := fun v ↦ ∀ u > 0, F (u, 1) ≤ v ∧ F (u, -1) ≤ v
    ((∃ y ∈ D, IsMaxOn F D y) ↔
      (∃ i, x i ≠ μ) ∧ ∃ y ∈ D, fderiv ℝ F y = 0 ∧ face (F y)) ∧
    (∀ y ∈ D, DifferentiableAt ℝ F y) ∧
    {y | y ∈ D ∧ IsMaxOn F D y} =
      {y | y ∈ D ∧ (∃ i, x i ≠ μ) ∧ fderiv ℝ F y = 0 ∧ face (F y) ∧
        ∀ a ∈ D, fderiv ℝ F a = 0 → F a ≤ F y} := by
  intro F D face
  have hc := SG3MeanShape.attained_iff hn x μ (by norm_num : (0 : ℝ) < 2)
  let eligible := fun v ↦ (∃ i, x i ≠ μ) ∧ face v
  have hcmp : (∃ y ∈ D, IsMaxOn F D y) ↔ ∃ y ∈ D, eligible (F y) := by
    constructor
    · intro h
      obtain ⟨hne, y, hy, hf⟩ := hc.mp h
      exact ⟨y, hy, hne, hf⟩
    · rintro ⟨y, hy, hne, hf⟩
      exact hc.mpr ⟨hne, y, hy, hf⟩
  have h := TP3Candidates.stationaryComparison (face := eligible)
    (isOpen_Ioi.prod isOpen_Ioo) hcmp (by
      intro y hy hm
      obtain ⟨a, ha, hne, hf⟩ := hcmp.mp ⟨y, hy, hm⟩
      exact ⟨hne, fun u hu ↦ ⟨(hf u hu).1.trans (hm ha), (hf u hu).2.trans (hm ha)⟩⟩)
  constructor
  · rw [h.1]
    constructor
    · rintro ⟨y, hy, hd, hne, hf⟩
      exact ⟨hne, y, hy, hd, hf⟩
    · rintro ⟨hne, y, hy, hd, hf⟩
      exact ⟨y, hy, hd, hne, hf⟩
  · refine ⟨fun y hy ↦ smooth x μ hy.2, ?_⟩
    rw [h.2]
    ext y
    change (_ ∧ _ ∧ (_ ∧ _) ∧ _) ↔ (_ ∧ _ ∧ _ ∧ _ ∧ _)
    tauto

private theorem halfMoment_sq :
    TwoPieceSGED.halfMoment 2 ^ 2 = 1 / π := by
  norm_num [TwoPieceSGED.halfMoment, Gamma_one_half_eq, div_pow, sq_sqrt pi_pos.le]

private theorem constant_face {n : ℕ} (hn : 0 < n) (c μ : ℝ) (hc : c ≠ μ) :
    let F := SG3MeanShape.height (fun _ : Fin n ↦ c) μ 2
    let k := TwoPieceSGED.halfMoment 2
    let u₀ := k / |c - μ|
    let b := if μ < c then true else false
    let s : ℝ := if b then 1 else -1
    ∀ u > 0, ∀ z ∈ Ioo (-1 : ℝ) 1, F (u,z) < F (u₀,-s) := by
  classical
  intro F k u₀ b s u hu z hz
  let d := |c - μ|
  let G := Gamma (1 + 1 / (2 : ℝ))
  have hk : 0 < k := div_pos (Gamma_pos_of_pos (by norm_num))
    (Gamma_pos_of_pos (by norm_num))
  have hd : 0 < d := abs_pos.mpr (sub_ne_zero.mpr hc)
  have hG : 0 < G := Gamma_pos_of_pos (by norm_num)
  have h₀ : 0 < u₀ := div_pos hk hd
  have hs : s ^ 2 = 1 := by cases hb : b <;> simp [s, hb]
  have hsd : c - μ = s * d := by
    rcases lt_or_gt_of_ne hc with h | h
    · simp [s, b, d, h.not_gt, abs_of_neg (sub_neg.mpr h)]
    · simp [s, b, d, h, abs_of_pos (sub_pos.mpr h)]
  have hzero : (c - μ) * u₀ + k * (-s) = 0 := by
    rw [hsd]
    dsimp [u₀]
    change s * d * (k / d) + k * -s = 0
    field_simp [hd.ne']
    ring
  have hface : F (u₀, -s) = (u₀ / G) ^ n := by
    unfold F SG3MeanShape.height
    change (u₀ / G) ^ n * ∏ i : Fin n × Bool,
      SG3HalfTrace.side 2 ((if i.2 then 1 else -1) * ((c - μ) * u₀ + k * -s))
        ((1 + (if i.2 then 1 else -1) * -s) / 2) = _
    simp only [hzero, mul_zero,
      SG3HalfTrace.side_eq_one (by norm_num : (0 : ℝ) < 2) (r := 0) le_rfl,
      Finset.prod_const_one, mul_one]
  rw [hface]
  let w := (1 + s * z) / 2
  have hw : 0 < w := by
    rcases hz with ⟨h₁, h₂⟩
    cases hb : b <;> simp [w, s, hb] <;> linarith
  have hw₁ : w < 1 := by
    rcases hz with ⟨h₁, h₂⟩
    cases hb : b <;> simp [w, s, hb] <;> linarith
  let r := s * ((c - μ) * u + k * z)
  have hr : r = d * u - k + 2 * k * w := by
    dsimp [r, w]
    rw [hsd]
    linear_combination d * u * hs
  let q := SG3HalfTrace.side 2 r w
  have hstrong : F (u,z) ≤ (u / G * q) ^ n := by
    unfold F SG3MeanShape.height
    let a : Bool → ℝ := fun j ↦
      SG3HalfTrace.side 2 ((if j then 1 else -1) * ((c - μ) * u + k * z))
        ((1 + (if j then 1 else -1) * z) / 2)
    change (u / G) ^ n * (∏ i : Fin n × Bool, a i.2) ≤ _
    rw [← Finset.univ_product_univ, Finset.prod_product, mul_pow]
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    rw [← show (∏ _ : Fin n, q) = q ^ n by simp]
    apply Finset.prod_le_prod₀
    · intro i _
      exact Finset.prod_nonneg (fun j _ ↦ SG3HalfTrace.side_nonneg _ _ _)
    · intro i _
      change (∏ j, a j) ≤ a b
      rw [Fintype.prod_bool]
      have hle (j : Bool) : a j ≤ 1 := SG3HalfTrace.side_le_one _ _ _
      have hn₀ (j : Bool) : 0 ≤ a j := SG3HalfTrace.side_nonneg _ _ _
      cases b
      · simpa only [one_mul] using mul_le_mul_of_nonneg_right (hle true) (hn₀ false)
      · simpa only [mul_one] using mul_le_mul_of_nonneg_left (hle false) (hn₀ true)
  rcases lt_or_ge u u₀ with hlt | hge
  · apply hstrong.trans_lt
    apply pow_lt_pow_left₀ _ (mul_nonneg (div_pos hu hG).le
      (SG3HalfTrace.side_nonneg _ _ _)) hn.ne'
    calc
      _ ≤ u / G := by
        simpa only [mul_one] using mul_le_mul_of_nonneg_left
          (SG3HalfTrace.side_le_one 2 r w) (div_pos hu hG).le
      _ < _ := div_lt_div_of_pos_right hlt hG
  · let t := u / u₀
    have ht : 1 ≤ t := (le_div_iff₀ h₀).mpr (by simpa using hge)
    have hdu : d * u = k * t := by
      dsimp [t, u₀]
      field_simp [hd.ne', hk.ne']
      ring
    have hru : k * (t + 1) ≤ r / w := by
      apply (le_div_iff₀ hw).mpr
      rw [hr, hdu]
      nlinarith [mul_nonneg (mul_nonneg hk.le (sub_nonneg.mpr ht))
        (sub_nonneg.mpr hw₁.le)]
    have hpos : 0 < k * (t + 1) := mul_pos hk (by linarith)
    have hrpos : 0 ≤ r := by
      have := mul_nonneg (hpos.le.trans hru) hw.le
      simpa [div_mul_cancel₀ _ hw.ne'] using this
    have hq : q ≤ exp (-(k * (t + 1)) ^ 2) := by
      unfold q SG3HalfTrace.side
      rw [ite_eq_left hw, max_eq_left hrpos, rpow_two]
      apply exp_le_exp.mpr
      exact neg_le_neg (pow_le_pow_left₀ hpos.le hru 2)
    have hk₂ : 1 / 4 ≤ k ^ 2 := by
      change 1 / 4 ≤ TwoPieceSGED.halfMoment 2 ^ 2
      rw [halfMoment_sq]
      exact one_div_le_one_div_of_le pi_pos pi_lt_four.le
    have hlog : log t ≤ t - 1 := log_le_sub_one_of_pos (by linarith)
    have hquad : t - 1 < (k * (t + 1)) ^ 2 := by
      nlinarith [sq_nonneg (t - 1),
        mul_nonneg (sub_nonneg.mpr hk₂) (sq_nonneg (t + 1))]
    have hsingle : u / G * q < u₀ / G := by
      have htpos : 0 < t := by linarith
      have hexp : t < exp ((k * (t + 1)) ^ 2) := by
        conv_lhs => rw [← exp_log htpos]
        rw [exp_lt_exp]
        exact hlog.trans_lt hquad
      have hstrict : t * q < 1 := by
        calc
          _ ≤ t * exp (-(k * (t + 1)) ^ 2) :=
            mul_le_mul_of_nonneg_left hq htpos.le
          _ < exp ((k * (t + 1)) ^ 2) * exp (-(k * (t + 1)) ^ 2) :=
            mul_lt_mul_of_pos_right hexp (exp_pos _)
          _ = 1 := by rw [← exp_add, add_neg_cancel, exp_zero]
      rw [show u / G = u₀ / G * t by dsimp [t]; field_simp [h₀.ne', hG.ne']]
      rw [mul_assoc]
      simpa only [mul_one] using mul_lt_mul_of_pos_left hstrict (div_pos h₀ hG)
    exact hstrong.trans_lt (pow_lt_pow_left₀ hsingle
      (mul_nonneg (div_pos hu hG).le (SG3HalfTrace.side_nonneg _ _ _)) hn.ne')

/-- All-zero residuals collapse. Otherwise a winning half-normal width
gives the unattained supremum, strictly above every finite fit. -/
theorem failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (μ : ℝ) :
    let F := SG3MeanShape.height x μ 2
    let D := Ioi (0 : ℝ) ×ˢ Ioo (-1 : ℝ) 1
    (∀ c : ℝ, c ≠ μ → (∀ i, x i = c) →
      let u₀ := TwoPieceSGED.halfMoment 2 / |c - μ|
      let z₀ : ℝ := if μ < c then -1 else 1
      ∀ y ∈ D, F y < F (u₀, z₀)) ∧
    ((∀ i, x i = μ) → Tendsto (fun u ↦ F (u, 0)) atTop atTop) ∧
    ((∃ i, x i ≠ μ) →
      ((¬ ∃ y ∈ D, IsMaxOn F D y) ↔
        ∀ y ∈ D, ∃ u > 0, F y < F (u, 1) ∨ F y < F (u, -1)) ∧
      ((¬ ∃ y ∈ D, IsMaxOn F D y) →
        ∃ u > 0, F (u, 1) = sSup (F '' D) ∨ F (u, -1) = sSup (F '' D))) := by
  intro F D
  refine ⟨?_, SG3MeanShape.collapse hn (by norm_num), ?_⟩
  · intro c hc hconst u₀ z₀ y hy
    have h := constant_face hn c μ hc y.1 hy.1 y.2 hy.2
    have hx : x = fun _ ↦ c := funext hconst
    dsimp only [F]
    rw [hx]
    by_cases hlt : μ < c
    · simpa [u₀, z₀, hlt] using h
    · simpa [u₀, z₀, hlt] using h
  · intro hne
    have hc := SG3MeanShape.attained_iff hn x μ (by norm_num : (0 : ℝ) < 2)
    refine ⟨?_, ?_⟩
    · constructor
      · intro hno y hy
        by_contra! h
        apply hno
        exact hc.mpr ⟨hne, y, hy, fun u hu ↦ h u hu⟩
      · intro h hmax
        obtain ⟨_, y, hy, hb⟩ := hc.mp hmax
        obtain ⟨u, hu, hr | hl⟩ := h y hy
        · exact hr.not_ge (hb u hu).1
        · exact hl.not_ge (hb u hu).2
    · intro hno
      rcases SG3MeanShape.failure hn x μ (by norm_num : (0 : ℝ) < 2) hno with
        ⟨he, _⟩ | ⟨_, ⟨_, u, hu, hb⟩, _⟩
      · obtain ⟨i, hi⟩ := hne
        exact (hi (he i)).elim
      · exact ⟨u, hu, hb.symm⟩

end UnivariateML.TP3NormalMean

end
