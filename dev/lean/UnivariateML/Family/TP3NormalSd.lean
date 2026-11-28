module

public import UnivariateML.Family.J2SGEDFixedMoments
public import UnivariateML.Generic.TP3Candidates
public import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
public import Mathlib.Analysis.Real.Pi.Bounds
public import Mathlib.Analysis.SpecialFunctions.Sqrt

-- Unfold the public likelihood chart without naming implementation helpers.
import all UnivariateML.Family.SG3FixedMoments

@[expose] public section

/-! The power-two, fixed-standard-deviation chart is the two-piece
normal chart. The free coordinates are mode and signed side-width difference. -/

namespace UnivariateML.TP3NormalSd

open Set Filter Real SG3FixedMoments
open scoped Topology

private theorem smooth {n : ℕ} (x : Fin n → ℝ) {σ : ℝ}
    {y : ℝ × ℝ} (hy : y.2 ∈ Ioo (-1 : ℝ) 1) :
    DifferentiableAt ℝ (freeMeanHeight x 2 σ) y := by
  let v : ℝ := Gamma (3 / 2) / Gamma (1 / 2)
  let d : ℝ := 3 * v - 4 * (TwoPieceSGED.halfMoment 2) ^ 2
  let W := fun a : ℝ × ℝ ↦ sqrt (v + d * a.2 ^ 2)
  have hv : v = 1 / 2 := by
    unfold v
    rw [show (3 : ℝ) / 2 = 1 / 2 + 1 by norm_num, Gamma_add_one (by norm_num)]
    field_simp [(Gamma_pos_of_pos (by norm_num : (0 : ℝ) < 1 / 2)).ne']
  have hk : TwoPieceSGED.halfMoment 2 ^ 2 = 1 / π := by
    norm_num [TwoPieceSGED.halfMoment, Gamma_one_half_eq, div_pow, sq_sqrt pi_pos.le]
  have hd : 0 ≤ d := by
    unfold d
    rw [hv, hk]
    have hq : (1 : ℝ) / π < 1 / 3 := one_div_lt_one_div_of_lt (by norm_num) pi_gt_three
    linarith
  have hW : DifferentiableAt ℝ W y := by
    unfold W
    apply DifferentiableAt.sqrt (by fun_prop)
    exact (add_pos_of_pos_of_nonneg (by rw [hv]; norm_num)
      (mul_nonneg hd (sq_nonneg _))).ne'
  unfold freeMeanHeight
  change DifferentiableAt ℝ (fun a : ℝ × ℝ ↦
    (W a / (2 * σ * Gamma (1 + 1 / (2 : ℝ)))) ^ n *
      ∏ i : Fin n × Bool, SG3HalfTrace.side 2
        ((if i.2 then 1 else -1) * ((x i.1 - a.1) / (2 * σ)) * W a)
        ((1 + (if i.2 then 1 else -1) * a.2) / 2)) y
  have hpeak : DifferentiableAt ℝ
      (fun a ↦ W a / (2 * σ * Gamma (1 + 1 / (2 : ℝ)))) y := by
    simpa only [div_eq_mul_inv] using hW.mul_const (2 * σ * Gamma (1 + 1 / (2 : ℝ)))⁻¹
  apply DifferentiableAt.fun_mul (hpeak.pow n)
  apply TP3Candidates.differentiableAt_finiteProduct
  rintro ⟨i,b⟩
  apply TP3Candidates.side_differentiableAt
  · exact (by fun_prop : DifferentiableAt ℝ
        (fun a : ℝ × ℝ ↦ (if b then 1 else -1) * ((x i - a.1) / (2 * σ))) y).fun_mul hW
  · fun_prop
  · rcases hy with ⟨hy₁, hy₂⟩
    cases b <;> simp <;> linarith

/-- Compare the stationary heights in the finite chart with the two
optimized half-normal heights. This describes the entire maximizing set,
including ties, observation joins, and any stationary interval. -/
theorem criterion_maximizers {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ}
    (hσ : 0 < σ) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let D : Set (ℝ × ℝ) := univ ×ˢ Ioo (-1 : ℝ) 1
      let F := SG3FixedMoments.freeMeanHeight x 2 σ
      let B := max (F (x l, 1)) (F (x h, -1))
      ((∃ y ∈ D, IsMaxOn F D y) ↔
        ∃ y ∈ D, fderiv ℝ F y = 0 ∧ B ≤ F y) ∧
      ((∀ i, x i = x l) → ¬ ∃ y ∈ D, IsMaxOn F D y) ∧
      (∀ y ∈ D, DifferentiableAt ℝ F y) ∧
      {y | y ∈ D ∧ IsMaxOn F D y} =
        {y | y ∈ D ∧ fderiv ℝ F y = 0 ∧ B ≤ F y ∧
          ∀ a ∈ D, fderiv ℝ F a = 0 → F a ≤ F y} := by
  obtain ⟨l, h, hx, hc⟩ :=
    SG3FixedMoments.freeMean_attained_iff hn x (by norm_num : (0 : ℝ) < 2) hσ
  refine ⟨l, h, hx, ?_⟩
  intro D F B
  have hcmp : (∃ y ∈ D, IsMaxOn F D y) ↔ ∃ y ∈ D, B ≤ F y := by
    simpa only [max_le_iff, B] using hc
  have h := TP3Candidates.stationaryComparison (face := fun v ↦ B ≤ v)
    (isOpen_univ.prod isOpen_Ioo) hcmp (by
      intro y hy hm
      obtain ⟨a, ha, hb⟩ := hcmp.mp ⟨y, hy, hm⟩
      exact hb.trans (hm ha))
  refine ⟨h.1, ?_, fun _ hy ↦ smooth x hy.2, h.2⟩
  intro hconst hmax
  obtain ⟨y, hy, hb⟩ := hcmp.mp hmax
  have hconstant := SG3FixedMoments.freeMean_constants hn (x l)
    (by norm_num : (0 : ℝ) < 2) hσ
  have hx' : x = fun _ ↦ x l := funext hconst
  have hlt : F y < F (x l, 1) := by
    rcases y with ⟨c,z⟩
    change freeMeanHeight x 2 σ (c,z) < freeMeanHeight x 2 σ (x l,1)
    have ht := hconstant.2 c z hy.2
    have he (p : ℝ × ℝ) : freeMeanHeight x 2 σ p =
        freeMeanHeight (fun _ : Fin n ↦ x l) 2 σ p := congrArg
          (fun data ↦ freeMeanHeight data 2 σ p) hx'
    rw [he, he]
    exact ht
  exact hlt.not_ge ((le_max_left _ _).trans hb)

/-- For constant data the two faces tie strictly above all finite fits.
For every sample, if the stationary comparison gives no finite fit, the
larger endpoint height is the supremum. -/
theorem failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let D : Set (ℝ × ℝ) := univ ×ˢ Ioo (-1 : ℝ) 1
      let F := SG3FixedMoments.freeMeanHeight x 2 σ
      let L := F (x h, -1)
      let R := F (x l, 1)
      (Tendsto (fun z ↦ F (x h, z)) (𝓝[>] (-1 : ℝ)) (𝓝 L) ∧
        Tendsto (fun z ↦ F (x l, z)) (𝓝[<] (1 : ℝ)) (𝓝 R)) ∧
      ((∀ i, x i = x l) → L = R ∧ ¬ ∃ y ∈ D, IsMaxOn F D y) ∧
      ((¬ ∃ y ∈ D, IsMaxOn F D y) → sSup (F '' D) = max L R) := by
  obtain ⟨l, h, hx, hf, hc, _, he⟩ :=
    J2SGEDFixedMoments.freeMean_failure_joined hn x
      (by norm_num : (0 : ℝ) < 2) hσ
  exact ⟨l, h, hx, hf, hc, fun hno ↦ (he hno).1⟩

end UnivariateML.TP3NormalSd

end
