module

public import Asymptotics.Families.FKMLContactTripleFlux
public import Asymptotics.Families.FKMLContactRegularTriple
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform information approximation for the regular contact triple, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

variable {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2))

def axisMap : V →ₗ[ℝ] ScoreSpace where
  toFun := axis
  map_add' v w := by ext i; fin_cases i <;> simp [axis]
  map_smul' c v := by ext i; fin_cases i <;> simp [axis]

def form (t : ℝ) (u v : V) :=
  ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2) (info t) u,v⟫ + (u 0 / 2) * v 0

include ht in
theorem form_eq (v : V) :
    form t v v = (∫ p, ⟪pairScore t p,v⟫ ^ 2 ∂unitLaw) + (v 0)^2/2 := by
  have hm := moments ht
  rw [form,← hm.variance v,variance_eq_integral (hm.square_integrable v).aemeasurable,hm.centered]
  simp only [sub_zero]
  ring

private def pairError (t d : ℝ) (u v : V) :=
  ⟪centerMean (trueParam 1 t) (core d) (axisMap u),axisMap v⟫ + form t u v

include ht in
private theorem pairError_symm (u v : V) :
    Tendsto (fun d ↦ pairError t d u v + pairError t d v u) (𝓝[>] 0) (𝓝 0) := by
  have h (x : V) : Tendsto (fun d ↦ pairError t d x x) (𝓝[>] 0) (𝓝 0) := by
    have he := (information ht x).add_const (form t x x)
    rw [show -(x 0)^2/2 - (∫ p, ⟪pairScore t p,x⟫ ^ 2 ∂unitLaw) + form t x x = 0 by
      rw [form_eq ht];ring] at he
    exact he
  have he := ((h (u + v)).sub (h u)).sub (h v)
  rw [sub_zero, sub_zero] at he
  apply he.congr'
  filter_upwards with d
  simp only [pairError, form, PiLp.add_apply, map_add, inner_add_left, inner_add_right]
  ring

private def basisV (i : Fin 2) : V := EuclideanSpace.single i 1

private theorem pairError_sum (t : ℝ) (d : ℝ) (v : V) :
    2 * pairError t d v v = ∑ i : Fin 2, ∑ j : Fin 2, v i * v j *
      (pairError t d (basisV i) (basisV j) + pairError t d (basisV j) (basisV i)) := by
  let B := fun x y ↦ pairError t d x y + pairError t d y x
  have he : (∑ i : Fin 2, v i • basisV i) = v := by
    ext i
    fin_cases i <;> simp [basisV, Fin.sum_univ_succ]
  have hL (w : V) : B v w = ∑ i : Fin 2, v i * B (basisV i) w := by
    conv_lhs => rw [← he]
    simp only [B, pairError, form, Fin.sum_univ_two, PiLp.add_apply, map_add, inner_add_left, inner_add_right, PiLp.smul_apply, smul_eq_mul, map_smul, real_inner_smul_left,
      real_inner_smul_right, mul_add]
    ring
  have hR (w : V) : B w v = ∑ j : Fin 2, v j * B w (basisV j) := by
    conv_lhs => rw [← he]
    simp only [B, pairError, form, Fin.sum_univ_two, PiLp.add_apply, map_add, inner_add_left, inner_add_right, PiLp.smul_apply, smul_eq_mul, map_smul, real_inner_smul_left,
      real_inner_smul_right, mul_add]
    ring
  rw [two_mul]
  change B v v = _
  rw [hL]
  apply Finset.sum_congr rfl
  intro i _
  rw [hR, Finset.mul_sum]
  exact Finset.sum_congr rfl fun j _ ↦ (mul_assoc _ _ _).symm

include ht in
theorem choose_core {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ δ > (0 : ℝ), δ ≤ d ∧ ∀ v : V,
      |⟪centerMean (trueParam 1 t) (core δ) (axis v),axis v⟫ +
        form t v v| ≤ ε * ‖v‖ ^ 2 := by
  have h : ∀ᶠ δ in 𝓝[>] (0 : ℝ), ∀ i j : Fin 2,
      |pairError t δ (basisV i) (basisV j) + pairError t δ (basisV j) (basisV i)| ≤ 2 * ε / 4 := by
    refine eventually_all.mpr fun i ↦ eventually_all.mpr fun j ↦ ?_
    have h' := (pairError_symm ht (basisV i) (basisV j)).abs
    rw [abs_zero] at h'
    exact (h'.eventually_lt_const (show 0 < 2 * ε / 4 by positivity)).mono fun _ hx ↦ hx.le
  obtain ⟨δ, hδ, h'⟩ := (h.and (Ioo_mem_nhdsGT hd)).exists
  refine ⟨δ, h'.1, h'.2.le, fun v ↦ ?_⟩
  change |pairError t δ v v| ≤ _
  have H : |2 * pairError t δ v v| ≤ ∑ _i : Fin 2, ∑ _j : Fin 2, ‖v‖ ^ 2 * (2 * ε / 4) := by
    rw [pairError_sum]
    refine (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun i _ ↦
      (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum fun j _ ↦ ?_))
    rw [abs_mul, abs_mul, sq]
    exact mul_le_mul (mul_le_mul (PiLp.norm_apply_le v i) (PiLp.norm_apply_le v j)
      (abs_nonneg _) (norm_nonneg _)) (hδ i j) (abs_nonneg _) (by positivity)
  norm_num [abs_mul] at H
  linarith

end Asymptotics.FKMLContact.Triple
