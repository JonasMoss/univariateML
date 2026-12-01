module

public import Asymptotics.LocScale.Taylor
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Integration by parts for location-scale score moments -/

public section

open Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped Matrix ENNReal

namespace Asymptotics.LocScale

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

@[expose] noncomputable def baseDensity (g : ℝ → ℝ) (z : ℝ) : ℝ := Real.exp (-g z)

theorem integrable_standardized_of_weighted {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hg : Continuous g) {F : ℝ → ℝ} (hF : Integrable (fun z ↦ baseDensity g z * F z)) :
    Integrable (fun x ↦ F ((x - p 0) / p 1)) (law g p) := by
  have hs : 0 < p 1 := hp
  have hd : Measurable (fun x ↦ ENNReal.ofReal (Real.exp (logDensity g x p))) := by
    unfold logDensity
    fun_prop
  rw [law, integrable_withDensity_iff_integrable_smul' hd
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (Real.exp_pos _).le, exp_logDensity hp, smul_eq_mul, mul_assoc]
  exact ((hF.comp_div hs.ne').comp_sub_right (p 0)).const_mul _

/-- A fourth moment in standardized coordinates gives the affine-square
observation moments used by the bounded-curvature expansion. -/
theorem affine_sq_memLp_of_fourth_moment {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hg : Continuous g) [IsProbabilityMeasure (law g p)]
    (h₄ : Integrable (fun z ↦ baseDensity g z * z ^ 4)) (a b : ℝ) :
    MemLp (fun x : ℝ ↦ (a * x - b) ^ 2) 2 (law g p) := by
  have hcont : Continuous (fun x : ℝ ↦ (x - p 0) / p 1) := by fun_prop
  have hz : MemLp (fun x : ℝ ↦ (x - p 0) / p 1) 4 (law g p) := by
    apply (integrable_norm_rpow_iff hcont.aestronglyMeasurable (by norm_num) (by simp)).mp
    simp_rw [ENNReal.toReal_ofNat, Real.norm_eq_abs, show (4 : ℝ) = ((4 : ℕ) : ℝ) by norm_num,
      Real.rpow_natCast, show ∀ z : ℝ, |z| ^ 4 = z ^ 4 by
        intro z
        rw [show |z| ^ 4 = (|z| ^ 2) ^ 2 by ring, sq_abs]
        ring]
    exact integrable_standardized_of_weighted hp hg h₄
  have ha : MemLp (fun x : ℝ ↦ a * x - b) 4 (law g p) := by
    have hs : 0 < p 1 := hp
    convert (hz.const_mul (a * p 1)).add (memLp_const (a * p 0 - b)) using 1
    funext x
    change a * x - b = a * p 1 * ((x - p 0) / p 1) + (a * p 0 - b)
    field_simp [hs.ne']
    ring
  have hr := ha.norm_rpow_div 2
  norm_num [ENNReal.toReal_ofNat] at hr
  rw [show (4 : ℝ≥0∞) = 2 * 2 by norm_num,
    ENNReal.mul_div_cancel_right (by norm_num) (by simp)] at hr
  simpa only [Real.norm_eq_abs, show (2 : ℝ) = ((2 : ℕ) : ℝ) by norm_num,
    Real.rpow_natCast, sq_abs] using hr

theorem integral_observation {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (hg : Continuous g) (F : ℝ → ℝ) :
    (∫ x, F x ∂law g p) = ∫ z, baseDensity g z * F (p 0 + p 1 * z) := by
  have hs : 0 < p 1 := hp
  have he (x : ℝ) : p 0 + p 1 * ((x - p 0) / p 1) = x := by
    field_simp [hs.ne']
    ring
  simpa only [he, baseDensity] using
    integral_standardized hp hg (fun z ↦ F (p 0 + p 1 * z))

private theorem source_projection {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (v : V) (z : ℝ) :
    ⟪sourceScore g (toSource p) (p 0 + p 1 * z), v⟫ =
      v 0 * p 1 - (v 0 * p 1 * z + (v 0 * p 0 - v 1)) * deriv g z := by
  have h : 0 < p 1 := hp
  have hz : (p 1)⁻¹ * (p 0 + p 1 * z) - p 0 / p 1 = z := by
    field_simp [h.ne']
    ring
  simp [sourceScore, toSource, PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply, hz]
  ring

private theorem sourceCurvature_affine {g : ℝ → ℝ} {p : V} (hp : p ∈ domain)
    (v : V) (z : ℝ) :
    sourceCurvature g (toSource p) v (p 0 + p 1 * z) =
      (v 0 * p 1) ^ 2 + deriv (deriv g) z * (v 0 * p 1 * z + (v 0 * p 0 - v 1)) ^ 2 := by
  have h : 0 < p 1 := hp
  have hz : (p 1)⁻¹ * (p 0 + p 1 * z) - p 0 / p 1 = z := by
    field_simp [h.ne']
    ring
  simp only [sourceCurvature, toSource, Fin.isValue, Matrix.cons_val_zero,
    Matrix.cons_val_one, PiLp.toLp_apply]
  rw [hz, div_eq_mul_inv, inv_inv]
  ring

private theorem continuous_sourceScore {g : ℝ → ℝ} (hg : ContDiff ℝ 2 g) (p : V) :
    Continuous (sourceScore g (toSource p)) := by
  let q := toSource p
  have hD : Continuous (fun x : ℝ ↦ deriv g (q 0 * x - q 1)) :=
    (hg.continuous_deriv (by norm_num)).comp (by fun_prop)
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_const.sub (continuous_id.mul hD)
  · exact hD

/-- A weighted moment of the first two derivatives justifies the score
identities by integration by parts. Strict curvature at zero ensures
positive definite information. -/
theorem scoreMoments_and_curvature {g : ℝ → ℝ} (hg : ContDiff ℝ 2 g)
    {p : V} (hp : p ∈ domain)
    (hW : Integrable (fun z ↦ baseDensity g z *
      ((1 + z ^ 2) * (1 + deriv g z ^ 2 + |deriv (deriv g) z|))))
    (hnn : ∀ z, 0 ≤ deriv (deriv g) z) (hpos : 0 < deriv (deriv g) 0) :
    ScoreMoments (law g p) (sourceScore g (toSource p)) (sourceInformation g p) ∧
      ∀ v, (∫ x, sourceCurvature g (toSource p) v x ∂law g p) =
        ⟪op (sourceInformation g p) v, v⟫ := by
  let d := baseDensity g
  let D := deriv g
  let E := deriv D
  let W (z : ℝ) := (1 + z ^ 2) * (1 + D z ^ 2 + |E z|)
  have hd : Continuous d := Real.continuous_exp.comp hg.continuous.neg
  have hD : Continuous D := hg.continuous_deriv (by norm_num)
  have hD' : ContDiff ℝ 1 D := ContDiff.deriv' (n := 1) hg
  have hE : Continuous E := hD'.continuous_deriv (by norm_num)
  have hd_pos (z : ℝ) : 0 < d z := Real.exp_pos _
  have hdi (z : ℝ) : HasDerivAt d (-D z * d z) z := by
    rw [mul_comm]
    exact (hg.differentiable (by norm_num) z).hasDerivAt.neg.exp
  have hdom {F : ℝ → ℝ} (hF : Continuous F) {C : ℝ} (h : ∀ z, |F z| ≤ C * W z) :
      Integrable (fun z ↦ d z * F z) := by
    refine (hW.const_mul C).mono' (hd.mul hF).aestronglyMeasurable (ae_of_all _ fun z ↦ ?_)
    rw [Real.norm_eq_abs, abs_mul, abs_of_pos (hd_pos z)]
    exact (mul_le_mul_of_nonneg_left (h z) (hd_pos z).le).trans_eq (by ring)
  have hbase (a b : ℝ) :
      Integrable (fun z ↦ d z * (a - (a * z + b) * D z) ^ 2) ∧
      (∫ z, d z * (a - (a * z + b) * D z)) = 0 ∧
      (∫ z, d z * (a ^ 2 + E z * (a * z + b) ^ 2)) =
        (∫ z, d z * (a - (a * z + b) * D z) ^ 2) ∧
      Integrable (fun z ↦ d z * (a ^ 2 + E z * (a * z + b) ^ 2)) := by
    let A (z : ℝ) := a * z + b
    let S (z : ℝ) := a - A z * D z
    let K (z : ℝ) := a ^ 2 + E z * A z ^ 2
    let C : ℝ := 2 * (a ^ 2 + b ^ 2)
    have hC : 0 ≤ C := by unfold C; positivity
    have hA (z : ℝ) : HasDerivAt A a z := by
      simpa [A] using ((hasDerivAt_id z).const_mul a).add_const b
    have hAz (z : ℝ) : A z ^ 2 ≤ C * (1 + z ^ 2) := by
      have h₁ := sq_nonneg (a * z - b)
      have h₂ := mul_nonneg (sq_nonneg b) (sq_nonneg z)
      dsimp [A, C]
      nlinarith [sq_nonneg a]
    have hW1 (z : ℝ) : 1 ≤ W z := by
      unfold W
      nlinarith [sq_nonneg z, sq_nonneg (D z), abs_nonneg (E z),
        mul_nonneg (sq_nonneg z) (sq_nonneg (D z)),
        mul_nonneg (sq_nonneg z) (abs_nonneg (E z))]
    have hCW (z : ℝ) (u : ℝ) (hu : 0 ≤ u) (hub : u ≤ 1 + D z ^ 2 + |E z|) :
        A z ^ 2 * u ≤ C * W z := by
      calc
        _ ≤ C * (1 + z ^ 2) * u := mul_le_mul_of_nonneg_right (hAz z) hu
        _ ≤ C * (1 + z ^ 2) * (1 + D z ^ 2 + |E z|) :=
          mul_le_mul_of_nonneg_left hub (mul_nonneg hC (by positivity))
        _ = _ := by unfold W; ring
    have hSi : Continuous S := by
      dsimp [S, A]
      fun_prop
    have hKc : Continuous K := by
      dsimp [K, A]
      fun_prop
    have hS₂ (z : ℝ) : S z ^ 2 ≤ (2 * a ^ 2 + 2 * C) * W z := by
      have h := hCW z (D z ^ 2) (sq_nonneg _) (by linarith [abs_nonneg (E z)])
      have h' := mul_le_mul_of_nonneg_left (hW1 z) (sq_nonneg a)
      have h₃ := sq_nonneg (a + A z * D z)
      unfold S
      nlinarith
    have habs_sq (t : ℝ) : |t| ≤ 1 + t ^ 2 := by
      nlinarith [sq_nonneg (|t| - 1), sq_abs t]
    have hSi₂ : Integrable (fun z ↦ d z * S z ^ 2) :=
      hdom (hSi.pow 2) (fun z ↦ by rw [abs_of_nonneg (sq_nonneg _)]; exact hS₂ z)
    have hSi₁ : Integrable (fun z ↦ d z * S z) :=
      hdom hSi (C := 1 + 2 * a ^ 2 + 2 * C) (fun z ↦ by
        nlinarith [habs_sq (S z), hS₂ z, hW1 z])
    have hAi : Integrable (fun z ↦ d z * A z) :=
      hdom (by dsimp [A]; fun_prop) (C := 1 + C) (fun z ↦ by
        have h := hCW z 1 zero_le_one (by linarith [sq_nonneg (D z), abs_nonneg (E z)])
        nlinarith [habs_sq (A z), hW1 z])
    have hADi : Integrable (fun z ↦ d z * (A z ^ 2 * D z)) := by
      apply hdom (C := C) (by dsimp [A]; fun_prop)
      intro z
      rw [abs_mul, abs_of_nonneg (sq_nonneg _)]
      exact hCW z |D z| (abs_nonneg _) (by linarith [habs_sq (D z), abs_nonneg (E z)])
    have hKi : Integrable (fun z ↦ d z * K z) := by
      apply hdom hKc (C := a ^ 2 + C)
      intro z
      have hk : 0 ≤ K z := add_nonneg (sq_nonneg _) (mul_nonneg (hnn z) (sq_nonneg _))
      rw [abs_of_nonneg hk]
      have h := hCW z |E z| (abs_nonneg _) (by linarith [sq_nonneg (D z)])
      rw [abs_of_nonneg (hnn z)] at h
      have h' := mul_le_mul_of_nonneg_left (hW1 z) (sq_nonneg a)
      dsimp [K]
      nlinarith
    have hds (z : ℝ) : HasDerivAt (fun z ↦ d z * A z) (d z * S z) z := by
      convert (hdi z).mul (hA z) using 1
      dsimp [S]
      ring
    have hdk (z : ℝ) : HasDerivAt (fun z ↦ d z * (A z ^ 2 * D z))
        (d z * K z - d z * S z ^ 2) z := by
      convert (hdi z).mul (((hA z).pow 2).mul
        (hg.differentiable_deriv_two z).hasDerivAt) using 1
      dsimp [K, S, E]
      ring
    have hk := integral_eq_zero_of_hasDerivAt_of_integrable hdk (hKi.sub hSi₂) hADi
    rw [integral_sub hKi hSi₂, sub_eq_zero] at hk
    exact ⟨hSi₂, integral_eq_zero_of_hasDerivAt_of_integrable hds hSi₁ hAi, hk, hKi⟩
  let ν := law g p
  let Y := sourceScore g (toSource p)
  have hY := continuous_sourceScore hg p
  have hproj (v : V) : MemLp (fun x ↦ ⟪Y x, v⟫) 2 ν := by
    apply (memLp_two_iff_integrable_sq (hY.inner continuous_const).aestronglyMeasurable).mpr
    let a := v 0 * p 1
    let b := v 0 * p 0 - v 1
    have h := integrable_standardized_of_weighted hp hg.continuous (hbase a b).1
    convert h using 1
    funext x
    have hs : 0 < p 1 := hp
    have he : p 0 + p 1 * ((x - p 0) / p 1) = x := by
      field_simp [hs.ne']
      ring
    conv_lhs => rw [← he]
    rw [source_projection hp]
  have hc (v : V) : (∫ x, ⟪Y x, v⟫ ∂ν) = 0 := by
    rw [integral_observation hp hg.continuous]
    simp_rw [Y, source_projection hp]
    exact (hbase _ _).2.1
  have hcoord (i : Fin 2) : MemLp (fun x ↦ Y x i) 2 ν := by
    convert hproj (EuclideanSpace.single i 1) using 1
    funext x
    simp [EuclideanSpace.inner_single_right]
  have hquad (v : V) : ⟪op (sourceInformation g p) v, v⟫ =
      ∫ x, ⟪Y x, v⟫ ^ 2 ∂ν := by
    have hi (i j : Fin 2) : Integrable (fun x ↦ Y x i * Y x j) ν :=
      memLp_one_iff_integrable.mp ((hcoord i).fun_mul (hcoord j))
    have hsum (i : Fin 2) : Integrable (fun x ↦ ∑ j, (Y x i * Y x j) * v j) ν :=
      integrable_finsetSum _ fun j _ ↦ (hi i j).mul_const _
    simp only [PiLp.inner_apply, RCLike.inner_apply, conj_trivial]
    have hop (i : Fin 2) : (op (sourceInformation g p) v) i =
        ∑ j, (∫ x, Y x i * Y x j ∂ν) * v j :=
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i
    simp_rw [hop, ← integral_mul_const, ← integral_finsetSum _ (fun j _ ↦ (hi _ j).mul_const _),
      ← integral_const_mul, ← integral_finsetSum _ (fun i _ ↦ (hsum i).const_mul _)]
    apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by simp [Fin.sum_univ_two]; ring
  have hk (v : V) : (∫ x, sourceCurvature g (toSource p) v x ∂ν) =
      ⟪op (sourceInformation g p) v, v⟫ := by
    rw [hquad, integral_observation hp hg.continuous, integral_observation hp hg.continuous]
    simp_rw [sourceCurvature_affine hp, Y, source_projection hp]
    exact (hbase _ _).2.2.1
  refine ⟨⟨?_, hY.measurable, hproj, hc, ?_⟩, hk⟩
  · rw [Matrix.posDef_iff_dotProduct_mulVec]
    refine ⟨?_, ?_⟩
    · ext i j
      simp [sourceInformation, Matrix.conjTranspose_apply, mul_comm]
    · intro w hw
      let v : V := WithLp.toLp 2 w
      have he : star w ⬝ᵥ (sourceInformation g p *ᵥ w) =
          ⟪op (sourceInformation g p) v, v⟫ := by
        simp only [PiLp.inner_apply, RCLike.inner_apply, dotProduct, conj_trivial, star_trivial]
        apply Finset.sum_congr rfl
        intro i _
        rw [show (op (sourceInformation g p) v) i = _ from
          congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
      rw [he, ← hk, integral_observation hp hg.continuous]
      simp_rw [sourceCurvature_affine hp]
      let a : ℝ := v 0 * p 1
      let b : ℝ := v 0 * p 0 - v 1
      let F (z : ℝ) := d z * (a ^ 2 + E z * (a * z + b) ^ 2)
      change 0 < ∫ z, F z
      have hF : Continuous F := by
        unfold F
        fun_prop
      have hn (z : ℝ) : 0 ≤ F z := mul_nonneg (hd_pos z).le
        (add_nonneg (sq_nonneg _) (mul_nonneg (hnn z) (sq_nonneg _)))
      have hi : Integrable F := (hbase a b).2.2.2
      apply integral_pos_of_integrable_nonneg_ne_zero (x := 0) hF hi hn
      have hs : 0 < p 1 := hp
      have hab : a ≠ 0 ∨ b ≠ 0 := by
        by_contra! h
        have h₀ : v 0 = 0 := (mul_eq_zero.mp h.1).resolve_right hs.ne'
        have h₁ : v 1 = 0 := by simpa [b, h₀] using h.2
        apply hw
        funext i
        fin_cases i
        · exact h₀
        · exact h₁
      apply ne_of_gt
      dsimp only [F]
      rw [mul_zero, zero_add]
      rcases hab with ha | hb
      · exact mul_pos (hd_pos 0) (add_pos_of_pos_of_nonneg (sq_pos_of_ne_zero ha)
          (mul_nonneg hpos.le (sq_nonneg _)))
      · exact mul_pos (hd_pos 0) (add_pos_of_nonneg_of_pos (sq_nonneg _)
          (mul_pos hpos (sq_pos_of_ne_zero hb)))
  · intro v
    rw [variance_eq_integral (hY.inner continuous_const).measurable.aemeasurable, hc v, hquad]
    simp only [sub_zero]
    rfl

end Asymptotics.LocScale

end
