module

public import Asymptotics.Families.NIGIGSetNoise
import Mathlib.Tactic

set_option linter.style.header false

/-! # A strict comparison at the zero-noise face

For a negative inverse score bounded away from zero, the quadratic loss
increases at least linearly with noise near the projected fit. A chord
bound then rules out even positive noise smaller than the approximation
error of the likelihood values.

## Deviations

This deterministic argument requires the chord bound in addition to the
usual uniform quadratic approximation on a bounded window.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
namespace Asymptotics.NIGIGSelect
open NIGContinuationIGScoreMoments NIGIGExpansion NIGNoiseDecision Face

local notation "M" => Matrix (Fin 4) (Fin 4) ℝ
local notation "op" => Matrix.toEuclideanCLM (n := Fin 4) (𝕜 := ℝ)
private noncomputable def e : V := EuclideanSpace.single 3 1

private theorem normal (J : M) (hJ : J.PosDef) (z : V) :
    op J (fit J 3 z) - z = (max 0 (-inward J 3 z) / J⁻¹ 3 3) • e := by
  have hinv (u : V) : op J (op J⁻¹ u) = u := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit),map_one]
    rfl
  have hd : op J⁻¹ e 3 = J⁻¹ 3 3 := by
    rw [Matrix.ofLp_toEuclideanCLM]
    change (J⁻¹ *ᵥ Pi.single 3 1) 3 = J⁻¹ 3 3
    rw [Matrix.mulVec_single_one]
    rfl
  have he (x : V) : ⟪e, x⟫ = x 3 := by simp [e,EuclideanSpace.inner_single_left]
  change op J (project e (op J⁻¹ e) (op J⁻¹ z)) - z = _
  rw [project,he,he,hd,map_add,map_smul,hinv,hinv,add_sub_cancel_left]
  rfl

private theorem overwrite (v : V) (d : ℝ) :
    setNoise v d = setNoise v 0 + d • e := by
  ext i
  fin_cases i <;> simp [setNoise,e]

private theorem rise (J : M) (hJ : J.PosDef) (z v : V) (d : ℝ) :
    d * (max 0 (-inward J 3 z) / J⁻¹ 3 3 +
      (op J (setNoise v 0 - fit J 3 z)) 3) ≤
    criterion (op J) z (setNoise v d) - criterion (op J) z (setNoise v 0) := by
  let H := matrixInformation hJ
  have hn := congrArg (fun u : V ↦ u 3) (normal J hJ z)
  simp only [PiLp.sub_apply, PiLp.smul_apply, smul_eq_mul,
    show e 3 = 1 by simp [e],mul_one] at hn
  have he (x : V) : ⟪x,e⟫ = x 3 := by simp [e,EuclideanSpace.inner_single_right]
  have hp := H.lower e
  have hp' : 0 ≤ ⟪op J e,e⟫ := le_trans (mul_nonneg H.positive.le (sq_nonneg _)) hp
  rw [overwrite v d,map_sub,PiLp.sub_apply,← hn]
  simp only [criterion,map_add,map_smul,inner_add_left,inner_add_right,
    real_inner_smul_left,real_inner_smul_right,H.symmetric e (setNoise v 0),he,
    PiLp.smul_apply,smul_eq_mul]
  rw [he] at hp'
  linarith only [mul_nonneg (sq_nonneg d) hp']

theorem margin {J : M} (hJ : J.PosDef) {a C : ℝ} (ha : 0 < a) (hC : 0 < C) :
    ∃ δ > 0, ∃ d ∈ Ioc (0:ℝ) 1, ∃ b > (0:ℝ), ∀ z v : V, inward J 3 z ≤ -a →
      ‖v - fit J 3 z‖ < δ → v 3 ≤ d ∧
      C*d^2 + 2*b < criterion (op J) z (setNoise v d) - criterion (op J) z (setNoise v 0) := by
  let m := a / J⁻¹ 3 3
  have hj : 0 < J⁻¹ 3 3 := (Matrix.posDef_inv_iff.mpr hJ).diag_pos
  have hm : 0 < m := div_pos ha hj
  let d := min 1 (m / (4*C))
  have hd : 0 < d := by unfold d; positivity
  have hd' : d * (4*C) ≤ m := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have hc : Continuous (fun w : V ↦ (op J (setNoise w 0)) 3) := by
    have : Continuous (fun w : V ↦ setNoise w 0) :=
      continuous_setNoise.comp (continuous_id.prodMk continuous_const)
    fun_prop
  obtain ⟨δ,hδ,hb⟩ := Metric.eventually_nhds_iff.mp
    ((hc.tendsto 0).eventually (lt_mem_nhds
      (show -(m/2) < (op J (setNoise 0 0)) 3 by
        rw [show setNoise 0 0 = 0 from setNoise_self 0,map_zero]
        simpa using neg_neg_of_pos (half_pos hm))))
  refine ⟨min δ d,lt_min hδ hd,d,⟨hd,min_le_left _ _⟩,m*d/16,by positivity,?_⟩
  intro z v hz hv
  have hf : fit J 3 z 3 = 0 := by
    rw [(solution hJ 3 z).2.2.2.2.1,max_eq_left (by linarith)]
  have he : setNoise (v - fit J 3 z) 0 = setNoise v 0 - fit J 3 z := by
    ext i
    fin_cases i <;> simp [setNoise,hf]
  have hx := hb (y := v - fit J 3 z) (by rw [dist_zero_right]; exact (lt_min_iff.mp hv).1)
  change -(m/2) < (op J (setNoise (v - fit J 3 z) 0)) 3 at hx
  rw [he] at hx
  have h0 : m ≤ max 0 (-inward J 3 z) / J⁻¹ 3 3 :=
    div_le_div_of_nonneg_right (le_max_of_le_right (by linarith)) hj.le
  constructor
  · have hp := (PiLp.norm_apply_le (v - fit J 3 z) 3).trans (lt_min_iff.mp hv).2.le
    simpa [hf] using (le_abs_self _).trans hp
  apply lt_of_lt_of_le _ (rise J hJ z v d)
  linarith only [mul_le_mul_of_nonneg_left hd' hd.le,
    mul_lt_mul_of_pos_left hx hd, mul_le_mul_of_nonneg_left h0 hd.le,mul_pos hm hd]

end Asymptotics.NIGIGSelect
