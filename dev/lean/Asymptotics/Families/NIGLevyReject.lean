module

public import Asymptotics.Families.NIGLevyChord
public import Asymptotics.Families.NIGLevyLocal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Strict noise exclusion from the Lévy base likelihood

A positive noise derivative of the quadratic loss at a zero-noise
point excludes every nearby trial with positive noise. A fixed step
on the noise ray first gives a strict loss margin. The chord bound
then controls steps smaller than the uniform approximation error.

## Deviations

This comparison uses the likelihood at zero tempering, with a bounded
root-n window and a derivative bounded away from zero. The center need
not optimize the unrestricted quadratic, so location may be held.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory RealInnerProductSpace
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw Face
open NIGLevyScore (information score scoreMoments)
local notation "op" => Matrix.toEuclideanCLM (n := Fin 3) (𝕜 := ℝ)

private theorem reset_continuous : Continuous (fun z : V × ℝ ↦ setNoise z.1 z.2) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp <;> fun_prop

private theorem reset_bound (R : ℝ) :
    ∃ B > (0:ℝ), ∀ v : V, ‖v‖ ≤ R → ∀ d ∈ Icc (0:ℝ) 1, ‖setNoise v d‖ ≤ B := by
  obtain ⟨M,hM⟩ := ((isCompact_closedBall (0:V) R).prod
    (isCompact_Icc (a := (0:ℝ)) (b := 1))).exists_bound_of_continuousOn
      reset_continuous.continuousOn
  refine ⟨max 1 M,lt_of_lt_of_le one_pos (le_max_left _ _),?_⟩
  intro v hv d hd
  exact (hM (v,d) ⟨by simpa using hv,hd⟩).trans (le_max_right _ _)

private theorem noise_growth {J : V →L[ℝ] V} (H : Information J) (z v : V) (d : ℝ) :
    d * (J (setNoise v 0) - z) 2 ≤
      criterion J z (setNoise v d) - criterion J z (setNoise v 0) := by
  let e : V := EuclideanSpace.single 2 1
  have he (x : V) : ⟪x,e⟫ = x 2 := by simp [e,EuclideanSpace.inner_single_right]
  have hp : 0 ≤ ⟪J e,e⟫ := (mul_nonneg H.positive.le (sq_nonneg _)).trans (H.lower e)
  have hreset : setNoise v d = setNoise v 0 + d • e := by
    ext i
    fin_cases i <;> simp [setNoise,e]
  rw [hreset,PiLp.sub_apply]
  simp only [criterion,map_add,map_smul,inner_add_left,inner_add_right,
    real_inner_smul_left,real_inner_smul_right,H.symmetric e (setNoise v 0),he,
    PiLp.smul_apply,smul_eq_mul]
  rw [he] at hp
  linarith only [mul_nonneg (sq_nonneg d) hp]

private theorem step_margin {J : V →L[ℝ] V} (H : Information J)
    {a C : ℝ} (ha : 0 < a) (hC : 0 < C) :
    ∃ δ > 0, ∃ d ∈ Ioc (0:ℝ) 1, ∃ ε > (0:ℝ), ∀ z b v : V, b 2 = 0 → a ≤ (J b - z) 2 →
      ‖v-b‖ < δ → v 2 ≤ d ∧
        C*d^2 + 2*ε < criterion J z (setNoise v d) - criterion J z (setNoise v 0) := by
  let d := min 1 (a / (4*C))
  have hd : 0 < d := by unfold d; positivity
  have hd' : d * (4*C) ≤ a := (le_div_iff₀ (by positivity)).mp (min_le_right _ _)
  have hc : Continuous (fun w : V ↦ J (setNoise w 0) 2) := by
    have : Continuous (fun w : V ↦ setNoise w 0) :=
      reset_continuous.comp (continuous_id.prodMk continuous_const)
    fun_prop
  have h0 : setNoise 0 0 = 0 := by ext i; fin_cases i <;> rfl
  obtain ⟨δ,hδ,hg⟩ := Metric.eventually_nhds_iff.mp
    ((hc.tendsto 0).eventually (lt_mem_nhds
      (show -(a/2) < J (setNoise 0 0) 2 by
        rw [h0,map_zero]
        simpa using neg_neg_of_pos (half_pos ha))))
  refine ⟨min δ d,lt_min hδ hd,d,⟨hd,min_le_left _ _⟩,a*d/16,by positivity,?_⟩
  intro z b v hb hz hv
  have he : setNoise (v-b) 0 = setNoise v 0 - b := by
    ext i
    fin_cases i <;> simp [setNoise,hb]
  have hx := hg (y := v-b) (by rw [dist_zero_right]; exact (lt_min_iff.mp hv).1)
  change -(a/2) < J (setNoise (v-b) 0) 2 at hx
  rw [he,map_sub,PiLp.sub_apply] at hx
  constructor
  · have hp := (PiLp.norm_apply_le (v-b) 2).trans (lt_min_iff.mp hv).2.le
    simpa [hb] using (le_abs_self _).trans hp
  apply lt_of_lt_of_le _ (noise_growth H z v d)
  rw [PiLp.sub_apply] at hz ⊢
  linarith only [mul_le_mul_of_nonneg_left hd' hd.le,
    mul_lt_mul_of_pos_left hx hd,mul_le_mul_of_nonneg_left hz hd.le,mul_pos ha hd]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {h : ℝ}

theorem reject (hh : 0 < h) (s : IIDSample P (law h 0)) {R a : ℝ} (hR : 0 < R) (ha : 0 < a) :
    ∃ δ > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ b v : V, b 2 = 0 →
      a ≤ (op (information h) b - normalizedScore s (score h) n ω) 2 →
      ‖v‖ ≤ R → ‖v-b‖ < δ → 0 < v 2 →
      ll s n ω ((√(n:ℝ))⁻¹ • v) < ll s n ω ((√(n:ℝ))⁻¹ • setNoise v 0) := by
  obtain ⟨C,hC,hc⟩ := chord hh hR s
  obtain ⟨δ,hδ,d,hd,ε,hε,hm⟩ := step_margin (matrixInformation (scoreMoments hh).posDef) ha hC
  obtain ⟨B,hB,hu⟩ := reset_bound R
  refine ⟨δ,hδ,?_⟩
  filter_upwards [hc,lan hh s hB] with ω hc hl
  filter_upwards [hc,hl ε hε] with n hc hl b v hb hz hv he hv2
  obtain ⟨hv',hg⟩ := hm (normalizedScore s (score h) n ω) b v hb hz he
  change C*d^2 + 2*ε < loss s n ω (setNoise v d) - loss s n ω (setNoise v 0) at hg
  let L := fun u ↦ ll s n ω ((√(n:ℝ))⁻¹ • u)
  have h0 := hl _ (hu v hv 0 ⟨le_rfl,zero_le_one⟩) le_rfl
  have h1 := hl _ (hu v hv d ⟨hd.1.le,hd.2⟩) hd.1.le
  have hg' : L (setNoise v d) - L (setNoise v 0) + C*d^2 < 0 := by
    unfold L
    linarith only [hg,(abs_le.mp h0).1,(abs_le.mp h1).2]
  have hch := (hc v d hv hv2 hv' hd.2).trans_lt (mul_neg_of_pos_of_neg hv2 hg')
  exact sub_neg.mp (neg_of_mul_neg_right hch hd.1.le)

end Asymptotics.NIGLevyExpansion
