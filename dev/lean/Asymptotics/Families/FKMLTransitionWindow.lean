module

public import Asymptotics.Families.FKMLTransitionScore
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical score oscillation on the opposite fractional window

## Deviations
Issue #142. The critical pole has infinite variance. Its contribution
is uniformly small on the shrinking window at the other endpoint.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Edge.Joint Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {t : ℝ}

private theorem oscillation {B : ℕ → Set ℝ} {l : ℝ}
    (hB : ∀ n, MeasurableSet (B n))
    (hl : Tendsto (fun n : ℕ ↦ (n:ℝ) * unitLaw.real (B n)) atTop (𝓝 l))
    {f g : ℕ → ℝ → ℝ} (hf : ∀ n, Measurable (f n)) (hg : ∀ n, Measurable (g n))
    {u : ℕ → ℝ} (hu : Tendsto u atTop (𝓝 0))
    (hd : ∀ᶠ n in atTop, ∀ x ∈ B n, x ∈ Ioo (0:ℝ) 1 → ‖phase (f n x) - phase (g n x)‖ ≤ u n)
    (he : ∀ x, Tendsto (fun n ↦ phase (f n x) - phase (g n x)) atTop (𝓝 0))
    (h : Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x in B n,
      ‖phase (g n x) - ∫ y, phase (g n y) ∂unitLaw‖ ∂unitLaw) atTop (𝓝 0)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x in B n,
      ‖phase (f n x) - ∫ y, phase (f n y) ∂unitLaw‖ ∂unitLaw) atTop (𝓝 0) := by
  let m (a : ℕ → ℝ → ℝ) n := ∫ x, phase (a n x) ∂unitLaw
  have hm : Tendsto (fun n ↦ m f n - m g n) atTop (𝓝 0) := by
    have ht : Tendsto (fun n ↦ ∫ x, phase (f n x) - phase (g n x) ∂unitLaw)
        atTop (𝓝 (∫ _ : ℝ, (0 : ℂ) ∂unitLaw)) := by
      apply tendsto_integral_filter_of_norm_le_const
      · exact Eventually.of_forall fun n ↦ ((phase_integrable (ν:=unitLaw) (hf n)).sub
          (phase_integrable (hg n))).aestronglyMeasurable
      · exact ⟨2,Eventually.of_forall fun n ↦ ae_of_all _ fun x ↦
          (norm_sub_le _ _).trans (by simp; norm_num)⟩
      exact ae_of_all _ he
    simp only [integral_zero] at ht
    exact ht.congr' (Eventually.of_forall fun n ↦ integral_sub
      (phase_integrable (hf n)) (phase_integrable (hg n)))
  have ht := (hl.mul (hu.add hm.norm)).add h
  simp only [norm_zero,add_zero,mul_zero] at ht
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun n ↦ mul_nonneg (Nat.cast_nonneg _)
      (integral_nonneg fun _ ↦ norm_nonneg _)) ?_
  filter_upwards [hd] with n hn
  rw [mul_assoc,← mul_add,← smul_eq_mul (unitLaw.real (B n)),← setIntegral_const]
  apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg _)
  have hi (a : ℕ → ℝ → ℝ) (ha : Measurable (a n)) :
      Integrable (fun x ↦ ‖phase (a n x)-m a n‖) (unitLaw.restrict (B n)) :=
    ((phase_integrable ha).sub (integrable_const _)).norm.restrict
  rw [← integral_add (integrable_const _) (hi g (hg n))]
  refine integral_mono_ae (hi f (hf n)) ((integrable_const _).add (hi g (hg n))) ?_
  filter_upwards [ae_restrict_mem (hB n),ae_restrict_of_ae (show ∀ᵐ x ∂unitLaw, x ∈ Ioo (0:ℝ) 1 from ae_restrict_mem measurableSet_Ioo)] with x hx hp
  calc
    _ = ‖(phase (f n x)-phase (g n x) - (m f n-m g n)) + (phase (g n x)-m g n)‖ := by
      unfold m; congr 1; ring
    _ ≤ _ := (norm_add_le _ _).trans
      (add_le_add ((norm_sub_le _ _).trans (add_le_add (hn x hx hp) le_rfl)) le_rfl)

theorem window_oscillation (ht : t ∈ Ioo (1/2:ℝ) 1) {B : ℕ → Set ℝ} {l : ℝ}
    (hB : ∀ n, MeasurableSet (B n))
    (hl : Tendsto (fun n : ℕ ↦ (n:ℝ) * unitLaw.real (B n)) atTop (𝓝 l))
    (hb : ∀ᶠ n in atTop, ∀ x ∈ B n, gap t c (1-inside x) ≤ 1/2)
    (M : StrongDual ℝ (ℝ × V)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * ∫ x in B n,
      ‖phase (M (summand t n x)) - ∫ y, phase (M (summand t n y)) ∂unitLaw‖ ∂unitLaw)
      atTop (𝓝 0) := by
  let L : StrongDual ℝ V := M.comp (ContinuousLinearMap.inr ℝ ℝ V)
  let g (n : ℕ) (x : ℝ) := L ((√(n:ℝ))⁻¹ • central c t x)
  have hg (n) : Measurable (g n) :=
    L.continuous.measurable.comp ((measurable_central c t).const_smul ((√(n:ℝ))⁻¹))
  have h (n : ℕ) (x : ℝ) :
      ‖phase (M (summand t n x)) - phase (g n x)‖ ≤
      ‖M‖ * (|(criticalRate n)⁻¹| * |basePole c t x|) := by
    let y := ((criticalRate n)⁻¹ * basePole c t x,(0 : V))
    have he : M (summand t n x) = M y + g n x := by
      change _ = M y + M (0, (√(n:ℝ))⁻¹ • central c t x)
      rw [← map_add]; simp [summand,y]
    rw [he,phase_add,← sub_one_mul,norm_mul,norm_phase,mul_one]
    apply (phase_bound _).trans
    have hy := M.le_opNorm y
    rw [Prod.norm_def,show ‖y.2‖ = 0 from norm_zero,max_eq_left (norm_nonneg _)] at hy
    simpa [y] using hy
  let C := 2+|∫ x, x⁻¹ ∂gapLaw c t|
  have hu (a : ℝ) : Tendsto (fun n ↦ ‖M‖ * (|(criticalRate n)⁻¹| * a)) atTop (𝓝 0) := by
    simpa using (criticalRate_atTop.inv_tendsto_atTop.abs.mul_const a).const_mul ‖M‖
  refine oscillation hB hl (fun n ↦ M.continuous.measurable.comp (summand_measurable t n))
    hg (hu C) ?_ (fun x ↦ squeeze_zero_norm (fun n ↦ h n x) (hu _)) ?_
  · filter_upwards [hb] with n hn x hx hp
    apply (h n x).trans
    apply mul_le_mul_of_nonneg_left _ (norm_nonneg _)
    apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
    have hd : 1/2 ≤ gap c t x := by
      have hi := hn x hx
      have hz := unit_le_gaps half_mem ⟨by linarith [ht.1],ht.2⟩ x
      rw [inside,ite_eq_left hp] at hi hz
      linarith
    rw [basePole,poleTerm,add_zero,show 1/c-1 = 1 by norm_num,one_mul]
    apply (abs_sub _ _).trans
    rw [abs_of_pos (inv_pos.mpr (by linarith : 0 < gap c t x))]
    exact add_le_add_left ((inv_anti₀ (by norm_num) hd).trans (by norm_num)) _
  obtain ⟨u,hu⟩ := (InnerProductSpace.toDual ℝ V).surjective L
  have he (n : ℕ) (x : ℝ) : phase (g n x) = Threshold.scoreChar u (central c t) n x := by
    unfold g
    rw [← hu,InnerProductSpace.toDual_apply_apply,real_inner_comm]
    unfold phase Threshold.scoreChar
    rw [real_inner_smul_left,mul_comm]
  simp_rw [he]
  exact scoreChar_oscillation (measurable_central _ _)
    (moments_closed FKMLDouble.half_closed ⟨ht.1.le,ht.2⟩).memLp hl u

end Asymptotics.FKMLTransition
