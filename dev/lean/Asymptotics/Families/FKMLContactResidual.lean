module

public import Asymptotics.Families.FKMLContactShapeNoise
public import Asymptotics.Families.FKMLCriticalLocation
import all Asymptotics.Families.FKMLCriticalOracle
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Relative pole residuals for one FKML contact

Issue #142. An arbitrarily small relative error and additive error
suffice at both fast rates. At the critical rate even a tight remainder
disappears after conversion to critical units.
-/

@[expose] public section
noncomputable section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {H : ℕ → Ω → ℝ}

def shapeNoise (t : ℝ) (n : ℕ) (w : Ω) :=
  scaledSum (fromSide s true) (fun p ↦ remainder t 1 p - t * FKMLMixed.score t 1 p 1) t n w

def RelativePole (t : ℝ) (H : ℕ → Ω → ℝ) :=
  ∀ k > (0:ℝ), ∀ᶠ i in highProbability P,
    let g := rightGaps s 1 t
    let z := (i.1:ℝ)^t * H i.1 i.2
    let X := residualAt g i.1 i.2 z
    z ∈ FKMLJoint.region t 1 g i.1 i.2 ∧
      |X + shapeNoise s t i.1 i.2| ≤ k*|X - residualAt g i.1 i.2 0| + k

private theorem residual_bound {x y u k R : ℝ} (hk : 0 < k) (hk' : k ≤ 1/2)
    (hy : |y| ≤ R) (hx : |x+u| ≤ k*|x-y|+k) :
    |x| ≤ 2*(|u|+k*R+k) := by
  have h := abs_sub (x+u) u
  rw [add_sub_cancel_right] at h
  have h' := mul_le_mul_of_nonneg_left ((abs_sub x y).trans (add_le_add le_rfl hy)) hk.le
  linarith only [h,h',hx,mul_le_mul_of_nonneg_right hk' (abs_nonneg x)]

theorem fractional_of_relative (ht : t ∈ Ioo (1/2:ℝ) 1) (h : RelativePole s t H)
    (ε : ℝ) (he : 0 < ε) :
    ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2 ((i.1:ℝ)^t*H i.1 i.2) ε := by
  apply highProbability_of_bounded (truth_tight ht ⟨by norm_num,le_rfl⟩ (rightGaps s 1 t))
  intro R hR
  let k := min (1/2) (ε/8/(R+1))
  have hk : 0 < k := by unfold k; positivity
  have hkR := (le_div_iff₀ (by positivity : 0 < R+1)).mp (show k ≤ ε/8/(R+1) from min_le_right _ _)
  have hu := (noise_small (fromSide s true) ht).abs
  rw [abs_zero] at hu
  filter_upwards [h k hk,hu.eventually (ge_mem_nhds (by positivity : 0 < ε/8))] with i hi hs hb
  rw [norm_eq_abs] at hb
  refine ⟨hi.1,(residual_bound hk (min_le_left _ _) hb hi.2).trans_lt ?_⟩
  change |shapeNoise s t i.1 i.2| ≤ ε/8 at hs
  linarith

local notation "c" => (1/2:ℝ)

theorem critical_of_relative (h : RelativePole s c H) :
    TendstoInMeasure P (fun n w ↦ criticalRate n * H n w -
      reference (rightGaps s 1 c) n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  let g := rightGaps s 1 c
  suffices ∀ᶠ i in highProbability P,
      |criticalRate i.1 * H i.1 i.2 - reference g i.1 i.2| < δ by
    simpa only [norm_eq_abs,sub_zero,not_lt] using highProbability_iff.mp this
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := ⟨by norm_num,le_rfl⟩
  apply highProbability_of_bounded (boundedInProbability_of_limit (reference_limit g hr))
  intro R hR
  apply highProbability_of_bounded (noise_tight (fromSide s true) (t:=c) rfl)
  intro B hB
  let k := min (1/2) (δ/128/R)
  have hk : 0 < k := by unfold k; positivity
  have hkR := (le_div_iff₀ hR).mp (show k ≤ δ/128/R from min_le_right _ _)
  filter_upwards [h k hk,global_loss g hr hδ one_pos,window g hr one_pos one_pos,
    highProbability_atTop P (eventually_gt_atTop 1),
    highProbability_atTop P (factor_limit.eventually (eventually_ge_atTop 1)),
    highProbability_atTop P (factor_limit.eventually (eventually_ge_atTop ((B+k)/(δ/128))))]
    with i hi hl hw hn hf hb hu hg
  rw [norm_eq_abs] at hg hu
  have hf0 : 0 < factor i.1 := by linarith
  let z := (i.1:ℝ)^c * H i.1 i.2
  have hy : |residualAt g i.1 i.2 0| ≤ factor i.1*R := by
    rw [score_units g hn,abs_mul,abs_of_pos hf0]
    exact mul_le_mul_of_nonneg_left hg hf0.le
  have hx := residual_bound hk (min_le_left _ _) hy hi.2
  change |shapeNoise s c i.1 i.2| ≤ B at hu
  have hx' : |-residualAt g i.1 i.2 z| ≤ δ/32*factor i.1 := by
    rw [abs_neg]
    apply hx.trans
    linarith only [hu,(div_le_iff₀ (by positivity : 0 < δ/128)).mp hb,
      mul_le_mul_of_nonneg_right hkR hf0.le]
  have hz : factor i.1*z = criticalRate i.1*H i.1 i.2 := by
    unfold z
    rw [← mul_assoc,← rate, (units hn).2]
  rw [← hz]
  exact stationary_close g hn hR hδ hk (min_le_left _ _) (by linarith) hf hg hx'
    hi.1 (D:=0) (by ring) (fun _ _ _ ↦ by rw [mul_zero]; positivity)
    (hw 0 (by norm_num)).1 hl.1 hl.2.2

end Asymptotics.FKMLContact
