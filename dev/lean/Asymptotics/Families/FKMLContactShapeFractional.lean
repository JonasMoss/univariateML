module

public import Asymptotics.Families.FKMLContactShapeNoise
public import Asymptotics.Families.FKMLContactShapeTransfer
public import Asymptotics.Families.FKMLContactRegularFast
public import Asymptotics.Families.FKMLTransitionFast
import all Asymptotics.Families.FKMLMixedGlobal
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fractional shape laws opposite an FKML contact, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.Face
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo (1/2:ℝ) 1)
    {Q : ℕ → Ω → Chart}

include ht in
theorem fractional_opposite_accurate (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s t oppositeOnly Q) :
    ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2
        (scaledShift true (FKMLGlobal.trueParam 1 t) Q i.1 i.2) ε := by
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := ⟨by norm_num,le_rfl⟩
  let g := rightGaps s 1 t
  let V := scaledShift true (FKMLGlobal.trueParam 1 t) Q
  have hv := shift_measurable true (FKMLGlobal.trueParam 1 t) hm
  intro ε hε
  apply highProbability_of_bounded (truth_tight ht hr g)
  intro R hR
  let k := min (1/2) (ε/8/R)
  have hk : 0 < k := by unfold k; positivity
  have hk' : k ≤ 1/2 := min_le_left _ _
  have hkR := (le_div_iff₀ hR).mp (show k ≤ ε/8/R from min_le_right _ _)
  have hs := (noise_small (fromSide s true) ht).abs
  rw [abs_zero] at hs
  refine highProbability_of_ae_imp (hs.eventually (ge_mem_nhds (show 0 < ε/8 by positivity))) ?_ ?_
  · intro n
    have hu : AEMeasurable (fun w ↦ residualAt g n w 0) P := by
      have h (i : ℕ) := (g.law i).aemeasurable
      unfold residualAt Edge.score
      fun_prop
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le hu.norm aemeasurable_const).compl.union
      (accurate_null g (hv n) n ε)
  filter_upwards [opposite_control s ⟨ht.1.le,ht.2⟩ hf hk] with w hw
  filter_upwards [hw] with n hn hsmall h0
  refine ⟨hn.1,?_⟩
  let X := residualAt g n w (V n w)
  let U := scaledSum (fromSide s true) (fun p ↦ remainder t 1 p - t * FKMLMixed.score t 1 p 1) t n w
  change |X| < ε
  rw [norm_eq_abs] at h0
  have h1 := abs_sub (X+U) U
  rw [add_sub_cancel_right] at h1
  have h2 := mul_le_mul_of_nonneg_left
    ((abs_sub X (residualAt g n w 0)).trans (add_le_add le_rfl h0)) hk.le
  linarith only [h1,h2,hn.2,hsmall,hkR,mul_le_mul_of_nonneg_right hk' (abs_nonneg X),hε]

include ht in
theorem fractional_opposite_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s t oppositeOnly Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^t*((Q n w).2.2-t)) atTop
      (fun z ↦ -poissonRoot (1/t) z * t) (fun _ ↦ P) (poissonLaw (1/t)) := by
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := ⟨by norm_num,le_rfl⟩
  let g := rightGaps s 1 t
  have hv := shift_measurable true (FKMLGlobal.trueParam 1 t) hm
  refine shape_of_shift (a:=some 1) (b:=none) s true (truth_mem ht' oppositeOnly).1 (show 0 < t by linarith [ht.1])
    ⟨⟨rfl,rfl⟩,rfl,mem_univ _⟩ hm (asHeld s ht' hf) (fun n ↦ (n:ℝ)^t)
    (scalar_peak ht hr g hv (fractional_opposite_accurate s ht hm hf))

include ht in
theorem fractional_opposite_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : RightFit s t oppositeOnly Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^t*((Q n w).2.1-t)) atTop
      (fun z ↦ -poissonRoot (1/t) z * t) (fun _ ↦ P) (poissonLaw (1/t)) :=
  fractional_opposite_limit (orientedRight s) ht (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp hf)

include ht in
theorem fractional_both_shapes_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t bothShapes Q) :
    TendstoInDistribution
      (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).2.1-1),(n:ℝ)^t*((Q n w).2.2-t))) atTop
      (fun z ↦ (0,-poissonRoot (1/t) z * t)) (fun _ ↦ P) (poissonLaw (1/t)) :=
  both_shapes_of_opposite s ⟨by linarith [ht.1],ht.2.le⟩ (R:=fun n ↦ (n:ℝ)^t) hm h
    (fractional_opposite_limit s ht hm)

include ht in
theorem fractional_both_shapes_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t bothShapes Q) :
    TendstoInDistribution
      (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).2.2-1),(n:ℝ)^t*((Q n w).2.1-t))) atTop
      (fun z ↦ (0,-poissonRoot (1/t) z * t)) (fun _ ↦ P) (poissonLaw (1/t)) :=
  right_both_shapes_of_opposite s ⟨by linarith [ht.1],ht.2.le⟩ (R:=fun n ↦ (n:ℝ)^t) hm h
    (fractional_opposite_right_limit s ht hm)

end Asymptotics.FKMLContact
