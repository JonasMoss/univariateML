module

public import Asymptotics.Families.FKMLContactGainPin
public import Asymptotics.Families.FKMLContactBothLimit
public import Asymptotics.Families.FKMLContactFastLimit
public import Asymptotics.Families.FKMLContactSpanLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape projections for optimized FKML contact gains

A common pair of scores drives the shape fits under every mask. The
two scalar subproblems use its individual coordinates. The joint fit
projects the pair in the information metric with the appropriate
physical constraint.

## Deviations
The opposite endpoint has shape in [1/2,1). The filter fixes limits
for spacing, fitted opposite shift and the common score.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open Asymptotics.FKMLJoint (Pair)
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector (active anchor witness witness_bound)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart} {L : Filter (ℕ × Ω)}

def gainShapes (t : ℝ) (f : Free) (Z : Pair) : Pair :=
  if f.fast && f.slow && active f then shapeProjection f t Z
  else if f.loc && f.scale && f.fast then (min 0 (Z.1/spanInfo t),0)
  else if f.loc && f.scale && f.slow then (0,Z.2/Fast.info t)
  else (0,0)

theorem continuous_gainShapes (t : ℝ) (f : Free) : Continuous (gainShapes t f) := by
  unfold gainShapes
  split
  · exact shapeProjection_cont _ _
  split
  · fun_prop
  split <;> fun_prop

theorem add_error {ι E : Type*} [NormedAddCommGroup E] {F : Filter ι}
    {X Y : ι → E} {x : E} (he : Tendsto (fun i ↦ X i - Y i) F (𝓝 0))
    (hy : Tendsto Y F (𝓝 x)) : Tendsto X F (𝓝 x) := by
  simpa only [sub_add_cancel,zero_add] using he.add hy

private theorem single_opposite (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t locScaleOpposite Q) :
    Tendsto (fun i ↦ √(i.1:ℝ)*((Q i.1 i.2).2.2-t) -
      normalizedScore s (Fast.S t) i.1 i.2 / Fast.info t) (highProbability P) (𝓝 0) := by
  have ha := Fast.equation s ht hm h
  refine highProbability_tendsto (Fast.shape_error s ht ha ?_)
  rcases ht.1.eq_or_lt with he|he
  · subst t
    exact Fast.critical_shift_small s hm (Fast.critical_accurate s hm h ha)
  exact Fast.fractional_shift_small s ⟨he,ht.2⟩ hm (Fast.fractional_accurate s ⟨he,ht.2⟩ hm h ha)

theorem gain_shapes_limit (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hl : L ≤ highProbability P) {m z : ℝ} {Z : Pair}
    (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (hz : Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 z))
    (hZ : Tendsto (fun i ↦ normalizedScore s (FKMLJoint.score 1 t) i.1 i.2) L (𝓝 Z)) :
    Tendsto (fun i ↦ scaledShapes s t f Q i.1 i.2) L (𝓝 (gainShapes t f Z)) := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have hp : ∀ᶠ i in highProbability P,
      normalizedScore s (FKMLJoint.score 1 t) i.1 i.2 =
        (normalizedScore s (J t) i.1 i.2,normalizedScore s (Fast.S t) i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards with n
    filter_upwards [both_score_sum s ht₀] with w hw
    rw [both_raw_eq,hw n]
    simp [FKMLJoint.vec]
  have hZ' := hZ.congr' (hp.filter_mono hl)
  unfold gainShapes
  split
  · rename_i hboth
    obtain ⟨⟨hf,hb⟩,ha⟩ := Bool.and_eq_true _ _ |>.mp hboth |>.imp_left (Bool.and_eq_true _ _ |>.mp)
    have hh := both_close s ht hm h hf hb (by simpa [active] using ha)
    unfold ShapesApprox at hh
    simp only [scaledShapes,witness,ha,ite_true]
    exact add_error (hh.mono_left hl) (((shapeProjection_cont f t).tendsto Z).comp hZ)
  rename_i hboth
  split
  · rename_i ha
    have hf : f = spanMask := by
      rcases f with ⟨_,_,_,_⟩
      simp [active] at ha hboth
      simp_all [spanMask]
    subst f
    have h₁ := add_error ((span_shape_close s ht hm h).mono_left hl)
      (tendsto_const_nhds.min (hZ'.fst_nhds.div_const (spanInfo t)))
    exact h₁.prodMk_nhds (root_right_zero s ht hm h hl hg hz (Or.inl rfl))
  rename_i ha
  split
  · rename_i hb
    have hf : f = locScaleOpposite := by
      rcases f with ⟨_,_,_,_⟩
      simp [active] at hb hboth
      simp_all [locScaleOpposite]
    subst f
    have h₂ := add_error ((single_opposite s ht hm h).mono_left hl)
      (hZ'.snd_nhds.div_const (Fast.info t))
    exact (root_left_zero s ht hm h hl hg hz (Or.inl rfl)).prodMk_nhds h₂
  rename_i hb
  refine (root_left_zero s ht hm h hl hg hz ?_).prodMk_nhds
    (root_right_zero s ht hm h hl hg hz ?_) <;>
    simp only [active] at * <;> grind

end Asymptotics.FKMLContact
