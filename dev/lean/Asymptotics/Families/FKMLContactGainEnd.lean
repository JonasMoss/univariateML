module

public import Asymptotics.Families.FKMLContactGainShapes
public import Asymptotics.Families.FKMLContactProfileLimit
public import Asymptotics.Families.FKMLContactOppositeFast
public import Asymptotics.Families.FKMLContactScaleOppositeFast
import all Asymptotics.Families.FKMLContactLeftProjectedLimit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Reconciling endpoint coordinates in FKML contact fits

A free opposite shift, a one-sided shift and a fixed shift have
different projections. Express the shifts from the profile, location,
scale and triple fits in one displacement coordinate.

## Deviations
The opposite endpoint has shape in [1/2,1). All displacements are in
canonical units, relative to the observation scale.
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

def gainEnd (f : Free) (u : ℝ) : ℝ :=
  if f.slow || (f.loc && f.scale) then u
  else if f.fast && f.loc then max 0 u
  else if f.fast && f.scale then min 0 u
  else 0

theorem continuous_gainEnd (f : Free) : Continuous (gainEnd f) := by
  unfold gainEnd
  split
  · exact continuous_id
  split
  · fun_prop
  split <;> fun_prop

omit [IsProbabilityMeasure P] in
theorem profile_end (ht : 0 < t) (h : GlobalFit s t f Q) (hb : f.slow = false)
    (hl : L ≤ highProbability P) {z : ℝ}
    (hz : Tendsto (fun i ↦ profileRate t i.1 * shift t (Q i.1 i.2)) L (𝓝 z)) :
    Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 z) := by
  refine hz.congr' ?_
  filter_upwards [(in_mask s h).filter_mono hl] with i hi
  rw [scaledEnd,shift,bothShift,hi.2.2.2.2 hb]
  field_simp
  ring

omit [IsProbabilityMeasure P] in
theorem clipped_end {a : Bool} (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (h : GlobalFit s t (pairMask a) Q) (hl : L ≤ highProbability P)
    {U : ℕ → Ω → ℝ} {u : ℝ} (hu : Tendsto (fun i ↦ U i.1 i.2) L (𝓝 u))
    (hb : BoundedInProbability P (spacing s t))
    (he : ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P,
      |profileRate t i.1 * shift t (Q i.1 i.2) -
        projectShift a t (fixedEdge s t i.1 i.2) (profileRate t i.1) (U i.1 i.2)| < ε) :
    Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 (gainEnd (pairMask a) u)) := by
  have hs := (highProbability_tendsto (edge_small s ht hb)).mono_left hl
  apply profile_end s (by linarith [ht.1]) h rfl hl
  apply add_error (Y:=fun i ↦ projectShift a t (fixedEdge s t i.1 i.2)
    (profileRate t i.1) (U i.1 i.2))
  · rw [Metric.tendsto_nhds]
    intro ε hε
    simpa only [Real.dist_eq,sub_zero] using (he ε hε).filter_mono hl
  cases a
  · simpa only [gainEnd,pairMask,projectShift,Bool.not_false,Bool.false_eq_true,
      Bool.false_and,Bool.true_and,Bool.false_or,↓reduceIte,mul_neg,neg_zero] using hs.neg.min hu
  simpa only [gainEnd,pairMask,projectShift,Bool.not_true,Bool.false_eq_true,
    Bool.false_and,Bool.true_and,Bool.false_or,↓reduceIte,mul_left_comm (profileRate t _) t,
    mul_zero] using (hs.const_mul t).max hu

theorem triple_end (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = false) (hl : L ≤ highProbability P)
    {m z : ℝ} (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (hz : Tendsto (fun i ↦ profileRate t i.1 * tripleShift s t Q i.1 i.2) L (𝓝 z)) :
    Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 z) := by
  have hh := hz.add (((pinned_diff s ht hm h hl hg (Or.inl hf)).sub
    (min_negligible s ht hl hg)).const_mul t)
  rw [sub_self,mul_zero,add_zero] at hh
  refine hh.congr fun i ↦ ?_
  unfold scaledEnd tripleShift bothShift
  ring

theorem loc_opposite_end (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locOpposite Q) (hl : L ≤ highProbability P)
    {m z : ℝ} (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (hz : Tendsto (fun i ↦ profileRate t i.1 * oppositeShift s t Q i.1 i.2) L (𝓝 z)) :
    Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 z) := by
  apply triple_end s ht hm h rfl hl hg
  refine hz.congr' ?_
  filter_upwards [(in_mask s h).filter_mono hl] with i hi
  rw [oppositeShift,tripleShift,hi.2.2.1 rfl]
  ring

theorem scale_opposite_end (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t scaleOpposite Q) (hl : L ≤ highProbability P)
    {m z : ℝ} (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (hz : Tendsto (fun i ↦ profileRate t i.1 * scaleOppositeShift s t Q i.1 i.2) L (𝓝 z)) :
    Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 z) := by
  have hb := (fit_converges s ht hm h hl).snd_nhds.snd_nhds
  have hh := hz.add ((((min_negligible s ht hl hg).sub
    (pinned_diff s ht hm h hl hg (Or.inl rfl))).const_mul t).div hb (by linarith [ht.1] : t ≠ 0))
  rw [sub_self,mul_zero,zero_div,add_zero] at hh
  refine hh.congr' ?_
  filter_upwards [(in_mask s h).filter_mono hl] with i hi
  simp only [Pi.div_apply,scaledEnd,bothShift,scaleOppositeShift,hi.2.1 rfl,div_eq_mul_inv]
  ring

omit [IsProbabilityMeasure P] in
theorem shift_identity (ht : 0 < t) (q : Chart) :
    FKMLMixed.shift (FKMLMixed.orient true (trueParam 1 t)) (FKMLMixed.orient true q) =
      bothShift t q := by
  simp only [FKMLMixed.shift,FKMLMixed.orient,FKMLMixed.lower,FKMLMixed.unit,ite_true,
    trueParam,bothShift]
  field_simp
  ring

omit [IsProbabilityMeasure P] in
theorem reference_gaps (t : ℝ) :
    leftGaps (FKMLMixed.fromSide s true) t 1 = rightGaps s 1 t := by
  have he : (fun j w ↦ gap t 1 (inside ((FKMLMixed.fromSide s true).obs j w))) =
      (fun j w ↦ gap t 1 (1-inside (s.obs j w))) := by
    funext j w
    change gap t 1 (inside (1-inside (s.obs j w))) = _
    have hp := inside_mem (s.obs j w)
    have h : 1-inside (s.obs j w) ∈ Ioo (0 : ℝ) 1 :=
      ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩
    rw [show inside (1-inside (s.obs j w)) = 1-inside (s.obs j w) from ite_eq_left h]
  unfold leftGaps rightGaps
  congr

end Asymptotics.FKMLContact
