module

public import Asymptotics.Families.FKMLHeldPaths
public import Asymptotics.Families.FKMLHeldSharp
public import Asymptotics.Families.FKMLHeldWeights
public import Asymptotics.Families.FKMLHeldCoarse
public import Asymptotics.Families.FKMLHeldGain
public import Asymptotics.Families.FKMLHeldLinear
public import Asymptotics.Families.FKMLHeldTangent
public import Asymptotics.Families.FKMLHeldTransfer
public import Asymptotics.Families.FKMLHeldWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Physical restrictions in normalized coordinates

## Deviations
Both shapes must lie strictly between one half and one. The holds refer
to the original FKML location and scale, normalized to one and t.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
open Asymptotics.FKMLProfile
namespace Asymptotics.FKMLHeld

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q : ℕ → Ω → Chart}

inductive Hold
  | loc
  | scale
  | joint

def Hold.null (k : Hold) (t : ℝ) : Set Chart :=
  match k with
  | .loc => location
  | .scale => scaleOnly t
  | .joint => both t

def Hold.direction (k : Hold) (t r : ℝ) : Pair :=
  match k with
  | .loc => (t,r)
  | .scale => (t^2,-r^2)
  | .joint => 0

def Hold.df : Hold → ℕ
  | .joint => 2
  | _ => 1

theorem Hold.closed (k : Hold) (t : ℝ) : IsClosed (k.null t) := by
  cases k
  · exact location_closed
  · exact scaleOnly_closed t
  · exact both_closed t

theorem Hold.mem (k : Hold) (t r : ℝ) : trueParam t r ∈ k.null t := by
  cases k
  · exact location_mem t r
  · exact scaleOnly_mem t r
  · exact both_mem t r

theorem Hold.stable (k : Hold) (t : ℝ) (q : Chart) (hq : q ∈ k.null t) (a b : ℝ) :
    (q.1,a,b) ∈ k.null t := by
  cases k <;> exact hq

variable {k : Hold}

/-- First control the reciprocal gaps using the coarse score bound. This
makes the mixed derivative estimate effective and improves both residuals. -/
theorem comparisons (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {S : Set Chart} (hc : trueParam t r ∈ S) (h : Held s t r S Q)
    (hs : ∀ z ∈ S, ∀ a b : ℝ, (z.1,a,b) ∈ S) :
    LooseFits t r (orientedLeft s) (fun n w ↦ (report t r Q n w).1) ∧
    LooseFits r t (orientedRight s) (fun n w ↦ (report t r Q n w).2) := by
  obtain ⟨hl,hu⟩ := paths s ht hr hc h hs
  obtain ⟨D,hD,hz⟩ := coarse s ht hr hc h
  obtain ⟨K,hK,hk⟩ := hl.weights ht hr hD hz
  obtain ⟨L,hL,hl'⟩ := hu.weights hr ht hD hz
  exact ⟨hl.loose ht hr (sharp s ht hr hc h hK hL hk hl' ht.1),
    hu.loose hr ht (sharp s ht hr hc h hK hL hk hl' hr.1)⟩

theorem held_linear (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Held s t r (k.null t) Q) :
    TendstoInMeasure P (fun n w ↦ fluctuation t r Q n w -
      FKMLProfile.project t r (k.direction t r) (normalizedScore s (influence t r) n w))
      atTop (fun _ ↦ 0) := by
  obtain ⟨hl',hu⟩ := comparisons s ht hr (k.mem t r) h (k.stable t)
  have hb := report_tight s ht hr hm hl' hu
  have hl := chart_limit s ht hr (k.mem t r) h
  have he := FKMLHeld.expansion s ht hr hm hl hl' hu
  have hh := h.mono (fun _ hi ↦ hi.1.2)
  cases k with
  | loc =>
    exact linearize s ht hr (location_geometry ht hr hl hb hh) he
      (D := fun n w ↦ (Q n w).2) hl.snd_nhds (location_tangent s ht hr h)
  | scale =>
    obtain ⟨K,_,hw⟩ := window s ht hr (Hold.scale.mem t r) h
    have hg := scale_geometry ht hr hl hb (K := K)
      (hw.mono fun _ hi ↦ (norm_snd_le _).trans hi) hh
    exact linearize s ht hr hg he (D := fun n w ↦ ((Q n w).2.1^2,-(Q n w).2.2^2))
      ((hl.snd_nhds.fst_nhds.pow 2).prodMk_nhds (hl.snd_nhds.snd_nhds.pow 2).neg)
        (scale_tangent s ht hr h)
  | joint =>
    exact linearize_zero s ht hr (both_geometry ht hr hl hb hh)

theorem held_gain (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Held s t r (k.null t) Q) :
    GainExpansion s ht hr Q := by
  obtain ⟨hl,hu⟩ := comparisons s ht hr (k.mem t r) h (k.stable t)
  have hc := chart_limit s ht hr (k.mem t r) h
  have ha := held_linear s ht hr hm h
  have hb := boundedInProbability_of_limit (limit_of_sub_tendstoInMeasure
    ((influence_clt s ht hr).continuous_comp (continuous_project t r (k.direction t r)))
    (fluctuation_measurable hm) ha)
  have hx := shape_gain ht hr hc (competitive s ht hr (k.mem t r) h) hb ha
    (FKMLHeld.expansion s ht hr hm hc hl hu)
  have hh := hx.add (gain_oracle s ht hr hm hl hu)
  rw [add_zero] at hh
  refine hh.congr fun i ↦ ?_
  rw [total_split s t r (fun n w ↦ toChart t r (Q n w))]
  ring

end Asymptotics.FKMLHeld
