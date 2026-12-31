module

public import Asymptotics.Families.FKMLContactGainEnd
public import Asymptotics.Families.FKMLContactCriticalPole
public import Asymptotics.Families.FKMLContactLocScaleCritical
public import Asymptotics.Families.FKMLContactRegularCritical
import all Asymptotics.Families.FKMLContactRegularCritical
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The fitted critical FKML pole under every contact mask

After pinning the contact endpoint the limiting right shift is the
common Gaussian score, its projection onto a half-line or zero. The
location and scale fit uses its trial bracket on the original sample.

## Deviations
Canonical left contact. The mask reduction also applies above the
critical shape. The score coupling here is for shape one half.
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

theorem gain_end_cases (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hl : L ≤ highProbability P) {m : ℝ} (u : ℝ)
    (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (ho : GlobalFit s t oppositeOnly Q → Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 u))
    (hp : ∀ a, GlobalFit s t (pairMask a) Q →
      Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 (gainEnd (pairMask a) u)))
    (hr : GlobalFit s t locOpposite Q →
      Tendsto (fun i ↦ profileRate t i.1 * oppositeShift s t Q i.1 i.2) L (𝓝 u))
    (hs : GlobalFit s t scaleOpposite Q →
      Tendsto (fun i ↦ profileRate t i.1 * scaleOppositeShift s t Q i.1 i.2) L (𝓝 u))
    (hd : GlobalFit s t locScale Q → Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 u))
    (hv : GlobalFit s t spanMask Q →
      Tendsto (fun i ↦ profileRate t i.1 * shift t (Q i.1 i.2)) L (𝓝 u))
    (hy : GlobalFit s t locScaleOpposite Q →
      Tendsto (fun i ↦ profileRate t i.1 * tripleShift s t Q i.1 i.2) L (𝓝 u))
    (hb : ∀ g : Free, GlobalFit s t g Q → g.fast = true → g.slow = true →
      (g.loc = true ∨ g.scale = true) → Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 u)) :
    Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 (gainEnd f u)) := by
  rcases f with ⟨l,r,a,b⟩
  cases l <;> cases r <;> cases a <;> cases b
  · exact pinned_end s ht hm h hl hg (.inr rfl) rfl (.inl rfl)
  · exact ho h
  · exact pinned_end s ht hm h hl hg (.inr rfl) rfl (.inl rfl)
  · exact ho (reduce_both_shapes s ⟨by linarith [ht.1],ht.2.le⟩ h)
  · exact pinned_end s ht hm h hl hg (.inl rfl) rfl (.inl rfl)
  · exact scale_opposite_end s ht hm h hl hg (hs h)
  · exact hp false h
  · exact hb _ h rfl rfl (.inr rfl)
  · exact pinned_end s ht hm h hl hg (.inl rfl) rfl (.inr rfl)
  · exact loc_opposite_end s ht hm h hl hg (hr h)
  · exact hp true h
  · exact hb _ h rfl rfl (.inl rfl)
  · exact hd h
  · exact triple_end s ht hm h rfl hl hg (hy h)
  · exact profile_end s (by linarith [ht.1]) h rfl hl (hv h)
  · exact hb _ h rfl rfl (.inl rfl)

local notation "c" => (1 / 2 : ℝ)
open Asymptotics.FKMLCritical (reference)

private theorem physical_critical_end (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c locScale Q) (hl : L ≤ highProbability P) {m u : ℝ}
    (hg : Tendsto (fun i ↦ spacing s c i.1 i.2) L (𝓝 m))
    (hu : Tendsto (fun i ↦ reference (rightGaps s 1 c) i.1 i.2) L (𝓝 u)) :
    Tendsto (fun i ↦ scaledEnd c Q i.1 i.2) L (𝓝 u) := by
  have ht : c ∈ Ico c 1 := ⟨le_rfl,by norm_num⟩
  have hsc := add_error ((critical_anchored_error s).mono_left hl) (hu.const_mul (3/2:ℝ))
  have hh := trial_error (X:=fun n w ↦ criticalRate n*((Q n w).1.2-1))
    (show 0 < (9/4:ℝ) by norm_num) (critical_anchored_limit s)
    (critical_scale_bounds s (critical_trial_change s) h)
  have hσ := add_error ((highProbability_tendsto hh).mono_left hl) (hsc.div_const (9/4))
  have he := ((pinned_diff s ht hm h hl hg (.inl rfl)).const_mul c).add (hσ.const_mul (1+c))
  rw [show c*0+(1+c)*(3/2*u/(9/4))=u by ring] at he
  apply profile_end s (by norm_num) h rfl hl
  refine he.congr fun i ↦ ?_
  simp only [profileRate,ite_true,shift]
  ring

theorem critical_end_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c f Q) (hl : L ≤ highProbability P) {m u : ℝ}
    (hg : Tendsto (fun i ↦ spacing s c i.1 i.2) L (𝓝 m))
    (hu : Tendsto (fun i ↦ reference (rightGaps s 1 c) i.1 i.2) L (𝓝 u)) :
    Tendsto (fun i ↦ scaledEnd c Q i.1 i.2) L (𝓝 (gainEnd f u)) := by
  have ht : c ∈ Ico c 1 := ⟨le_rfl,by norm_num⟩
  refine gain_end_cases s ht hm h hl u hg ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_
  · intro ho
    have he := critical_error s hm ho
    rw [reference_gaps] at he
    have hh := add_error ((highProbability_tendsto he).mono_left hl) hu
    refine hh.congr fun i ↦ ?_
    rw [FKMLCritical.displacement,shift_identity (by norm_num),
      scaledEnd,profileRate,ite_eq_left rfl]
  · intro a hp
    refine clipped_end s ht hp hl hu
      (boundedInProbability_of_limit ((reference_joint s).continuous_comp continuous_fst)) ?_
    intro ε hε
    have htight := boundedInProbability_of_limit
      ((reference_joint s).continuous_comp continuous_snd)
    have hd := half_pos hε
    have hh := profile_close s ht hm hp (Z:=reference (rightGaps s 1 c)) htight hd
      (by positivity : 0 < ε/2/4)
    filter_upwards [hh,free_critical s hd] with i hi hroot
    simp only [profileRate,↓reduceIte,two_mul,add_halves] at hi ⊢
    exact hi hroot.1 hroot.2
  · intro hr
    have he := critical_of_relative s (opposite_pole s ht hm hr)
    simpa only [profileRate,ite_true] using add_error ((highProbability_tendsto he).mono_left hl) hu
  · intro hs
    have he := critical_of_relative s (scale_opposite_relative s ht hm hs)
    simpa only [profileRate,ite_true] using add_error ((highProbability_tendsto he).mono_left hl) hu
  · exact fun hd ↦ physical_critical_end s hm hd hl hg hu
  · exact fun hv ↦ add_error ((span_critical_close s hm hv).mono_left hl) hu
  · intro hy
    have he := Fast.critical_accurate s hm hy (Fast.equation s ht hm hy)
    simpa only [profileRate,ite_true] using add_error ((highProbability_tendsto he).mono_left hl) hu
  intro g hb ha ho hf
  have hs := both_shapes_tight s ht hm (both_close s ht hm hb ha ho hf)
  exact add_error ((both_critical_close s hm hb ha ho hf hs).mono_left hl) hu

end Asymptotics.FKMLContact
