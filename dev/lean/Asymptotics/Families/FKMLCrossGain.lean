module

public import Asymptotics.Families.FKMLCrossDef
import all Asymptotics.Families.FKMLHeldTransfer
import all Asymptotics.Families.FKMLJointGainLimit
import all Asymptotics.Families.FKMLJointGainOracle
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Gains with a subset of mobile fractional endpoints

A fixed endpoint has zero shift, so its canonical gain and its contribution
to the fixed-shape gain error vanish. A mobile endpoint uses the approximate
stationarity comparison and the canonical power maximizer.

## Deviations
The comparison assumes tight endpoint shifts and the stated side fits.
The fitted gain here keeps the shapes at their true values.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.FKMLJoint Asymptotics.FKMLHeld
namespace Asymptotics.FKMLCross

attribute [local instance] poissonLaw_probability
variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def selectedGain (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (a b : Bool) (n : ℕ) (w : Ω) :=
  keep a (Window.sampleLog 1 (1/t) (leftGaps s t r) (roots s ht hr n w).1 n w) +
  keep b (Window.sampleLog 1 (1/r) (rightGaps s t r) (roots s ht hr n w).2 n w)

private theorem side_loss (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1)
    {Y Z : ℕ → Ω → ℝ} {a : Bool} (hf : SideFit a t r s Y)
    (hY : BoundedInProbability P Y) (hZ : BoundedInProbability P Z)
    (hz : ∀ n > 0, ∀ w, feasible (scale 1 (1 / t) n) n (fun j ↦ y.obs j w) (Z n w) ∧
      Edge.score (gapLaw t r) (1 / t) (scale 1 (1 / t) n) n (fun j ↦ y.obs j w) (Z n w) = 0) :
    Tendsto (fun i ↦ Window.sampleLog 1 (1/t) y (Y i.1 i.2) i.1 i.2 -
      keep a (Window.sampleLog 1 (1/t) y (Z i.1 i.2) i.1 i.2)) (highProbability P) (𝓝 0) := by
  cases a
  · apply tendsto_const_nhds.congr'
    simp only [SideFit, Bool.false_eq_true, ↓reduceIte] at hf
    filter_upwards [hf] with i hi
    simp [keep, hi, Window.sampleLog, Window.logMark]
  · exact FKMLHeld.canonical_loss ht hr s y hy hp hf hY hZ hz

private theorem side_condition (ht : t ∈ Frac) (hr : r ∈ Frac)
    (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    {a : Bool} {Y : ℕ → Ω → ℝ} (hf : SideFit a t r s Y) :
    ∀ᶠ i in highProbability P, Y i.1 i.2 = 0 ∨ Accurate y i.1 i.2 (Y i.1 i.2) 1 := by
  cases a
  · simp only [SideFit, Bool.false_eq_true, ↓reduceIte] at hf
    exact hf.mono fun _ hi ↦ Or.inl hi
  · exact (FKMLHeld.residual ht hr s y hy hf one_pos).mono fun _ hi ↦ Or.inr hi

private theorem side_control (s : IIDSample P unitLaw) (y : IIDSample P (gapLaw t r))
    (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hp : ∀ j w, s.obs j w ∈ Ioo (0 : ℝ) 1)
    (hy : ∀ j w, y.obs j w = gap t r (s.obs j w))
    {K ε : ℝ} (hK : 0 < K) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ h : ℝ, |(i.1:ℝ)^t * h| ≤ K →
      ((i.1:ℝ)^t * h = 0 ∨ Accurate y i.1 i.2 ((i.1:ℝ)^t * h) 1) →
      (∀ j < i.1, 0 < gap t r (s.obs j i.2) + h) ∧
      ∀ k : ℝ, |(i.1:ℝ)^r * k| ≤ K →
        (∀ j < i.1, 0 < gap r t (1-s.obs j i.2) + k) →
        |Gain.sideError s t r i.1 i.2 h k| < ε := by
  filter_upwards [Gain.side_small s y ht hr hp hy hK hε,
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hn
  rintro h hh (hz | ha)
  · have h₀ := (mul_eq_zero.mp hz).resolve_left
      (Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) t).ne'
    subst h
    refine ⟨fun j _ ↦ by simpa using Path.gap_pos' ht hr (hp j i.2), ?_⟩
    intro k _ _
    simpa [Gain.sideError, centeredGain] using hε
  · exact ⟨support_of_accurate s y hy hn ha, fun k hk hs ↦ hi h k hh hk hs ha⟩

private theorem error_small {K ε : ℝ} (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (1 / 2 : ℝ) 1) (hK : 0 < K) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ h k : ℝ,
      |(i.1:ℝ)^t * h| ≤ K → |(i.1:ℝ)^r * k| ≤ K →
      ((i.1:ℝ)^t * h = 0 ∨ Accurate (leftGaps s t r) i.1 i.2 ((i.1:ℝ)^t * h) 1) →
      ((i.1:ℝ)^r * k = 0 ∨ Accurate (rightGaps s t r) i.1 i.2 ((i.1:ℝ)^r * k) 1) →
      |gainError s t r i.1 i.2 h k| < ε := by
  have hp (j : ℕ) (w : Ω) : (orientedLeft s).obs j w ∈ Ioo (0:ℝ) 1 := inside_mem _
  have hp' (j : ℕ) (w : Ω) : (orientedRight s).obs j w ∈ Ioo (0:ℝ) 1 :=
    ⟨sub_pos.mpr (hp j w).2,sub_lt_self _ (hp j w).1⟩
  have hl := side_control (orientedLeft s) (leftGaps s t r) ht hr hp (fun _ _ ↦ rfl)
    hK (half_pos hε)
  have hr' := side_control (orientedRight s) (rightGaps s t r) hr ht hp' (fun _ _ ↦ rfl)
    hK (half_pos hε)
  filter_upwards [hl,hr',highProbability_atTop P (eventually_gt_atTop 0)] with i hL hR hn
  intro h k hh hk ha hb
  obtain ⟨hy,hl'⟩ := hL h hh ha
  obtain ⟨hz,hr''⟩ := hR k hk hb
  have hy' : ∀ j < i.1, 0 < gap t r (1-(orientedRight s).obs j i.2) + h := by
    simpa only [orientedLeft,orientedRight,sub_sub_cancel] using hy
  have hz' : ∀ j < i.1, 0 < gap r t (1-(orientedLeft s).obs j i.2) + 0 := by
    intro j _
    rw [add_zero]
    exact Path.gap_pos' hr ht (hp' j i.2)
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  rw [gainError_eq s ht0 hr0 hn hy hz]
  have hh' := hl' 0 (by simpa using hK.le) hz'
  have hk' := hr'' h hh hy'
  exact (abs_add_le _ _).trans_lt ((add_lt_add hh' hk').trans_eq (add_halves _))

theorem gain_error (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {Q : ℕ → Ω → Chart} {a b : Bool} (hf : Fits s t r Q a b)
    (hb : BoundedInProbability P (report t r Q)) :
    Tendsto (fun i ↦ fittedGain s t r (fun n w ↦ toChart t r (Q n w)) i.1 i.2 -
      selectedGain s ht hr a b i.1 i.2) (highProbability P) (𝓝 0) := by
  obtain ⟨hf,hg⟩ := hf
  obtain ⟨hL,hR⟩ := split_bound hb
  obtain ⟨hz,hv⟩ := split_bound (roots_bound s ht hr)
  have hp (j : ℕ) (w : Ω) : (orientedLeft s).obs j w ∈ Ioo (0:ℝ) 1 := inside_mem _
  have hp' (j : ℕ) (w : Ω) : (orientedRight s).obs j w ∈ Ioo (0:ℝ) 1 :=
    ⟨sub_pos.mpr (hp j w).2,sub_lt_self _ (hp j w).1⟩
  have hl := side_loss ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl)
    hp hf hL hz (fun _ hn w ↦ poleFit_spec ⟨by linarith [ht.1],ht.2⟩
      ⟨by linarith [hr.1],hr.2.le⟩ (leftGaps s t r) hn w)
  have hr' := side_loss hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl)
    hp' hg hR hv (fun _ hn w ↦ poleFit_spec ⟨by linarith [hr.1],hr.2⟩
      ⟨by linarith [ht.1],ht.2.le⟩ (rightGaps s t r) hn w)
  have herr : Tendsto (fun i ↦ gainError s t r i.1 i.2
      (toChart t r (Q i.1 i.2)).1.1 (toChart t r (Q i.1 i.2)).1.2)
      (highProbability P) (𝓝 0) := by
    have ha := side_condition ht hr (orientedLeft s) (leftGaps s t r) (fun _ _ ↦ rfl) hf
    have hu := side_condition hr ht (orientedRight s) (rightGaps s t r) (fun _ _ ↦ rfl) hg
    rw [Metric.tendsto_nhds]
    intro e he
    apply highProbability_of_bounded hb
    intro R hR
    filter_upwards [ha,hu,error_small s ht hr hR he] with i h1 h2 h3
    intro h4
    rw [Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,max_le_iff] at h4
    rw [Real.dist_eq,sub_zero]
    exact h3 _ _ h4.1 h4.2 h1 h2
  have hh := herr.add (hl.add hr')
  simp only [zero_add] at hh
  refine hh.congr' (Eventually.of_forall fun i ↦ ?_)
  simp only [fittedGain,selectedGain,gainError,report,scaledReport]
  ring

end Asymptotics.FKMLCross
