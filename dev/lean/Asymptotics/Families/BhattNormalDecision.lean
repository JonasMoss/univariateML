module

public import Asymptotics.Families.BhattMatchedEightSample
public import Asymptotics.Families.BhattNormalChart
public import Asymptotics.Families.NormalFaceDecision
public import Asymptotics.Families.EMGNormalMomentsSign

set_option linter.style.header false

/-! # Exact normal selection in the Bhattacharjee family

Compare the best normal with all positive uniform half-widths, including
the uniform boundary itself. With probability tending to one, a positive
empirical excess kurtosis selects the normal strictly and a negative one
admits a strict improvement. This works with the true mean held at zero
and with the mean fitted.

## Deviations

Observations are standard normal. We prove the decision and its limiting
probability. No assertion about uniqueness of a positive-width maximizer
is needed. The probability of a strict win uses outer measure.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.BhattNormalDecision
open NormalFaceFit
open BhattNormalChart (criterion)
open BhattMatchedEight
open Bhatt (fitDomain fitLog)
open Supp3BhattVarianceChart (width)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {n : ℕ} {x : Fin n → ℝ} {m s t δ : ℝ}
local notation "N" => gaussianReal 0 1

noncomputable def center (held : Bool) (x : Fin n → ℝ) : ℝ :=
  if held then 0 else first x

/-- Positive widths at positive Gaussian SD, together with the uniform
face whenever the fitted interval contains the entire sample. -/
def values (held : Bool) (x : Fin n → ℝ) : Set ℝ :=
  {y | (∃ p ∈ fitDomain, 0 < p.1 ∧ (held = true → p.2.1 = 0) ∧ y = criterion x p) ∨
    (∃ a m : ℝ, 0 < a ∧ (held = true → m = 0) ∧ (∀ i, |x i - m| ≤ a) ∧
      y = -log (2*a) + log (2*π)/2)}

theorem criterion_eq (hn : 0 < n) (hs : 0 < s) :
    criterion x (s*width t,m,s*Supp3BhattVarianceChart.scale t) =
      normal x m s + gain x m s t := by
  rw [← BhattNormalChart.normal hn hs]
  unfold criterion gain
  rw [EMGNormalSample.avg_sub]
  ring

private theorem centered (held : Bool) (x : Fin n → ℝ) :
    center held x = first x ∨ center held x = 0 := by
  cases held <;> simp [center]

theorem chart (sample : IIDSample P N) (held : Bool) (hδ : 0 < δ) (hd : δ ≤ 1 / 16) :
    ∃ G : ℕ → Set Ω, Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w, w ∈ G n → 0 < n → let x := data sample n w;
                                Chart x (center held x) (values held x) (gain x) δ := by
  obtain ⟨G,hG,hg⟩ := BhattNormalChart.confine sample hδ
  obtain ⟨H,hH,hh⟩ := BhattNormalChart.uniform_excluded sample
  refine ⟨fun n ↦ G n ∩ H n,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [Set.compl_inter]; exact measure_union_le _ _
  intro n w hw hn x
  constructor
  · rintro y (⟨p,hp,ha,hc,rfl⟩ | ⟨a,m,ha,_,hm,rfl⟩) hy
    · obtain ⟨m,s,t,hm,hs,hs',ht,ht',rfl⟩ := hg n w hw.1 hn p hp hy
      have ht0 : 0 < t := by
        apply lt_of_le_of_ne ht
        rintro rfl
        simp [BhattNormalChart.width_zero] at ha
      refine ⟨m,s,t,?_,hm,hs',ht0,ht',criterion_eq hn hs⟩
      cases held
      · exact Or.inl rfl
      · exact Or.inr ⟨rfl,hc rfl⟩
    · exact False.elim ((hh n w hw.2 hn a m ha hm).not_ge hy)
  · intro s t hs ht ht'
    obtain ⟨hp,ha⟩ := BhattNormalChart.chart_mem (center held x) hs ht (by linarith)
    exact Or.inl ⟨_,hp,ha,fun he ↦ by simp [center,he],(criterion_eq hn hs).symm⟩

theorem agreement (sample : IIDSample P N) (held : Bool) :
    Tendsto (fun n ↦ P {ω | let x := data sample n ω;
                            ¬ Decision x (center held x) (values held x) (√(n : ℝ) * empirical x)})
      atTop (𝓝 0) := by
  apply NormalFaceFit.agreement sample (center held) empirical (values held) gain
    (k := 4) (b := 1 / 2700) (by decide) C_pos (by norm_num)
  · exact fun x ↦ comparison x (centered held x)
  · exact fun _ ↦ chart sample held
  · exact fun hη ↦ EMGNormalMoments.quartic_strip sample hη

/-- The probability that the best normal strictly beats every positive
uniform half-width tends to one half under either mean constraint. -/
theorem probability (sample : IIDSample P N) (held : Bool) :
    Tendsto (fun n ↦ P {ω | let x := data sample n ω;
                            Wins x (center held x) (values held x)}) atTop (𝓝 (1 / 2)) := by
  let G (n : ℕ) := {ω | let x := data sample n ω;
                        Decision x (center held x) (values held x) (√(n : ℝ) * empirical x)}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := agreement sample held
  exact SelectionPriority.transfer hG (fun _ _ hw ↦ Decision.iff hw)
    (EMGNormalMoments.quartic_half sample)

/-- Positive empirical excess kurtosis and strict normal selection agree
up to events of vanishing probability. -/
theorem kurtosis (sample : IIDSample P N) (held : Bool) :
    Tendsto (fun n ↦ P {ω | let x := data sample n ω;
                            ¬ (Wins x (center held x) (values held x) ↔
                               0 < EMGNormalMoments.excess x held)}) atTop (𝓝 0) := by
  have h := (agreement sample held).add (EMGNormalMoments.quartic_sign sample held)
  rw [add_zero] at h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  by_contra hbad
  rw [Set.mem_union, Set.mem_ofPred_eq, Set.mem_ofPred_eq, not_or, not_not, not_not] at hbad
  exact hw ((Decision.iff hbad.1).trans hbad.2.symm)

end Asymptotics.BhattNormalDecision
