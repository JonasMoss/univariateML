module

public import UnivariateML.Family.Endpoint2GeneralizedBeta
public import Asymptotics.Basic.BinaryDecision
public import Asymptotics.Basic.SelectionPriority
public import Asymptotics.Families.GenBetaSoftSharp
public import Asymptotics.Families.GenBetaSoftExist
public import Asymptotics.Families.GenBetaSoftTransfer

set_option linter.style.header false

/-! # Attainment probabilities at the generalized beta power face

Two global fits can resolve a tie in opposite ways. Their exact
sharp-selection indicators have the same limit, so simultaneous
attainment has vanishing probability. The sharp fit is approachable by
finite triples. Thus ordinary attainment can be tested in the finite
model alone.

## Deviations

The observations are on the log-distance scale at positive shift
and rate. The probability bounds allow nonmeasurable existence events
and do not assert uniqueness within either branch.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaSoft
open GenBetaPowerLocal (V positiveDomain)
open Face (highProbability highProbability_iff highProbability_atTop)
open Twopiece4GedGlobalPoisson (globalShape)
open Twopiece4GedPathLaw (law)
open LeftGammaRace (profiled)
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {r c : ℝ} {n : ℕ}

/-- Existence of a maximum over finite triples in the order power,
lower shape, upper shape. -/
def finiteMLE (y : Fin n → ℝ) : Prop :=
  ∃ v ∈ positiveDomain, IsMaxOn (fun w : V ↦ sample y (w 0) (w 1) (w 2)) positiveDomain v

theorem finiteMLE_iff (hn : 0 < n) (hr : 0 < r) (hc : 0 < c)
    {x : Fin n → ℝ} (hx : ∀ j, 0 ≤ x j) :
    finiteMLE (fun j ↦ c + x j) ↔ FiniteAttained hn r c x := by
  constructor
  · rintro ⟨v, hv, hm⟩
    have hu : ∀ a p q : ℝ, 0 < a → 0 < p → 0 < q →
        sample (fun j ↦ c + x j) a p q ≤ sample (fun j ↦ c + x j) (v 0) (v 1) (v 2) := by
      intro a p q ha hp hq
      let w : V := WithLp.toLp 2 ![a, p, q]
      have hw : w ∈ positiveDomain := ⟨ha, hp, hq⟩
      have h := isMaxOn_iff.mp hm w hw
      simpa [w] using h
    exact ⟨v 0, v 1, v 2, hv.1, hv.2.1, hv.2.2, fun _ hA ↦
      sharp_le_of_finite hn hr hc hx hu hA, hu⟩
  rintro ⟨a, p, q, ha, hp, hq, hb⟩
  refine ⟨WithLp.toLp 2 ![a, p, q], ⟨ha, hp, hq⟩, isMaxOn_iff.mpr ?_⟩
  intro w hw
  simpa using hb.2 (w 0) (w 1) (w 2) hw.1 hw.2.1 hw.2.2

/-- At a winning sharp fit the sharp value is the actual supremum
over finite triples, including in the absence of a finite maximizer. -/
theorem sharp_supremum (hn : 0 < n) (hr : 0 < r) (hc : 0 < c)
    {x : Fin n → ℝ} (hx : ∀ j, 0 ≤ x j) {A : ℝ} (hA : 0 < A)
    (hb : Beats hn r c x (profiled hn r x (A, 0))) :
    IsLUB ((fun w : V ↦ sample (fun j ↦ c + x j) (w 0) (w 1) (w 2)) '' positiveDomain)
      (profiled hn r x (A, 0)) := by
  constructor
  · rintro _ ⟨v, hv, rfl⟩
    exact hb.2 (v 0) (v 1) (v 2) hv.1 hv.2.1 hv.2.2
  intro z hz
  refine sharp_le_of_finite hn hr hc hx ?_ hA
  intro a p q ha hp hq
  let w : V := WithLp.toLp 2 ![a, p, q]
  have hw : w ∈ positiveDomain := ⟨ha, hp, hq⟩
  have hh := hz (mem_image_of_mem _ hw)
  simpa [w] using hh

open UnivariateML.Endpoint2GeneralizedBeta (logLik unitData)
open Real (exp log)

/-- On the original scale the log Jacobian is common to every trial. -/
theorem dossier_sample {b : ℝ} (hb : 0 < b) {y : Fin n → ℝ} (hy : ∀ j, 0 < y j)
    (v : V) :
    logLik (fun j ↦ b * exp (-y j)) b (v 1) (v 2) (v 0) =
      sample y (v 0) (v 1) (v 2) - ∑ j, log (b * exp (-y j)) := by
  rw [logLik, sample, ← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro j _
  have hu : unitData (fun k ↦ b * exp (-y k)) b (v 0) j = exp (-(v 0 * y j)) := by
    rw [unitData, mul_div_cancel_left₀ _ hb.ne', Real.rpow_def_of_pos (Real.exp_pos _),
      Real.log_exp, neg_mul, mul_comm]
  rw [hu, Real.log_exp, point, GenBetaSuperunitShape.physicalLog_eq _ (hy j)]
  simp [GenBetaConditionalAllFreeShape.gapLog]
  ring

def ordinary (b : ℝ) (x : Fin n → ℝ) : Prop :=
  ∃ v ∈ positiveDomain, IsMaxOn (fun w : V ↦ logLik x b (w 1) (w 2) (w 0)) positiveDomain v

theorem ordinary_iff {b : ℝ} (hb : 0 < b) {y : Fin n → ℝ} (hy : ∀ j, 0 < y j) :
    ordinary b (fun j ↦ b * exp (-y j)) ↔ finiteMLE y := by
  simp only [ordinary, finiteMLE, isMaxOn_iff, dossier_sample hb hy, sub_le_sub_iff_right]

theorem Global.sharp_probability {s : IIDSample P (expMeasure r)}
    {m : EstimatorSequence Ω (ℝ × ℝ)} {Q : EstimatorSequence Ω ℝ}
    (hw : Global s c m Q) (hr : 0 < r) (hc : 0 < c) :
    Tendsto (fun n ↦ P {ω | (m.estimate n ω).2 = 0}) atTop
      (𝓝 (law {z | globalShape z = 0})) :=
  BinaryDecision.indicator_tendsto (fun n ω ↦ (m.estimate n ω).2 = 0)
    (fun z ↦ globalShape z = 0) (hw.hard_law hr hc)

theorem probabilities (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r)) :
    Tendsto (fun n ↦ P {ω | ∃ hn : 0 < n, SharpAttained hn r c (fun j ↦ s.obs j ω)})
      atTop (𝓝 (law {z | globalShape z = 0})) ∧
    Tendsto (fun n ↦ P {ω | finiteMLE (fun j : Fin n ↦ c + s.obs j ω)})
      atTop (𝓝 (1 - law {z | globalShape z = 0})) ∧
    Tendsto (fun n ↦ P {ω | (∃ hn : 0 < n, SharpAttained hn r c (fun j ↦ s.obs j ω)) ∧
      finiteMLE (fun j : Fin n ↦ c + s.obs j ω)}) atTop (𝓝 0) := by
  obtain ⟨h, _, hh, he⟩ := exists_prefer hr hc s false
  obtain ⟨f, _, hf, fe⟩ := exists_prefer hr hc s true
  let G (n : ℕ) := {ω | ((∃ hn : 0 < n, SharpAttained hn r c (fun j ↦ s.obs j ω)) ↔
      (h.estimate n ω).2 = 0) ∧
    (finiteMLE (fun j : Fin n ↦ c + s.obs j ω) ↔ (f.estimate n ω).2 ≠ 0) ∧
    ((f.estimate n ω).2 = 0 → (h.estimate n ω).2 = 0)}
  have hg : ∀ᶠ i in highProbability P, i.2 ∈ G i.1 := by
    filter_upwards [he, fe, hf, positive_data s,
      highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with i ha hb hw hx hn
    have ha' : (h.estimate i.1 i.2).2 = 0 ↔
        SharpAttained hn r c (fun j ↦ s.obs j i.2) := ha hn
    have hb' : (f.estimate i.1 i.2).2 = 0 ↔
        ¬ FiniteAttained hn r c (fun j ↦ s.obs j i.2) := hb hn
    refine ⟨⟨fun ⟨_, h⟩ ↦ ha'.mpr h, fun hz ↦ ⟨hn, ha'.mp hz⟩⟩,
      (finiteMLE_iff hn hr hc hx).trans ?_, fun hz ↦ ha'.mpr ?_⟩
    · exact (not_not.symm).trans (not_congr hb'.symm)
    rcases hw hn with ⟨hp, _, hw⟩ | ⟨a, p, ha, hp, hq, _, hw⟩
    · exact ⟨_, hp, by rw [← hz]; exact hw⟩
    exact False.elim (hb'.mp hz ⟨a, p, _, ha, hp, hq, hw⟩)
  exact SelectionPriority.limits
    (A := fun n ↦ {ω | (h.estimate n ω).2 = 0})
    (B := fun n ↦ {ω | (f.estimate n ω).2 = 0})
    (H := fun n ↦ {ω | ∃ hn : 0 < n, SharpAttained hn r c (fun j ↦ s.obs j ω)})
    (F := fun n ↦ {ω | finiteMLE (fun j : Fin n ↦ c + s.obs j ω)})
    (G := G)
    (fun n ↦ measurableSet_eq_fun (h.measurable_estimate n).snd measurable_const)
    (fun n ↦ measurableSet_eq_fun (f.measurable_estimate n).snd measurable_const)
    (hh.sharp_probability hr hc) (hf.sharp_probability hr hc)
    (highProbability_iff.mp hg) (fun _ _ hω ↦ hω)

/-- Every winning report diagnoses ordinary attainment on the same
high-probability event. This allows arbitrary tie breaking. -/
theorem attainment_agreement (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r)) :
    ∀ᶠ i in highProbability P, ∀ hn : 0 < i.1, ∀ v Q,
      Wins hn r c (fun j ↦ s.obs j i.2) v Q →
      (v.2 = 0 ↔ SharpAttained hn r c (fun j ↦ s.obs j i.2)) ∧
      (0 < v.2 ↔ finiteMLE (fun j : Fin i.1 ↦ c + s.obs j i.2)) := by
  have ht : ∀ᶠ i in highProbability P,
      ¬ ((∃ hn : 0 < i.1, SharpAttained hn r c (fun j ↦ s.obs j i.2)) ∧
        finiteMLE (fun j : Fin i.1 ↦ c + s.obs j i.2)) := by
    simpa only [highProbability_iff, not_not] using (probabilities hr hc s).2.2
  filter_upwards [ht, positive_data s] with i hi hx hn v Q hw
  rcases hw with ⟨hp, hz, hw⟩ | ⟨a, p, ha, hp, hQ, hv, hw⟩
  · have hs : SharpAttained hn r c (fun j ↦ s.obs j i.2) :=
      ⟨_, hp, by rw [← hz]; exact hw⟩
    exact ⟨iff_of_true hz hs, iff_of_false (not_lt.mpr hz.le)
      (fun hf ↦ hi ⟨⟨hn, hs⟩, hf⟩)⟩
  have hf := (finiteMLE_iff hn hr hc hx).mpr ⟨a, p, Q, ha, hp, hQ, hw⟩
  have hv' : 0 < v.2 := by rw [hv]; dsimp; positivity
  exact ⟨iff_of_false hv'.ne' (fun hs ↦ hi ⟨⟨hn, hs⟩, hf⟩), iff_of_true hv' hf⟩

theorem ordinary_probability {b : ℝ} (hb : 0 < b) (hr : 0 < r) (hc : 0 < c)
    (s : IIDSample P (expMeasure r)) :
    Tendsto (fun n ↦ P {ω | ordinary b (fun j : Fin n ↦ b * exp (-(c + s.obs j ω)))})
      atTop (𝓝 (1 - law {z | globalShape z = 0})) := by
  refine SelectionPriority.transfer (G := fun n ↦ {ω | ∀ j : Fin n, 0 ≤ s.obs j ω})
    (highProbability_iff.mp (positive_data s)) ?_ (probabilities hr hc s).2.1
  intro n ω hw
  exact ordinary_iff hb (fun j ↦ add_pos_of_pos_of_nonneg hc (hw j))

end
end Asymptotics.GenBetaSoft
end
