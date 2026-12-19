module

public import Asymptotics.Families.GenBetaSoftGamma
public import Asymptotics.Families.GenBetaSoftConditional
public import Asymptotics.Families.GenBetaSoftProbability

set_option linter.style.header false

/-! # The closed generalized beta fit at a smaller power endpoint

The optimized value is the supremum over ordinary triples. Feasible
shifted exponentials cannot exceed it, and every gamma trial loses
strictly with probability tending to one. The width flag detects
ordinary attainment for the original observations.

## Deviations

The endpoint is held, all three shapes are free and log distances have
a fixed strictly positive shift. The estimator law includes branch
agreement but does not establish uniqueness within the finite branch.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaSoft
noncomputable section

open ProbabilityTheory Face LeftGammaRace
open scoped ENNReal
variable {n : ℕ} {r c : ℝ} {x : Fin n → ℝ} {v : ℝ × ℝ} {q : ℝ}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P (expMeasure r)} {m : EstimatorSequence Ω (ℝ × ℝ)}
  {Q : EstimatorSequence Ω ℝ}

open LeftGammaClosure LeftGammaJointRace Twopiece4GedGlobalPoisson Twopiece4GedPathLaw

open GenBetaPowerLocal (V positiveDomain)

def sharpProbability := law {z | globalShape z = 0}

theorem sharp_bounds : 0 < sharpProbability ∧ sharpProbability < 1 := by
  have he : jointLaw {z : Z × ℝ | globalShape z.1 = 0} = sharpProbability := by
    have h := globalTuple_aemeasurable.fst.nullMeasurableSet_preimage
      (measurableSet_singleton (0 : ℝ))
    have hp : jointLaw.map Prod.fst = law := by simp [jointLaw]
    rw [← hp] at h
    have hh := Measure.map_apply₀ measurable_fst.aemeasurable h
    rw [hp] at hh
    exact hh.symm
  rw [← he]
  refine ⟨hard_positive, ?_⟩
  have hm := decision_law.aemeasurable.nullMeasurableSet_preimage
    (measurableSet_singleton (0 : ℝ))
  have hf := finite_positive
  change 0 < jointLaw ((fun z : Z × ℝ ↦ globalShape z.1) ⁻¹' {0})ᶜ at hf
  rw [measure_compl₀ hm (measure_ne_top _ _), measure_univ] at hf
  exact tsub_pos_iff_lt.mp hf

def value (hn : 0 < n) (r c : ℝ) (x : Fin n → ℝ) (v : ℝ × ℝ) (q : ℝ) :=
  if v.2 = 0 then profiled hn r x v
  else sample (fun j ↦ c + x j) (n * r / v.2) (v.1 / (n * r / v.2)) q

theorem Wins.value_spec {hn : 0 < n} (hw : Wins hn r c x v q) (hr : 0 < r) (hc : 0 < c)
    (hx : ∀ i, 0 ≤ x i) :
    Beats hn r c x (value hn r c x v q) ∧
    IsLUB ((fun w : V ↦ sample (fun j ↦ c + x j) (w 0) (w 1) (w 2)) '' positiveDomain)
      (value hn r c x v q) := by
  rcases hw with ⟨hA, hz, hb⟩ | ⟨a, p, ha, hp, hq, rfl, hb⟩
  · have hv : v = (v.1, 0) := Prod.ext rfl hz
    rw [value, ite_eq_left hz]
    refine ⟨hb, ?_⟩
    rw [hv] at hb ⊢
    exact sharp_supremum hn hr hc hx hA hb
  have ht : 0 < n * r / a := by positivity
  simp only [value, ite_eq_right ht.ne', div_div_cancel₀ (by positivity : (n : ℝ) * r ≠ 0),
    mul_div_cancel_right₀ _ ha.ne']
  refine ⟨hb, ?_, ?_⟩
  · rintro _ ⟨w, hw, rfl⟩
    exact hb.2 _ _ _ hw.1 hw.2.1 hw.2.2
  · intro z hz
    let w : V := WithLp.toLp 2 ![a, p, q]
    have hw : w ∈ positiveDomain := ⟨ha, hp, hq⟩
    have hh := hz (mem_image_of_mem _ hw)
    simpa [w] using hh

theorem Global.closed (hw : Global s c m Q) (hr : 0 < r) (hc : 0 < c)
    {b : ℝ} (hb : 0 < b) :
    ∀ᶠ i in highProbability P, ∀ hn : 0 < i.1,
      let x := fun j : Fin i.1 ↦ s.obs j i.2
      let L := value hn r c x (m.estimate i.1 i.2) (Q.estimate i.1 i.2)
      IsLUB ((fun w : V ↦ sample (fun j ↦ c + x j) (w 0) (w 1) (w 2)) '' positiveDomain) L ∧
      (∀ d A : ℝ, 0 < A → (∀ j, d ≤ c + x j) →
        (∑ j, (log A - A * (c + x j - d))) ≤ L) ∧
      (∀ q t : ℝ, 0 < q → 0 < t → (∑ j, log (gammaPDFReal q t (c + x j))) < L) ∧
      (0 < (m.estimate i.1 i.2).2 ↔ ordinary b (fun j ↦ b * exp (-(c + x j)))) := by
  filter_upwards [hw, positive_data s, gamma_exclusion hr hc s, attainment_agreement hr hc s]
    with i hi hx hg ht hn
  intro x L
  obtain ⟨hs, hl⟩ := (hi hn).value_spec hr hc hx
  refine ⟨hl, fun d A hA hd ↦ (shift_le_profile hn hr hA hd).trans (hs.1 _ hA), ?_, ?_⟩
  · intro q t hq ht
    have he := hg q t hq ht
    rw [← Fin.sum_univ_eq_sum_range (f := fun j ↦ log (gammaPDFReal q t (c + s.obs j i.2))),
      ← Fin.sum_univ_eq_sum_range (f := fun j ↦ log r - r * s.obs j i.2)] at he
    exact he.trans_le ((sharp_truth hn hr hx).trans (hs.1 _ hr))
  · rw [ordinary_iff hb (y := fun j ↦ c + x j) (fun j ↦ add_pos_of_pos_of_nonneg hc (hx j))]
    exact (ht hn _ _ (hi hn)).2

theorem closed_fit_limit (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r)) :
    (∃ m Q, Global s c m Q) ∧
    ∀ m Q, Global s c m Q →
      TendstoInDistribution (report s c m Q) atTop (limit r) (fun _ ↦ P) jointLaw :=
  ⟨exists_global hr hc s, fun _ _ h ↦ h.joint hr hc⟩

end
end Asymptotics.GenBetaSoft
end
