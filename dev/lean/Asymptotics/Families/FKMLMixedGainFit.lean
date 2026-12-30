module

public import Asymptotics.Families.FKMLMixedGainCompare
public import Asymptotics.Families.FKMLMultiTrial
public import Asymptotics.Families.FKMLRegularGain
import all Asymptotics.Families.FKMLRegularGlobal
import Asymptotics.Families.FKMLSlowSlice
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mixed likelihood gains at global FKML fits

Evaluate the two-sided comparison on the original physical observations.
Reflection is applied to the data and parameters together. No additional
measurability of the intermediate inverse probabilities is needed.

## Deviations
Any compatible parameter holds. Requires a bounded scaled fit and a
relative clearance bound on the fast side, explicitly displayed below.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {Q : ℕ → Ω → Chart} {R ε : ℝ}

theorem fitted_shift_gain (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : MultiFit s hq d f Q) (hR : 0 < R) (hε : 0 < ε) :
    ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      let z := orient d q
      let m := shift z (orient d (Q n w))
      let p := fun i ↦ (fromSide s d).obs i w
      let X := multiError d false q Q n w
      |(n : ℝ) ^ z.2.1 * m| ≤ R → ‖X‖ ≤ R →
      (∀ i < n, (1 + R)⁻¹ * gap z.2.1 z.2.2 (p i) ≤ gap z.2.1 z.2.2 (p i) + m) →
      ∃ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap z.2.1 z.2.2 (u i) = gap z.2.1 z.2.2 (p i) + m) ∧
      |sampleGain s q Q n w - logChange z.2.1 z.2.2 n p u + slowCost z (central s d q n w) X| ≤
        ε * ‖X‖ ^ 2 + K * n * m ^ 2 := by
  have hz := orient_domain d hq
  have ht₀ : 0 < (orient d q).2.1 := by linarith [ht.1]
  obtain ⟨δ, hδ, K, hK, h⟩ := same_shift (fromSide s d) hz ht hr hR hε
  refine ⟨K, hK, ?_⟩
  filter_upwards [sample_interior s, hf, multi_coordinates_in false s d f hq ht₀ hf, h]
    with w hp hw hc he
  filter_upwards [hw, he, hc.2.1.eventually (ge_mem_nhds hδ),
    hc.2.2.eventually (ge_mem_nhds hδ), hc.2.1.eventually_lt_const zero_lt_one,
    hc.1.snd_nhds.fst_nhds.eventually_const_lt ht₀] with n hn hb hm hx h₁ ha
  dsimp only
  intro hrm hrx hgap
  have hv := orient_domain d hn.1.1
  have hmove := multiChart_inverse false hz.1 ht₀ hv.1 ha
    (by linarith only [(abs_lt.mp h₁).1]) (by simp)
  have htrue (i : ℕ) (_ : i < n) : 0 < density ((observed s hq).obs i w) q := by
    change 0 < density (physical q (s.obs i w)) q
    rw [density_on hq (hp i)]
    exact weight_pos hq (hp i)
  have hcmp := isMaxOn_iff.mp hn.2 q ⟨hq, multiRegion_self d f q⟩
  rw [total_real _ _ _ _ htrue] at hcmp
  have hpos := total_positive (observed s hq) n w hn.1.1
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) hcmp))
  have H := hb _ _ hm hx hrm hrx hgap
  rw [hmove] at H
  have hd (i : ℕ) (hi : i < n) :
      0 < density (physical (orient d q) ((fromSide s d).obs i w)) (orient d (Q n w)) := by
    rw [fromSide_obs s d hp, orient_density d q hn.1.1]
    exact hpos i hi
  obtain ⟨u, hu, h⟩ := H hv hd
  refine ⟨u, hu, ?_⟩
  have heq : sampleGain s q Q n w =
      logTotal (orient d q) (fun i ↦ (fromSide s d).obs i w) n (orient d (Q n w)) -
        logTotal (orient d q) (fun i ↦ (fromSide s d).obs i w) n (orient d q) := by
    rw [sampleGain, logTotal, logTotal, ← Finset.sum_sub_distrib]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    rw [fromSide_obs s d hp, orient_density d q hn.1.1, orient_density d q hq]
    simp [logValue, hn.1.1, hq]
  rw [heq]
  exact h

end Asymptotics.FKMLMixed
