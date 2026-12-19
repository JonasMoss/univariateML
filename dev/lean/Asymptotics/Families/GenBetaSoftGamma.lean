module

public import Asymptotics.Families.GenBetaGammaFaceApprox
public import Asymptotics.Families.GenBetaSoftExclude
import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false

/-! # Excluding gamma fits at a shifted exponential truth

Every gamma likelihood on positive data is the limit of finite
generalized beta likelihoods with powers tending to zero. A common
upper bound over small positive powers therefore also controls every
gamma fit, with the same margin.

## Deviations

The deterministic comparison requires positive observations. The
shifted exponential law has strictly positive shift and rate.
-/

public section
open MeasureTheory ProbabilityTheory Real Set Filter Topology
namespace Asymptotics.GenBetaSoft

open GenBetaGamma (gamma_approx fromFinite fromGamma)
open GenBetaSuperunitShape (physicalLog physicalLog_eq)
open GenBetaPowerLocal (positiveDomain)
open Face (highProbability highProbability_atTop highProbability_iff)

theorem gamma_le_of_small_power {n : ℕ} {x : ℕ → ℝ} {B : ℝ}
    (hx : ∀ j < n, 0 < x j)
    (hb : ∀ v ∈ positiveDomain, v 0 ≤ 1 → (∑ j ∈ Finset.range n, physicalLog v (x j)) ≤ B)
    {q t : ℝ} (hq : 0 < q) (ht : 0 < t) :
    (∑ j ∈ Finset.range n, log (gammaPDFReal q t (x j))) ≤ B := by
  obtain ⟨v, hv, hh, hl⟩ := gamma_approx q t hq ht
  have hm : Tendsto (fun k ↦ (v k 0)^2) atTop (𝓝 0) := by
    have hd := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousAt.tendsto.comp hh
    simpa [Function.comp_def, fromFinite, fromGamma] using hd
  have hs : Tendsto (fun k ↦ ∑ j ∈ Finset.range n, physicalLog (v k) (x j)) atTop
      (𝓝 (∑ j ∈ Finset.range n, log (gammaPDFReal q t (x j)))) := by
    apply tendsto_finsetSum
    intro j hj
    have hpos := hx j (Finset.mem_range.mp hj)
    refine (hl _ hpos).congr fun k ↦ ?_
    rw [physicalLog_eq _ hpos]
    rfl
  apply le_of_tendsto hs
  filter_upwards [hm.eventually (gt_mem_nhds one_pos)] with k hk
  exact hb _ (hv k) (by nlinarith only [show (v k 0)^2 < 1 from hk])

variable {r c : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem gamma_gap_of_small_power (hc : 0 < c) (s : IIDSample P (expMeasure r)) (B : ℕ → Ω → ℝ)
    (hf : ∀ᶠ i in highProbability P, ∀ v ∈ positiveDomain, v 0 ≤ 1 →
      (∑ j ∈ Finset.range i.1, physicalLog v (c + s.obs j i.2)) ≤ B i.1 i.2) :
    ∀ᶠ i in highProbability P, ∀ q t : ℝ, 0 < q → 0 < t →
      (∑ j ∈ Finset.range i.1, log (gammaPDFReal q t (c + s.obs j i.2))) ≤ B i.1 i.2 := by
  have hx : ∀ᵐ ω ∂P, ∀ j : ℕ, 0 < s.obs j ω :=
    ae_all_iff.mpr fun j ↦ TauCeti.Probability.ae_pos_of_hasLaw_expMeasure (s.law j)
  have hx' : ∀ᶠ i in highProbability P, ∀ j : ℕ, 0 < s.obs j i.2 :=
    highProbability_iff.mpr (tendsto_const_nhds.congr fun _ ↦ (ae_iff.mp hx).symm)
  filter_upwards [hf, hx'] with i h hi q t hq ht
  exact gamma_le_of_small_power (x := fun j ↦ c + s.obs j i.2)
    (fun j _ ↦ add_pos hc (hi j)) h hq ht

variable [IsProbabilityMeasure P]

theorem gamma_gap (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r)) :
    ∃ δ > (0 : ℝ), ∀ᶠ i in highProbability P, ∀ q t : ℝ, 0 < q → 0 < t →
      (∑ j ∈ Finset.range i.1, log (gammaPDFReal q t (c + s.obs j i.2))) ≤
        (∑ j ∈ Finset.range i.1, (log r - r * s.obs j i.2)) - i.1 * δ := by
  obtain ⟨δ, hd, h⟩ := finite_gap hr hc s 1 one_pos
  refine ⟨δ, hd, gamma_gap_of_small_power hc s
    (fun n ω ↦ (∑ j ∈ Finset.range n, (log r - r * s.obs j ω)) - n * δ) ?_⟩
  filter_upwards [h] with i hi v hv ha
  exact hi v hv (fun hbad ↦ ha.not_gt hbad.1)

theorem gamma_exclusion (hr : 0 < r) (hc : 0 < c) (s : IIDSample P (expMeasure r)) :
    ∀ᶠ i in highProbability P, ∀ q t : ℝ, 0 < q → 0 < t →
      (∑ j ∈ Finset.range i.1, log (gammaPDFReal q t (c + s.obs j i.2))) <
        (∑ j ∈ Finset.range i.1, (log r - r * s.obs j i.2)) := by
  obtain ⟨δ, hd, hg⟩ := gamma_gap hr hc s
  filter_upwards [hg, highProbability_atTop P (eventually_gt_atTop 0)] with i hi hn q t hq ht
  exact (hi q t hq ht).trans_lt (sub_lt_self _ (by positivity))

end Asymptotics.GenBetaSoft
end
