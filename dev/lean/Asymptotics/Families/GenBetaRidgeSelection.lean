module

public import Asymptotics.Families.GenBetaRidgeOuter
public import Asymptotics.Families.GenBetaRidgeOscillation
public import Asymptotics.Families.GenBetaRidgeCurvature
public import Asymptotics.Families.GenBetaRidgeShift
public import Asymptotics.Families.GenBetaRidgeGamma
public import Asymptotics.Families.GenBetaRidgeEquation
public import Asymptotics.Families.GenBetaRidgeMeshUpper
public import Asymptotics.Families.GenBetaRidgeScanTail
public import Asymptotics.Families.GenBetaRidgeLower

set_option linter.style.header false

/-! # Selection on the exponential ridge from the central scan height

The likelihood comparisons outside the central window are unconditional
under iid sampling. They include the gamma and shifted exponential faces.
A clipped tilt on a sparse grid supplies the central height needed for
existence of a finite winner and uniform control of all choices.

## Deviations

The marked law of the central scan,
uniqueness and measurability of a maximizing choice are separate questions.
The comparison uses standardized exponential observations.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ} {x : Fin n → ℝ} {a l q : ℝ}

structure Excluded (x : Fin n → ℝ) : Prop where
  ordinary : ∀ a l q : ℝ, 0 < a → a ∉ powers n → 0 < l → 0 < q →
    gain x a l q - baseline x ≤ radius n / 2
  gamma : ∀ l q : ℝ, 0 < l → 0 < q → gammaGain x l q - baseline x ≤ radius n / 2
  shifted : ∀ l c : ℝ, 0 < l → 0 ≤ c → (∀ j, c ≤ x j) →
    gain x 1 l 1 + n * l * c - baseline x ≤ radius n / 2

theorem exclusion (s : IIDSample P (expMeasure 1)) :
    ∀ᶠ i in highProbability P, Excluded (fun j : Fin i.1 ↦ s.obs j i.2) := by
  obtain ⟨K, hk, hb⟩ := strip_bound s
  obtain ⟨A, hA, hm⟩ := intermediate_limit hk hb
  have hA' : 0 < A := by linarith
  have he : ∀ᵐ w ∂P, ∀ j, 0 < s.obs j w :=
    ae_all_iff.mpr fun j ↦ ((s.law j).ae_iff (p := fun y ↦ 0 < y) (by fun_prop)).mpr
      (TauCeti.Probability.ae_pos_expMeasure 1)
  have hp : ∀ᶠ i in highProbability P, ∀ j, 0 < s.obs j i.2 :=
    highProbability_iff.mpr (tendsto_const_nhds.congr fun _ ↦ (ae_iff.mp he).symm)
  filter_upwards [hm, hp, compact_limit s hA', sparse_cutoff s,
    shift_limit s (show (0 : ℝ) < 1 / 2 by norm_num)] with i hi hx hc hs ht
  refine ⟨?_, gamma_outer (fun j ↦ hx j) hA' hc, ?_⟩
  · intro a l q ha ho hl hq
    rcases le_total a A with h | h
    · exact hc a ⟨ha, h⟩ l q hl hq
    rcases le_total a (sparseCutoff i.1) with hu | hu
    · exact hi a l q h ho hu hl hq
    simpa only [one_div, inv_mul_eq_div] using hs a l q hu hl hq
  · intro l c hl hc hx
    simpa only [one_div, inv_mul_eq_div] using ht 1 l c hl hc hx

def peak (x : Fin n → ℝ) :=
  sSup ((fun t ↦ (scan x (exp t))^2 / 2) '' window n)

theorem peak_attained (x : Fin n → ℝ) (hn : (window n).Nonempty) :
    (∃ a ∈ powers n, (scan x a)^2 / 2 = peak x) ∧
      ∀ a ∈ powers n, (scan x a)^2 / 2 ≤ peak x := by
  let f := fun t ↦ (scan x (exp t))^2 / 2
  have hf : Continuous f := ((continuous_scan n x).pow 2).div_const _
  have hk : IsCompact (f '' window n) := isCompact_Icc.image hf
  obtain ⟨t, ht, he⟩ := hk.sSup_mem (hn.image f)
  refine ⟨⟨exp t, mem_image_of_mem exp ht, he⟩, ?_⟩
  rintro _ ⟨u, hu, rfl⟩
  exact le_csSup hk.bddAbove (mem_image_of_mem f hu)

theorem scan_upper (s : IIDSample P (expMeasure 1)) :
    ∀ᶠ i in highProbability P, ∀ a ∈ powers i.1,
      |scan (fun j : Fin i.1 ↦ s.obs j i.2) a| ≤ radius i.1 / 2 :=
  mesh_upper s (scan_tail s)

theorem separation (s : IIDSample P (expMeasure 1)) :
    ∀ᶠ i in highProbability P, let x := fun j : Fin i.1 ↦ s.obs j i.2
      Separated x ∧ Excluded x := by
  filter_upwards [exclusion s, bulk_small s, scan_upper s, scan_lower s] with i he hz hu hl
  exact ⟨⟨⟨hz, hu⟩, hl, he.ordinary⟩, he⟩

structure Selected (x : Fin n → ℝ) (a l q ε η : ℝ) : Prop where
  comparison : Matches x a l q ε
  height_error : |(gain x a l q - baseline x) - peak x| ≤ 4 * ε
  correction : |a * (l - fittedRate x) / (q - 1) - π ^ 2 / 6| < η
  improvement : radius n / 2 < gain x a l q - baseline x
  off : q ≠ 1
  gamma : ∀ b r : ℝ, 0 < b → 0 < r → gammaGain x b r < gain x a l q
  shifted : ∀ b c : ℝ, 0 < b → 0 ≤ c → (∀ j, c ≤ x j) →
    gain x 1 b 1 + n * b * c < gain x a l q

theorem Winner.selected {ε η : ℝ} (hw : Winner x a l q) (h : Accuracy x ε)
    (hs : Separated x) (he : Excluded x)
    (hc : |a * (l - fittedRate x) / (q - 1) - π ^ 2 / 6| < η) :
    Selected x a l q ε η := by
  have hz := hw.best h hs
  have hm := hw.matches h hs
  have hb := hz.above h hs
  rw [(coords_eq x h.ready.positive hw.1 hw.2.1 hw.2.2.1).2] at hb
  refine ⟨hm, ?_, hc, hb, ?_, fun b r hb' hr ↦ by linarith [he.gamma b r hb' hr],
    fun b c hb' hc' hx ↦ by linarith [he.shifted b c hb' hc' hx]⟩
  · obtain ⟨⟨_, ⟨t, ht, rfl⟩, ht'⟩, hu⟩ := peak_attained x ⟨log a, hm.central⟩
    obtain ⟨h₁, h₂⟩ := abs_le.mp hm.likelihood
    exact abs_le.mpr ⟨by linarith [hm.scan_gap t ht], by linarith [hu a hz.1, h.ready.small]⟩
  · intro hq
    have hh := hm.same_sign
    simp [hq] at hh

/-- All finite maximizing choices satisfy the comparisons simultaneously.
Both likelihood and squared-shape errors vanish deterministically. -/
theorem selection (s : IIDSample P (expMeasure 1)) :
    ∃ err : ℕ → ℝ, Tendsto err atTop (𝓝 0) ∧
      Tendsto (fun n ↦ shapeError n (err n)) atTop (𝓝 0) ∧
      ∀ η > (0 : ℝ), ∀ᶠ i in highProbability P, let x := fun j : Fin i.1 ↦ s.obs j i.2
        (∃ a l q : ℝ, Winner x a l q) ∧
          ∀ a l q : ℝ, Winner x a l q → Selected x a l q (err i.1) η := by
  obtain ⟨err, he, hq, hh⟩ := accuracy
  refine ⟨err, he, hq, ?_⟩
  intro η hη
  filter_upwards [separation s, highProbability_atTop P hh,
    highProbability_atTop P (rate_ratio hη)] with i hi ht hc
  intro x
  obtain ⟨hs, ho⟩ := hi
  have h := ht x hs.control
  obtain ⟨a, z, hbest⟩ := h.ready.exists_best hs.control
  exact ⟨⟨_, _, _, hbest.winner h hs⟩, fun a l q hw ↦
    hw.selected h hs ho (hc x a l q hs hw)⟩

end
end Asymptotics.GenBetaRidge
end
