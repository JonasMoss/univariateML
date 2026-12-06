module

public import Asymptotics.Lattice.Leakage
public import UnivariateML.Family.Discrete4BBinom
public import UnivariateML.Family.D8BBinomAlpha
import all UnivariateML.Family.Discrete4BBinom
import all UnivariateML.Family.D8BBinomAlpha
import Mathlib.Probability.ProbabilityMassFunction.Constructions

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.BetaBinomialAtoms

open UnivariateML.Discrete4BBinom

theorem mass_nonneg (m k : ℕ) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    0 ≤ mass m k a b := by
  by_cases h : k ≤ m
  · exact (mass_pos h ha hb).le
  · simp [mass,Nat.choose_eq_zero_of_lt (Nat.lt_of_not_ge h)]

theorem mass_sum (m : ℕ) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    ∑ k ∈ Finset.range (m+1), mass m k a b = 1 := by
  have he (k : ℕ) : mass m k a b = UnivariateML.D8BBinomAlpha.cell m k a b := by
    unfold mass UnivariateML.D8BBinomAlpha.cell rising UnivariateML.D8BBinomAlpha.rising
    ring
  simp_rw [he]
  exact UnivariateML.D8BBinomAlpha.cell_sum m ha hb

noncomputable def law (m : ℕ) (a b : ℝ) (ha : 0 < a) (hb : 0 < b) : ProbabilityMeasure ℕ :=
  ⟨(PMF.ofFinset (fun k ↦ ENNReal.ofReal (mass m k a b)) (Finset.range (m+1))
    (by rw [← ENNReal.ofReal_sum_of_nonneg (fun k _ ↦ mass_nonneg m k ha hb),
      mass_sum m ha hb, ENNReal.ofReal_one])
    (fun k hk ↦ by
      have h : m < k := by simp at hk; omega
      simp [mass,Nat.choose_eq_zero_of_lt h])).toMeasure, inferInstance⟩

theorem law_mass (m : ℕ) (a b : ℝ) (ha : 0 < a) (hb : 0 < b) (k : ℕ) :
    (law m a b ha hb : Measure ℕ).real {k} = mass m k a b := by
  unfold law
  simp only [ProbabilityMeasure.coe_mk, measureReal_def,
    PMF.toMeasure_apply_singleton _ _ (measurableSet_singleton _), PMF.ofFinset_apply]
  exact ENNReal.toReal_ofReal (mass_nonneg _ _ ha hb)

theorem mass_continuousAt (m k : ℕ) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    ContinuousAt (fun p : ℝ × ℝ ↦ mass m k p.1 p.2) (a,b) := by
  unfold mass
  exact ((continuousAt_const.mul ((rising_cont k).continuousAt.comp continuous_fst.continuousAt)).mul
    ((rising_cont (m-k)).continuousAt.comp continuous_snd.continuousAt)).div
    ((rising_cont m).continuousAt.comp (continuous_fst.add continuous_snd).continuousAt)
    (rising_pos m (add_pos ha hb)).ne'

theorem mass_reflect {m k : ℕ} (hk : k ≤ m) (a b : ℝ) :
    mass m k a b = mass m (m-k) b a := by
  unfold mass
  rw [Nat.choose_symm hk, show m-(m-k) = k by omega]
  ring

/-- For any positive size and fixed positive alpha, both endpoint atoms have
actual local alternatives with arbitrary small leakage. -/
theorem heldAlpha_leakage_charts {m : ℕ} (hm : 0 < m) {a : ℝ} (ha : 0 < a) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε,
      (∃ b, ∃ hb : 0 < b, (law m a b ha hb : Measure ℕ).real {0} = 1-q) ∧
      (∃ b, ∃ hb : 0 < b, (law m a b ha hb : Measure ℕ).real {m} = 1-q) := by
  let f : ℝ → ℝ := fun b ↦ mass m 0 a b
  let g : ℝ → ℝ := fun b ↦ mass m m a b
  have hsum : f 1 + g 1 ≤ 1 := by
    let μ := law m a 1 ha zero_lt_one
    have h := measureReal_union (μ := (μ : Measure ℕ))
      (by simp [hm.ne] : Disjoint ({0}:Set ℕ) {m}) (measurableSet_singleton m)
    have hh := measureReal_le_one (μ := (μ : Measure ℕ)) (s := {0} ∪ {m})
    rw [h] at hh
    rw [law_mass, law_mass] at hh
    exact hh
  have hf1 : f 1 < 1 := by linarith [mass_pos (le_refl m) ha zero_lt_one]
  have hg1 : g 1 < 1 := by linarith [mass_pos (Nat.zero_le m) ha zero_lt_one]
  let ε := min (1-f 1) (1-g 1)
  refine ⟨ε,lt_min (sub_pos.mpr hf1) (sub_pos.mpr hg1),?_⟩
  intro q hq
  have hqf : q < 1-f 1 := hq.2.trans_le (min_le_left _ _)
  have hqg : q < 1-g 1 := hq.2.trans_le (min_le_right _ _)
  have ht : Tendsto f atTop (𝓝 1) := by
    simpa [f] using mass_at_infinity (m := m) (k := 0) (Nat.zero_le m) ha
  have ht' : Tendsto g (𝓝[>] 0) (𝓝 1) := by
    simpa [g] using mass_at_zero (m := m) (k := m) le_rfl ha
  obtain ⟨b,hb,hfb⟩ := ((eventually_gt_atTop (1:ℝ)).and
    (ht.eventually (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])))).exists
  have he : ∀ᶠ t : ℝ in 𝓝[>] 0, t ∈ Ioo 0 1 :=
    (show ∀ᶠ t : ℝ in 𝓝[>] 0, t ∈ Ioi (0:ℝ) from self_mem_nhdsWithin).and
      (mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds zero_lt_one))
  obtain ⟨c,hc,hgc⟩ := (he.and (ht'.eventually
    (Ioi_mem_nhds (show 1-q < 1 by linarith [hq.1])))).exists
  have hcont (k : ℕ) : ContinuousOn (fun b ↦ mass m k a b) (Ioi 0) := by
    intro t ht
    have h : 0 < t := ht
    exact (ContinuousAt.comp (g := fun p : ℝ × ℝ ↦ mass m k p.1 p.2)
      (f := fun t : ℝ ↦ (a,t)) (mass_continuousAt m k ha h) (by fun_prop)).continuousWithinAt
  obtain ⟨b',hb',hf⟩ := intermediate_value_Icc hb.le
    ((hcont 0).mono (fun x hx ↦ zero_lt_one.trans_le hx.1))
    (show 1-q ∈ Icc (f 1) (f b) from ⟨by linarith,hfb.le⟩)
  obtain ⟨c',hc',hg⟩ := intermediate_value_Icc' hc.2.le
    ((hcont m).mono (fun x hx ↦ hc.1.trans_le hx.1))
    (show 1-q ∈ Icc (g 1) (g c) from ⟨by linarith,hgc.le⟩)
  have hbpos : 0 < b' := zero_lt_one.trans_le hb'.1
  have hcpos : 0 < c' := hc.1.trans_le hc'.1
  exact ⟨⟨b',hbpos,(law_mass _ _ _ _ _ _).trans hf⟩,
    ⟨c',hcpos,(law_mass _ _ _ _ _ _).trans hg⟩⟩

/-- The symmetric held-beta slice, including both endpoints. -/
theorem heldBeta_leakage_charts {m : ℕ} (hm : 0 < m) {b : ℝ} (hb : 0 < b) :
    ∃ ε > 0, ∀ q ∈ Ioo 0 ε,
      (∃ a, ∃ ha : 0 < a, (law m a b ha hb : Measure ℕ).real {0} = 1-q) ∧
      (∃ a, ∃ ha : 0 < a, (law m a b ha hb : Measure ℕ).real {m} = 1-q) := by
  obtain ⟨ε,hε,hchart⟩ := heldAlpha_leakage_charts hm hb
  refine ⟨ε,hε,?_⟩
  intro q hq
  obtain ⟨⟨a,ha,hla⟩,⟨c,hc,hlc⟩⟩ := hchart q hq
  rw [law_mass] at hla hlc
  refine ⟨⟨c,hc,?_⟩,⟨a,ha,?_⟩⟩
  · rw [law_mass, mass_reflect (Nat.zero_le m), Nat.sub_zero]
    exact hlc
  · rw [law_mass, mass_reflect (le_refl m), Nat.sub_self]
    exact hla

end Asymptotics.BetaBinomialAtoms
end
