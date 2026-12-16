module

public import Asymptotics.Families.ParetoScaleBounds
public import Asymptotics.Families.ParetoScaleFrequency
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Simultaneous exclusion of exterior threshold and scale trials

The law of large numbers at the true density gives a fixed benchmark.
Only two additional sample counts are needed for a deterministic
compact rectangle to contain every competitive trial.

## Deviations

The lower exponent is fixed above one. The comparison is simultaneous
on events of probability tending to one, with a gap in total log
likelihood of at least the sample size.
-/

public section

open Real Set MeasureTheory Filter Topology

namespace Asymptotics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A finite log likelihood at truth beats a fixed empirical upper bound.
The trial event can depend on the benchmark and need not be measurable. -/
theorem exteriorGap_of_total_bound {Θ : Type*} {ν : Measure ℝ} (s : IIDSample P ν)
    {L : ℝ → Θ → EReal} {f : ℝ → ℝ} {t : ℝ} {q : Θ} {S K : Set Θ}
    (hm : Measurable f) (hi : Integrable f ν)
    (ht : ∀ᵐ x ∂ν, t < x ∧ L x q = (f x : EReal)) (hq : q ∈ K)
    {G : ℕ → Set Ω} (hg : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hb : ∀ n ω, ω ∈ G n → (∀ i, t < s.obs i ω) → ∀ z ∈ S \ K,
      extendedTotal s L n ω z ≤ (((n : ℝ) * ((∫ x, f x ∂ν) - 2) : ℝ) : EReal)) :
    ExteriorGap P (extendedTotal s L) S K 1 := by
  let b := (∫ x, f x ∂ν) - 2
  let T := {ω | ∀ i, t < s.obs i ω ∧ L (s.obs i ω) q = (f (s.obs i ω) : EReal)}
  have hT : P Tᶜ = 0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    have h := ht
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  let H (n : ℕ) := {ω | b + 1 < empiricalMean s f n ω}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      have h : AEMeasurable (empiricalMean s f n) P :=
        (Finset.aemeasurable_fun_sum _ fun i _ ↦ hm.comp_aemeasurable
          (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹
      exact nullMeasurableSet_lt aemeasurable_const h
    filter_upwards [s.empiricalMean_tendsto_ae hm hi] with ω hω
    exact hω.eventually (lt_mem_nhds (by unfold b; linarith : b + 1 < ∫ x, f x ∂ν))
  refine ⟨fun n ↦ if 0 < n then (G n ∩ H n) ∩ T else ∅, ?_, ?_⟩
  · have h := hg.add hH
    rw [zero_add] at h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    rw [ite_eq_left hn, compl_inter, compl_inter]
    exact (measure_union_le _ _).trans (by rw [hT, add_zero]; exact measure_union_le _ _)
  intro n ω hω z hz
  change ω ∈ (if 0 < n then (G n ∩ H n) ∩ T else ∅) at hω
  split_ifs at hω with hn
  swap
  · exact False.elim hω
  refine ⟨q, hq, ?_⟩
  have hn' : 0 < (n : ℝ) := by positivity
  have he : ∀ i, L (s.obs i ω) q = (f (s.obs i ω) : EReal) := fun i ↦ (hω.2 i).2
  have htruth : extendedTotal s L n ω q =
      ((∑ i ∈ Finset.range n, f (s.obs i ω) : ℝ) : EReal) := by
    unfold extendedTotal
    simp_rw [he]
    exact (map_sum Real.toERealAddHom (fun i ↦ f (s.obs i ω)) (Finset.range n)).symm
  have hlow : b + 1 < empiricalMean s f n ω := hω.1.2
  rw [empiricalMean, smul_eq_mul, lt_inv_mul_iff₀ hn'] at hlow
  apply lt_of_le_of_lt (add_le_add (hb n ω hω.1.1 (fun i ↦ (hω.2 i).1) z hz) le_rfl)
  rw [htruth, ← EReal.coe_add, ← mul_add]
  exact EReal.coe_lt_coe_iff.mpr hlow

namespace ParetoScaleGlobal

open ParetoClanMoving

/-- A deterministic exterior bound from a single occupancy condition
confines a Pareto fit with either free scale or free upper shape. -/
theorem exterior_of_box {p : GB2.Parameter} (hp : p ∈ GB2.domain) (t : ℝ)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) {ε : ℝ} (he : 0 < ε)
    {b : ℝ} {L : ℝ → ℝ × ℝ → EReal}
    (hL : ∀ x, L x (t, b) = LocalRootExtended.densityLog (D x (t, p)))
    (box : ∀ B : ℝ, ∀ {δ : ℝ}, 0 < δ →
      ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ region ∧ (t, b) ∈ K ∧
      ∀ n (d : ℕ → ℝ), (∀ i, t < d i) → (∃ i ∈ Finset.range n, d i ≤ t + δ) →
        (∑ i ∈ Finset.range n, if d i ≤ t + 2 * δ then (1 : ℝ) else 0) ≤ (n : ℝ) * ε →
        ∀ z ∈ region \ K, ∑ i ∈ Finset.range n, L (d i) z ≤ (((n : ℝ) * B : ℝ) : EReal)) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ region ∧ (t, b) ∈ K ∧
      ExteriorGap P (extendedTotal s L) region K 1 := by
  obtain ⟨δ, hδ, hg⟩ := frequency hp t s he
  let f := fun x ↦ log (D x (t, p))
  have hm : Measurable f :=
    Real.measurable_log.comp (density_measurable t (p 3) (p 0) (p 1) (p 2))
  have ht : ∀ᵐ x ∂law t (p 3) (p 0) (p 1) (p 2),
      t < x ∧ L x (t, b) = (f x : EReal) := by
    have h : ∀ᵐ x ∂law t (p 3) (p 0) (p 1) (p 2), t < x := by
      rw [law_eq_map]
      apply (ae_map_iff (show Measurable (fun y : ℝ ↦ t + exp y) by fun_prop).aemeasurable
        (p := fun x ↦ t < x) measurableSet_Ioi).mpr
      exact ae_of_all _ fun _ ↦ lt_add_of_pos_right _ (exp_pos _)
    filter_upwards [h] with x hx
    rw [hL]
    exact ⟨hx, ite_eq_left (show 0 < D x (t, p) from density_pos hx)⟩
  obtain ⟨K, hK, hKD, hq, hb⟩ := box
    ((∫ x, f x ∂law t (p 3) (p 0) (p 1) (p 2)) - 2) hδ
  let G (n : ℕ) := {ω | (∃ i ∈ Finset.range n, s.obs i ω ≤ t + δ) ∧
    (∑ i ∈ Finset.range n, if s.obs i ω ≤ t + 2 * δ then (1 : ℝ) else 0) ≤ (n : ℝ) * ε}
  refine ⟨K, hK, hKD, hq, exteriorGap_of_total_bound s hm
    (ParetoThresholdGlobal.truth_log_integrable hp t) ht hq (G := G) hg ?_⟩
  exact fun n ω hw h ↦ hb n (fun i ↦ s.obs i ω) h hw.1 hw.2

theorem exterior {p : GB2.Parameter} (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ region ∧ (t, p 3) ∈ K ∧
      ExteriorGap P (extendedTotal s (criterion p)) region K 1 := by
  let ε := tailPower p / (2 * (tailPower p + 1))
  have he : 0 < ε := by
    have := tail_pos hp
    unfold ε
    positivity
  exact exterior_of_box hp t s he (fun _ ↦ rfl) (exterior_box hp ha t)

end ParetoScaleGlobal
end Asymptotics
end
