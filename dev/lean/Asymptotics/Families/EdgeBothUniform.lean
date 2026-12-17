module

public import Asymptotics.Families.EdgeBothSheets
public import Asymptotics.Families.EdgeBothChart
import all Asymptotics.Families.EdgeRate

set_option linter.style.header false

/-! # Simultaneous localization of all competitive fits

The escape event quantifies over the whole set of trials in a small
neighborhood of truth. Its measurability allows the random radius
of the joint expansion to be reduced to a deterministic radius in
probability. The same mixed-rate box then contains every exact fit.

## Deviations

The probability bound is uniform over competing trials at one fixed
true distribution. It does not require a measurable estimator.
-/

public section

open Real MeasureTheory Filter Topology Set
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ} {f : ℝ → JointParam}
    {J : Matrix (Fin 2) (Fin 2) ℝ}

theorem Family.uniform_rate (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hm : 0 < m) (hcons : FreeConsistent s L N φ v c m)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hb : JointExpansion s N φ v c f (Matrix.toEuclideanCLM (𝕜 := ℝ) J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) :
    ∀ ε > (0 : ℝ), ∃ B > 0, ∀ᶠ n : ℕ in atTop, P {ω | ¬ ∀ D A r,
      Admissible (depths s c n ω) D A → m ≤ jointTrial v n r 1 →
      0 ≤ freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) D A r →
      |D| ≤ B ∧ A ≤ B ∧ ‖r‖ ≤ B} ≤ ENNReal.ofReal ε := by
  intro ε hε
  let η := ENNReal.ofReal (ε / 4)
  have hη : 0 < η := ENNReal.ofReal_pos.mpr (by positivity)
  obtain ⟨δ, hδ, e, he, C, hC, hmargin⟩ := h.sample s
  obtain ⟨R, _, hscore⟩ := exists_eventually_norm_tail (hs.clt s) hη
  let W := C / (ε / 4)
  have hW : 0 < W := by unfold W; positivity
  let K := C * (W + 2)
  have hK : 0 < K := by unfold K; positivity
  obtain ⟨B, hB, hbox⟩ := hb.free_box h.peak hs.posDef hδ he hK L R
  refine ⟨B + 1, by positivity, ?_⟩
  let M (n : ℕ) := {ω | ¬ Margin L v (depths s c n ω) δ e K}
  let S (n : ℕ) := {ω | R ≤ ‖normalizedScore s f n ω‖}
  let bad (n : ℕ) := toMeasurable P (M n ∪ S n)
  let E (n : ℕ) (t : ℝ) := {ω | FreeEscape L N φ v c m (B + 1) t
    (fun i : Fin n ↦ s.obs i ω)} \ bad n
  have hmeas (n : ℕ) (t : ℝ) : NullMeasurableSet (E n t) P := by
    have hx : AEMeasurable (fun ω i ↦ s.obs (i : Fin n) ω) P :=
      aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable
    exact (hx.nullMeasurable (h.escape_meas hm hN hφ _ _ n)).diff
      (measurableSet_toMeasurable _ _).nullMeasurableSet
  have hmono (n : ℕ) : Monotone (E n) := by
    rintro a b hab ω ⟨⟨d, w, r, hx, ha, hu, hout, ⟨h₁, h₂, h₃⟩, hg⟩, hgood⟩
    exact ⟨⟨d, w, r, hx, ha, hu, hout, ⟨h₁.trans hab, h₂.trans hab, h₃.trans hab⟩, hg⟩, hgood⟩
  have hevent : ∀ᵐ ω ∂P, ∃ t > 0, ∀ᶠ n in atTop, ω ∉ E n t := by
    filter_upwards [hbox] with ω hw
    obtain ⟨t, ht, he'⟩ := hw
    refine ⟨t / 2, half_pos ht, ?_⟩
    filter_upwards [he'] with n hn
    rintro ⟨⟨d, w, r, _, ha, _, hout, ⟨h₁, h₂, h₃⟩, hg⟩, hbad⟩
    have hgood : ω ∉ M n ∪ S n := fun H ↦ hbad (subset_toMeasurable _ _ H)
    have hM : Margin L v (depths s c n ω) δ e K :=
      not_not.mp fun hno ↦ hgood (Or.inl hno)
    have hS : ‖normalizedScore s f n ω‖ ≤ R :=
      le_of_not_ge fun hno ↦ hgood (Or.inr hno)
    have hh := half_lt_self ht
    obtain ⟨hd, hw, hr⟩ := hn d w r hM hS ha hg
      ⟨h₁.trans_lt hh, h₂.trans_lt hh, h₃.trans_lt hh⟩
    rcases hout with ho | ho | ho <;> linarith
  obtain ⟨t, ht, ht'⟩ := shrink_window hmeas hmono hevent hη
  have hc := hcons t ht
  filter_upwards [ht', hscore, hc.eventually (gt_mem_nhds hη), eventually_gt_atTop 0]
    with n hn hs' hc' hn0
  have hM : P (M n) ≤ η := by
    apply (hmargin hn0 hW).trans
    have hne : C / W = ε / 4 := by unfold W; field_simp
    rw [hne]
  have hbad : P (bad n) ≤ η + η := by
    unfold bad
    rw [measure_toMeasurable]
    exact (measure_union_le _ _).trans (add_le_add hM hs'.le)
  have hbound : η + (η + η) + η = ENNReal.ofReal ε := by
    unfold η
    rw [← ENNReal.ofReal_add (by positivity) (by positivity),
      ← ENNReal.ofReal_add (by positivity) (by positivity),
      ← ENNReal.ofReal_add (by positivity) (by positivity)]
    congr 1
    ring
  rw [← hbound]
  refine le_trans ?_ (add_le_add ((measure_union_le _ _).trans (add_le_add hn hbad)) hc'.le)
  refine le_trans (measure_mono_ae ?_) (measure_union_le _ _)
  filter_upwards [sample_pos s] with ω hx hfail
  by_cases hno : ω ∈ bad n
  · exact Or.inl (Or.inr hno)
  apply or_iff_not_imp_right.mpr
  intro hcons'
  apply Or.inl
  refine ⟨?_, hno⟩
  by_contra hn'
  apply hfail
  intro D A r ha hu hg
  obtain ⟨h₁, h₂, h₃⟩ := not_not.mp hcons' D A r ha hu hg
  by_contra! hout
  exact hn' ⟨D, A, r, fun i ↦ (hx i).le, ha, hu, by grind,
    ⟨h₁.le, h₂.le, h₃.le⟩, hg⟩

theorem lap_uniform (s : IIDSample P (powerHalf 1)) :
    ∀ ε > (0 : ℝ), ∃ B > 0, ∀ᶠ n : ℕ in atTop, P {ω | ¬ ∀ D A r,
      LineExact (power 1) (fun u ↦ log (powerScale u)) powPhi 1 1 1
        (bothSet powerHalf 0 1) (fun i : Fin n ↦ s.obs i ω) D A r →
      |D| ≤ B ∧ A ≤ B ∧ ‖r‖ ≤ B} ≤ ENNReal.ofReal ε := by
  have h := power_family one_pos
  obtain ⟨G, hg⟩ := power_both_chart one_pos
  have hp : powerScale 1 = 1 := by norm_num [powerScale]
  intro ε hε
  obtain ⟨B, hB, he⟩ := h.uniform_rate s one_pos (power_free_consistent le_rfl s)
    power_log_cont power_smooth.cont (power_joint_expansion one_pos s) (power_joint_moments one_pos)
    ε hε
  refine ⟨B, hB, ?_⟩
  filter_upwards [he] with n hn
  refine le_trans (measure_mono_ae ?_) hn
  filter_upwards [sample_pos s] with ω hx hfail hgood
  apply hfail
  intro D A r hf
  have had : Admissible (fun i : Fin n ↦ (1 : ℝ) * n * s.obs i ω) 0 0 :=
    ⟨le_rfl, fun _ i ↦ mul_nonneg (by positivity) (hx i).le⟩
  have hz (i : Fin n) : max (s.obs i ω) 0 = s.obs i ω := max_eq_left (hx i).le
  have hu : 1 ≤ jointTrial 1 n 0 1 := by simp [jointTrial_one]
  have hS : bothSet powerHalf 0 1 (0 / (n * 1)) (0 / n) (jointTrial 1 n 0) := by
    simpa [jointTrial] using hg.truth
  have hgain : 0 ≤ freeGain (power 1) (fun u ↦ log (powerScale u)) powPhi 1 1
      (fun i : Fin n ↦ s.obs i ω) D A r := by
    simpa [freeGain, sampleGain, jointGain, jointTrial_one, jointTrial_zero, hz, power]
      using hf.2.2.2 0 0 0 had hu hS
  apply hgood D A r
  · change Admissible (fun i : Fin n ↦ powerScale 1 * n * s.obs i ω) D A
    rw [hp]
    exact hf.1
  · exact hf.2.1
  · change 0 ≤ freeGain (power (powerScale 1)) (fun u ↦ log (powerScale u)) powPhi 1
      (powerScale 1) (fun i : Fin n ↦ s.obs i ω) D A r
    rw [hp]
    exact hgain

end Asymptotics.ThinEdge
