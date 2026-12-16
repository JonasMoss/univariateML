module

public import Asymptotics.Families.EdgeFreeGap
public import Asymptotics.Families.EdgeJoinUniform

set_option linter.style.header false

/-! # Exact exclusion of vanishing widths with free shape

With arbitrarily high probability a single sample comparison works
throughout a fixed neighborhood of the true shape. Comparing each trial
to the hard fit with its own scale and shape cancels the shape normalizer.
Any competitive trial of sufficiently small scaled width is exactly the
hard fit and places its join at the first observation.

## Deviations

The join excess is bounded and scale and shape must be local. The
comparison needs the hard competitor at unchanged scale and shape.
A hold on the reported mean or standard deviation can preclude it.
-/

@[expose] public section

open MeasureTheory Real Filter Set
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L φ : ℝ → ℝ → ℝ} {c v B δ : ℝ} {ν : Measure ℝ}

def FreeMargin (L φ : ℝ → ℝ → ℝ) (v c B δ : ℝ) {n : ℕ} (x : Fin n → ℝ) : Prop :=
  ∀ u, |u - v| < δ → StrictMonoOn (φ u) (Ici 0) ∧ HardMargin (L u) (φ u) c B δ x

def FreeSelection (s : IIDSample P ν) (L φ : ℝ → ℝ → ℝ) (v c : ℝ) : Prop :=
  ∀ B : ℝ, ∀ ε > (0 : ℝ), ∃ δ > 0, ∀ᶠ n : ℕ in atTop,
    P {ω | ¬ FreeMargin L φ v c B δ (fun i : Fin n ↦ s.obs i ω)} ≤ ENNReal.ofReal ε

theorem Family.free_selection (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hpos : ∀ t > 0, 0 < L v t) (hm : ∀ {u}, 0 < u → StrictMonoOn (φ u) (Ici 0))
    (henv : ∀ ρ > 0, ∃ H, Integrable H (halfLaw (L v) c) ∧
      ∀ u ∈ Icc (v / 2) (2 * v), JoinEnvelope (φ u) ρ H) :
    FreeSelection s L φ v c := by
  intro B ε hε
  obtain ⟨ρ, hr, hcontrol⟩ := h.join_control s hε
  obtain ⟨G, hi, hg⟩ := henv ρ hr
  have hv := h.shape
  have hv' : v ∈ Icc (v / 2) (2 * v) := ⟨by linarith, by linarith⟩
  obtain ⟨K, hk, havg⟩ := hcontrol G hi (hg _ hv').nonneg
  obtain ⟨d, hd, hgap⟩ := h.free_gap hpos hk B
  let δ := min d (v / 2)
  have hδ : δ ≤ d := min_le_left _ _
  refine ⟨δ, lt_min hd (half_pos hv), ?_⟩
  filter_upwards [havg] with n hn
  refine le_trans (measure_mono ?_) hn
  intro ω hno hgood
  apply hno
  intro u hu
  have hu' := abs_lt.mp (hu.trans_le (min_le_right _ _))
  have hiu : u ∈ Icc (v / 2) (2 * v) := ⟨by linarith, by linarith⟩
  have hm' := hm ((half_pos hv).trans_le hiu.1)
  refine ⟨hm', ?_⟩
  intro Y hy D A r hb hb' hD hA hA'
  have htrial : D - Y ≤ d ∨ D - Y ≤ B ∧ A ≤ d :=
    hD.imp (fun hh ↦ by linarith) (fun hh ↦ ⟨hh.1, hh.2.trans hδ⟩)
  have hh := hgap (φ := φ) (r := r) (hu.trans_le hδ) (hg u hiu) hgood.1 hy
    (hgood.2.2 Y hy) hgood.2.1 hb (hb'.trans (by linarith)) htrial hA
    (hA'.trans (mul_le_mul_of_nonneg_right hδ (Nat.cast_nonneg n)))
  exact hh.2.trans (hard_best h.peak hm' hy D r)

theorem FreeMargin.winner {n : ℕ} {x : Fin n → ℝ} {Y D A : ℝ}
    {N : ℝ → ℝ} {η : JointParam} (hm : FreeMargin L φ v c B δ x)
    (hc : 0 < c) (hy : IsLeast (range fun i ↦ c * n * x i) Y)
    (hf : Admissible (fun i ↦ c * n * x i) D A)
    (hu : |jointTrial v n η 1 - v| < δ)
    (hb : 1 / 2 ≤ exp (η 0 / sqrt n)) (hb' : exp (η 0 / sqrt n) ≤ 1 + δ)
    (hD : D - Y ≤ B) (hA : A ≤ δ)
    (hfit : freeGain L N φ v c x Y 0 η ≤ freeGain L N φ v c x D A η) :
    A = 0 ∧ D = Y := by
  obtain ⟨hφ, hg⟩ := hm _ hu
  apply hg.winner hc hφ hy hf hb hb' hD hA
  simpa only [add_zero] using (freeGain_le_iff L N φ v c x Y 0 D A η 0).mp
    (by simpa only [add_zero] using hfit)

theorem power_free_selection (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    FreeSelection s (power (powerScale v)) powPhi v (powerScale v) :=
  (power_family hv).free_selection s (power_loss hv (powerScale_pos hv)).pos
    powPhi_strict (fun _ hρ ↦ power_join_uniform hv hρ)

theorem student_free_selection (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    FreeSelection s (student (studentScale v)) stuPhi v (studentScale v) :=
  (student_family hv).free_selection s (student_loss hv (studentScale_pos hv)).pos
    stuPhi_strict (fun _ hρ ↦ student_join_uniform hv hρ)

end Asymptotics.ThinEdge
