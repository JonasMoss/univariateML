module

public import Asymptotics.Families.EdgeMomentExist

set_option linter.style.header false

/-! # Locally identical restrictions have the same global maximizers

If two restrictions contain truth and agree on a physical neighborhood,
their global maximizers coincide with probability tending to one.
One event works simultaneously for all restrictions at a given radius.
Even a fit on a multivalued relation can then use a local graph.

## Deviations

The neighborhood radius is fixed before taking the probability limit.
The theorem concerns the oriented positive broad-width chart and uses
physical consistency over all competitive trials.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L : ℝ → ℝ → ℝ} {φ f : ℝ → ℝ} {c q v I : ℝ}
    {s : IIDSample P (halfLaw (L v) c)} {D A r : ℕ → Ω → ℝ}
    {S T : ℕ → Set (ℝ × ℝ × ℝ)}

def AgreeNear (c δ : ℝ) (n : ℕ) (U V : Set (ℝ × ℝ × ℝ)) : Prop :=
  ∀ d a t : ℝ, 0 ≤ a → |d / (n * c)| < δ → a / n < δ → |t / sqrt n| < δ →
    ((d, a, t) ∈ U ↔ (d, a, t) ∈ V)

private theorem change_restriction (h : Family L c v) {n : ℕ} {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) {δ : ℝ}
    (hbox : ∀ d a t : ℝ, Admissible (fun i ↦ c * n * x i) d a →
      0 ≤ heldGain (L v) φ c x d a t →
      |d / (n * c)| < δ ∧ a / n < δ ∧ |t / sqrt n| < δ)
    {U V : Set (ℝ × ℝ × ℝ)} (hz : (0, 0, 0) ∈ U) (hag : AgreeNear c δ n U V)
    {D A r : ℝ} (hf : RestrictedExact (L v) φ c U x D A r) :
    RestrictedExact (L v) φ c V x D A r := by
  have had : Admissible (fun i ↦ c * n * x i) 0 0 :=
    ⟨le_rfl, fun _ i ↦ mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg _)) (hx i).le⟩
  have hm (i : Fin n) : max (x i) 0 = x i := max_eq_left (hx i).le
  have h0 : 0 ≤ heldGain (L v) φ c x D A r := by
    simpa [heldGain, sampleGain, broadGain, hm, h.zero _ h.shape] using hf.2.2 0 0 0 had hz
  obtain ⟨hd, ha, ht⟩ := hbox _ _ _ hf.1 h0
  refine ⟨hf.1, (hag _ _ _ hf.1.1 hd ha ht).mp hf.2.1, ?_⟩
  intro d a t hfeas hv
  rcases le_total (heldGain (L v) φ c x d a t) 0 with hlo | hhi
  · exact hlo.trans h0
  obtain ⟨hd', ha', ht'⟩ := hbox _ _ _ hfeas hhi
  exact hf.2.2 d a t hfeas ((hag _ _ _ hfeas.1 hd' ha' ht').mpr hv)

theorem Family.same_maxima (h : Family L c v) (hd : RadialLoss (L v) φ c)
    (s : IIDSample P (halfLaw (L v) c)) {δ : ℝ} (hδ : 0 < δ) :
    Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ U V : Set (ℝ × ℝ × ℝ),
      (0, 0, 0) ∈ U → (0, 0, 0) ∈ V → AgreeNear c δ n U V →
      ∀ d a t, RestrictedExact (L v) φ c U (fun i : Fin n ↦ s.obs i ω) d a t ↔
        RestrictedExact (L v) φ c V (fun i : Fin n ↦ s.obs i ω) d a t}) atTop (𝓝 0) := by
  obtain ⟨γ, hγ, ht⟩ := hd.consistent s δ hδ
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
    (fun _ ↦ bot_le) (fun n ↦ measure_mono_ae ?_)
  filter_upwards [sample_pos s] with ω hx
  intro hbad hgood
  apply hbad
  intro U V hu hv hag d a t
  have hbox := fun d a t hf (hg : 0 ≤ heldGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) d a t) ↦
    hgood d a t hf ((mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (Nat.cast_nonneg _))
      hγ.le).trans hg)
  exact ⟨change_restriction h (fun i ↦ hx i) hbox hu hag,
    change_restriction h (fun i ↦ hx i) hbox hv
      (fun _ _ _ ha h₁ h₂ h₃ ↦ (hag _ _ _ ha h₁ h₂ h₃).symm)⟩

theorem RestrictedFit.transfer (fit : RestrictedFit s (L v) φ c S D A r)
    (h : Family L c v) (hd : RadialLoss (L v) φ c)
    (hs : ∀ n, (0, 0, 0) ∈ S n) (ht : ∀ n, (0, 0, 0) ∈ T n)
    {δ : ℝ} (hδ : 0 < δ) (hag : ∀ n, AgreeNear c δ n (S n) (T n)) :
    RestrictedFit s (L v) φ c T D A r := by
  refine ⟨fit.meas, ?_⟩
  have he := fit.exact.add (h.same_maxima hd s hδ)
  rw [add_zero] at he
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds he
    (fun _ ↦ bot_le) (fun n ↦ ?_)
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  refine or_iff_not_imp_right.mpr fun hh hfit ↦ hw ?_
  exact (not_not.mp hh _ _ (hs n) (ht n) (hag n) _ _ _).mp hfit

end Asymptotics.ThinEdge
