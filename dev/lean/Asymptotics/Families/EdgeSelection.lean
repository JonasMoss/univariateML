module

public import Asymptotics.Families.EdgeExact
public import Asymptotics.Families.EdgeHardContact
public import Asymptotics.Families.EdgeFirstDepth
public import Asymptotics.Families.EdgeRelativeGap

set_option linter.style.header false

/-! # Exact exclusion of thin positive widths near hard contact

A simultaneous comparison to the admissible first-depth trial, with
an explicit gain gap. The three failure probabilities control the
first depth, its relative separation and an integrable sample average.

## Deviations

The comparison fixes shape and keeps the broad scale unchanged. It
applies on the unrestricted join and width chart when the hard trial
is available. It does not assert convergence of the maximizing join.
-/

@[expose] public section

open Set Filter Real MeasureTheory
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} {φ H : ℝ → ℝ} {L : ℝ → ℝ → ℝ} {c v : ℝ}

private theorem envelope_tight (s : IIDSample P ν) (hc : 0 < c)
    (hi : Integrable H ν) (hp : ∀ x, 0 ≤ H x) {ε : ℝ} (he : 0 < ε) :
    ∃ K : ℝ, 0 < K ∧ ∀ {n : ℕ}, 0 < n →
      P {ω | ¬ (∑ i : Fin n, H (s.obs i ω)) ≤ n * c * K} ≤ ENNReal.ofReal ε := by
  let m := ∫ x, H x ∂ν
  have hm : 0 ≤ m := integral_nonneg hp
  let K := (m + 1) / (c * ε)
  have hk : 0 < K := by unfold K; positivity
  refine ⟨K, hk, ?_⟩
  intro n hn
  let F (i : Fin n) := H ∘ s.obs i
  have hf (i : Fin n) (_ : i ∈ Finset.univ) : Integrable (F i) P :=
    (s.law i).integrable_comp hi
  have h := mul_meas_ge_le_integral_of_nonneg (f := fun ω ↦ ∑ i, F i ω)
    (ae_of_all _ fun ω ↦ Finset.sum_nonneg fun i _ ↦ hp (s.obs (i : Fin n) ω))
    (integrable_finsetSum _ hf) (n * c * K)
  have hm' (i : Fin n) : (∫ ω, F i ω ∂P) = m :=
    (s.law i).integral_comp hi.aestronglyMeasurable
  rw [integral_finsetSum _ hf] at h
  simp only [hm', Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at h
  refine le_trans (measure_mono (t := {ω | (n : ℝ) * c * K ≤ ∑ i, F i ω})
    (fun ω hw ↦ (not_le.mp hw).le)) ?_
  apply (ENNReal.le_ofReal_iff_toReal_le (measure_ne_top _ _) he.le).mpr
  apply le_of_mul_le_mul_left _ (show 0 < (n : ℝ) * c * K by positivity)
  exact h.trans (by unfold K; field_simp; linarith)

/-- Every positive-width candidate in this neighborhood loses at
least A/4 against contact at the same broad scale. -/
def HardMargin (L φ : ℝ → ℝ) (c B δ : ℝ) {n : ℕ} (x : Fin n → ℝ) : Prop :=
  ∀ Y, IsLeast (range fun i ↦ c * n * x i) Y → ∀ D A r : ℝ,
    1 / 2 ≤ exp (r / sqrt n) → exp (r / sqrt n) ≤ 1 + δ →
    (D ≤ Y + δ ∨ (D - Y ≤ B ∧ A ≤ δ)) → 0 < A → A ≤ δ * n →
    heldGain L φ c x D A r + A / 4 ≤ heldGain L φ c x Y 0 r

def HardSelection (s : IIDSample P ν) (L φ : ℝ → ℝ) (c : ℝ) : Prop :=
  ∀ B : ℝ, ∀ ε > (0 : ℝ), ∃ δ > 0, ∀ᶠ n : ℕ in atTop,
    P {ω | ¬ HardMargin L φ c B δ (fun i : Fin n ↦ s.obs i ω)} ≤ ENNReal.ofReal ε

/-- Common data event for comparing a trial with contact. The envelope
may depend on the gap fraction, but is chosen before observing the data. -/
def JoinControl (c ρ K : ℝ) (G : ℝ → ℝ) {n : ℕ} (x : Fin n → ℝ) : Prop :=
  (∀ i, 0 < x i) ∧ (∑ i, G (x i)) ≤ n * c * K ∧
  ∀ Y, IsLeast (range (fun i ↦ c * n * x i)) Y →
    ∀ i, x i ≤ Y / (n * c) ∨ ρ * x i ≤ x i - Y / (n * c)

theorem Family.join_control (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ ρ > 0, ∀ G, Integrable G (halfLaw (L v) c) → (∀ x, 0 ≤ G x) →
      ∃ K > 0, ∀ᶠ n : ℕ in atTop,
        P {ω | ¬ JoinControl c ρ K G (fun i : Fin n ↦ s.obs i ω)} ≤ ENNReal.ofReal ε := by
  let e := ε / 3
  have he : 0 < e := by unfold e; positivity
  obtain ⟨M, hM, hfirst⟩ := h.first_tight s he
  let ρ := min (1 / 2) (e / (2 * M ^ 2))
  have hr : 0 < ρ := by unfold ρ; positivity
  have hρ : 2 * ρ * M ^ 2 ≤ e := by
    have := (le_div_iff₀ (by positivity : 0 < 2 * M ^ 2)).mp
      (show ρ ≤ e / (2 * M ^ 2) from min_le_right _ _)
    linarith
  refine ⟨ρ, hr, ?_⟩
  intro G hi hg
  obtain ⟨K, hk, havg⟩ := envelope_tight s h.peak hi hg he
  refine ⟨K, hk, ?_⟩
  filter_upwards [hfirst, eventually_gt_atTop 0] with n hn hn'
  have hrel := (h.relative_gap s hM hr (min_le_left _ _) n).trans (ENNReal.ofReal_le_ofReal hρ)
  have htotal := (measure_union_le _ _).trans (add_le_add
    ((measure_union_le _ _).trans (add_le_add hn hrel)) (havg hn'))
  rw [← ENNReal.ofReal_add he.le he.le, ← ENNReal.ofReal_add (by positivity) he.le,
    show e + e + e = ε by unfold e; ring] at htotal
  refine le_trans (measure_mono_ae ?_) htotal
  filter_upwards [sample_pos s] with ω hx
  simp only [Set.mem_union, Set.mem_ofPred_eq]
  intro hw
  by_contra! hgood
  apply hw
  exact ⟨fun i ↦ hx i, hgood.2, fun Y hy ↦ hgood.1.2 Y hy (hgood.1.1 Y hy)⟩

theorem Family.selection (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hpos : ∀ t > 0, 0 < L v t) (hφ : StrictMonoOn φ (Ici 0))
    (henv : ∀ ρ > 0, ∃ H, Integrable H (halfLaw (L v) c) ∧ JoinEnvelope φ ρ H) :
    HardSelection s (L v) φ c := by
  intro B ε hε
  obtain ⟨ρ, hr, hcontrol⟩ := h.join_control s hε
  obtain ⟨G, hi, hg⟩ := henv ρ hr
  obtain ⟨K, hk, havg⟩ := hcontrol G hi hg.nonneg
  obtain ⟨δ, hd, hgap⟩ := h.held_gap hpos hg hk B
  refine ⟨δ, hd, ?_⟩
  filter_upwards [havg] with n hn
  refine le_trans (measure_mono ?_) hn
  intro ω hno hgood
  apply hno
  intro Y hy D A r hb hb' hD hA hA'
  have hh := hgap hgood.1 hy (hgood.2.2 Y hy) hgood.2.1 hb hb'
    (hD.imp_left fun hh ↦ by linarith) hA hA'
  exact hh.2.trans (hard_best h.peak hφ hy D r)

/-- If a trial with sufficiently small scaled width matches or beats
hard contact at the same scale, it is itself the hard contact trial. -/
theorem HardMargin.winner {l : ℝ → ℝ} {n : ℕ} {x : Fin n → ℝ} {B δ Y D A r : ℝ}
    (hm : HardMargin l φ c B δ x) (hc : 0 < c) (hφ : StrictMonoOn φ (Ici 0))
    (hy : IsLeast (range fun i ↦ c * n * x i) Y)
    (hf : Admissible (fun i ↦ c * n * x i) D A)
    (hb : 1 / 2 ≤ exp (r / sqrt n)) (hb' : exp (r / sqrt n) ≤ 1 + δ)
    (hD : D - Y ≤ B) (hA : A ≤ δ)
    (hfit : heldGain l φ c x Y 0 r ≤ heldGain l φ c x D A r) : A = 0 ∧ D = Y := by
  rcases hf.1.eq_or_lt with ha | ha
  · subst A
    exact ⟨rfl, hard_contact hc hφ hy hf hfit⟩
  obtain ⟨j, _⟩ := hy.1
  have hn : (1 : ℝ) ≤ n := by exact_mod_cast (Nat.zero_lt_of_lt j.isLt : 0 < n)
  have hn' := hA.trans (le_mul_of_one_le_right (ha.le.trans hA) hn)
  have h := hm Y hy D A r hb hb' (.inr ⟨hD, hA⟩) ha hn'
  linarith only [ha, h, hfit]

end Asymptotics.ThinEdge
