module

public import Asymptotics.Families.EdgeFamily
public import Asymptotics.Families.EdgeNormalizer

set_option linter.style.header false

/-! # A linear margin for the finite-sample half-face contrast

The exact width normalizer consumes part of the margin. A second part
absorbs error in the bulk comparison. The remaining margin controls the
absolute join and the width, uniformly even at zero width.

## Deviations

This result is local in the original coordinates. The upper bound on the
bulk term is a premise, with an arbitrary additive allowance U which can
include negative curvature in regular coordinates.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.ThinEdge

/-- Uniform implication for every admissible trial, allowing different
bulk likelihoods and different upper bounds at different trials. -/
def Margin {n : ℕ} (L : ℝ → ℝ → ℝ) (v : ℝ) (x : Fin n → ℝ) (δ ε K : ℝ) : Prop :=
  ∀ u D A w bulk U : ℝ, |u - v| < δ → D < δ * n → A ≤ δ * n → 0 < w → w ≤ 1 + δ →
    Admissible x D A → bulk ≤ D + ε * |D| + U →
    sampleGain (L u) x D A w bulk + ε * (|D| + A) ≤ K + U

private theorem absorb {b r ε B D A F : ℝ} (hr : 1 < r) (hrb : r < b)
    (he : 2 * ε ≤ 1) (hd : 2 * ε * r ≤ b - r) (ha : 2 * ε * r ≤ r - 1)
    (hB : 0 < B) (hA : 0 ≤ A) (hf : F ≤ D - A)
    (hg : r * F + (b - r) * D + (r - 1) * A ≤ b * r * (B + 2)) :
    F + 2 * ε * (|D| + A) ≤ b * (B + 2) := by
  have hr0 := zero_lt_one.trans hr
  rcases le_total D 0 with h | h
  · rw [abs_of_nonpos h]
    have hpos : 0 < b * (B + 2) := mul_pos (hr0.trans hrb) (by positivity)
    linarith only [hf, hpos, mul_le_mul_of_nonneg_right he (sub_nonneg.mpr (h.trans hA))]
  rw [abs_of_nonneg h]
  apply le_of_mul_le_mul_left _ hr0
  linarith only [hg, mul_le_mul_of_nonneg_right hd h, mul_le_mul_of_nonneg_right ha hA]

theorem margin_of_counts {L : ℝ → ℝ → ℝ} {c v : ℝ} (h : Family L c v) :
    ∃ b r ε δ : ℝ, 1 < r ∧ r < b ∧ 0 < ε ∧ 0 < δ ∧
    ∀ {d : ℝ}, d ≤ δ → ∀ {n : ℕ}, 0 < n → ∀ (x : Fin n → ℝ) {B : ℝ}, 0 < B →
      CountBound x r (d * n) B → Margin L v x d ε (b * (B + 2)) := by
  obtain ⟨b,hb,hg⟩ := moving_gain h.shape h.joint h.mono h.growth h.mass
  obtain ⟨r,hr,hrb⟩ := exists_between hb
  have hr0 := zero_lt_one.trans hr
  let ε := min (1 / 2) (min ((b - r) / (2 * r)) ((r - 1) / (2 * r)))
  have he : 0 < ε := by unfold ε; positivity [sub_pos.mpr hrb, sub_pos.mpr hr]
  have he' := (le_min_iff.mp (le_refl ε))
  have hp := le_min_iff.mp he'.2
  have hD := (le_div_iff₀ (by positivity : 0 < 2 * r)).mp hp.1
  have hA := (le_div_iff₀ (by positivity : 0 < 2 * r)).mp hp.2
  obtain ⟨a,ha,hw⟩ := log_width he
  obtain ⟨d,hd,hnear⟩ := Metric.eventually_nhds_iff.mp ((lt_mem_nhds h.shape).and hg)
  refine ⟨b,r,ε,min d a,hr,hrb,he,lt_min hd ha,?_⟩
  intro ρ hρ n hn x B hB hx u D A w bulk U hu hd' ha' hw' hw'' hf hupp
  obtain ⟨hu0,hu'⟩ := hnear (y := u) (by rw [Real.dist_eq]; exact hu.trans_le (le_min_iff.mp hρ).1)
  have hc : ContinuousOn (L u) (Ici 0) :=
    h.joint.comp (continuous_const.prodMk continuous_id).continuousOn (fun _ ht ↦ ⟨hu0, ht⟩)
  have hm := h.mono _ hu0
  have hz := h.zero _ hu0
  have hmarg := empirical_bound hc hm hz (zero_lt_one.trans hb) hu' hr0 hB hx hd' hf
  have hl := absorb hr hrb (by linarith only [he'.1] : 2 * ε ≤ 1)
    (by linarith only [hD]) (by linarith only [hA]) hB hf.1 (empirical_le hm hz x D A) hmarg
  have hlog := hw hn hw' (hw''.trans (by linarith [(le_min_iff.mp hρ).2])) hf.1
    (ha'.trans (mul_le_mul_of_nonneg_right (le_min_iff.mp hρ).2 (Nat.cast_nonneg _)))
  linarith only [hl, sampleGain_le (L u) x hlog hupp]

end Asymptotics.ThinEdge
