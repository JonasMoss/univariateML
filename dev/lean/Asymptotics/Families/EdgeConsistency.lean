module

public import Asymptotics.Families.EdgeCompact
public import Asymptotics.Families.EdgeSample

set_option linter.style.header false

/-! # From total-width confinement to physical consistency

Exclude the complement of an arbitrary physical neighborhood on a
compact box of joins and widths. The resulting event controls every
competitive trial, with a fixed positive tolerance per observation.

## Deviations

The scale in this chart is the ordinary broad scale. The reduction uses
a uniform strict separation hypothesis on compact sets away from truth.
It makes no assertion that a global maximizer has been chosen.
-/

@[expose] public section

open MeasureTheory Real Filter Topology Set
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {L φ : ℝ → ℝ} {c : ℝ}

def HeldConsistent (s : IIDSample P ν) (L φ : ℝ → ℝ) (c : ℝ) : Prop :=
  ∀ ε > (0 : ℝ), ∃ γ > 0, Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ D A r : ℝ,
    Admissible (depths s c n ω) D A →
    -(n : ℝ) * γ ≤ heldGain L φ c (fun i : Fin n ↦ s.obs i ω) D A r →
    |D / (n * c)| < ε ∧ A / n < ε ∧ |r / sqrt n| < ε}) atTop (𝓝 0)

theorem HeldCompact.consistent {s : IIDSample P ν} (hc : HeldCompact s L φ c)
    (hsep : ∀ K : Set (ℝ × ℝ × ℝ), IsCompact K →
      (∀ z ∈ K, 0 ≤ z.2.1 ∧ 0 ≤ z.2.2 ∧ 0 < z.2.1 + z.2.2) → (0,0,1) ∉ K →
      ∃ δ > 0, Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ D A r : ℝ,
        Admissible (depths s c n ω) D A →
        (D / (n * c), A / n, exp (r / sqrt n)) ∈ K →
        heldGain L φ c (fun i : Fin n ↦ s.obs i ω) D A r < -(n : ℝ) * δ}) atTop (𝓝 0)) :
    HeldConsistent s L φ c := by
  intro ε hε
  obtain ⟨M, H, _, _, hbox⟩ := hc
  let U : Set (ℝ × ℝ × ℝ) := Ioo (-ε) ε ×ˢ Iio ε ×ˢ Ioo (exp (-ε)) (exp ε)
  let box : Set (ℝ × ℝ × ℝ) :=
    Icc (-M) M ×ˢ Icc 0 (exp H) ×ˢ Icc 0 (exp H)
  let K := (box ∩ {z | exp (-H) ≤ z.2.1 + z.2.2}) \ U
  have hk : IsCompact K :=
    ((isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)).inter_right
      (isClosed_le continuous_const (continuous_snd.fst.add continuous_snd.snd))).diff
      (isOpen_Ioo.prod (isOpen_Iio.prod isOpen_Ioo))
  have hd : ∀ z ∈ K, 0 ≤ z.2.1 ∧ 0 ≤ z.2.2 ∧ 0 < z.2.1 + z.2.2 :=
    fun _ hz ↦ ⟨hz.1.1.2.1.1, hz.1.1.2.2.1, (exp_pos _).trans_le hz.1.2⟩
  have hn : (0,0,1) ∉ K := fun hh ↦ hh.2
    ⟨⟨neg_lt_zero.mpr hε, hε⟩, hε, exp_lt_one_iff.mpr (neg_lt_zero.mpr hε),
      one_lt_exp_iff.mpr hε⟩
  obtain ⟨δ,hδ,hbad⟩ := hsep K hk hd hn
  refine ⟨min 1 δ, lt_min one_pos hδ, ?_⟩
  have ht := hbox.add hbad
  rw [add_zero] at ht
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
    (fun _ ↦ bot_le) (fun n ↦ (measure_mono ?_).trans (measure_union_le _ _))
  intro ω hw
  apply or_iff_not_imp_left.mpr
  intro h₁ h₂
  apply hw
  intro D A r hf hg
  have hγ : -(n : ℝ) ≤ -(n : ℝ) * min 1 δ := by
    simpa using mul_le_mul_of_nonpos_left (min_le_left 1 δ) (neg_nonpos.mpr (Nat.cast_nonneg n))
  have hδ' := (mul_le_mul_of_nonpos_left (min_le_right 1 δ)
    (neg_nonpos.mpr (Nat.cast_nonneg n))).trans hg
  obtain ⟨hD, hW⟩ := not_not.mp h₁ D A r hf (hγ.trans hg)
  let W := A / n + exp (r / sqrt n)
  have ha := div_nonneg hf.1 (Nat.cast_nonneg n)
  have hw0 : 0 < W := add_pos_of_nonneg_of_pos ha (exp_pos _)
  have hu : W ≤ exp H := (log_le_iff_le_exp hw0).mp (abs_le.mp hW).2
  have hl : exp (-H) ≤ W := (le_log_iff_exp_le hw0).mp (abs_le.mp hW).1
  have hmem : (D / (n * c), A / n, exp (r / sqrt n)) ∈ U := by
    by_contra hn'
    exact (h₂ D A r hf
      ⟨⟨⟨abs_le.mp hD, ⟨ha,(le_add_of_nonneg_right (exp_pos _).le).trans hu⟩,
        (exp_pos _).le,(le_add_of_nonneg_left ha).trans hu⟩,hl⟩,hn'⟩).not_ge hδ'
  exact ⟨abs_lt.mpr hmem.1, hmem.2.1, abs_lt.mpr
    ⟨exp_lt_exp.mp hmem.2.2.1, exp_lt_exp.mp hmem.2.2.2⟩⟩

end Asymptotics.ThinEdge
