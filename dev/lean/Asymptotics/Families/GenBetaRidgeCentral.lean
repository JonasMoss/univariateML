module

public import Asymptotics.Families.GenBetaRidgeExpansion
public import Asymptotics.Families.GenBetaRidgeSlice
public import Asymptotics.Families.GenBetaRidgeWindow

set_option linter.style.header false

/-! # Maximization over the central range of log powers

On a single explicit score event, the likelihood has a maximizer
on the window with both nuisance coordinates free. Every such winner
has squared score within a vanishing additive error of the best on
the window. This controls all maximizers simultaneously.

## Deviations

The result is deterministic. The score event, the outer ranges and
the distribution of the near-maximal scan are separate problems.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal
variable {n : ℕ} {a R δ C ε : ℝ}

def powers (n : ℕ) := exp '' window n

def Controlled (x : Fin n → ℝ) : Prop :=
  |bulk x| ≤ radius n / 2 ∧ ∀ a ∈ powers n, |scan x a| ≤ radius n / 2

def Best (x : Fin n → ℝ) (a : ℝ) (z : ℝ × ℝ) : Prop :=
  a ∈ powers n ∧ z ∈ domain n a ∧
    ∀ b ∈ powers n, ∀ u ∈ domain n b, localGain x b u.1 u.2 ≤ localGain x a z.1 z.2

theorem Scales.box_subset {ρ : ℝ} (h : Scales n a δ ρ) (hs : R * δ ≤ 1 / 2) :
    box R ⊆ domain n a := by
  intro z hz
  have hn : 0 < (n : ℝ) := by exact_mod_cast h.sample
  have ha := zero_lt_one.trans_le h.power
  have hi := info_pos
  have hv := (scaled_small (by positivity) h.bulk (abs_le.mpr hz.1)).trans hs
  have hw := (scaled_small (by positivity) h.edge (abs_le.mpr hz.2)).trans hs
  exact ⟨by linarith [(abs_le.mp hv).1], by linarith [(abs_le.mp hw).1]⟩

theorem Central.box_subset (h : Central n a δ) (hs : R * δ ≤ 1 / 2) :
    box R ⊆ domain n a := Scales.box_subset h hs

structure Ready (n : ℕ) (ε : ℝ) : Prop where
  positive : 0 < n
  ne : (powers n).Nonempty
  large : 1 ≤ radius n
  small : 0 ≤ ε
  gap : 16 * ε < (radius n)^2
  inside : ∀ a ∈ powers n, box (radius n) ⊆ domain n a
  error : ∀ (x : Fin n → ℝ) (a : ℝ), a ∈ powers n → ∀ z ∈ box (radius n),
    |localGain x a z.1 z.2 - quad (bulk x) (scan x a) z.1 z.2| ≤ ε

theorem ready (hC : 0 < C) (hB : MixedBound C) :
    ∀ᶠ n : ℕ in atTop, Ready n (tolerance C (radius n) (small n)) := by
  filter_upwards [central_window info_pos, eventually_gt_atTop (0 : ℕ),
    (tolerance_zero C).eventually (gt_mem_nhds (show (0:ℝ) < 1 / 16 by norm_num))]
    with n hn hp he
  obtain ⟨hne, hR, hs, hc⟩ := hn
  have hR' : 0 < radius n := by linarith
  refine ⟨hp, hne.image exp, hR, ?_, by nlinarith, ?_, ?_⟩
  · have hi := info_pos
    unfold tolerance small
    positivity
  · rintro _ ⟨t, ht, rfl⟩
    exact (hc t ht).box_subset hs
  · rintro x _ ⟨t, ht, rfl⟩
    exact expansion_bound x hC hB (hc t ht) hR hs

theorem power_pos (ha : a ∈ powers n) : 0 < a := by
  obtain ⟨t, _, rfl⟩ := ha
  exact exp_pos _

variable {x : Fin n → ℝ} {z : ℝ × ℝ}

theorem Controlled.in_box (h : Controlled x) (ha : a ∈ powers n) :
    (bulk x, scan x a) ∈ box (radius n) := by
  have hr := (abs_nonneg _).trans h.1
  exact ⟨abs_le.mp (h.1.trans (by linarith)), abs_le.mp ((h.2 a ha).trans (by linarith))⟩

theorem Ready.exists_best (h : Ready n ε) (hx : Controlled x) :
    ∃ a z, Best x a z := by
  have hk : IsCompact (powers n) := isCompact_Icc.image continuous_exp
  obtain ⟨a, ha, z, hz, ho⟩ := local_exists_max x hk h.ne (fun _ ↦ power_pos)
    h.inside (h.error x) hx.1 hx.2 (zero_lt_one.trans_le h.large) h.small h.gap
  exact ⟨a, z, ha, h.inside a ha hz, ho⟩

theorem Best.lower (hz : Best x a z) (h : Ready n ε) (hx : Controlled x)
    {b : ℝ} (hb : b ∈ powers n) :
    ((bulk x)^2 + (scan x b)^2) / 2 - ε ≤ localGain x a z.1 z.2 := by
  have hin := hx.in_box hb
  refine le_trans ?_ (hz.2.2 b hb _ (h.inside b hb hin))
  have he := (abs_le.mp (h.error x b hb _ hin)).1
  dsimp only at he ⊢
  rw [quad_eq] at he
  simp only [sub_self, zero_pow (by decide : 2 ≠ 0), add_zero, zero_div, sub_zero] at he
  linarith

theorem Best.bounds (hz : Best x a z) (h : Ready n ε) (hx : Controlled x) :
    (z.1 - bulk x)^2 + (z.2 - scan x a)^2 ≤ 4 * ε ∧
    |localGain x a z.1 z.2 - ((bulk x)^2 + (scan x a)^2) / 2| ≤ ε ∧
    ∀ b ∈ powers n, (scan x b)^2 / 2 ≤ (scan x a)^2 / 2 + 2 * ε := by
  have ha := hz.1
  obtain ⟨h₁, h₂⟩ := profile_transfer (local_concave x (power_pos ha)) (h.inside a ha)
    (h.error x a ha) hx.1 (hx.2 a ha) (zero_lt_one.trans_le h.large) h.small h.gap
  have hu := h₂ z hz.2.1
  have hl := hz.lower h hx ha
  exact ⟨(h₁ z hz.2.1 (hz.2.2 a ha _ (h.inside a ha (hx.in_box ha)))).2,
    abs_le.mpr ⟨by linarith, by linarith⟩, fun b hb ↦ by linarith [hz.lower h hx hb]⟩

end
end Asymptotics.GenBetaRidge
end
