module

public import Asymptotics.Families.BhattRace
public import Mathlib.Data.Nat.Nth
import TauCeti.Probability.StrongLaw

set_option linter.style.header false

/-! # Ordered side labels in the uniform Bhattacharjee race

On a single full-measure set each side has limiting frequency one half.
Its zero-based indices in the marked race are strictly increasing and
bounded above by an affine function of slope 2.1. The same intercept
works for both sides.

## Deviations

An index defaults to zero if that occurrence does not exist. The
measurability statements include these paths. The enumeration and
growth results require the frequency limits.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.BhattSigns
open Twopiece4SgedMarkedUniform (signLaw)
open BhattRace (signs)

def count (s : ℕ → Bool) (b : Bool) (n : ℕ) := Nat.count (fun i ↦ s i = b) n

def good (s : ℕ → Bool) : Prop :=
  ∀ b : Bool, Tendsto (fun n : ℕ ↦ (count s b n : ℝ) / n) atTop (𝓝 (1/2))

noncomputable def idx (s : ℕ → Bool) (b : Bool) (i : ℕ) :=
  Nat.nth (fun j ↦ s j = b) i

noncomputable def first (s : ℕ → Bool) (b : Bool) := idx s b 0

theorem count_measurable (b : Bool) (n : ℕ) : Measurable (fun s ↦ count s b n) := by
  unfold count
  induction n with
  | zero => simp
  | succ n ih =>
    simp only [Nat.count_succ]
    exact ih.add (Measurable.ite (measurableSet_eq_fun (measurable_pi_apply n) measurable_const)
      measurable_const measurable_const)

theorem good_measurable : MeasurableSet {s | good s} := by
  simp only [good, ofPred_forall]
  apply MeasurableSet.iInter
  intro b
  exact measurableSet_tendsto _ (fun n ↦
    ((measurable_from_nat (f := Nat.cast (R := ℝ))).comp (count_measurable b n)).div_const _)

theorem idx_measurable (b : Bool) (i : ℕ) : Measurable (fun s ↦ idx s b i) := by
  have hm (k : ℕ) (hk : k ≠ 0) : MeasurableSet {s | idx s b i = k} := by
    have he : {s | idx s b i = k} = {s | s k = b} ∩ {s | count s b k = i} := by
      ext s
      constructor
      · intro h
        change idx s b i = k at h
        have hn : idx s b i ≠ 0 := h ▸ hk
        rw [← h]
        exact ⟨Nat.nth_mem_of_ne_zero hn, Nat.count_nth (Nat.lt_card_toFinset_of_nth_ne_zero hn)⟩
      · rintro ⟨h,hi⟩
        change count s b k = i at hi
        rw [← hi]
        exact Nat.nth_count (p := fun j ↦ s j = b) h
    rw [he]
    exact (measurableSet_eq_fun (measurable_pi_apply k) measurable_const).inter
      (measurableSet_eq_fun (count_measurable b k) measurable_const)
  apply measurable_to_countable'
  intro k
  change MeasurableSet {s | idx s b i = k}
  by_cases hk : k = 0
  · subst k
    rw [show {s | idx s b i = 0} = (⋃ j : ℕ, {s | idx s b i = j+1})ᶜ by
      ext s
      cases hi : idx s b i <;> simp [hi]]
    exact (MeasurableSet.iUnion fun j ↦ hm (j+1) (Nat.succ_ne_zero _)).compl
  exact hm k hk

theorem first_measurable (b : Bool) : Measurable (fun s ↦ first s b) := idx_measurable b 0

theorem good_ae : ∀ᵐ s ∂signs, good s := by
  apply ae_all_iff.mpr
  intro b
  let f : Bool → ℝ := ({b} : Set Bool).indicator 1
  have hi : Integrable f (signLaw (1 / 2)) :=
    (integrable_const _).indicator (measurableSet_singleton b)
  have hmean : (∫ x, f x ∂signLaw (1 / 2)) = 1 / 2 := by
    rw [show f = ({b} : Set Bool).indicator 1 from rfl,
      integral_indicator_one (measurableSet_singleton b), Measure.real]
    cases b <;> norm_num [signLaw, add_apply, smul_apply,
      Measure.dirac_apply, Set.indicator, ENNReal.toReal_ofReal]
  have h := TauCeti.Probability.strong_law_ae_infinitePi (signLaw (1 / 2)) hi
  rw [hmean] at h
  filter_upwards [h] with s hs
  refine hs.congr (fun n ↦ ?_)
  simp only [smul_eq_mul, f, indicator, mem_singleton_iff, Pi.one_apply, Finset.sum_boole,
    count, Nat.count_eq_card_filter_range, div_eq_inv_mul]

variable {s : ℕ → Bool}

private theorem lower (hs : good s) :
    ∀ᶠ n : ℕ in atTop, ∀ b, (n : ℝ) ≤ 21 / 10 * count s b n := by
  apply eventually_all.mpr
  intro b
  filter_upwards [(hs b).eventually (lt_mem_nhds (by norm_num : (10 : ℝ)/21 < 1/2)),
    eventually_gt_atTop 0] with n h hn
  have h' := (lt_div_iff₀ (Nat.cast_pos.mpr hn)).mp h
  linarith

theorem infinite (hs : good s) (b : Bool) : {i | s i = b}.Infinite := by
  intro hf
  obtain ⟨n,h,h'⟩ := ((lower hs).and
    (tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop
      (21 / 10 * (hf.toFinset.card : ℝ))))).exists
  have hle : (count s b n : ℝ) ≤ hf.toFinset.card := by
    exact_mod_cast Nat.count_le_card (p := fun i ↦ s i = b) hf n
  linarith [h b]

theorem idx_strictMono (hs : good s) (b : Bool) : StrictMono (idx s b) :=
  Nat.nth_strictMono (infinite hs b)

theorem idx_sign (hs : good s) (b : Bool) (i : ℕ) : s (idx s b i) = b :=
  Nat.nth_mem_of_infinite (p := fun j ↦ s j = b) (infinite hs b) i

theorem first_sign (hs : good s) (b : Bool) : s (first s b) = b := idx_sign hs b 0

theorem first_le {b : Bool} {i : ℕ} (hi : s i = b) : first s b ≤ i := by
  rw [first, idx, Nat.nth_zero]
  exact Nat.sInf_le hi

theorem idx_bound (hs : good s) :
    ∃ A : ℝ, 0 ≤ A ∧ ∀ b i, (idx s b i : ℝ) ≤ A + 21 / 10 * i := by
  obtain ⟨N,hN⟩ := eventually_atTop.mp (lower hs)
  refine ⟨N, by positivity, fun b i ↦ ?_⟩
  rcases le_total (idx s b i) N with h | h
  · exact le_add_of_le_of_nonneg (Nat.cast_le.mpr h) (by positivity)
  have he : count s b (idx s b i) = i :=
    Nat.count_nth_of_infinite (p := fun j ↦ s j = b) (infinite hs b) i
  have hh := hN _ h b
  rw [he] at hh
  exact le_add_of_nonneg_of_le (by positivity) hh

end Asymptotics.BhattSigns
end
