module
public import UnivariateML.Family.SichelCells
public import UnivariateML.Family.SichelFiniteLimit
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open scoped NNReal ENNReal

/-! # Cell profiles of escaping Sichel sequences

A positive count whose probability stays positive forces all limiting
cells to be positive by log-convexity. At infinity the homogeneous
recurrence makes their successive ratios constant. Normalization
bounds the resulting count probabilities by a single Poisson law.

## Deviations

The upper bound suffices for comparing likelihoods. The argument does
not require the limiting count probabilities to sum to one.
-/

namespace UnivariateML.Sichel
open MixedPoisson

/-- Subsequential pointwise limits of tilted moments. -/
def cellProfile (u : ℕ → Coeff) (s : ℕ → ℝ) :=
  ∀ j, Tendsto (fun n ↦ cell (param (u n)) j) atTop (𝓝 (s j))

variable {u : ℕ → Coeff} {s : ℕ → ℝ} {p : Coeff}

theorem exists_profile (hu : ∀ n, param (u n) ∈ domain) :
    ∃ s φ, StrictMono φ ∧ cellProfile (u ∘ φ) s := by
  let B (j : ℕ) := Icc (0:ℝ) (j.factorial:ℝ)
  have hk := isCompact_pi_infinite (s := B) (fun _ ↦ isCompact_Icc)
  obtain ⟨s, _, φ, hφ, hs⟩ := hk.tendsto_subseq (x := fun n ↦ cell (param (u n)))
    (fun n j ↦ ⟨(cell_pos (hu n) j).le, cell_le (hu n) j⟩)
  exact ⟨s, φ, hφ, tendsto_pi_nhds.mp hs⟩

theorem cellProfile.mass (hs : cellProfile u s) (j : ℕ) :
    Tendsto (fun n ↦ Sichel.mass (param (u n)) j) atTop (𝓝 (s j / j.factorial)) := by
  refine ((hs j).div_const _).congr' (.of_forall fun n ↦ ?_)
  exact mul_div_cancel_left₀ _ (by positivity : (j.factorial:ℝ) ≠ 0)

theorem cellProfile.convex (hs : cellProfile u s) (hu : ∀ n, param (u n) ∈ domain) (j : ℕ) :
    s (j + 1) ^ 2 ≤ s j * s (j + 2) :=
  le_of_tendsto_of_tendsto ((hs _).pow 2) ((hs _).mul (hs _))
    (.of_forall fun n ↦ cell_logConvex (hu n) j)

theorem cellProfile.positive (hs : cellProfile u s) (hu : ∀ n, param (u n) ∈ domain)
    {k : ℕ} (hk : 0 < k) (h : 0 < s k) (j : ℕ) : 0 < s j := by
  have hn (a : ℕ) : 0 ≤ s a := ge_of_tendsto (hs a) (.of_forall fun n ↦ (cell_pos (hu n) a).le)
  have step (a : ℕ) (ha : 0 < s (a+1)) : 0 < s a ∧ 0 < s (a+2) := by
    have hp := (sq_pos_of_pos ha).trans_le (hs.convex hu a)
    exact ⟨pos_of_mul_pos_left hp (hn _), pos_of_mul_pos_right hp (hn _)⟩
  have down (a : ℕ) (ha : a ≤ k) : 0 < s a :=
    Nat.decreasingInduction (motive := fun i _ ↦ 0 < s i) (fun i _ hi ↦ (step i hi).1) h ha
  cases j with
  | zero => exact down 0 (Nat.zero_le _)
  | succ j =>
    induction j with
    | zero => exact down 1 hk
    | succ j ih => exact (step j ih).2

theorem cellProfile.regular (hs : cellProfile u s) (hu : ∀ n, param (u n) ∈ domain)
    (h : ∀ j, 0 < s j) (ht : Tendsto u atTop (𝓝 p)) : Sichel.regular (param p) := by
  by_contra hn
  obtain ⟨k, hk⟩ := exists_nat_gt (-p.1)
  have hc := ge_of_tendsto ht.snd_nhds.fst_nhds (.of_forall fun n ↦ (hu n).1.le)
  have hd := ge_of_tendsto ht.snd_nhds.snd_nhds (.of_forall fun n ↦ (hu n).2.le)
  have hr : Sichel.regular (param (shift p k)) := by
    simp only [Sichel.regular, shift, param]
    exact ⟨hc, by linarith, Or.inr (by linarith), Or.inl (by linarith)⟩
  have he : Tendsto (fun n ↦ shift (u n) k) atTop (𝓝 (shift p k)) :=
    (show Continuous (fun q ↦ shift q k) by unfold shift; fun_prop).continuousAt.tendsto.comp ht
  have hz := (tendsto_Z (fun n ↦ shift_mem (hu n) k) he hr).div_atTop (divergent_Z hu ht hn)
  exact (h k).ne' (tendsto_nhds_unique (hs k) (hz.congr' (.of_forall fun n ↦ by
    dsimp only
    rw [shift_eq, term_integral (hu n), mul_div_cancel_left₀ _ (Z_pos (hu n)).ne'])))

theorem cellProfile.geometric_le (hs : cellProfile u s) (hu : ∀ n, param (u n) ∈ domain)
    {m : ℝ} (hm : 0 < m) (he : ∀ j, s (j + 1) = s j * m) :
    ∀ j, s j / j.factorial ≤ pmf m j := by
  have hpow (j : ℕ) : s j = s 0 * m^j := by
    induction j with
    | zero => simp
    | succ j ih => rw [he, ih, pow_succ, mul_assoc]
  let C := s 0 / Real.exp (-m)
  have hsum : HasSum (pmf m) 1 := hasSum_one_poissonMeasure ⟨m, hm.le⟩
  have hC : C ≤ 1 := by
    rw [← mul_one C]
    apply hasSum_le_of_sum_le (hsum.mul_left C)
    intro t
    have he' (j : ℕ) : C * pmf m j = s j / j.factorial := by
      rw [hpow, pmf]
      unfold C
      field_simp
    simp only [he']
    apply le_of_tendsto (tendsto_finsetSum t (fun j _ ↦ hs.mass j))
    apply Eventually.of_forall
    intro n
    let _ := mix_probability (hu n)
    have hsum' : HasSum (Sichel.mass (param (u n))) 1 :=
      MixedPoisson.normalized measurable_id (mix_ae_pos _)
    exact (hsum'.summable.sum_le_tsum t (fun j _ ↦ (mass_pos (hu n) j).le)).trans_eq
      hsum'.tsum_eq
  intro j
  rw [hpow, pmf]
  exact div_le_div_of_nonneg_right
    (mul_le_mul_of_nonneg_right ((div_le_one (Real.exp_pos _)).mp hC) (by positivity))
    (by positivity)

private theorem geometric {l c d : ℝ} (hc : 0 ≤ c) (hd : 0 ≤ d)
    (hn : ¬ (l = 0 ∧ c = 0 ∧ d = 0))
    (h : ∀ j, 0 < s j) (hcw : ∀ j, s (j + 1) ^ 2 ≤ s j * s (j + 2))
    (h0 : 2 * l * s 0 ≤ d * s 1) (he : ∀ j, c * s j + 2 * l * s (j + 1) = d * s (j + 2)) :
    ((0 < c ∧ 0 < d) ∨ (l ≠ 0 ∧ 0 < d) ∨ (l ≠ 0 ∧ 0 < c)) ∧
    ∃ m > 0, ∀ j, s (j + 1) = s j * m := by
  let r (j : ℕ) := s (j + 1)/s j
  have hr (j : ℕ) : 0 < r j := div_pos (h _) (h _)
  have hmono (j : ℕ) : r j ≤ r (j + 1) := by
    exact (div_le_div_iff₀ (h j) (h (j + 1))).mpr (by rw [← sq, mul_comm (s (j+1+1))]; exact hcw j)
  have he' (j : ℕ) : c / r j + 2 * l = d * r (j + 1) := by
    unfold r
    have hj := h j
    have hj' := h (j + 1)
    field_simp
    linarith [he j]
  have hpair : (0 < c ∧ 0 < d) ∨ (l ≠ 0 ∧ 0 < d) ∨ (l ≠ 0 ∧ 0 < c) := by
    rcases hc.eq_or_lt with h1|h1 <;> rcases hd.eq_or_lt with h2|h2
    · subst c d
      exact (hn ⟨by simpa using he' 0, rfl, rfl⟩).elim
    · right; left
      refine ⟨fun h3 ↦ ?_, h2⟩
      subst l c
      have heq := he' 0
      rw [zero_div] at heq
      linarith [mul_pos h2 (hr (0+1))]
    · right; right
      refine ⟨fun h3 ↦ ?_, h1⟩
      subst l d
      have heq := he' 0
      linarith [div_pos h1 (hr 0)]
    exact Or.inl ⟨h1,h2⟩
  have hflat (j : ℕ) : r j = r (j + 1) := by
    apply (hmono j).antisymm
    rcases hc.eq_or_lt with h1|h1
    · subst c
      have hd' : 0 < d := by
        rcases hpair with h'|h'|h' <;> first | exact h'.2 | exact (lt_irrefl _ h'.2).elim
      apply le_of_mul_le_mul_left _ hd'
      rw [← he', zero_div, zero_add]
      cases j with
      | zero =>
        rw [show r 0 = s 1 / s 0 from rfl, ← mul_div_assoc]
        exact (le_div_iff₀ (h 0)).mpr h0
      | succ j => rw [← he', zero_div, zero_add]
    by_contra! hlt
    have hdiv := div_lt_div_of_pos_left h1 (hr _) hlt
    have hm := mul_le_mul_of_nonneg_left (hmono (j + 1)) hd
    linarith [he' j, he' (j + 1)]
  refine ⟨hpair, r 0, hr 0, fun j ↦ ?_⟩
  have hj : r 0 = r j := by
    induction j with
    | zero => rfl
    | succ j ih => exact ih.trans (hflat j)
  rw [hj, show r j = s (j + 1)/s j from rfl, mul_div_cancel₀ _ (h j).ne']

/-- A diverging sequence with nonvanishing likelihood must have at least
two unbounded coefficients. Its limiting likelihood is bounded above by
a Poisson likelihood. -/
theorem cellProfile.escape (hs : cellProfile u s) (hu : ∀ n, param (u n) ∈ domain)
    (h : ∀ j, 0 < s j) {a : ℕ → ℝ} (ha : ∀ n, 0 < a n) (hz : Tendsto a atTop (𝓝 0))
    (ht : Tendsto (fun n ↦ a n • u n) atTop (𝓝 p)) (hp : p ≠ 0) :
    ((0 < p.2.1 ∧ 0 < p.2.2) ∨ (p.1 ≠ 0 ∧ 0 < p.2.2) ∨ (p.1 ≠ 0 ∧ 0 < p.2.1)) ∧
    ∃ m > 0, ∀ j, s j / j.factorial ≤ pmf m j := by
  have hl : Tendsto (fun n ↦ a n * (u n).1) atTop (𝓝 p.1) := ht.fst_nhds
  have hc : Tendsto (fun n ↦ a n * (u n).2.1) atTop (𝓝 p.2.1) := ht.snd_nhds.fst_nhds
  have hd : Tendsto (fun n ↦ a n * (u n).2.2) atTop (𝓝 p.2.2) := ht.snd_nhds.snd_nhds
  have hcn := ge_of_tendsto hc (.of_forall fun n ↦ (mul_pos (ha n) (hu n).1).le)
  have hdn := ge_of_tendsto hd (.of_forall fun n ↦ (mul_pos (ha n) (hu n).2).le)
  have hd' : Tendsto (fun n ↦ a n * ((u n).2.2+2)) atTop (𝓝 p.2.2) := by
    simpa only [mul_add, zero_mul, add_zero] using hd.add (hz.mul_const 2)
  have hz' : 2 * p.1 * s 0 ≤ p.2.2 * s 1 := by
    refine le_of_tendsto_of_tendsto ((hl.const_mul 2).mul (hs 0)) (hd'.mul (hs 1))
      (.of_forall fun n ↦ ?_)
    have he := mul_le_mul_of_nonneg_left (cell_first (hu n)) (ha n).le
    simp only [param] at *
    linarith
  have he (j : ℕ) : p.2.1 * s j + 2 * p.1 * s (j + 1) = p.2.2 * s (j + 2) := by
    have ht1 := ((hc.mul (hs j)).add ((hl.const_mul 2).mul (hs (j + 1)))).add
      ((hz.mul_const (2*(j+1:ℝ))).mul (hs (j + 1)))
    rw [zero_mul, zero_mul, add_zero] at ht1
    refine tendsto_nhds_unique ht1 (((hd'.mul (hs (j + 2)))).congr' (.of_forall fun n ↦ ?_))
    have he := congrArg (fun z ↦ a n * z) (recurrence (hu n) j)
    simp only [param] at *
    linarith
  have hn : ¬ (p.1 = 0 ∧ p.2.1 = 0 ∧ p.2.2 = 0) :=
    fun hh ↦ hp (Prod.ext hh.1 (Prod.ext hh.2.1 hh.2.2))
  obtain ⟨hpair, m, hm, hm'⟩ := geometric hcn hdn hn h (hs.convex hu) hz' he
  exact ⟨hpair, m, hm, hs.geometric_le hu hm hm'⟩

end UnivariateML.Sichel
end
