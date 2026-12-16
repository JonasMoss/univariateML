module

public import Asymptotics.Families.EdgeWindow
public import Asymptotics.Families.EdgePowerLoss
public import Asymptotics.Families.EdgeStudentLoss

set_option linter.style.header false

/-! # Uniqueness on the infinite half-face path

Two global winners would win together in a sufficiently large finite window.
A bound on the joins of all competitive trials gives existence as well.

## Deviations

We assume ordered divergent arrivals with absolutely continuous finite
windows. The sufficient condition for attainment is separate. Neither
confinement nor a sample likelihood limit is asserted.
-/

@[expose] public section
open Set Filter MeasureTheory
namespace Asymptotics.ThinEdge

def feasible : Set (Option (ℝ × ℝ)) := {i | ∀ x, i = some x → 0 < x.2}

def location : Option (ℝ × ℝ) → ℝ
  | none => 0
  | some x => x.1

def winners (loss : ℝ → ℝ) (E : ℕ → ℝ) :=
  {i ∈ feasible | IsMaxOn (criterion loss E) feasible i}

def confined (loss : ℝ → ℝ) (E : ℕ → ℝ) : Prop :=
  ∃ B, ∀ i ∈ feasible, E 0 ≤ criterion loss E i → location i ≤ B

private theorem expand_mem {s : ℝ} (hs : 0 < s) (i : Option Trial) :
    expand s i ∈ feasible := by
  cases i with
  | none => simp [expand, feasible]
  | some x => simpa [expand, feasible] using mul_pos hs x.pos

private theorem represents {s : ℝ} (hs : 0 < s) {i : Option (ℝ × ℝ)}
    (hi : i ∈ feasible) (hcap : location i ≤ s) : ∃ t, expand s t = i := by
  match i with
  | none => exact ⟨none, rfl⟩
  | some x =>
    let y : Trial := ⟨x.1 / s, x.2 / s, (div_le_one hs).mpr hcap, div_pos (hi x rfl) hs⟩
    exact ⟨some y, by simp [expand, y, mul_div_cancel₀ _ hs.ne']⟩

variable {loss : ℝ → ℝ} {E : ℕ → ℝ}

def resolved (loss : ℝ → ℝ) (E : ℕ → ℝ) : Prop :=
  (winners loss E).Subsingleton ∧ (confined loss E → (winners loss E).Nonempty)

/-- Once the cap covers the competitive joins, the entire set of
maximizers agrees after undoing the window normalization. -/
theorem eventual_winners (h0 : loss 0 = 0) (hm : Monotone E)
    (ht : Tendsto E atTop atTop) (hb : confined loss E) :
    ∀ᶠ k in atTop, expand (E (k + 1)) ''
      {i | IsMaxOn (objective loss (window E k)) univ i} = winners loss E := by
  obtain ⟨B, hB⟩ := hb
  have he := ht.comp (tendsto_add_atTop_nat 1)
  filter_upwards [he.eventually (eventually_gt_atTop 0),
    he.eventually (eventually_ge_atTop B)] with k hs hcap
  change 0 < E (k + 1) at hs
  change B ≤ E (k + 1) at hcap
  ext i
  constructor
  · rintro ⟨t, ht', rfl⟩
    have hcmp (a : Option Trial) :
        criterion loss E (expand (E (k + 1)) a) ≤ criterion loss E (expand (E (k + 1)) t) := by
      rw [expand_eq h0 hm k hs, expand_eq h0 hm k hs]
      exact ht' (mem_univ _)
    refine ⟨expand_mem hs t, ?_⟩
    intro j hj
    rcases le_total (criterion loss E j) (E 0) with h | h
    · exact h.trans (hcmp none)
    obtain ⟨a,rfl⟩ := represents hs hj ((hB j hj h).trans hcap)
    exact hcmp a
  · intro hi
    have hhard : E 0 ≤ criterion loss E i := hi.2 (show none ∈ feasible by simp [feasible])
    obtain ⟨t,rfl⟩ := represents hs hi.1 ((hB i hi.1 hhard).trans hcap)
    refine ⟨t, ?_, rfl⟩
    intro a _
    change objective loss (window E k) a ≤ objective loss (window E k) t
    rw [← expand_eq h0 hm k hs, ← expand_eq h0 hm k hs]
    exact hi.2 (expand_mem hs a)

theorem resolve (h0 : loss 0 = 0) (hm : Monotone E) (ht : Tendsto E atTop atTop)
    (hw : ∀ k, 0 < E (k + 1) → ∃! i, IsMaxOn (objective loss (window E k)) univ i) :
    resolved loss E := by
  have big (B : ℝ) : ∃ k, 0 < E (k + 1) ∧ B ≤ E (k + 1) := by
    obtain ⟨k, hk, hb⟩ := ((ht.eventually (eventually_gt_atTop 0)).and
      (ht.eventually (eventually_ge_atTop B))).exists
    exact ⟨k, hk.trans_le (hm (Nat.le_succ _)), hb.trans (hm (Nat.le_succ _))⟩
  constructor
  · intro i hi j hj
    obtain ⟨k, hs, hb⟩ := big (max (location i) (location j))
    obtain ⟨w, _, hu⟩ := hw k hs
    have eq {a} (ha : a ∈ winners loss E) (hc : location a ≤ E (k + 1)) :
        a = expand (E (k + 1)) w := by
      obtain ⟨t,rfl⟩ := represents hs ha.1 hc
      refine congrArg _ (hu t ?_)
      intro b _
      change objective loss (window E k) b ≤ objective loss (window E k) t
      rw [← expand_eq h0 hm k hs, ← expand_eq h0 hm k hs]
      exact ha.2 (expand_mem hs b)
    exact (eq hi (max_le_iff.mp hb).1).trans (eq hj (max_le_iff.mp hb).2).symm
  · intro hconf
    obtain ⟨k, hk, hs⟩ := ((eventual_winners h0 hm ht hconf).and
      ((ht.comp (tendsto_add_atTop_nat 1)).eventually (eventually_gt_atTop 0))).exists
    obtain ⟨w, hw', _⟩ := hw k hs
    rw [← hk]
    exact ⟨_, w, hw', rfl⟩

variable {Ω : Type*} [MeasurableSpace Ω] {p : Measure Ω} {Y : Ω → ℕ → ℝ}

structure Arrivals (p : Measure Ω) (Y : Ω → ℕ → ℝ) : Prop where
  order : ∀ᵐ ω ∂p, Monotone (Y ω) ∧ Tendsto (Y ω) atTop atTop
  density : ∀ k, QuasiMeasurePreserving (fun ω ↦ window (Y ω) k) p volume

theorem ae_resolved {d : ℝ → ℝ} (h : IdentifyingLoss loss d)
    (ht : Tendsto loss atTop atTop) (h0 : loss 0 = 0) (hy : Arrivals p Y) :
    ∀ᵐ ω ∂p, resolved loss (Y ω) := by
  have hw : ∀ᵐ ω ∂p, ∀ k, 0 < Y ω (k + 1) →
      ∃! i, IsMaxOn (objective loss (window (Y ω) k)) univ i :=
    ae_all_iff.mpr fun k ↦ (hy.density k).ae
      (window_winner h ht (Measure.AbsolutelyContinuous.refl _))
  filter_upwards [hy.order, hw] with ω ho hw'
  exact resolve h0 ho.1 ho.2 hw'

theorem power_path {ν c : ℝ} (hv : 0 < ν) (hc : 0 < c) (hy : Arrivals p Y) :
    ∀ᵐ ω ∂p, resolved (fun x ↦ (x / c) ^ ν) (Y ω) :=
  ae_resolved (power_loss hv hc) (power_top hv hc) (power_zero hv hc) hy

theorem student_path {ν c : ℝ} (hv : 0 < ν) (hc : 0 < c) (hy : Arrivals p Y) :
    ∀ᵐ ω ∂p, resolved (fun x ↦ (ν + 1) / 2 * Real.log (1 + (x / c)^2 / ν)) (Y ω) :=
  ae_resolved (student_loss hv hc) (student_top hv hc) (student_zero hv hc) hy

end Asymptotics.ThinEdge
