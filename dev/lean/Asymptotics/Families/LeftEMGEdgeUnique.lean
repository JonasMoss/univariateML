module

public import Asymptotics.Basic.SmoothingUniquePair
public import Asymptotics.Families.LeftEMGEdgeKernel
public import Asymptotics.Families.LeftEMGEdgeWindow

set_option linter.style.header false

/-! # Uniqueness in the translated exponential smoothing experiment

Vary two adjacent spacings in opposite directions. The minimum and the
next observed gap are kept fixed, so every subsequent gap can be varied
between its neighbours without altering the lower or upper tail bounds.
The joint displacement and width are therefore identified by the scores
of the active trial on the resulting countable family of lines.

## Deviations

The measurable optimum and upper growth bound are inputs. No measurable
choice of maximizer is required. The conclusion gives uniqueness assuming
attainment, which is proved separately in `LeftEMGEdgeWindow`.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.LeftEMGEdgeUnique

open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open LeftEMGEdgeWindow LeftEMGEdgeRace LeftEMGEdgePenalty SmoothingUnique

def Upper (x : ℕ → ℝ) : Prop :=
  ∃ A : ℝ, 0 ≤ A ∧ ∀ i : ℕ, gap x i ≤ A + 9 / 8 * i

def good : Set (ℕ → ℝ) :=
  {x | (∀ j, 0 < x j) ∧ (headTail x).1 ∈ goodTail ∧ Upper x}

theorem upper_measurable : MeasurableSet {x | Upper x} := by
  have he : {x | Upper x} =
      ⋃ a : ℕ, ⋂ i : ℕ, {x | gap x i ≤ (a : ℝ) + 9 / 8 * i} := by
    ext x
    simp only [mem_ofPred_eq, mem_iUnion, mem_iInter]
    constructor
    · rintro ⟨A, _, ha⟩
      obtain ⟨n, hn⟩ := exists_nat_gt A
      exact ⟨n, fun i ↦ (ha i).trans (add_le_add hn.le le_rfl)⟩
    · rintro ⟨a, ha⟩
      exact ⟨a, Nat.cast_nonneg _, ha⟩
  rw [he]
  refine MeasurableSet.iUnion fun a ↦ MeasurableSet.iInter fun i ↦ ?_
  apply measurableSet_le _ measurable_const
  unfold gap
  exact Finset.measurable_fun_sum _ fun j _ ↦ measurable_pi_apply _

theorem good_measurable : MeasurableSet good := by
  have h : MeasurableSet {x : ℕ → ℝ | ∀ j, 0 < x j} := by
    rw [show {x : ℕ → ℝ | ∀ j, 0 < x j} =
      ⋂ j, (fun x : ℕ → ℝ ↦ x j) ⁻¹' Ioi 0 by ext x; simp]
    exact MeasurableSet.iInter fun j ↦ measurableSet_Ioi.preimage (measurable_pi_apply j)
  exact h.inter ((goodTail_measurable.preimage
    (measurable_fst.comp headTail_measurable)).inter upper_measurable)

theorem good_ae (hu : ∀ᵐ x ∂stdExpSpace, Upper x) : ∀ᵐ x ∂stdExpSpace, x ∈ good := by
  filter_upwards [raw_positive, tail_good, hu] with x hx hg h using ⟨hx, hg, h⟩

theorem gap_move (x : ℕ → ℝ) (u : ℝ) (n m : ℕ) :
    gap (move (n + 2) (n + 3) x u) m = gap x m + (if n + 1 = m then u else 0) := by
  simpa [gap, move] using arrival_move (fun i ↦ x (i + 1)) u (n + 1) m

theorem good_move {x : ℕ → ℝ} (hx : x ∈ good) (u : ℝ) (n : ℕ) :
    move (n + 2) (n + 3) x u ∈ good ↔ u ∈ Ioo (-x (n + 2)) (x (n + 3)) := by
  constructor
  · intro h
    have h₁ := h.1 (n + 2)
    have h₂ := h.1 (n + 3)
    simp [move] at h₁ h₂
    exact ⟨by linarith, by linarith⟩
  intro h
  have hp : ∀ j, 0 < move (n + 2) (n + 3) x u j := by
    intro j
    unfold move
    split_ifs
    · linarith [h.1]
    · linarith [h.2]
    exact hx.1 _
  refine ⟨hp, ?_, ?_⟩
  · obtain ⟨N,hN⟩ := hx.2.1
    refine ⟨max N (n + 2), fun i hi ↦ ?_⟩
    have he := gap_move x u n i
    have h₁ : move (n + 2) (n + 3) x u 1 = x 1 := by simp [move]
    rw [gap_eq _ hp,gap_eq x hx.1,h₁,ite_eq_right (show n + 1 ≠ i by omega),add_zero] at he
    rw [add_left_cancel he]
    exact hN i (by omega)
  · obtain ⟨A,hA,hB⟩ := hx.2.2
    refine ⟨A + |u|, by positivity, fun i ↦ ?_⟩
    rw [gap_move]
    split_ifs <;> linarith [hB i, le_abs_self u, abs_nonneg u]

noncomputable def line (hu : ∀ᵐ x ∂stdExpSpace, Upper x) (n : ℕ) : Line stdExpSpace := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hac : expMeasure 1 ≪ (volume : Measure ℝ) := by
    unfold expMeasure gammaMeasure
    exact withDensity_absolutelyContinuous _ _
  have hg := good_ae hu
  rw [stdExpSpace_def] at hg
  have ho (x : ℕ → ℝ) (hx : x ∈ good) :
      IsOpen {t | move (n + 2) (n + 3) x t ∈ good} := by
    simp_rw [good_move hx]
    exact isOpen_Ioo
  let L := pairLine (show n + 2 ≠ n + 3 by omega) hac good_measurable hg ho
  exact { L with transfer := by rw [stdExpSpace_def]; exact L.transfer }

theorem gap_diverges {x : ℕ → ℝ} (hx : x ∈ good) :
    Tendsto (fun n : ℕ ↦ gap x (n + 1)) atTop atTop := by
  obtain ⟨B,hB⟩ := gap_bound hx.1 hx.2.1
  apply tendsto_atTop.2
  intro b
  obtain ⟨k,hk⟩ := exists_nat_gt (2 * (b + B))
  filter_upwards [eventually_ge_atTop k] with n hn
  have hkn : (k : ℝ) ≤ ((n + 1 : ℕ) : ℝ) := Nat.cast_le.mpr (by omega)
  linarith [hB (n + 1)]

theorem limit_move {x : ℕ → ℝ} (hx : x ∈ good) {p : Point} (hp : p ∈ smooth)
    (n : ℕ) (u : ℝ) (hy : move (n + 2) (n + 3) x u ∈ good) :
    limit (move (n + 2) (n + 3) x u) p =
      limit x p + loss ((gap x (n + 1) - p.1) / p.2) -
        loss ((gap x (n + 1) + u - p.1) / p.2) := by
  change 0 < p.2 at hp
  have h := gain_change (p.1 - loss (-p.1 / p.2)) (n + 1)
    (penalty_summable hx.1 hx.2.1 p.1 hp) (penalty_summable hy.1 hy.2.1 p.1 hp)
    (fun k hk ↦ by simp [gap_move, Ne.symm hk])
  simpa only [limit, ite_eq_left hp, criterion, gap_move x u n (n + 1), ↓reduceIte] using h

variable {V : (ℕ → ℝ) → ℝ}

/-- The one-edge EMG limit, with unit first-spacing scale and the hard
fit represented by zero. Every noninitial gap can be varied on an open
interval of an absolutely continuous spacing line. -/
noncomputable def experiment (hm : Measurable V)
    (hopt : ∀ x : ℕ → ℝ, (∀ j, 0 < x j) → (headTail x).1 ∈ goodTail →
      Upper x → IsLUB (limit x '' insert (0 : Point) smooth) (V x))
    (hu : ∀ᵐ x ∂stdExpSpace, Upper x) :
    Experiment stdExpSpace Unit (0 : Point) smooth limit V where
  line i := line hu i.2
  mark x _ n := gap x (n + 1)
  diverges := (good_ae hu).mono fun _ hx _ ↦ gap_diverges hx
  admissible := (good_ae hu).mono fun _ hx _ ↦ hx
  kernel _ := LeftEMGEdgeKernel.gaussian
  r _ := 1
  r_pos _ := one_pos
  d p _ := p.1
  t p := p.2
  t_pos _ hp := hp
  separate := lt_irrefl (0 : ℝ)
  injective _ _ _ _ hd ht := Prod.ext (congrFun hd ()) ht
  measurable := hm
  optimum _ x hx := hopt x hx.1 hx.2.1 hx.2.2
  hard _ _ _ := by simp [limit]
  change _ n x hx p hp u hy := by
    simp only [one_mul]
    exact limit_move hx hp n u hy

/-- All maximizers agree almost surely, including on the event that the
hard translated exponential fit wins. -/
theorem ae_unique (hm : Measurable V)
    (hopt : ∀ x : ℕ → ℝ, (∀ j, 0 < x j) → (headTail x).1 ∈ goodTail →
      Upper x → IsLUB (limit x '' insert (0 : Point) smooth) (V x))
    (hu : ∀ᵐ x ∂stdExpSpace, Upper x) :
    ∀ᵐ x ∂stdExpSpace, {p | p ∈ insert (0 : Point) smooth ∧
      IsMaxOn (limit x) (insert 0 smooth) p}.Subsingleton :=
  (experiment hm hopt hu).ae_smoothing_unique

end Asymptotics.LeftEMGEdgeUnique
