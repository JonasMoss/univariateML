module

public import Asymptotics.Families.EdgeBox
public import Asymptotics.Families.EdgeWinner

set_option linter.style.header false

/-! # Reading the infinite criterion from a compact trial window

If the first arrival is inside the window, the hard branch reports that
arrival. Each soft branch retains exactly the infinite crossing cost.
The regular coordinate contributes a separate quadratic in both cases.

## Deviations

This is a deterministic comparison for divergent ordered paths. The
window must cover the winner for the maximizing reports to agree.
Uniqueness concerns reports only, since trial indices can be aliased.
-/

@[expose] public section

open Filter Set RealInnerProductSpace
namespace Asymptotics.ThinEdge
open HalfPoissonFiniteLaw

noncomputable def edgeJoin (Y : ℕ → ℝ) (i : Option (ℝ × ℝ)) :=
  i.elim (Y 0) Prod.fst

noncomputable def edgeWidth (i : Option (ℝ × ℝ)) := i.elim 0 Prod.snd

namespace Trials

local notation "U" => unitInterval
local notation "E" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (n := Fin 1) (𝕜 := ℝ)

variable {T : Type*} [MetricSpace T] {L : ℝ → ℝ → ℝ} {c v I : ℝ}
  (q : Trials T c) (h : Family L c v) {Y : ℕ → ℝ}

noncomputable def branch : T ⊕ U → Option (ℝ × ℝ) :=
  Sum.elim (fun t ↦ some (q.D t, q.A t)) (fun _ ↦ none)

noncomputable def regular : T ⊕ U → ℝ :=
  Sum.elim (fun t ↦ q.η t 0) (fun t ↦ q.κ t 0)

theorem branch_feasible (t : T ⊕ U) : q.branch t ∈ feasible := by
  cases t with
  | inl t => simp [branch, feasible, q.widths t]
  | inr t => simp [branch, feasible]

theorem report_branch (Y : ℕ → ℝ) (t : T ⊕ U) :
    q.report (Y 0, t) = (edgeJoin Y (q.branch t), edgeWidth (q.branch t), q.regular t,
      if edgeWidth (q.branch t) = 0 then 1 else 0) := by
  cases t with
  | inl t => simp [branch, regular, edgeWidth, edgeJoin, (q.widths t).ne']
  | inr t => simp [branch, regular, edgeWidth, edgeJoin]

private theorem covers_branch {i : Option (ℝ × ℝ)} (hi : i ∈ feasible) {r : ℝ}
    (hc : q.Covers (edgeJoin Y i) (edgeWidth i) r) :
    ∃ t, q.branch t = i ∧ q.regular t = r := by
  rcases hc with ⟨t, hD, hA, hr⟩ | ⟨_, hA, t, hr⟩
  · cases i with
    | none => exact ((q.widths t).ne' hA).elim
    | some x => exact ⟨.inl t, congrArg some (Prod.ext hD hA), hr⟩
  · cases i with
    | none => exact ⟨.inr t, rfl, hr⟩
    | some x => exact ((hi x rfl).ne' hA).elim

noncomputable def arrivalPath (Y : ℕ → ℝ) (I : ℝ) (z : E) :=
  q.limit I (∑' j, augment c q.R (q.mark h) (Y j / c), z)

include h in
private theorem truncation (ht : Tendsto Y atTop atTop) :
    ∃ n : ℕ, 0 < n ∧ ∀ j ≥ n, q.R < Y j / c := by
  obtain ⟨k, hk⟩ := eventually_atTop.1 (ht.eventually (eventually_gt_atTop (q.R * c)))
  exact ⟨k + 1, Nat.succ_pos _, fun j hj ↦
    (lt_div_iff₀ h.peak).mpr (hk j ((Nat.le_succ k).trans hj))⟩

theorem arrival_depth (hm : Monotone Y) (ht : Tendsto Y atTop atTop)
    (hp : 0 < Y 0) (hcap : Y 0 ≤ c * q.R) (I : ℝ) (z : E) :
    (q.arrivalPath h Y I z).1 = Y 0 := by
  obtain ⟨n, hn, hn'⟩ := q.truncation h ht
  let x : Fin n → ℝ := fun j ↦ Y j / c
  have hx (j : Fin n) : 0 ≤ x j := div_nonneg (hp.le.trans (hm (Nat.zero_le _))) h.peak.le
  have he : (∑' j, augment c q.R (q.mark h) (Y j / c)) =
      sumMarks (augment c q.R (q.mark h)) x := by
    rw [tsum_eq_sum (s := Finset.range n), sumMarks, Fin.sum_univ_eq_sum_range
      (fun j ↦ augment c q.R (q.mark h) (Y j / c))]
    intro j hj
    exact augment_zero h.peak q.pos (q.mark_zero h) _
      (hn' j (not_lt.mp (mt Finset.mem_range.mpr hj)))
  unfold arrivalPath
  rw [he]
  apply (windowField_least h.peak q.pos (q.mark h) x hx I q.η q.κ
    q.D.continuous q.A.continuous z).unique
  have hcx (j : Fin n) : c * x j = Y j := mul_div_cancel₀ _ h.peak.ne'
  refine ⟨mem_insert_of_mem _ ⟨⟨0, hn⟩, hcx _⟩, ?_⟩
  rintro y (rfl | ⟨j, rfl⟩)
  · exact hcap
  · exact (hm (Nat.zero_le j.val)).trans_eq (hcx j).symm

private theorem arrival_cost (ht : Tendsto Y atTop atTop) (t : T) :
    markPart (∑' j, augment c q.R (q.mark h) (Y j / c)) t =
      ∑' j, L v (max ((q.D t - Y j) / q.A t) 0) := by
  obtain ⟨n, _, hn⟩ := q.truncation h ht
  have he (j : ℕ) : q.mark h (Y j / c) t = L v (max ((q.D t - Y j) / q.A t) 0) := by
    simp only [mark, crossingMark, ContinuousMap.coe_mk, mul_div_cancel₀ _ h.peak.ne']
  simp_rw [← he]
  change (∑' j, augment c q.R (q.mark h) (Y j / c)) (.inl t) = _
  rw [tsum_eq_sum (s := Finset.range n), tsum_eq_sum (s := Finset.range n)]
  · simp [ContinuousMap.sum_apply]
  · intro j hj
    rw [q.mark_zero h _ (hn j (not_lt.mp (mt Finset.mem_range.mpr hj)))]
    rfl
  · intro j hj
    exact augment_zero h.peak q.pos (q.mark_zero h) _
      (hn j (not_lt.mp (mt Finset.mem_range.mpr hj)))

theorem arrival_value (hm : Monotone Y) (ht : Tendsto Y atTop atTop)
    (hp : 0 < Y 0) (hcap : Y 0 ≤ c * q.R) (I : ℝ) (z : E) (t : T ⊕ U) :
    (q.arrivalPath h Y I z).2 t =
      criterion (L v) Y (q.branch t) + z 0 * q.regular t - I * (q.regular t) ^ 2 / 2 := by
  have hz (x : E) : ⟪z, x⟫ = z 0 * x 0 := by
    simp [PiLp.inner_apply, mul_comm]
  cases t with
  | inl t =>
    change q.D t - q.A t - markPart (∑' j, augment c q.R (q.mark h) (Y j / c)) t +
      ⟪z, q.η t⟫ - ⟪op (scalarInfo I) (q.η t), q.η t⟫ / 2 = _
    rw [q.arrival_cost h ht, hz, scalar_quadratic]
    rfl
  | inr t =>
    change (q.arrivalPath h Y I z).1 - 0 - 0 + ⟪z, q.κ t⟫ -
      ⟪op (scalarInfo I) (q.κ t), q.κ t⟫ / 2 = _
    rw [q.arrival_depth h hm ht hp hcap, sub_zero, sub_zero, hz, scalar_quadratic]
    rfl

private theorem optimal_components {a b r s z I : ℝ} (hI : 0 < I) (hs : I * s = z)
    (hab : a ≤ b) (hrev : b + z * s - I * s ^ 2 / 2 ≤ a + z * r - I * r ^ 2 / 2) :
    b ≤ a ∧ r = s := by
  subst z
  have hr : r = s := by
    by_contra he
    nlinarith only [hab, hrev, mul_pos hI (sq_pos_of_ne_zero (sub_ne_zero.mpr he))]
  subst r
  exact ⟨by linarith only [hrev], rfl⟩

/-- A covered winner determines every maximizing report, including the branch
indicator, even when the trials have several indices for the same report. -/
theorem arrival_report (hm : Monotone Y) (ht : Tendsto Y atTop atTop)
    (hp : 0 < Y 0) (hcap : Y 0 ≤ c * q.R) (hI : 0 < I) (z : E)
    {i : Option (ℝ × ℝ)} (hi : i ∈ winners (L v) Y)
    (hu : ∀ j ∈ winners (L v) Y, j = i)
    (hc : q.Covers (edgeJoin Y i) (edgeWidth i) (z 0 / I)) :
    let p := q.arrivalPath h Y I z
    ∀ t, IsMaxOn p.2 univ t →
      q.report (p.1, t) =
        (edgeJoin Y i, edgeWidth i, z 0 / I, if edgeWidth i = 0 then 1 else 0) := by
  intro p t htmax
  obtain ⟨u, hu', hz⟩ := q.covers_branch hi.1 hc
  have hrev : (q.arrivalPath h Y I z).2 u ≤ (q.arrivalPath h Y I z).2 t :=
    htmax (mem_univ _)
  rw [q.arrival_value h hm ht hp hcap, q.arrival_value h hm ht hp hcap, hu', hz] at hrev
  obtain ⟨he, hr⟩ := optimal_components hI (mul_div_cancel₀ (z 0) hI.ne')
    (hi.2 (q.branch_feasible t)) hrev
  have hb := hu (q.branch t) ⟨q.branch_feasible t, fun _ hj ↦ (hi.2 hj).trans he⟩
  unfold p
  rw [q.arrival_depth h hm ht hp hcap, q.report_branch, hb, hr]

end Trials
end Asymptotics.ThinEdge
