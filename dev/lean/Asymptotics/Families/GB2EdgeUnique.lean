module

public import Asymptotics.Families.GB2EdgeSupports
public import Asymptotics.Families.GB2EdgeTouch
public import Asymptotics.Families.GB2EdgeKink

set_option linter.style.header false

/-! # Almost sure uniqueness in the two-width GB2 experiment

Translate the contact together with a spacing. Only the preceding costs
change, so differences between consecutive spacing slopes recover one
mark slope. For a kink winner even the first spacing suffices, since its
slope identifies the width and the optimal value recovers the contact.

## Deviations

This concerns the limiting experiment. The iid estimator result retains
the coupling and comparison hypotheses of GB2EdgeLaw.
-/

@[expose] public section
open Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

variable {x : Path} {p q : Trial} {j : ℕ}

private theorem move_support (h : Arrival (marks x)) (hj : 0 < j)
    (hp : Wins (limit (marks x)) (some p)) {s : ℝ}
    (hs : HasDerivAt (movedValue x p j) s (x j)) : Supports x j s := by
  refine ⟨_,hs,?_,.of_forall fun t ↦ ⟨some (p.move (t - x j)), (move_score h p hj t).symm⟩⟩
  simpa [movedValue] using (show ∀ r, limit (marks x) r ≤ limit (marks x) (some p) from hp)

private theorem fixed_support {r : Option Trial} (hr : Wins (limit (marks x)) r)
    (he : ∀ᶠ t in 𝓝 (x j), limit (marks (Function.update x j t)) r = limit (marks x) r) :
    Supports x j 0 :=
  ⟨_,hasDerivAt_const (x j) (limit (marks x) r),hr,he.mono fun _ ht ↦ ⟨r,ht.symm⟩⟩

private theorem kink_support (h : Arrival (marks x)) (hu : p.u = 0)
    (hp : Wins (limit (marks x)) (some p)) : Supports x 1 (1 - 1 / p.w) :=
  move_support h one_pos hp (kink_deriv hu (kink_bounds h hu hp).1 x)

private def slope (x : Path) (p : Trial) (j : ℕ) :=
  1 - ∑ i ∈ Finset.range j, markSlope p (marks x i - marks x 0)

private theorem slope_step (x : Path) (p : Trial) (j : ℕ) :
    slope x p j - slope x p (j+1) = markSlope p (marks x j - marks x 0) := by
  rw [slope,slope,Finset.sum_range_succ]
  ring

private theorem smooth_support (h : Arrival (marks x)) (hu : 0 < p.u)
    (hp : Wins (limit (marks x)) (some p)) (hj : 0 < j) : Supports x j (slope x p j) :=
  move_support h hj hp (smooth_deriv hu x j)

private theorem no_flat_tail (h : Arrival (marks x)) (ha : Agrees x)
    (hu : 0 < p.u) (hp : Wins (limit (marks x)) (some p))
    (hf : ∀ᶠ j in atTop, Supports x j 0) : False := by
  obtain ⟨N,hN⟩ := eventually_atTop.1 (hf.and (eventually_gt_atTop 0))
  have he (j : ℕ) (hj : N ≤ j) : slope x p j = 0 :=
    ha j (hN j hj).2 (smooth_support h hu hp (hN j hj).2) (hN j hj).1
  have hs := slope_step x p N
  rw [he N le_rfl,he (N+1) (Nat.le_succ _),sub_zero] at hs
  exact (markSlope_pos hu _).ne hs

private theorem smooth_unique (h : Arrival (marks x)) (ha : Agrees x)
    (hu : 0 < p.u) (hv : 0 < q.u) (hp : Wins (limit (marks x)) (some p))
    (hq : Wins (limit (marks x)) (some q)) : p = q := by
  have he (j : ℕ) (hj : 0 < j) : slope x p j = slope x q j :=
    ha j hj (smooth_support h hu hp hj) (smooth_support h hv hq hj)
  have hm (j : ℕ) (hj : 0 < j) :
      markSlope p (marks x j - marks x 0) = markSlope q (marks x j - marks x 0) := by
    rw [← slope_step,← slope_step,he j hj, he (j+1) (Nat.succ_pos j)]
  exact markSlope_identify hu hv (sub_lt_sub_right (h.strict (by decide : 1 < 2)) _)
    (sub_lt_sub_right (h.strict (by decide : 2 < 3)) _)
    (hm 1 one_pos) (hm 2 (by decide)) (hm 3 (by decide))

private theorem hard_alone (h : Arrival (marks x)) (ha : Agrees x)
    (h0 : Wins (limit (marks x)) none) (hp : Wins (limit (marks x)) (some p)) : False := by
  have hf (i : ℕ) : Supports x i 0 := fixed_support h0 (.of_forall fun _ ↦ rfl)
  rcases p.left.eq_or_lt with hu|hu
  · have he := ha 1 one_pos (kink_support h hu.symm hp) (hf 1)
    exact (sub_pos.mpr ((div_lt_one p.pos).mpr (kink_bounds h hu.symm hp).2)).ne he.symm
  exact no_flat_tail h ha hu hp (.of_forall hf)

private theorem soft_unique (h : Arrival (marks x)) (ha : Agrees x)
    (hp : Wins (limit (marks x)) (some p)) (hq : Wins (limit (marks x)) (some q)) : p = q := by
  rcases p.left.eq_or_lt with hu|hu <;> rcases q.left.eq_or_lt with hv|hv
  · have he := ha 1 one_pos (kink_support h hu.symm hp) (kink_support h hv.symm hq)
    apply kink_eq_of_width h hu.symm hv.symm hp hq
    have ht : 1 / p.w = 1 / q.w := sub_right_injective he
    exact inv_injective (by simpa only [one_div] using ht)
  · exact (no_flat_tail h ha hv hq ((far_kink h hu.symm).mono fun _ hh ↦ fixed_support hp hh)).elim
  · exact (no_flat_tail h ha hu hp ((far_kink h hv.symm).mono fun _ hh ↦ fixed_support hq hh)).elim
  exact smooth_unique h ha hu hv hp hq

theorem unique_of_agrees (h : Arrival (marks x)) (ha : Agrees x) : Unique x := by
  obtain ⟨q,hq⟩ := attained h
  refine ⟨q,hq,?_⟩
  intro p hp
  match p,q with
  | none,none => rfl
  | none,some _ => exact (hard_alone h ha hp hq).elim
  | some _,none => exact (hard_alone h ha hq hp).elim
  | some _,some _ => exact congrArg some (soft_unique h ha hp hq)

/-- The joint competition of the hard trial, both axes and the smooth
interior has a unique maximizer almost surely. -/
theorem ae_unique : ∀ᵐ x ∂stdExpSpace, Unique x :=
  (arrival_ae.and ae_agrees).mono fun _ h ↦ unique_of_agrees h.1 h.2

/-- Joint iid law under coupled consistency and comparison alone. -/
theorem iid_law_of_fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (expMeasure 1)) (f : ∀ n : ℕ, (Fin n → ℝ) → Statistic)
    (hm : ∀ n, Measurable (f n)) (hc : ∀ᵐ x ∂stdExpSpace, CoupledFit (fun n ↦ f n ∘ row n) x) :
    ∃ W : Path → Report, Measurable W ∧
      (∀ᵐ x ∂stdExpSpace, ∀ q, Wins (limit (marks x)) q → W x = report 1 (limit (marks x)) q) ∧
      TendstoInDistribution (fun n ω ↦ standardize n (f n (OrderedArrivals.ordered s n ω))) atTop
        (fun z : Path × ℝ ↦ (z.1 0, W z.1, z.2))
        (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) :=
  iid_law s f hm hc ae_unique

end
end Asymptotics.GB2Edge
end
