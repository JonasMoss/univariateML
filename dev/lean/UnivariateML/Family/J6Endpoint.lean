module

public import UnivariateML.Family.Endpoint
public import Mathlib.Analysis.SpecialFunctions.Exp

import Mathlib.Tactic

set_option linter.style.header false

/-!
## Deviations

For uniform with one endpoint held, a fit means a positive-likelihood
maximizer. Incompatibility gives zero likelihood throughout the parameter
domain, and the statements include that branch explicitly.
-/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.Endpoint

variable {n : ℕ}

private theorem minFacts (hn : 0 < n) (x : Fin n → ℝ) :
    (∀ i, sampleMin hn x ≤ x i) ∧ ∃ i, x i = sampleMin hn x := by
  exact ⟨fun i ↦ Finset.min'_le _ _ (Finset.mem_image.mpr ⟨i, Finset.mem_univ _, rfl⟩),
    (Finset.mem_image.mp (Finset.min'_mem _ _)).imp fun _ h ↦ h.2⟩

private theorem maxFacts (hn : 0 < n) (x : Fin n → ℝ) :
    (∀ i, x i ≤ sampleMax hn x) ∧ ∃ i, x i = sampleMax hn x := by
  exact ⟨fun i ↦ Finset.le_max' _ _ (Finset.mem_image.mpr ⟨i, Finset.mem_univ _, rfl⟩),
    (Finset.mem_image.mp (Finset.max'_mem _ _)).imp fun _ h ↦ h.2⟩

private theorem maximum_bounded {α : Type*} {f : α → ℝ} {D : Set α} {p : α}
    (h : IsMaxOn f D p) : BddAbove (f '' D) :=
  ⟨f p, by rintro _ ⟨q, hq, rfl⟩; exact h hq⟩

namespace Uniform

/-- Atlas unif / all free / criterion and uniqueness. Positive range gives
exactly the extreme-endpoint fit. Zero range gives an unbounded likelihood. -/
theorem j6_joint (hn : 0 < n) (x : Fin n → ℝ) :
    ∀ p : ℝ × ℝ, (p ∈ domain none none ∧ IsMaxOn (likelihood x) (domain none none) p) ↔
      sampleMin hn x < sampleMax hn x ∧ p = (sampleMin hn x, sampleMax hn x) := by
  have hs : fit hn x none none ∈ support x :=
    fun i ↦ ⟨(minFacts hn x).1 i, (maxFacts hn x).1 i⟩
  by_cases h : sampleMin hn x < sampleMax hn x
  · obtain ⟨hm, p, _, hu⟩ := mle hn (x := x) (lower := none) (upper := none) h hs
    intro q
    refine ⟨fun hq ↦ ⟨h, (hu q hq).trans (hu _ hm).symm⟩, ?_⟩
    rintro ⟨_, rfl⟩
    exact hm
  · have he : (fit hn x none none).1 = (fit hn x none none).2 := by
      have hmin := (minFacts hn x).1 ⟨0, hn⟩
      have hmax := (maxFacts hn x).1 ⟨0, hn⟩
      exact le_antisymm (hmin.trans hmax) (le_of_not_gt h)
    intro p
    exact iff_of_false (fun hp ↦ collapse_unbounded hn (Or.inl rfl) he hs
      (maximum_bounded hp.2)) (fun hp ↦ h hp.1)

/-- Atlas unif / all free / failure. At zero range the likelihood of the
interval from the common value to that value plus width diverges. -/
theorem j6_constant_collapse (hn : 0 < n) {x : Fin n → ℝ} {c : ℝ}
    (hx : ∀ i, x i = c) :
    Tendsto (fun w ↦ likelihood x (c, c + w)) (𝓝[>] 0) atTop := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have h := tendsto_log_nhdsGT_zero.const_mul_atBot_of_neg (neg_lt_zero.mpr hn')
  apply (tendsto_exp_atTop.comp h).congr'
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with w hw
  have hs : (c, c + w) ∈ support x := by
    intro i
    simp [hx, le_of_lt (show 0 < w from hw)]
  rw [likelihood, likelihoodOn, ite_eq_left hs, logLik]
  simp only [Function.comp_apply, add_sub_cancel_left, neg_mul]

/-- Atlas unif / min / criterion. A positive-likelihood maximum exists
exactly at compatibility and positive fitted width. Incompatibility
leaves zero likelihood at every mathematical candidate. -/
theorem j6_heldLower (hn : 0 < n) (x : Fin n → ℝ) (a : ℝ) :
    ((∃ p ∈ domain (some a) none,
      IsMaxOn (likelihood x) (domain (some a) none) p ∧ 0 < likelihood x p) ↔
      a ≤ sampleMin hn x ∧ a < sampleMax hn x) ∧
    (sampleMin hn x < a → ∀ p ∈ domain (some a) none, likelihood x p = 0) := by
  have hz (h : sampleMin hn x < a) (p) (hp : p ∈ domain (some a) none) :
      likelihood x p = 0 := by
    obtain ⟨i, hi⟩ := (minFacts hn x).2
    exact incompatible_zero (Or.inl ⟨a, i, rfl, by simpa only [hi] using h⟩) hp
  refine ⟨?_, hz⟩
  constructor
  · rintro ⟨p, hp, hm, hpos⟩
    have hc : a ≤ sampleMin hn x := le_of_not_gt fun h ↦ hpos.ne' (hz h p hp)
    refine ⟨hc, lt_of_not_ge fun h ↦ ?_⟩
    have hw : a = sampleMax hn x :=
      le_antisymm (hc.trans (((minFacts hn x).1 ⟨0, hn⟩).trans
        ((maxFacts hn x).1 ⟨0, hn⟩))) h
    have hs : fit hn x (some a) none ∈ support x :=
      fun i ↦ ⟨hc.trans ((minFacts hn x).1 i), (maxFacts hn x).1 i⟩
    exact collapse_unbounded hn (x := x) (lower := (some a)) (upper := none)
      (Or.inr rfl) hw hs (maximum_bounded hm)
  · rintro ⟨hc, hw⟩
    have hs : fit hn x (some a) none ∈ support x :=
      fun i ↦ ⟨hc.trans ((minFacts hn x).1 i), (maxFacts hn x).1 i⟩
    have hm := (mle hn (x := x) (lower := (some a)) (upper := none) hw hs).1
    exact ⟨_, hm.1, hm.2, by rw [likelihood, likelihoodOn, ite_eq_left hs]; exact exp_pos _⟩

/-- Atlas unif / max / criterion. A positive-likelihood maximum exists
exactly at compatibility and positive fitted width. Incompatibility
leaves zero likelihood at every mathematical candidate. -/
theorem j6_heldUpper (hn : 0 < n) (x : Fin n → ℝ) (b : ℝ) :
    ((∃ p ∈ domain none (some b),
      IsMaxOn (likelihood x) (domain none (some b)) p ∧ 0 < likelihood x p) ↔
      sampleMax hn x ≤ b ∧ sampleMin hn x < b) ∧
    (b < sampleMax hn x → ∀ p ∈ domain none (some b), likelihood x p = 0) := by
  have hz (h : b < sampleMax hn x) (p) (hp : p ∈ domain none (some b)) :
      likelihood x p = 0 := by
    obtain ⟨i, hi⟩ := (maxFacts hn x).2
    exact incompatible_zero (Or.inr ⟨b, i, rfl, by simpa only [hi] using h⟩) hp
  refine ⟨?_, hz⟩
  constructor
  · rintro ⟨p, hp, hm, hpos⟩
    have hc : sampleMax hn x ≤ b := le_of_not_gt fun h ↦ hpos.ne' (hz h p hp)
    refine ⟨hc, lt_of_not_ge fun h ↦ ?_⟩
    have hw : sampleMin hn x = b :=
      le_antisymm (((minFacts hn x).1 ⟨0, hn⟩).trans
        (((maxFacts hn x).1 ⟨0, hn⟩).trans hc)) h
    have hs : fit hn x none (some b) ∈ support x :=
      fun i ↦ ⟨(minFacts hn x).1 i, ((maxFacts hn x).1 i).trans hc⟩
    exact collapse_unbounded hn (x := x) (lower := none) (upper := (some b))
      (Or.inl rfl) hw hs (maximum_bounded hm)
  · rintro ⟨hc, hw⟩
    have hs : fit hn x none (some b) ∈ support x :=
      fun i ↦ ⟨(minFacts hn x).1 i, ((maxFacts hn x).1 i).trans hc⟩
    have hm := (mle hn (x := x) (lower := none) (upper := (some b)) hw hs).1
    exact ⟨_, hm.1, hm.2, by rw [likelihood, likelihoodOn, ite_eq_left hs]; exact exp_pos _⟩

end Uniform

namespace ParetoPower

/-- Atlas pareto and power / all free / criterion. Positive samples attain
exactly when they are nonconstant, in either endpoint orientation. -/
theorem j6_joint_criterion (family : Family) (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) :
    (∃ p ∈ domain none none, IsMaxOn (likelihood family x) (domain none none) p) ↔
      ∃ i j, x i ≠ x j := by
  refine ⟨?_, fun h ↦ (jointMLE family hn hx h).exists⟩
  rintro ⟨p, _, hp⟩
  by_contra h
  let j : Fin n := ⟨0, hn⟩
  exact constant_unbounded family hn (endpoint := none) (hx j) rfl
    (fun i ↦ not_ne_iff.mp fun hij ↦ h ⟨i, j, hij⟩) (maximum_bounded hp)

/-- Atlas pareto / b / criterion and power / alpha / criterion. With a
compatible endpoint, some observation is strictly away from it exactly
when the likelihood has a finite maximum. -/
theorem j6_heldEndpoint_criterion (family : Family) (hn : 0 < n) {x : Fin n → ℝ}
    {e : ℝ} (he : 0 < e) (hs : (e, 0) ∈ support family x) :
    (∃ p ∈ domain (some e) none, IsMaxOn (likelihood family x) (domain (some e) none) p) ↔
      ∃ i, family.orient e < family.orient (x i) := by
  have hneq : (∃ i, x i ≠ e) ↔ ∃ i, family.orient e < family.orient (x i) := by
    constructor
    · rintro ⟨i, hi⟩
      refine ⟨i, lt_of_le_of_ne (hs i).2 ?_⟩
      intro h
      cases family <;> simp [Family.orient] at h <;> exact hi h.symm
    · rintro ⟨i, hi⟩
      exact ⟨i, fun h ↦ hi.ne (congrArg family.orient h.symm)⟩
  rw [← hneq]
  refine ⟨?_, fun h ↦ (heldEndpoint family hn he hs h).exists⟩
  rintro ⟨p, _, hp⟩
  by_contra h
  exact constant_unbounded family hn (endpoint := some e) he rfl
    (by simpa using h) (maximum_bounded hp)

/-- Atlas pareto / a / uniqueness. The unique endpoint at fixed positive
shape is the sample minimum, including for a constant positive sample. -/
theorem j6_pareto_heldShape (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) {a : ℝ} (ha : 0 < a) (q : ℝ × ℝ) :
    (q ∈ domain none (some a) ∧ IsMaxOn (likelihood .pareto x) (domain none (some a)) q) ↔
      q = (sampleMin hn x, a) := by
  obtain ⟨i, hi⟩ := (minFacts hn x).2
  have he : 0 < (fit .pareto hn x none (some a)).1 := (hx i).trans_eq hi
  have hs : fit .pareto hn x none (some a) ∈ support .pareto x :=
    fun j ↦ ⟨hx j, (minFacts hn x).1 j⟩
  obtain ⟨hm, p, _, hu⟩ := mle .pareto hn he hs ha
  exact ⟨fun h ↦ (hu q h).trans (hu _ hm).symm, by rintro rfl; exact hm⟩

/-- Atlas pareto / b / failure. At the common endpoint the likelihood
diverges along positive shape tending to infinity. -/
theorem j6_pareto_heldEndpoint_collapse (hn : 0 < n) {x : Fin n → ℝ} {b : ℝ}
    (hb : 0 < b) (hx : ∀ i, x i = b) :
    Tendsto (fun a ↦ likelihood .pareto x (b, a)) atTop atTop := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hs (a : ℝ) : (b, a) ∈ support .pareto x :=
    fun i ↦ ⟨by rw [hx i]; exact hb, by rw [hx i]⟩
  apply (tendsto_exp_atTop.comp
    (tendsto_atTop_add_const_right atTop (-(∑ i, log (x i)))
      (tendsto_log_atTop.const_mul_atTop hn'))).congr
  intro a
  rw [likelihood, likelihoodOn, ite_eq_left (hs a)]
  simp [Function.comp_apply, logLik, gap, hx, sub_eq_add_neg]

end ParetoPower

end UnivariateML.Endpoint

end
