module

public import UnivariateML.Family.Misc

import Mathlib.Tactic.ByContra
import Mathlib.Tactic.NormNum

set_option linter.style.header false

@[expose] public section

open Set Filter
open scoped Topology

namespace UnivariateML.Gompertz

variable {n : ℕ}

private theorem j5_zero_of_sum_nonpos {x : Fin n → ℝ} (hx : ∀ i, 0 ≤ x i)
    (h : sampleSum x ≤ 0) : ∀ i, x i = 0 := by
  intro i
  by_contra hi
  exact h.not_gt (Finset.sum_pos' (fun j _ ↦ hx j)
    ⟨i, Finset.mem_univ _, lt_of_le_of_ne (hx i) (Ne.symm hi)⟩)

/-- Atlas Gompertz, a, criterion, failure and uniqueness. Zero data give an
entire ray. With positive sum there is a unique fit above the score
threshold and an unattained exponential limit otherwise. -/
theorem j5_heldHazard_classification (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i)
    {a : ℝ} (ha : 0 < a) :
    ((∃ b ∈ Ioi (0 : ℝ), IsMaxOn (logLik x a) (Ioi 0) b) ↔
      (∀ i, x i = 0) ∨ a * squareSum x / 2 < sampleSum x) ∧
    ((∀ i, x i = 0) → ∀ b ∈ Ioi (0 : ℝ), IsMaxOn (logLik x a) (Ioi 0) b) ∧
    (0 < sampleSum x → a * squareSum x / 2 < sampleSum x →
      ∃! b, b ∈ Ioi (0 : ℝ) ∧ IsMaxOn (logLik x a) (Ioi 0) b) ∧
    (0 < sampleSum x → sampleSum x ≤ a * squareSum x / 2 →
      Tendsto (logLik x a) (𝓝[>] 0) (𝓝 (logLik x a 0)) ∧
      (∀ b > 0, logLik x a b < logLik x a 0) ∧
      sSup (logLik x a '' Ioi 0) = logLik x a 0) := by
  have hface := fun hs ↦ heldHazard_face x hx hs ha
  have huniq := fun hs ↦ (heldHazard_iff x hx hs ha).mpr
  refine ⟨⟨?_, ?_⟩, fun hz b _ ↦ heldHazard_zero x hz a b, huniq, hface⟩
  · rintro ⟨b, hb, hm⟩
    by_cases hs : 0 < sampleSum x
    · right
      by_contra! he
      obtain ⟨ht, hlt, _⟩ := hface hs he
      apply (hlt b hb).not_ge
      apply le_of_tendsto ht
      filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with t ht
      exact hm ht
    · exact .inl (j5_zero_of_sum_nonpos hx (le_of_not_gt hs))
  · rintro (hz | ht)
    · exact ⟨1, zero_lt_one, heldHazard_zero x hz a 1⟩
    · have hs : 0 < sampleSum x :=
        (div_nonneg (mul_nonneg ha.le (Finset.sum_nonneg fun i _ ↦ sq_nonneg (x i)))
          (by norm_num)).trans_lt ht
      exact (huniq hs ht).exists

/-- Atlas Gompertz, b, criterion. A positive sample sum gives a finite
hazard fit. All-zero data diverge as hazard grows. -/
theorem j5_heldRate_exists_iff (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i)
    {b : ℝ} (_hb : 0 < b) :
    (∃ a ∈ Ioi (0 : ℝ), IsMaxOn (fun u ↦ logLik x u b) (Ioi 0) a) ↔
      0 < sampleSum x := by
  constructor
  · rintro ⟨a, _, hm⟩
    by_contra! hs
    obtain ⟨u, hu, hlt⟩ := ((eventually_gt_atTop (0 : ℝ)).and
      ((heldRate_zero hn x (j5_zero_of_sum_nonpos hx hs) b).eventually
        (eventually_gt_atTop (logLik x a b)))).exists
    exact hlt.not_ge (hm hu)
  · intro hs
    exact ((heldRate_iff hn x hx b).mpr hs).exists

/-- Atlas Gompertz, all free, criterion, failure and uniqueness.
Nonconstant data below the moment threshold have one maximizer.
Other nonconstant data have the unattained exponential supremum, and
constant data give unbounded likelihood. -/
theorem j5_joint_classification (hn : 0 < n) (x : Fin n → ℝ) (hx : ∀ i, 0 ≤ x i) :
    let vary := ∃ i j, x i ≠ x j
    let wins := (n : ℝ) * squareSum x < 2 * sampleSum x ^ 2
    ((∃ p ∈ domain, IsMaxOn (joint x) domain p) ↔ vary ∧ wins) ∧
    (vary ∧ wins → ∃! p, p ∈ domain ∧ IsMaxOn (joint x) domain p) ∧
    (¬ vary → ¬ BddAbove (joint x '' domain)) ∧
    (vary → ¬ wins →
      Tendsto (fun b ↦ joint x (b, hazard x b)) (𝓝[>] 0)
        (𝓝 (logLik x (n / sampleSum x) 0)) ∧
      (∀ p ∈ domain, joint x p < logLik x (n / sampleSum x) 0) ∧
      sSup (joint x '' domain) = logLik x (n / sampleSum x) 0) := by
  intro vary wins
  have hs (hv : vary) : 0 < sampleSum x := by
    by_contra! hs'
    obtain ⟨i, j, hij⟩ := hv
    have hz := j5_zero_of_sum_nonpos hx hs'
    exact hij ((hz i).trans (hz j).symm)
  have hf (hv : vary) (hw : ¬ wins) := exponential_face hn x hx (hs hv) (le_of_not_gt hw)
  have hc (hv : ¬ vary) : ¬ BddAbove (joint x '' domain) := by
    let i : Fin n := ⟨0, hn⟩
    apply constant_unbounded hn x (c := x i)
    intro j
    by_contra he
    exact hv ⟨j, i, he⟩
  have hu (h : vary ∧ wins) := (joint_iff hn x hx h.1).mpr h.2
  refine ⟨⟨?_, fun h ↦ (hu h).exists⟩, hu, hc, hf⟩
  rintro ⟨p, hp, hm⟩
  have hB : joint x p ∈ upperBounds (joint x '' domain) := by
    rintro _ ⟨q, hq, rfl⟩
    exact hm hq
  have hv : vary := by
    by_contra he
    exact hc he ⟨_, hB⟩
  refine ⟨hv, ?_⟩
  by_contra hw
  obtain ⟨_, hlt, heq⟩ := hf hv hw
  apply (hlt p hp).not_ge
  rw [← heq]
  exact csSup_le ⟨_, mem_image_of_mem _ hp⟩ hB

end UnivariateML.Gompertz

end
