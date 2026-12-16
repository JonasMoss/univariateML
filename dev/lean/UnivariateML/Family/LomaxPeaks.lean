module

public import UnivariateML.Family.LomaxTwoPoint
import UnivariateML.Family.LomaxPolynomial
import UnivariateML.Generic.RolleCount
import UnivariateML.Generic.PoleRoots
import Mathlib.Algebra.Polynomial.Roots
import Mathlib.Data.Set.Card
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Number of global Lomax fits

We count distinct roots, without a simplicity assumption. The score derivative
has a rational expression whose numerator alternates sign at the negative
poles. Those roots and the root at zero leave at most twice the number of
levels minus two positive roots. Rolle's theorem transfers this bound to the
score itself, then separates any two global maximizers.

## Deviations

This file proves the upper bound for ordinary nonempty positive samples,
allowing repetitions. Attainability for general level counts is separate.
-/

@[expose] public section

namespace UnivariateML.LomaxPeaks

open Set Topology Lomax LomaxTwoPoint LomaxPolynomial

noncomputable section

variable {n : ℕ}

private def poles (x : Fin n → ℝ) (i : Fin n) : ℝ := -(x i)⁻¹

private theorem poles_card (x : Fin n → ℝ) :
    (Finset.univ.image (poles x)).card = (Finset.univ.image x).card := by
  have hi : Function.Injective (fun t : ℝ ↦ -t⁻¹) := fun _ _ h ↦ inv_injective (neg_injective h)
  rw [← Finset.card_image_of_injective (Finset.univ.image x) hi, Finset.image_image]
  rfl

private theorem deriv_zero_at_zero (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    deriv (H x) 0 = 0 := by
  rw [(h_deriv hn hx le_rfl).deriv]
  have hn' : (n : ℝ) ≠ 0 := by positivity
  simp [U, avg, hn', Finset.sum_neg_distrib, neg_div]

private theorem eval_erase {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    {r : ℝ} (hr : 0 ≤ r) (s : Finset ℝ) (hs : s = Finset.univ.image (poles x)) (i : Fin n) :
    (denom (s.erase (poles x i))).eval r = (denom s).eval r * (x i / (1 + r * x i)) := by
  have hi : poles x i ∈ s := hs.symm ▸ Finset.mem_image_of_mem _ (Finset.mem_univ i)
  have he : (denom s).eval r = (r - poles x i) * (denom (s.erase (poles x i))).eval r := by
    unfold denom
    rw [← Finset.mul_prod_erase s _ hi, Polynomial.eval_mul, Polynomial.eval_sub,
      Polynomial.eval_X, Polynomial.eval_C]
  rw [he, poles]
  have hp := hx i
  have hb : 0 < 1 + r * x i := by positivity
  field_simp
  ring

private theorem deriv_root (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (s : Finset ℝ) (hs : s = Finset.univ.image (poles x)) {r : ℝ} (hr : 0 ≤ r)
    (hz : deriv (H x) r = 0) : (num s (poles x)).eval r = 0 := by
  let D := (denom s).eval r
  let S (i : Fin n) := x i / (1 + r * x i)
  let V (i : Fin n) := -x i / (1 + r * x i) ^ 2
  let W (i : Fin n) := (1 + r * x i)⁻¹
  have hd (i : Fin n) : (denom (s.erase (poles x i))).eval r = D * S i :=
    eval_erase hx hr s hs i
  have h₁ (i : Fin n) : -poles x i * (D * S i) = D * W i := by
    have hi := hx i
    simp only [poles, neg_neg, S, W]
    field_simp
  have h₂ (i : Fin n) : -poles x i * (D * S i) ^ 2 = -(D ^ 2) * V i := by
    have hi := hx i
    simp only [poles, neg_neg, S, V]
    field_simp
  rw [(h_deriv hn hx hr).deriv] at hz
  change avg S + avg V / avg W ^ 2 = 0 at hz
  have hw : 0 < avg W := by
    refine div_pos (Finset.sum_pos (fun i _ ↦ ?_) ⟨⟨0, hn⟩, Finset.mem_univ _⟩) (by positivity)
    dsimp [W]
    have := hx i
    positivity
  have he : avg S * avg W ^ 2 + avg V = 0 := by
    field_simp at hz
    simpa using hz
  simp only [num, Polynomial.eval_sub, Polynomial.eval_mul, Polynomial.eval_pow,
    Polynomial.eval_finsetSum, Polynomial.eval_C, hd, h₁, h₂, ← Finset.mul_sum]
  unfold avg at he
  have hn' : (0 : ℝ) < n := by positivity
  field_simp at he
  change D * _ * (D * _) ^ 2 - (n : ℝ) ^ 2 * D * (-(D ^ 2) * _) = 0
  linear_combination D ^ 3 * he

/-- The transformed score has at most `2k - 2` distinct positive roots on
a sample with `k` occupied levels. -/
theorem score_bound (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (u : Finset ℝ) (hu : ∀ r ∈ u, 0 < r ∧ H x r = 0) :
    u.card + 2 ≤ 2 * (Finset.univ.image x).card := by
  let s := Finset.univ.image (poles x)
  have ha (i : Fin n) : poles x i < 0 := neg_neg_of_pos (inv_pos.mpr (hx i))
  have hs : s.Nonempty := ⟨_, Finset.mem_image_of_mem _ (Finset.mem_univ ⟨0, hn⟩)⟩
  have hneg (z : ℝ) (hz : z ∈ s) : z < 0 := by
    obtain ⟨i, _, rfl⟩ := Finset.mem_image.mp hz
    exact ha i
  obtain ⟨hp, t, htc, ht⟩ := PoleRoots.negative_roots s hs hneg (num s (poles x))
    (pole_sign _ s rfl ha)
  have hz (r : ℝ) (hr : r ∈ insert 0 u) : 0 ≤ r ∧ H x r = 0 := by
    rcases Finset.mem_insert.mp hr with rfl | h
    · exact ⟨le_rfl, score_zero_at_zero hn x⟩
    exact ⟨(hu r h).1.le, (hu r h).2⟩
  obtain ⟨v, hvc, _, hv⟩ := RolleCount.between (insert 0 u) (H x)
    (fun a ha _ _ _ _ hr ↦ (h_deriv hn hx ((hz a ha).1.trans hr.1)).continuousAt.continuousWithinAt)
    (fun a ha b hb ↦ (hz a ha).2.trans (hz b hb).2.symm)
  rw [Finset.card_insert_of_notMem (fun h ↦ (hu 0 h).1.false)] at hvc
  have hvp (r : ℝ) (hr : r ∈ v) : 0 < r := by
    obtain ⟨a, ha, har⟩ := (hv r hr).1
    exact (hz a ha).1.trans_lt har
  have hsub : (insert 0 (t ∪ v)).val ⊆ (num s (poles x)).roots := by
    intro r hr
    apply (Polynomial.mem_roots hp).mpr
    change r ∈ insert 0 (t ∪ v) at hr
    rcases Finset.mem_insert.mp hr with rfl | h
    · exact deriv_root hn hx s rfl le_rfl (deriv_zero_at_zero hn hx)
    rcases Finset.mem_union.mp h with h | h
    · exact (ht r h).2
    exact deriv_root hn hx s rfl (hvp r h).le (hv r h).2
  have hc := Polynomial.card_le_degree_of_subset_roots hsub
  have hdis : Disjoint t v := Finset.disjoint_left.mpr fun r h h' ↦
    (ht r h).1.not_ge (hvp r h').le
  have h0 : (0 : ℝ) ∉ t ∪ v := fun h ↦ (Finset.mem_union.mp h).elim
    (fun h' ↦ (ht 0 h').1.false) (fun h' ↦ (hvp 0 h').false)
  rw [Finset.card_insert_of_notMem h0, Finset.card_union_of_disjoint hdis] at hc
  have hd := degree_bound (poles x) s rfl hn
  have he : s.card = (Finset.univ.image x).card := poles_card x
  omega

/-- A finite collection of global maximizing rates has fewer elements
than the number of distinct observations. -/
theorem profile_bound (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (s : Finset ℝ) (hs : ∀ r ∈ s, 0 < r ∧ IsMaxOn (F x) (Ioi 0) r) :
    s.card < (Finset.univ.image x).card := by
  obtain ⟨t, htc, hd, ht⟩ := RolleCount.between s (F x)
    (fun a ha _ _ _ _ hr ↦
      (f_deriv hn hx ((hs a ha).1.trans_le hr.1)).continuousAt.continuousWithinAt)
    (fun a ha b hb ↦ le_antisymm ((hs b hb).2 (hs a ha).1) ((hs a ha).2 (hs b hb).1))
  have h := score_bound hn hx (s ∪ t) (by
    intro r hr
    rcases Finset.mem_union.mp hr with h | h
    · obtain ⟨hp, hm⟩ := hs r h
      exact ⟨hp, stationary_score hn hx hp (hm.isLocalMax (Ioi_mem_nhds hp)).deriv_eq_zero⟩
    obtain ⟨⟨a, ha, har⟩, hz⟩ := ht r h
    have hp := (hs a ha).1.trans har
    exact ⟨hp, stationary_score hn hx hp hz⟩)
  rw [Finset.card_union_of_disjoint hd] at h
  omega

/-- The set of all finite global maximizers, in shape-rate coordinates. -/
def winners (x : Fin n → ℝ) : Set (ℝ × ℝ) :=
  {p | p ∈ domain ∧ IsMaxOn (fun q : ℝ × ℝ ↦ logLik x q.1 q.2) domain p}

private theorem finite_collection (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (s : Finset (ℝ × ℝ)) (hs : ↑s ⊆ winners x) :
    s.card < (Finset.univ.image x).card := by
  have hp (p : ℝ × ℝ) (h : p ∈ s) := joint_to_profile hn hx (hs h).1 (hs h).2
  have hi : InjOn Prod.snd (↑s : Set (ℝ × ℝ)) := by
    intro p h q h' he
    exact Prod.ext ((hp p h).1.trans ((congrArg (shape x) he).trans (hp q h').1.symm)) he
  rw [← Finset.card_image_iff.mpr hi]
  apply profile_bound hn hx
  intro r hr
  obtain ⟨p, h, rfl⟩ := Finset.mem_image.mp hr
  exact ⟨(hs h).1.2, (hp p h).2⟩

/-- For a nonempty positive sample with `k` distinct values, there are at most
`k - 1` different global Lomax MLEs. The exponential limit is excluded. -/
theorem global_bound (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    (winners x).Finite ∧ (winners x).ncard < (Finset.univ.image x).card := by
  have hf : (winners x).Finite := by
    by_contra hi
    obtain ⟨s, hs, hcard⟩ := Set.Infinite.exists_subset_card_eq hi (Finset.univ.image x).card
    exact (finite_collection hn hx s hs).ne hcard
  refine ⟨hf, ?_⟩
  have h := finite_collection hn hx hf.toFinset (by simp)
  rwa [← Set.ncard_coe_finset, Set.Finite.coe_toFinset] at h

end

end UnivariateML.LomaxPeaks
