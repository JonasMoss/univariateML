module

public import UnivariateML.Family.Base7bTriangular

import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp

set_option linter.style.header false

/-!
# Triangular knot comparisons

At a held endpoint the maximizing set is on the positive-likelihood
domain. The two-level comparisons include both directions. The
null-set claim for three or more levels is `MC2Triangular.ae_no_knot_ties`.
-/

@[expose] public section

open Set UnivariateML.LocScaleTriangular UnivariateML.Triangular

namespace UnivariateML.D6Triangular

private theorem lower_widths {n : ℕ} {x : Fin n → ℝ} {a c : ℝ}
    {p : ℝ × ℝ} (hp : p ∈ heldLowerModeDomain x a c) :
    (a, c + p.2, c) ∈ heldLowerDomain x a ∧
      jointLikelihood x (a, c + p.2, c) = widthLikelihood x c p := by
  have h : p.1 = c-a := hp.2
  have e : c - p.1 = a := by linarith
  refine ⟨⟨⟨by linarith [hp.1.2.2.1, h], ?_, ?_⟩, rfl⟩, ?_⟩
  · exact ⟨by linarith [hp.1.1, h], by linarith [hp.1.2.1]⟩
  · intro i
    simpa only [e, mem_Icc] using hp.1.2.2.2 i
  · unfold jointLikelihood widthLikelihood
    rw [e]

private theorem upper_widths {n : ℕ} {x : Fin n → ℝ} {b c : ℝ}
    {p : ℝ × ℝ} (hp : p ∈ heldUpperModeDomain x b c) :
    (c - p.1, b, c) ∈ heldUpperDomain x b ∧
      jointLikelihood x (c - p.1, b, c) = widthLikelihood x c p := by
  have h : p.2 = b-c := hp.2
  have e : c + p.2 = b := by linarith
  refine ⟨⟨⟨by linarith [hp.1.2.2.1, h], ?_, ?_⟩, rfl⟩, ?_⟩
  · exact ⟨by linarith [hp.1.1], by linarith [hp.1.2.1, h]⟩
  · intro i
    simpa only [e, mem_Icc] using hp.1.2.2.2 i
  · unfold jointLikelihood widthLikelihood
    rw [e]

private theorem widths_from_joint {n : ℕ} {x : Fin n → ℝ} {a b c : ℝ}
    (hp : (a, b, c) ∈ jointDomain x) :
    (c-a,b-c) ∈ widthDomain x c ∧
      widthLikelihood x c (c-a,b-c) = jointLikelihood x (a,b,c) := by
  change a < b ∧ (a ≤ c ∧ c ≤ b) ∧ (∀ i, a ≤ x i ∧ x i ≤ b) at hp
  refine ⟨⟨sub_nonneg.mpr hp.2.1.1, sub_nonneg.mpr hp.2.1.2, by linarith [hp.1], ?_⟩, ?_⟩
  · intro i
    simpa only [show c - (c-a) = a by ring, show c + (b-c) = b by ring] using hp.2.2 i
  · unfold widthLikelihood jointLikelihood
    rw [show c - (c-a) = a by ring, show c + (b-c) = b by ring]

/-- All positive winners at a held lower endpoint, with unique widths at each candidate knot. -/
theorem held_lower {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (a : ℝ) :
    let D := heldLowerDomain x a
    let L := jointLikelihood x
    let W := {p ∈ D | 0 < L p ∧ IsMaxOn L D p}
    let S := {p ∈ D | (∃ i, x i = p.2.2) ∧ 0 < L p ∧
      IsMaxOn L {q ∈ D | q.2.2 = p.2.2} p}
    (W.Nonempty ↔ (∀ j, a ≤ x j) ∧ ∃ j, x j ≠ a) ∧
    (∀ p ∈ S, ∀ q ∈ S, p.2.2 = q.2.2 → p = q) ∧
    W = {p ∈ S | IsMaxOn L S p} := by
  intro D L W S
  refine ⟨held_lower_criterion hn x a, ?_, ?_⟩
  · rintro ⟨ap,bp,cp⟩ hp ⟨aq,bq,cq⟩ hq (he : cp = cq)
    subst cq
    have ea : ap = a := hp.1.2
    have eb : aq = a := hq.1.2
    subst ap
    subst aq
    obtain ⟨hdp, hep⟩ := widths_from_joint hp.1.1
    obtain ⟨hdq, heq⟩ := widths_from_joint hq.1.1
    have h (b : ℝ) (hb : (a,b,cp) ∈ S) :
        IsMaxOn (widthLikelihood x cp) (heldLowerModeDomain x a cp) (cp-a,b-cp) := by
      intro v hv
      obtain ⟨hd, he⟩ := lower_widths hv
      change widthLikelihood x cp v ≤ _
      rw [(widths_from_joint hb.1.1).2, ← he]
      exact hb.2.2.2 (show (a,cp+v.2,cp) ∈ {q ∈ D | q.2.2 = cp} from ⟨hd,rfl⟩)
    have eq := held_lower_mode_unique hn x ⟨hdp, rfl⟩ ⟨hdq, rfl⟩
      (hep.symm ▸ hp.2.2.1) (heq.symm ▸ hq.2.2.1) (h bp hp) (h bq hq)
    have hbp : bp = bq := by have e := congrArg Prod.snd eq; dsimp at e; linarith
    rw [hbp]
  · ext p
    change (p ∈ D ∧ 0 < L p ∧ IsMaxOn L D p) ↔ p ∈ S ∧ IsMaxOn L S p
    constructor
    · rintro ⟨hp,hpos,hm⟩
      exact ⟨⟨hp, held_lower_winner_is_knot hn x hp hpos hm, hpos, fun _ hq ↦ hm hq.1⟩,
        fun _ hq ↦ hm hq.1⟩
    · rintro ⟨hp,hm⟩
      have hcompat : (∀ j, a ≤ x j) ∧ ∃ j, x j ≠ a := by
        have ea : p.1 = a := hp.1.2
        refine ⟨fun j ↦ ea ▸ (hp.1.1.2.2 j).1, ?_⟩
        by_contra! h
        obtain ⟨i,hi⟩ := hp.2.1
        have ec : p.2.2 = a := hi.symm.trans (h i)
        have hx : x = fun _ ↦ a := funext h
        obtain ⟨ap,bp,cp⟩ := p
        change ap = a at ea
        change cp = a at ec
        subst ap
        subst cp
        have hs : ¬ BddAbove (widthLikelihood x a '' heldLowerModeDomain x a a) := by
          rw [hx]
          exact held_lower_mode_collapse hn a
        apply hs
        refine ⟨L (a,bp,a), ?_⟩
        rintro z ⟨v,hv,rfl⟩
        obtain ⟨hd,he⟩ := lower_widths hv
        rw [← he]
        exact hp.2.2.2 (show (a,a+v.2,a) ∈ {q ∈ D | q.2.2 = a} from ⟨hd,rfl⟩)
      obtain ⟨q,hq,hpos,hmax⟩ := (held_lower_criterion hn x a).mpr hcompat
      have hqs : q ∈ S := ⟨hq, held_lower_winner_is_knot hn x hq hpos hmax,
        hpos, fun _ hr ↦ hmax hr.1⟩
      exact ⟨hp.1, hp.2.2.1, fun _ hr ↦ (hmax hr).trans (hm hqs)⟩

/-- All positive winners at a held upper endpoint, with unique widths at each candidate knot. -/
theorem held_upper {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (b : ℝ) :
    let D := heldUpperDomain x b
    let L := jointLikelihood x
    let W := {p ∈ D | 0 < L p ∧ IsMaxOn L D p}
    let S := {p ∈ D | (∃ i, x i = p.2.2) ∧ 0 < L p ∧
      IsMaxOn L {q ∈ D | q.2.2 = p.2.2} p}
    (W.Nonempty ↔ (∀ j, x j ≤ b) ∧ ∃ j, x j ≠ b) ∧
    (∀ p ∈ S, ∀ q ∈ S, p.2.2 = q.2.2 → p = q) ∧
    W = {p ∈ S | IsMaxOn L S p} := by
  intro D L W S
  refine ⟨held_upper_criterion hn x b, ?_, ?_⟩
  · rintro ⟨ap,bp,cp⟩ hp ⟨aq,bq,cq⟩ hq (he : cp = cq)
    subst cq
    have ea : bp = b := hp.1.2
    have eb : bq = b := hq.1.2
    subst bp
    subst bq
    obtain ⟨hdp, hep⟩ := widths_from_joint hp.1.1
    obtain ⟨hdq, heq⟩ := widths_from_joint hq.1.1
    have h (a : ℝ) (hb : (a,b,cp) ∈ S) :
        IsMaxOn (widthLikelihood x cp) (heldUpperModeDomain x b cp) (cp-a,b-cp) := by
      intro v hv
      obtain ⟨hd, he⟩ := upper_widths hv
      change widthLikelihood x cp v ≤ _
      rw [(widths_from_joint hb.1.1).2, ← he]
      exact hb.2.2.2 (show (cp-v.1,b,cp) ∈ {q ∈ D | q.2.2 = cp} from ⟨hd,rfl⟩)
    have eq := held_upper_mode_unique hn x ⟨hdp, rfl⟩ ⟨hdq, rfl⟩
      (hep.symm ▸ hp.2.2.1) (heq.symm ▸ hq.2.2.1) (h ap hp) (h aq hq)
    have hap : ap = aq := by have e := congrArg Prod.fst eq; dsimp at e; linarith
    rw [hap]
  · ext p
    change (p ∈ D ∧ 0 < L p ∧ IsMaxOn L D p) ↔ p ∈ S ∧ IsMaxOn L S p
    constructor
    · rintro ⟨hp,hpos,hm⟩
      exact ⟨⟨hp, held_upper_winner_is_knot hn x hp hpos hm, hpos, fun _ hq ↦ hm hq.1⟩,
        fun _ hq ↦ hm hq.1⟩
    · rintro ⟨hp,hm⟩
      have hcompat : (∀ j, x j ≤ b) ∧ ∃ j, x j ≠ b := by
        have ea : p.2.1 = b := hp.1.2
        refine ⟨fun j ↦ ea ▸ (hp.1.1.2.2 j).2, ?_⟩
        by_contra! h
        obtain ⟨i,hi⟩ := hp.2.1
        have ec : p.2.2 = b := hi.symm.trans (h i)
        have hx : x = fun _ ↦ b := funext h
        obtain ⟨ap,bp,cp⟩ := p
        change bp = b at ea
        change cp = b at ec
        subst bp
        subst cp
        have hs : ¬ BddAbove (widthLikelihood x b '' heldUpperModeDomain x b b) := by
          rw [hx]
          exact held_upper_mode_collapse hn b
        apply hs
        refine ⟨L (ap,b,b), ?_⟩
        rintro z ⟨v,hv,rfl⟩
        obtain ⟨hd,he⟩ := upper_widths hv
        rw [← he]
        exact hp.2.2.2 (show (b-v.1,b,b) ∈ {q ∈ D | q.2.2 = b} from ⟨hd,rfl⟩)
      obtain ⟨q,hq,hpos,hmax⟩ := (held_upper_criterion hn x b).mpr hcompat
      have hqs : q ∈ S := ⟨hq, held_upper_winner_is_knot hn x hq hpos hmax,
        hpos, fun _ hr ↦ hmax hr.1⟩
      exact ⟨hp.1, hp.2.2.1, fun _ hr ↦ (hmax hr).trans (hm hqs)⟩

private theorem widthFormula (x : Fin n → ℝ) (c : ℝ) (p : ℝ × ℝ) :
    widthLikelihood x c p = (2/(p.1+p.2))^n * ∏ j,
      (if x j < c then (x j-c+p.1)/p.1 else if c < x j then (c+p.2-x j)/p.2 else 1) := by
  unfold widthLikelihood likelihood factor
  simp only [show c+p.2-(c-p.1) = p.1+p.2 by ring,
    show c-(c-p.1) = p.1 by ring, show c+p.2-c = p.2 by ring,
    show ∀ j, x j-(c-p.1) = x j-c+p.1 by intro j; ring]

private theorem reflect_width_domain (x : Fin n → ℝ) (c : ℝ) (p : ℝ × ℝ) :
    p.swap ∈ widthDomain (fun j ↦ -x j) (-c) ↔ p ∈ widthDomain x c := by
  simp only [widthDomain, mem_ofPred_eq, Prod.fst_swap, Prod.snd_swap]
  constructor <;> rintro ⟨h₁,h₂,h₃,h⟩
  · exact ⟨h₂,h₁,by linarith,fun j ↦ by obtain ⟨hl,hu⟩ := h j; exact ⟨by linarith,by linarith⟩⟩
  · exact ⟨h₂,h₁,by linarith,fun j ↦ by obtain ⟨hl,hu⟩ := h j; exact ⟨by linarith,by linarith⟩⟩

private theorem reflect_width_value (x : Fin n → ℝ) (c : ℝ) (p : ℝ × ℝ) :
    widthLikelihood (fun j ↦ -x j) (-c) p.swap = widthLikelihood x c p := by
  rw [widthFormula,widthFormula]
  simp only [Prod.fst_swap,Prod.snd_swap,add_comm p.2 p.1]
  congr 1
  apply Finset.prod_congr rfl
  intro j _
  rcases lt_trichotomy (x j) c with h | h | h
  · rw [ite_eq_left h,ite_eq_right (not_lt_of_ge (neg_le_neg h.le)),
      ite_eq_left (neg_lt_neg h)]
    congr 1
    ring
  · rw [h]
    simp
  · rw [ite_eq_right (not_lt_of_ge h.le),ite_eq_left h,ite_eq_left (neg_lt_neg h)]
    congr 1
    ring

/-- Exact knot comparisons and the two-level count rule. The nullity of
ties in three or more levels is `MC2Triangular.ae_no_knot_ties`. -/
theorem all_free_knots {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    let D := jointDomain x
    let L := jointLikelihood x
    let W := {p ∈ D | IsMaxOn L D p}
    ((∀ i j, x i = x j) → W = ∅) ∧
    ((∃ i j, x i ≠ x j) →
      ∃ w : Fin n → ℝ × ℝ,
        (∀ i, w i ∈ widthDomain x (x i) ∧
          IsMaxOn (widthLikelihood x (x i)) (widthDomain x (x i)) (w i) ∧
          ∀ v ∈ widthDomain x (x i),
            IsMaxOn (widthLikelihood x (x i)) (widthDomain x (x i)) v → v = w i) ∧
        W = {p | ∃ i, p = (x i - (w i).1, x i + (w i).2, x i) ∧
          ∀ j, widthLikelihood x (x j) (w j) ≤ widthLikelihood x (x i) (w i)} ∧
        ∀ a b : ℝ, a < b → (∀ i, x i = a ∨ x i = b) →
          (∃ i, x i = a) → (∃ i, x i = b) →
          ∀ i j, x i = a → x j = b →
            let A := (Finset.univ.filter fun k ↦ x k = a).card
            let B := (Finset.univ.filter fun k ↦ x k = b).card
            let U := widthLikelihood x (x i) (w i)
            let V := widthLikelihood x (x j) (w j)
            (U ≤ V ↔ A ≤ B) ∧ (V ≤ U ↔ B ≤ A)) ∧
    (let p : ℝ × (ℝ × ℝ) := (0,3/2,0)
     let q : ℝ × (ℝ × ℝ) := (-1/2,1,1)
     p ≠ q ∧ p ∈ jointDomain twoObservations ∧ q ∈ jointDomain twoObservations ∧
       jointLikelihood twoObservations p = 16/27 ∧ jointLikelihood twoObservations q = 16/27 ∧
       IsMaxOn (jointLikelihood twoObservations) (jointDomain twoObservations) p ∧
       IsMaxOn (jointLikelihood twoObservations) (jointDomain twoObservations) q) := by
  classical
  intro D L W
  obtain ⟨hc, hn'⟩ := Base7Triangular.all_free_knot_maximizers hn x
  refine ⟨hc, fun hnc ↦ ?_, two_observation_reflected_tie⟩
  obtain ⟨w, hw, he⟩ := hn' hnc
  refine ⟨w, hw, he, ?_⟩
  intro a b hab hx ha hb i j hi hj A B U V
  dsimp [U, V]
  have hi_mem := (hw i).1
  have hj_mem := (hw j).1
  have hi_max := (hw i).2.1
  have hj_max := (hw j).2.1
  rw [hi] at hi_mem hi_max ⊢
  rw [hj] at hj_mem hj_max ⊢
  refine ⟨Base7bTriangular.two_level_knot_comparison x hab hx ha hb
    hi_mem hj_mem hi_max hj_max, ?_⟩
  let y := fun k ↦ -x k
  have hy (k : Fin n) : y k = -b ∨ y k = -a := by
    rcases hx k with e | e
    · exact Or.inr (congrArg Neg.neg e)
    · exact Or.inl (congrArg Neg.neg e)
  have refl {c : ℝ} {p : ℝ × ℝ} (hm : IsMaxOn (widthLikelihood x c) (widthDomain x c) p) :
      IsMaxOn (widthLikelihood y (-c)) (widthDomain y (-c)) p.swap := by
    intro q hq
    have hqd : q.swap ∈ widthDomain x c :=
      (reflect_width_domain x c q.swap).mp (by simpa using hq)
    have hv := hm hqd
    change widthLikelihood x c q.swap ≤ widthLikelihood x c p at hv
    rw [← reflect_width_value x c p, ← reflect_width_value x c q.swap] at hv
    simpa [y] using hv
  have H := Base7bTriangular.two_level_knot_comparison y (neg_lt_neg hab) hy
    (let ⟨k, hk⟩ := hb; ⟨k, congrArg Neg.neg hk⟩)
    (let ⟨k, hk⟩ := ha; ⟨k, congrArg Neg.neg hk⟩)
    ((reflect_width_domain x b _).mpr hj_mem) ((reflect_width_domain x a _).mpr hi_mem)
    (refl hj_max) (refl hi_max)
  simpa [y, A, B, reflect_width_value] using H

end UnivariateML.D6Triangular

end
