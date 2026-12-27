module

public import UnivariateML.Family.UrnCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Certificates for unknown urn populations

Two adjacent ratios identify the first maximizing population. Equality at
that point requires the next population too. For a free stopping count
compare the certified maxima of all its feasible slices.

## Deviations

These certificates cover finite maximizing sets and all-zero samples.
The negative law uses total draws as data and unmarked count as search
coordinate. Input decoding and resource limits are external.
-/

@[expose] public section
namespace UnivariateML.Urn.Check
open Set
variable {h : ℕ}

def winners (N : ℕ) (q : ℚ) := if q = 1 then [N, N+1] else [N]

private theorem mem_winners {N j : ℕ} {q : ℚ} :
    j ∈ winners N q ↔ j = N ∨ (j = N+1 ∧ (q : ℝ) = 1) := by
  have eq : (q : ℝ) = 1 ↔ q = 1 := by exact_mod_cast Iff.rfl
  by_cases e : q = 1 <;> simp [winners, eq, e]

def popQ (m k N : ℕ) (x : Fin h → ℕ) : ℚ :=
  ∏ i, ((N+1-m : ℕ) : ℚ) * ((N+1-k : ℕ) : ℚ) /
    (((N+1 : ℕ) : ℚ) * ((N+1+x i-m-k : ℕ) : ℚ))

def feasible (m k N : ℕ) (x : Fin h → ℕ) :=
  m ≤ N ∧ k ≤ N ∧ ∀ i, x i ≤ m ∧ x i ≤ k ∧ m+k ≤ N+x i

instance (m k N : ℕ) (x : Fin h → ℕ) : Decidable (feasible m k N x) := by
  unfold feasible
  infer_instance

def Hyper (m k : ℕ) (x : Fin h → ℕ) (N : ℕ) (ps : List ℕ) :=
  0 < h ∧ 0 < m ∧ 0 < k ∧ (∃ i, 0 < x i) ∧ feasible m k N x ∧ popQ m k N x ≤ 1 ∧
  (feasible m k (N-1) x → 1 < popQ m k (N-1) x) ∧ ps = winners N (popQ m k N x)

instance (m k : ℕ) (x : Fin h → ℕ) (N : ℕ) (ps : List ℕ) : Decidable (Hyper m k x N ps) := by
  unfold Hyper
  infer_instance

section
open Hypergeometric

private theorem pop_cast (m k N : ℕ) (x : Fin h → ℕ) :
    (popQ m k N x : ℝ) = populationRatio m N k x := by
  simp [popQ, populationRatio]

private theorem pos {m k N : ℕ} {x : Fin h → ℕ} (hc : feasible m k N x) :
    0 < Hypergeometric.likelihood m N k x := by
  apply Finset.prod_pos
  intro i _
  obtain ⟨a,b,c⟩ := hc
  obtain ⟨d,e,f⟩ := c i
  rw [mass_choose ⟨a,b,d,e,f⟩]
  exact div_pos (mul_pos (Nat.cast_pos.mpr (Nat.choose_pos d))
    (Nat.cast_pos.mpr (Nat.choose_pos (by omega)))) (Nat.cast_pos.mpr (Nat.choose_pos b))

theorem Hyper.correct {m k N : ℕ} {x : Fin h → ℕ} {ps : List ℕ}
    (ok : Hyper m k x N ps) (j : ℕ) :
    j ∈ ps ↔ j ∈ populationDomain m k x ∧
      IsMaxOn (fun n ↦ Hypergeometric.likelihood m n k x) (populationDomain m k x) j := by
  obtain ⟨hh,hm,hk,hx,hN,stop,prev,rfl⟩ := ok
  have up {i j : ℕ} (hi : feasible m k i x) (hij : i ≤ j) : feasible m k j x := by
    exact ⟨hi.1.trans hij,hi.2.1.trans hij,fun t ↦ by have := hi.2.2 t; omega⟩
  have before {i : ℕ} (hi : feasible m k i x) (lt : i < N) : 1 < populationRatio m i k x := by
    have hp := (Rat.cast_lt (K := ℝ)).mpr (prev (up hi (by omega)))
    rw [Rat.cast_one, pop_cast] at hp
    by_cases eq : i = N-1
    · rwa [eq]
    exact lt_of_not_ge fun bad ↦ (population_single_crossing hh hm hk hi
      (show i < N-1 by omega) bad).not_ge hp.le
  have hs := (Rat.cast_le (K := ℝ)).mpr stop
  rw [Rat.cast_one, pop_cast] at hs
  obtain ⟨b,hb,win⟩ := population_maximizers x hh hm hk
    (fun i ↦ ⟨(hN.2.2 i).1,(hN.2.2 i).2.1⟩) hx
  have best := ((win b).mpr (Or.inl rfl)).2
  have eq : b = N := by
    rcases lt_trichotomy b N with lt | eq | gt
    · have better := lt_mul_of_one_lt_right (pos hb) (before hb lt)
      rw [← population_adjacent hb] at better
      exact False.elim (better.not_ge (best (up hb (Nat.le_succ b))))
    · exact eq
    have hp := up hN (show N ≤ b-1 by omega)
    have le : populationRatio m (b-1) k x ≤ 1 := by
      rcases (show N ≤ b-1 by omega).eq_or_lt with e | e
      · rwa [← e]
      exact (population_single_crossing hh hm hk hN e hs).le
    have ge := mul_le_of_le_one_right (pos hp).le le
    rw [← population_adjacent hp, show b-1+1 = b by omega] at ge
    have bad := (win (b-1)).mp ⟨hp, fun _ ht ↦ (best ht).trans ge⟩
    omega
  subst b
  rw [mem_winners, pop_cast, win]

end

open NegHypergeometric Discrete4NHyper

def negQ (m r n : ℕ) (x : Fin h → ℕ) : ℚ :=
  let A := (m : ℚ)+n+1
  ∏ i, (A-m)*(A-(r+((x i-r : ℕ) : ℚ))) / (A*(A-m-(r+((x i-r : ℕ) : ℚ))+r))

private theorem neg_cast (m r n : ℕ) (x : Fin h → ℕ) :
    (negQ m r n x : ℝ) = whiteRatio r m (m+n+1) (fun i ↦ x i-r) := by
  simp [negQ,whiteRatio,whiteFactor]

def validStop (m r : ℕ) (x : Fin h → ℕ) := 0 < r ∧ r ≤ m ∧ ∀ i, r ≤ x i
instance (m r : ℕ) (x : Fin h → ℕ) : Decidable (validStop m r x) := by
  unfold validStop
  infer_instance

def First (m r n : ℕ) (x : Fin h → ℕ) :=
  (∀ i, x i-r ≤ n) ∧ negQ m r n x ≤ 1 ∧
  (0 < n → (∀ i, x i-r ≤ n-1) → 1 < negQ m r (n-1) x)
instance (m r n : ℕ) (x : Fin h → ℕ) : Decidable (First m r n x) := by
  unfold First
  infer_instance

def Negative (m r : ℕ) (x : Fin h → ℕ) (n : ℕ) (ps : List ℕ) :=
  0 < h ∧ validStop m r x ∧ First m r n x ∧ ps = winners (m+n) (negQ m r n x)
instance (m r : ℕ) (x : Fin h → ℕ) (n : ℕ) (ps : List ℕ) :
    Decidable (Negative m r x n ps) := by
  unfold Negative
  infer_instance

theorem Negative.correct {m r n : ℕ} {x : Fin h → ℕ} {ps : List ℕ}
    (ok : Negative m r x n ps) (j : ℕ) :
    m+j ∈ ps ↔ IsMaxOn (fun b ↦ totalLikelihood x (m+b) m r)
      (Ici (maxBlackDraws fun i ↦ x i-r)) j ∧ ∀ i, x i-r ≤ j := by
  obtain ⟨hh,⟨hr,hm,hx⟩,⟨hn,stop,prev⟩,rfl⟩ := ok
  let y := fun i ↦ x i-r
  obtain ⟨b,hb,hs,pre,win⟩ := held_mark_stop_positive hh x hr hm hx
  have hN := (white_feasible_iff y n).mpr hn
  have eq : b = n := by
    rcases lt_trichotomy b n with lt | e | gt
    · have hp : n-1 ∈ Ici (maxBlackDraws y) := le_trans hb (show b ≤ n-1 by omega)
      have hprev := (Rat.cast_lt (K := ℝ)).mpr (prev (by omega) ((white_feasible_iff y _).mp hp))
      rw [Rat.cast_one,neg_cast] at hprev
      rcases (show b ≤ n-1 by omega).eq_or_lt with e | e
      · rw [← e] at hprev
        exact False.elim (hprev.not_ge hs)
      have cross := white_single_crossing hh y (A := (m : ℝ)+b+1)
        (B := (m : ℝ)+((n-1 : ℕ) : ℝ)+1) (r := r) (m := m)
        (by exact_mod_cast hr) (by exact_mod_cast hm) (by linarith [Nat.cast_nonneg (α := ℝ) b])
        (by linarith [show (b : ℝ) < ((n-1 : ℕ) : ℝ) by exact_mod_cast e])
        (fun i ↦ by
          have hi : (y i : ℝ) ≤ b := by exact_mod_cast (white_feasible_iff y _).mp hb i
          linarith) hs
      exact False.elim (hprev.not_ge cross.le)
    · exact e
    have hc := (Rat.cast_le (K := ℝ)).mpr stop
    rw [Rat.cast_one, neg_cast] at hc
    exact False.elim ((pre n hN gt).not_ge hc)
  subst b
  rw [mem_winners, neg_cast, ← white_feasible_iff, win]
  simp only [Nat.add_assoc, Nat.add_left_cancel_iff]

/-- Points are (total population, stopping count). -/
def admissible (m : ℕ) (x : Fin h → ℕ) (p : Point) :=
  validStop m p.2 x ∧ m ≤ p.1 ∧ ∀ i, x i-p.2 ≤ p.1-m

instance (m : ℕ) (x : Fin h → ℕ) (p : Point) : Decidable (admissible m x p) := by
  unfold admissible
  infer_instance

def value (m : ℕ) (x : Fin h → ℕ) (p : Point) : ℚ := score true p.1 x (m,p.2)

noncomputable def objective (m : ℕ) (x : Fin h → ℕ) (p : Point) : ℝ :=
  totalLikelihood x p.1 m p.2

private theorem value_cast (m : ℕ) (x : Fin h → ℕ) (p : Point) :
    (value m x p : ℝ) = objective m x p := cast_score true p.1 x (m,p.2)

/-- One witness per feasible stopping count. The only candidates from
each slice are its first winner and possibly its immediate successor. -/
def Joint (m : ℕ) (x : Fin h → ℕ) (b : Fin (m + 1) → ℕ) (a : Point) (ps : List Point) :=
  0 < h ∧ admissible m x a ∧
  (∀ p ∈ ps, admissible m x p ∧ value m x p = value m x a) ∧
  ∀ r : Fin (m + 1), validStop m r.val x →
    First m r.val (b r) x ∧
    ∀ N ∈ winners (m+b r) (negQ m r.val (b r) x),
      value m x (N,r.val) ≤ value m x a ∧
      (value m x (N,r.val) = value m x a → (N,r.val) ∈ ps)

instance (m : ℕ) (x : Fin h → ℕ) (b : Fin (m + 1) → ℕ) (a : Point) (ps : List Point) :
    Decidable (Joint m x b a ps) := by
  unfold Joint
  infer_instance

theorem Joint.correct {m : ℕ} {x : Fin h → ℕ} {b : Fin (m + 1) → ℕ} {a : Point}
    {ps : List Point} (ok : Joint m x b a ps) :
    ∀ p, p ∈ ps ↔ admissible m x p ∧ IsMaxOn (objective m x) {q | admissible m x q} p := by
  obtain ⟨hh,ha,valid,test⟩ := ok
  have bound (p : Point) (hp : admissible m x p) :
      objective m x p ≤ objective m x a ∧ (objective m x p = objective m x a → p ∈ ps) := by
    obtain ⟨N,r⟩ := p
    change validStop m r x ∧ m ≤ N ∧ ∀ i, x i-r ≤ N-m at hp
    obtain ⟨hr,hN,hy⟩ := hp
    let t : Fin (m + 1) := ⟨r,Nat.lt_succ_of_le hr.2.1⟩
    obtain ⟨first,check⟩ := test t hr
    let W := winners (m+b t) (negQ m r (b t) x)
    have hc : Negative m r x (b t) W := ⟨hh,hr,first,rfl⟩
    have head : m+b t ∈ W := mem_winners.mpr (Or.inl rfl)
    have best := ((hc.correct (b t)).mp head).1
    have eq : m+(N-m) = N := by omega
    have le : objective m x (N,r) ≤ objective m x (m+b t,r) := by
      have v := best ((white_feasible_iff _ _).mpr hy)
      change totalLikelihood x (m+(N-m)) m r ≤ totalLikelihood x (m+b t) m r at v
      rw [eq] at v
      exact v
    have top : objective m x (m+b t,r) ≤ objective m x a := by
      rw [← value_cast, ← value_cast, Rat.cast_le]
      exact (check _ head).1
    refine ⟨le.trans top,fun equal ↦ ?_⟩
    have mem : N ∈ W := by
      rw [← eq, hc.correct]
      refine ⟨fun j hj ↦ ?_,hy⟩
      change totalLikelihood x (m+j) m r ≤ totalLikelihood x (m+(N-m)) m r
      rw [eq]
      exact (best hj).trans (top.trans equal.ge)
    rw [← value_cast, ← value_cast, Rat.cast_inj] at equal
    exact (check N mem).2 equal
  intro p
  constructor
  · intro hp
    obtain ⟨adm,e⟩ := valid p hp
    have eq : objective m x p = objective m x a := by rw [← value_cast, ← value_cast, e]
    exact ⟨adm,fun q hq ↦ (bound q hq).1.trans_eq eq.symm⟩
  · rintro ⟨adm,best⟩
    exact (bound p adm).2 (le_antisymm (bound p adm).1 (best ha))

section
open Hypergeometric

/-- A missing start denotes an unattained supremum. -/
def ZeroHyper (m k : ℕ) (x : Fin h → ℕ) (start : Option ℕ) :=
  0 < h ∧ (∀ i, x i = 0) ∧ start = if m = 0 ∨ k = 0 then some (max m k) else none

instance (m k : ℕ) (x : Fin h → ℕ) (start : Option ℕ) :
    Decidable (ZeroHyper m k x start) := by
  unfold ZeroHyper
  infer_instance

theorem ZeroHyper.correct {m k : ℕ} {x : Fin h → ℕ} {start : Option ℕ}
    (ok : ZeroHyper m k x start) (N : ℕ) :
    (∃ a, start = some a ∧ a ≤ N) ↔ N ∈ populationDomain m k x ∧
      IsMaxOn (fun n ↦ Hypergeometric.likelihood m n k x) (populationDomain m k x) N := by
  obtain ⟨hh,hz,rfl⟩ := ok
  split
  next flat =>
    constructor
    · rintro ⟨a,ha,le⟩
      have eq := Option.some.inj ha
      obtain ⟨hm,hk⟩ := max_le_iff.mp (eq.trans_le le)
      have hn : N ∈ populationDomain m k x := ⟨hm,hk,fun i ↦ by rw [hz i]; omega⟩
      exact ⟨hn,fun _ hj ↦
        le_of_eq ((population_flat hj flat).trans (population_flat hn flat).symm)⟩
    · exact fun hN ↦ ⟨_,rfl,max_le hN.1.1 hN.1.2.1⟩
  next pos =>
    have no := (population_zero_escape (K := m) (n := k) x hh (by omega) (by omega) hz).2.2.2
    exact iff_of_false (by simp) (fun hN ↦ no ⟨N,hN⟩)

end

/-- On zero data the stopping count must be zero even when freely fitted. -/
def ZeroNegative (m : ℕ) (x : Fin h → ℕ) (start : Point) :=
  0 < h ∧ (∀ i, x i = 0) ∧ start = (m,0)

instance (m : ℕ) (x : Fin h → ℕ) (start : Point) : Decidable (ZeroNegative m x start) := by
  unfold ZeroNegative
  infer_instance

theorem ZeroNegative.correct {m : ℕ} {x : Fin h → ℕ} {start : Point}
    (ok : ZeroNegative m x start) (p : Point) :
    start.1 ≤ p.1 ∧ p.2 = start.2 ↔ (∀ i, Compatible p.1 m p.2 (x i)) ∧
      IsMaxOn (objective m x) {q | ∀ i, Compatible q.1 m q.2 (x i)} p := by
  obtain ⟨hh,hz,rfl⟩ := ok
  have forced (q : Point) (hq : ∀ i, Compatible q.1 m q.2 (x i)) :
      m ≤ q.1 ∧ q.2 = 0 := by
    obtain ⟨hm,_,hr⟩ := hq ⟨0,hh⟩
    rw [hz] at hr
    exact ⟨hm,by split at hr <;> omega⟩
  constructor
  · rintro ⟨hm,hr⟩
    change p.2 = 0 at hr
    refine ⟨fun i ↦ by simp [Compatible,hr,hz i,hm], fun q hq ↦ ?_⟩
    obtain ⟨hn,he⟩ := forced q hq
    change objective m x q ≤ objective m x p
    simp only [objective,hr,he,held_zero_stop_flat x hn hz,held_zero_stop_flat x hm hz,le_refl]
  · exact fun hp ↦ forced p hp.1

end UnivariateML.Urn.Check
