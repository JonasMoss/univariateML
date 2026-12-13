module

public import UnivariateML.Family.AlgebraicBBinomHeights
public import UnivariateML.Family.TranscendenceNegBinomial
public import UnivariateML.Family.D8BBinomAlpha
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-!
# Strict attainment comparisons for unrestricted beta-binomial size

With an observed count strictly between zero and another observation, at
or above equidispersion a finite maximizer must strictly beat the active
growing-size face. The converse follows from the existing escape analysis.
The argument compares the optimized height at each feasible size, including
when the fixed-size supremum is attained at several points.

## Deviations

At equidispersion the comparison is unconditional. Above equidispersion
the negative-binomial height theorem uses real Schanuel explicitly.
These are existence criteria. They provide no effective tail cutoff in
the absence of a strict witness.
-/

@[expose] public section

open Set Real
namespace UnivariateML.AlgebraicBBinomHeights
open BetaBinomial

/-- A finite-size supremum cannot equal the optimized negative-binomial
height above equidispersion. -/
theorem held_size_ne_nb (hSC : RealSchanuel) {m n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ m) (hp : ∃ i, 0 < x i) (hv : mean x < variance x) :
    sSup ((fun q : ℝ × ℝ ↦ logLik m x q.1 q.2) '' domain) ≠
    sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain) := by
  intro he
  have ha := held_size_height_isAlgebraic hn x hx
  dsimp only at ha
  rw [he] at ha
  exact NegBinomial.transcendental_exp_sSup hSC hn hp hv ha

private theorem strict_criterion {n M : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M)
    (hv : mean x ≤ variance x) {B : ℝ}
    (hb : sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain) = B)
    (hne : ∀ m : ℕ, (∀ i, x i ≤ m) →
      sSup ((fun p : ℝ × ℝ ↦ logLik m x p.1 p.2) '' domain) ≠ B) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    (∃ q ∈ D, IsMaxOn L D q) ↔ ∃ q ∈ D, B < L q := by
  intro D L
  have hw := (D8BBinomAlpha.active_face_attainment hn x hM hi hv).1
  rw [hb] at hw
  constructor
  · rintro ⟨q,hq,hmax⟩
    obtain ⟨w,hw',hle⟩ := hw.mp ⟨q,hq,hmax⟩
    refine ⟨q,hq,lt_of_le_of_ne (hle.trans (hmax hw')) ?_⟩
    intro he
    have hg : IsGreatest ((fun p : ℝ × ℝ ↦ logLik q.1 x p.1 p.2) '' domain) (L q) :=
      ⟨⟨q.2,hq.2,rfl⟩, by
        rintro _ ⟨p,hp,rfl⟩
        exact hmax (a := (q.1,p)) ⟨hq.1,hp⟩⟩
    exact hne q.1 hq.1 (hg.csSup_eq.trans he.symm)
  · rintro ⟨q,hq,he⟩
    exact hw.mpr ⟨q,hq,he.le⟩

/-- At equidispersion, some finite fit must strictly beat the fitted Poisson. -/
theorem equidispersed_iff {n M : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M)
    (hv : mean x = variance x) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    (∃ q ∈ D, IsMaxOn L D q) ↔ ∃ q ∈ D, BinomialSize.poissonLogLik x < L q := by
  obtain ⟨i,hpos,_⟩ := id hi
  have hp : ∃ j, 0 < x j := ⟨i,hpos⟩
  have ht := hpos.trans_le (Finset.single_le_sum (f := x) (fun _ _ ↦ Nat.zero_le _)
    (Finset.mem_univ i))
  refine strict_criterion hn x hM hi hv.le ?_
    (fun _ hx ↦ held_size_ne_poisson hn x hx ht)
  rw [(NegBinomial.poisson_supremum hn ((NegBinomial.mean_pos_iff hn x).mpr hp) hv.ge).2]
  unfold NegBinomial.poisson NegBinomial.constant BinomialSize.poissonLogLik
  rw [Finset.sum_sub_distrib, Finset.sum_sub_distrib, ← Finset.sum_mul,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  unfold NegBinomial.mean NegBinomial.total BinomialSize.mean
  ring

/-- Above equidispersion, some finite fit must strictly beat the fitted NB. -/
theorem overdispersed_iff (hSC : RealSchanuel) {n M : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hM : ∃ i, x i = M) (hi : ∃ i, 0 < x i ∧ x i < M)
    (hv : mean x < variance x) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    let B := sSup ((fun q : ℝ × ℝ ↦ NegBinomial.logLik x q.1 q.2) '' NegBinomial.domain)
    (∃ q ∈ D, IsMaxOn L D q) ↔ ∃ q ∈ D, B < L q :=
  strict_criterion hn x hM hi hv.le rfl (fun _ hx ↦
    held_size_ne_nb hSC hn x hx (hi.imp fun _ h ↦ h.1) hv)

/-- Full unconditional attainment criterion. Each comparison can use an
attained fixed-size profile. Only the overdispersed strict upgrade above
assumes Schanuel. -/
theorem all_free_criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let D : Set (ℕ × ℝ × ℝ) := {q | (∀ i, x i ≤ q.1) ∧ q.2 ∈ domain}
    let L := fun q : ℕ × ℝ × ℝ ↦ logLik q.1 x q.2.1 q.2.2
    let Attains := ∃ q ∈ D, IsMaxOn L D q
    let Profile := fun q : ℕ × ℝ × ℝ ↦
      IsMaxOn (fun p : ℝ × ℝ ↦ logLik q.1 x p.1 p.2) domain q.2
    (∀ c : ℕ, (∀ i, x i = c) → (Attains ↔ c = 0) ∧
      ∀ q ∈ D, IsMaxOn L D q ↔ q.1 = 0) ∧
    ((∀ i, x i ≤ 1) → (∃ i, x i = 0) → (∃ i, x i = 1) →
      Attains ∧ ∀ q ∈ D, IsMaxOn L D q ↔
        q.1 = 1 ∧ q.2.1/(q.2.1+q.2.2) = proportion 1 x) ∧
    (∀ M : ℕ, 2 ≤ M → (∀ i, x i = 0 ∨ x i = M) →
      (∃ i, x i = 0) → (∃ i, x i = M) → ¬ Attains) ∧
    (∀ M : ℕ, (∃ i, x i = M) → (∃ i, 0 < x i ∧ x i < M) →
      variance x < mean x →
      (Attains ↔ ∃ q ∈ D, Profile q ∧ (q.1 : ℝ) < mean x ^ 2 / (mean x - variance x) ∧
        sSup (BinomialSize.profile x '' BinomialSize.feasible x) ≤ L q)) ∧
    (∀ M : ℕ, (∃ i, x i = M) → (∃ i, 0 < x i ∧ x i < M) →
      variance x = mean x →
      (Attains ↔ ∃ q ∈ D, Profile q ∧ BinomialSize.poissonLogLik x < L q)) ∧
    (∀ M : ℕ, (∃ i, x i = M) → (∃ i, 0 < x i ∧ x i < M) →
      mean x < variance x →
      ∃ w ∈ NegBinomial.domain,
        IsMaxOn (fun p : ℝ × ℝ ↦ NegBinomial.logLik x p.1 p.2) NegBinomial.domain w ∧
        (Attains ↔ ∃ q ∈ D, Profile q ∧ NegBinomial.logLik x w.1 w.2 ≤ L q)) := by
  intro D L Attains Profile
  obtain ⟨hc, hb, he, hu, ho⟩ := D8BBinomAlpha.all_free_criterion hn x
  have prof {q : ℕ × ℝ × ℝ} (hq : q ∈ D) (hm : IsMaxOn L D q) : Profile q :=
    fun ⦃p⦄ hp ↦ hm (a := (q.1,p)) ⟨hq.1,hp⟩
  refine ⟨hc, hb, he, ?_, ?_, ?_⟩
  · intro M hM hi hv
    have h := hu M hM hi hv
    constructor
    · rintro ⟨q,hq,hm⟩
      have ht := (D7BBinom.underdispersed_maximizers hn x hM hi hv q hq).mp hm
      exact ⟨q,hq,prof hq hm,ht.1.2,ht.2.1⟩
    · rintro ⟨q,hq,_,hk,hv'⟩
      exact h.mpr ⟨q,hq,hk,hv'⟩
  · intro M hM hi hv
    have h := equidispersed_iff hn x hM hi hv.symm
    constructor
    · rintro ⟨q,hq,hm⟩
      obtain ⟨w,hw,hwB⟩ := h.mp ⟨q,hq,hm⟩
      exact ⟨q,hq,prof hq hm,hwB.trans_le (hm hw)⟩
    · rintro ⟨q,hq,_,hB⟩
      exact h.mpr ⟨q,hq,hB⟩
  · intro M hM hi hv
    obtain ⟨w,hw,hmax,hB⟩ := (D8BBinomAlpha.active_face_cutoff hn x
      (hi.imp fun _ h ↦ h.1)).2.1 hv
    have h := ho M hM hi hv.le
    dsimp only at h
    rw [hB] at h
    refine ⟨w,hw,hmax,?_⟩
    constructor
    · rintro ⟨q,hq,hm⟩
      obtain ⟨v,hv',hle⟩ := h.mp ⟨q,hq,hm⟩
      exact ⟨q,hq,prof hq hm,hle.trans (hm hv')⟩
    · rintro ⟨q,hq,_,hle⟩
      exact h.mpr ⟨q,hq,hle⟩

end UnivariateML.AlgebraicBBinomHeights
