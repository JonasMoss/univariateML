module

public import Asymptotics.Families.GKSkewComparison
import all UnivariateML.Family.GKFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Compact bounds uniform in g-and-k skew

An observation off the median controls scale from below if the exponent
is bounded. If the exponent varies without bound, a held scale or separation
from every observation gives score bounds directly. The graph inequalities
then control the remaining parameters independently of skew.

## Deviations

The distance conditions exclude constant samples at the median and
the scale-collapse regimes. Those samples require a separate test.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open scoped Matrix ENNReal

namespace Asymptotics.GKSkew

noncomputable section

open GKTail

variable {p q : Param} {g z x a : ℝ} {n : ℕ}


variable {X : Fin n → ℝ} {S : Set Param} {d k c : ℝ}

theorem inverse_scale (hp : p ∈ D) (g x : ℝ) (hd : 0 < d) (hx : d ≤ |x - p.1.1|) :
    -log p.1.2 ≤ -log (d/2) + (2 * p.2 + 1) * |inv g x p| := by
  have hg := GKFit.growth g (-log p.1.2) (inv g x p) hp.2
  rw [neg_neg,exp_log hp.1] at hg
  have he : forward (GK.shape g) 0 p.1.2 p.2 (inv g x p) = x - p.1.1 := by
    have hv := eval_inv hp g x
    unfold Q forward at hv
    unfold forward
    linarith
  rw [he] at hg
  have hv := log_le_log (by positivity : 0 < d / 2)
    (show d / 2 ≤ exp (log p.1.2 + (2 * p.2 + 1) * |inv g x p|) by linarith)
  rw [log_exp] at hv
  linarith

def ceiling (n : ℕ) (d k b : ℝ) :=
  -log (d/2) + (2*k+1) * (n * (-log (d/2) - log (1/500)) - b + (n * (2*k+1))^2 + 1)

theorem bounded_scale (hp : p ∈ D) (hk : p.2 ≤ k) (hd : 0 < d)
    {j : Fin n} (hx : d ≤ |X j - p.1.1|) {b : ℝ} (hb : b ≤ total g X p) :
    exp (-ceiling n d k b) ≤ p.1.2 := by
  let z (i : Fin n) := inv g (X i) p
  obtain ⟨m,_,hm⟩ := Finset.exists_max_image Finset.univ (fun i ↦ |z i|)
    ⟨j,Finset.mem_univ _⟩
  let q := |z m|
  have hn : 0 < (n : ℝ) := by exact_mod_cast (Nat.zero_le j.val).trans_lt j.isLt
  have ht : -log p.1.2 ≤ -log (d/2) + (2 * k + 1) * q := by
    have hq : |inv g (X j) p| ≤ q := hm j (Finset.mem_univ _)
    exact (inverse_scale hp g (X j) hd hx).trans (add_le_add le_rfl
      (mul_le_mul (by linarith) hq (abs_nonneg _) (by linarith [hp.2])))
  have hb' : b ≤ n * (-log p.1.2 - log (1 / 500)) - q ^ 2 / 2 := by
    have he := GKFit.total_upper g hp.2 (-log p.1.2,z) m
    apply hb.trans
    simpa only [Asymptotics.GKTail.total,L_inv hp,GKFit.total,neg_neg,exp_log hp.1,z,q] using he
  have hr : q ≤ n * (-log (d/2) - log (1/500)) - b + (n * (2*k+1))^2 + 1 := by
    linarith [mul_le_mul_of_nonneg_left ht hn.le,sq_nonneg (q/2 - n*(2*k+1)),
      sq_nonneg (q/2 - 1)]
  rw [← le_log_iff_exp_le hp.1,neg_le]
  exact ht.trans (add_le_add le_rfl (mul_le_mul_of_nonneg_left hr (by linarith [hp.2])))

theorem levels (hS : IsClosed S) (hd : 0 < d) (hc : 0 < c)
    (hsep : ∀ p ∈ D ∩ S, ∃ i, d ≤ |X i - p.1.1|)
    (hcov : ∀ p ∈ D ∩ S, p.2 ≤ k ∨ c ≤ p.1.2 ∨ ∀ i, d ≤ |X i - p.1.1|) :
    Levels X (D ∩ S) := by
  intro b
  let v := min c (exp (-ceiling n d k b))
  let H := {a : ℝ × ℝ | (∃ i, d ≤ |X i - a.1|) ∧ (v ≤ a.2 ∨ ∀ i, d ≤ |X i - a.1|)}
  have hh : UnivariateML.GKTail.Separated X H d v :=
    ⟨hd,lt_min hc (exp_pos _),fun _ _ h ↦ h.1,fun _ _ h ↦ h.2⟩
  obtain ⟨R,K,hb⟩ := hh.level_bounds b
  let B := exp (-(-log (d/2) + (2 * K + 1) * R))
  let A := (Icc (-R) R ×ˢ Icc B R) ×ˢ Icc (0 : ℝ) K
  have hA : IsCompact A := (isCompact_Icc.prod isCompact_Icc).prod isCompact_Icc
  refine ⟨A ∩ S,hA.inter_right hS,fun q h ↦ ⟨⟨lt_of_lt_of_le (exp_pos _) h.1.1.2.1,
    h.1.2.1⟩,h.2⟩,?_⟩
  intro p hp g h
  obtain ⟨j,hj⟩ := hsep p hp
  have hv : p.1 ∈ H := by
    refine ⟨⟨_,hj⟩,?_⟩
    rcases hcov p hp with hk|hs|hx
    · exact Or.inl ((min_le_right _ _).trans (bounded_scale hp.1 hk hd hj h))
    · exact Or.inl ((min_le_left _ _).trans hs)
    · exact Or.inr hx
  let z := fun i ↦ inv g (X i) p
  let r : UnivariateML.GKTail.Point n := (p.1,p.2,z)
  have hr : r ∈ UnivariateML.GKTail.graph X H g :=
    ⟨hv,hp.1.1.le,hp.1.2,fun _ ↦ eval_inv hp.1 _ _⟩
  have he : total g X p = UnivariateML.GKTail.total g r :=
    Finset.sum_congr rfl fun _ _ ↦ L_inv hp.1 _ _
  obtain ⟨hm,hs,hk,hz⟩ := hb g r hr (he ▸ h)
  change p.2 ≤ K at hk
  have hB : B ≤ p.1.2 := by
    rw [← le_log_iff_exp_le hp.1.1,neg_le]
    have hR : |inv g (X j) p| ≤ R := hz j
    exact (inverse_scale hp.1 g (X j) hd hj).trans (add_le_add le_rfl
      (mul_le_mul (by linarith) hR (abs_nonneg _) (by linarith [hp.1.2])))
  exact ⟨⟨⟨abs_le.mp hm,hB,hs⟩,hp.1.2,hk⟩,hp.2⟩

end
end Asymptotics.GKSkew
end
