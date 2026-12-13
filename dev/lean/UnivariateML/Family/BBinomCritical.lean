module

public import UnivariateML.Family.BetaBinomial
import Mathlib.Analysis.Calculus.LocalExtr.Basic
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity

set_option linter.style.header false

/-!
# Derivations at an interior beta-binomial maximum

For a derivation D, the function u ↦ D(exp u) / exp u is additive.
Applied to a log likelihood this is exactly the directional derivative
along (D a, D b), since each logarithm has a positive affine argument.

## Deviations

This argument concerns the positive two-shape domain at a fixed size.
It does not address an unattained supremum or maximization across sizes.
-/

@[expose] public section

open Real Set Filter Topology
namespace UnivariateML.AlgebraicBBinomHeights
open BetaBinomial

private noncomputable def logD (D : ℝ → ℝ) (u : ℝ) : ℝ := D (exp u) / exp u

variable {D : ℝ → ℝ}

private theorem logD_add (hmul : ∀ x y, D (x * y) = x * D y + y * D x) :
    ∀ u v, logD D (u + v) = logD D u + logD D v := by
  intro u v
  unfold logD
  rw [exp_add, hmul]
  field_simp
  ring

private theorem natCast_zero (h1 : D 1 = 0) (hadd : ∀ x y, D (x + y) = D x + D y)
    (k : ℕ) : D k = 0 := by
  induction k with
  | zero =>
    have h := hadd 0 0
    rw [zero_add] at h
    simpa using (add_eq_left.mp h.symm)
  | succ k ih => rw [Nat.cast_succ, hadd, ih, h1, zero_add]

/-- At an interior maximum, every derivation annihilates the ordinary likelihood. -/
theorem critical_derivation_zero {m n : ℕ} (x : Fin n → ℕ) (hx : ∀ i, x i ≤ m)
    (q : ℝ × ℝ) (hq : q ∈ domain)
    (hmax : IsMaxOn (fun p : ℝ × ℝ ↦ logLik m x p.1 p.2) domain q)
    (D : ℝ → ℝ) (h1 : D 1 = 0) (hadd : ∀ x y, D (x + y) = D x + D y)
    (hmul : ∀ x y, D (x * y) = x * D y + y * D x) :
    D (Real.exp (logLik m x q.1 q.2)) = 0 := by
  let L : ℝ →+ ℝ := AddMonoidHom.mk' (logD D) (logD_add hmul)
  have hlog {z : ℝ} (hz : 0 < z) : L (log z) = D z / z := by
    change logD D _ = _
    unfold logD
    rw [exp_log hz]
  have rising (u : ℝ → ℝ) (hu : HasDerivAt u (D (u 0)) 0) (hpos : 0 < u 0)
      (k : ℕ) : HasDerivAt (fun t ↦ risingLog k (u t)) (L (risingLog k (u 0))) 0 := by
    unfold risingLog
    rw [map_sum]
    apply HasDerivAt.fun_sum
    intro j _
    have h : 0 < u 0 + j := by positivity
    rw [hlog h, hadd, natCast_zero h1 hadd, add_zero]
    exact (hu.add_const (j : ℝ)).log h.ne'
  let line (z t : ℝ) := z + t * D z
  have hzero (z : ℝ) : line z 0 = z := by simp [line]
  have hd (z : ℝ) : HasDerivAt (line z) (D (line z 0)) 0 := by
    rw [hzero]
    simpa [line] using (((hasDerivAt_id' (0 : ℝ)).mul_const (D z)).const_add z)
  have ha : 0 < line q.1 0 := by rw [hzero]; exact hq.1
  have hb : 0 < line q.2 0 := by rw [hzero]; exact hq.2
  have hab : HasDerivAt (fun t ↦ line q.1 t + line q.2 t)
      (D (line q.1 0 + line q.2 0)) 0 := by
    rw [hadd]
    exact (hd q.1).add (hd q.2)
  let f (t : ℝ) := logLik m x (line q.1 t) (line q.2 t)
  have hf : HasDerivAt f (L (f 0)) 0 := by
    unfold f logLik
    rw [map_sum]
    apply HasDerivAt.fun_sum
    intro i _
    have hc : 0 < (m.choose (x i) : ℝ) := by exact_mod_cast Nat.choose_pos (hx i)
    rw [map_sub, map_add, map_add, hlog hc, natCast_zero h1 hadd, zero_div]
    exact ((((hasDerivAt_const (0 : ℝ) (log (m.choose (x i) : ℝ))).add
      (rising _ (hd q.1) ha (x i))).add (rising _ (hd q.2) hb (m - x i))).sub
      (rising _ hab (add_pos ha hb) m))
  have he : f 0 = logLik m x q.1 q.2 := by simp [f, hzero]
  have hl : IsLocalMax f 0 := by
    filter_upwards [(hd q.1).continuousAt.eventually (Ioi_mem_nhds ha),
      (hd q.2).continuousAt.eventually (Ioi_mem_nhds hb)] with t ht hu
    rw [he]
    exact isMaxOn_iff.mp hmax (line q.1 t, line q.2 t) ⟨ht, hu⟩
  have hz := hl.hasDerivAt_eq_zero hf
  rw [he] at hz
  change D (exp (logLik m x q.1 q.2)) / exp (logLik m x q.1 q.2) = 0 at hz
  exact (div_eq_zero_iff.mp hz).resolve_right (exp_pos _).ne'

end UnivariateML.AlgebraicBBinomHeights
