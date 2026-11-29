module

public import Mathlib.NumberTheory.Transcendental.Lindemann.AnalyticalPart
public import Mathlib.RingTheory.Localization.Integral
import Mathlib.Data.Nat.Prime.Infinite
import Mathlib.Data.Nat.Prime.Int
import Mathlib.Topology.Algebra.Order.Floor
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.NormNum

set_option linter.style.header false

/-!
The integer-exponent case uses Mathlib's exponential approximating
polynomial only at integer roots. Thus each approximant evaluated at a
root is an integer. This gives the arithmetic integer-exponent instance
without assuming the general algebraic-exponent theorem.
-/

@[expose] public section

open Polynomial Filter
open scoped Polynomial Topology BigOperators Nat

namespace UnivariateML.D8ExpInteger

private theorem remove_initial_zeros {x : ℂ} (hx : x ≠ 0) (p : ℤ[X])
    (hp : p ≠ 0) (hroot : aeval x p = 0) :
    ∃ q : ℤ[X], q.coeff 0 ≠ 0 ∧ aeval x q = 0 := by
  let S := {n : ℕ | ∃ q : ℤ[X], q.natDegree = n ∧ q ≠ 0 ∧ aeval x q = 0}
  have he : ∃ n, n ∈ S := ⟨p.natDegree,p,rfl,hp,hroot⟩
  classical
  obtain ⟨q,hqdeg,hq,hqroot⟩ := Nat.find_spec he
  refine ⟨q,?_,hqroot⟩
  intro h0
  have hD : 0 < q.natDegree := by
    by_contra! H
    exact hq (by simpa [h0] using eq_C_of_natDegree_eq_zero (Nat.eq_zero_of_le_zero H))
  have heq : X*q.divX = q := by
    simpa [h0] using X_mul_divX_add q
  have hNe : q.divX ≠ 0 := fun h ↦ hq (by simpa [h] using heq.symm)
  have hv := congrArg (aeval x) heq
  rw [map_mul,aeval_X,hqroot] at hv
  have hr := (mul_eq_zero.mp hv).resolve_left hx
  have hm : q.divX.natDegree < Nat.find he := by
    rw [← hqdeg,natDegree_divX_eq_natDegree_tsub_one]
    omega
  exact (Nat.find_min he hm) ⟨q.divX,rfl,hNe,hr⟩

private theorem no_exp_relation {z : ℤ} (hz : z ≠ 0) (a : ℕ → ℤ) (N : ℕ) (ha : a 0 ≠ 0) :
    ∑ j ∈ Finset.range (N+1), (a j : ℂ)*Complex.exp ((j : ℂ)*(z : ℂ)) ≠ 0 := by
  classical
  intro hRel
  let r (j : ℕ) : ℤ := ((j : ℤ)+1)*z
  let f : ℤ[X] := ∏ j ∈ Finset.range N, (X-C (r j))
  have rne (j : ℕ) : r j ≠ 0 := mul_ne_zero (by positivity) hz
  have hf0 : f.eval 0 ≠ 0 := by
    unfold f
    rw [eval_prod]
    exact Finset.prod_ne_zero_iff.mpr fun j _ ↦ by simp [rne j]
  have hf : f ≠ 0 := fun h ↦ hf0 (by simp [h])
  have hroot (j : ℕ) (hj : j ∈ Finset.range N) : (r j : ℂ) ∈ f.aroots ℂ := by
    apply mem_aroots.mpr
    refine ⟨hf,?_⟩
    unfold f
    rw [map_prod]
    exact Finset.prod_eq_zero hj (by simp)
  obtain ⟨c,hc⟩ := LindemannWeierstrass.exp_polynomial_approx f hf0
  let C : ℝ := ∑ j ∈ Finset.range N, ‖(a (j+1) : ℂ)‖
  have hL := FloorSemiring.tendsto_mul_pow_div_factorial_sub_atTop C c 1
  obtain ⟨K,hK⟩ := eventually_atTop.mp (hL.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1)))
  obtain ⟨p,hp,hprime⟩ := Nat.exists_infinite_primes (max K (max (f.eval 0).natAbs (a 0).natAbs+1))
  have hp_f : (f.eval 0).natAbs < p := by omega
  have hp_a : (a 0).natAbs < p := by omega
  have hpK : K ≤ p := (le_max_left _ _).trans hp
  obtain ⟨u,hu,g,_,hg⟩ := hc p hp_f hprime
  let Z : ℤ := u*a 0+(p : ℤ)*(∑ j ∈ Finset.range N, a (j+1)*g.eval (r j))
  have ha_nd : ¬ (p : ℤ) ∣ a 0 := by
    intro h
    exact hp_a.not_ge (Nat.le_of_dvd (Int.natAbs_pos.mpr ha) (Int.natCast_dvd.mp h))
  have hZ : Z ≠ 0 := by
    intro h
    have hdiv : (p : ℤ) ∣ u*a 0 := by
      have haveZ : u*a 0 = -(p : ℤ)*(∑ j ∈ Finset.range N, a (j+1)*g.eval (r j)) := by
        dsimp [Z] at h
        linarith
      rw [haveZ,neg_mul]
      exact dvd_neg.mpr (dvd_mul_right _ _)
    have hprime' : Prime (p : ℤ) := Nat.prime_iff_prime_int.mp hprime
    exact (hprime'.dvd_mul.mp hdiv).elim hu ha_nd
  let E (j : ℕ) : ℂ := (u : ℂ)*Complex.exp (r j) - (p : ℂ)*g.aeval (r j : ℂ)
  have herr (j : ℕ) (hj : j ∈ Finset.range N) :
      ‖E j‖ ≤ c^p/(p-1)! := by
    simpa [E,nsmul_eq_mul,zsmul_eq_mul] using hg (hroot j hj)
  have hsum : (∑ j ∈ Finset.range N, (a (j+1) : ℂ)*E j) = -(Z : ℂ) := by
    have H : (∑ j ∈ Finset.range N, (a (j+1) : ℂ)*Complex.exp (r j)) = -(a 0 : ℂ) := by
      rw [Finset.sum_range_succ'] at hRel
      simp only [Nat.cast_zero,zero_mul,Complex.exp_zero,mul_one] at hRel
      apply eq_neg_of_add_eq_zero_left
      simpa [r,Nat.cast_succ] using hRel
    unfold E Z
    push_cast
    simp_rw [mul_sub, Finset.sum_sub_distrib, mul_left_comm (a (_+1) : ℂ), ← Finset.mul_sum]
    rw [H]
    have cast_eval (w : ℤ) : g.aeval (w : ℂ) = ((g.eval w : ℤ) : ℂ) := by
      simp [Polynomial.aeval_def]
    simp_rw [cast_eval]
    ring
  have H : ‖(Z : ℂ)‖ ≤ C*c^p/(p-1)! := by
    rw [mul_div_assoc,← norm_neg,← hsum,Finset.sum_mul]
    refine (norm_sum_le _ _).trans (Finset.sum_le_sum fun j hj ↦ ?_)
    rw [Complex.norm_mul]
    exact mul_le_mul_of_nonneg_left (herr j hj) (norm_nonneg _)
  have h1 : 1 ≤ ‖(Z : ℂ)‖ := by
    rw [Complex.norm_intCast,← Int.cast_abs]
    exact_mod_cast (show (1 : ℤ) ≤ |Z| by exact Int.one_le_abs hZ)
  exact (h1.trans H).not_gt (hK p hpK)

/-- The real exponential of a nonzero integer is transcendental
over the rationals. -/
theorem exp_int_transcendental (z : ℤ) (hz : z ≠ 0) :
    Transcendental ℚ (Real.exp (z : ℝ)) := by
  intro h
  obtain ⟨p,hp,hEval⟩ := (IsFractionRing.isAlgebraic_iff ℤ ℚ ℝ).mpr h
  have hC : aeval (Complex.exp (z : ℂ)) p = 0 := by
    rw [← Complex.ofReal_intCast,← Complex.ofReal_exp,← Complex.ofReal_zero]
    have H := map_aeval_eq_aeval_map (φ := RingHom.id ℤ) (ψ := Complex.ofRealHom)
      (by ext; simp) p (Real.exp (z : ℝ))
    simpa [hEval] using H.symm
  obtain ⟨q,hq,hEval⟩ := remove_initial_zeros (Complex.exp_ne_zero _) p hp hC
  rw [aeval_eq_sum_range] at hEval
  have H := no_exp_relation hz q.coeff q.natDegree hq
  apply H
  simp_rw [Complex.exp_nat_mul]
  simpa using hEval

/-- A nonzero rational multiple preserves transcendence of the integer exponential. -/
theorem rat_mul_exp_int_transcendental (q : ℚ) (hq : q ≠ 0) (z : ℤ) (hz : z ≠ 0) :
    Transcendental ℚ ((q : ℝ) * Real.exp (z : ℝ)) := by
  intro h
  apply exp_int_transcendental z hz
  have hq' : (q : ℝ) ≠ 0 := by exact_mod_cast hq
  have hInv : IsIntegral ℚ ((q : ℝ)⁻¹) := by
    simpa using (isIntegral_algebraMap (R := ℚ) (A := ℝ) (x := q⁻¹))
  have hm := hInv.mul h.isIntegral
  rw [← mul_assoc, inv_mul_cancel₀ hq', one_mul] at hm
  exact hm.isAlgebraic

/-- The likelihood at the fitted Poisson rate is transcendental on positive-total data. -/
theorem fitted_poisson_height_transcendental {n : ℕ} (hn : 0 < n)
    (x : Fin n → ℕ) (hx : 0 < ∑ i, x i) :
    let r : ℝ := (∑ i, x i : ℕ) / (n : ℝ)
    Transcendental ℚ (∏ i, Real.exp (-r) * r^(x i)/(x i).factorial) := by
  let S : ℕ := ∑ i, x i
  let t : ℚ := (S : ℚ) / (n : ℚ)
  let q : ℚ := ∏ i, t^(x i) / (x i).factorial
  have ht : 0 < t := div_pos (Nat.cast_pos.mpr hx) (Nat.cast_pos.mpr hn)
  have hq : q ≠ 0 := (Finset.prod_pos fun i _ ↦ div_pos (pow_pos ht _)
    (Nat.cast_pos.mpr (Nat.factorial_pos _))).ne'
  have hS : (-(S : ℤ)) ≠ 0 := neg_ne_zero.mpr (by exact_mod_cast hx.ne')
  change Transcendental ℚ (∏ i, Real.exp (-((S : ℝ)/(n : ℝ))) *
    ((S : ℝ)/(n : ℝ))^(x i)/(x i).factorial)
  have hs : (∑ _i : Fin n, -(S : ℝ)/(n : ℝ)) = -(S : ℝ) := by
    simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    field_simp
  have he : (∏ _i : Fin n, Real.exp (-(S : ℝ)/(n : ℝ))) =
      Real.exp (-(S : ℝ)) := by rw [← Real.exp_sum, hs]
  simp_rw [← neg_div, mul_div_assoc, Finset.prod_mul_distrib, he]
  rw [mul_comm]
  simpa [q, t] using rat_mul_exp_int_transcendental q hq (-(S : ℤ)) hS

end UnivariateML.D8ExpInteger
end
