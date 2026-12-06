module
public import Asymptotics.Families.Twopiece4MovingPower
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Rate2MovingTail

/-- On the outer half of the radius, a bounded local displacement
costs at most a fixed exponential multiplier. On the inner half,
including observations crossing the moving join, the contribution
is exponentially small in sample size. -/
theorem displaced_power_bound {N D a R u d t : ℝ}
    (hN : 0<N) (hD : 0≤D) (hND : 4*D≤N)
    (hu : 0≤u) (hd : |d|≤D) (ha : 0<a) (ht : t∈Icc a R) :
    |exp (-u/N)+d/N|^(N/t) ≤
      exp (2*D/a)*exp (-u/R)+(3/4:ℝ)^(N/R) := by
  have ht' := ha.trans_le ht.1
  have hR := ht'.trans_le ht.2
  have hrad := exp_pos (-u/N)
  have hshift : |d/N|≤D/N := by rw [abs_div,abs_of_pos hN]; exact div_le_div_of_nonneg_right hd hN.le
  have hbase : |exp (-u/N)+d/N|≤exp (-u/N)+D/N :=
    (abs_add_le _ _).trans (by rw [abs_of_pos hrad]; linarith)
  by_cases h : (1/2:ℝ)≤exp (-u/N)
  · have hle : exp (-u/N)+D/N≤exp (-u/N)*exp (2*D/N) := by
      have h₁ := add_one_le_exp (2*D/N)
      have h₂ : D/N≤exp (-u/N)*(2*D/N) := by
        calc
          D/N = (1/2)*(2*D/N) := by ring
          _ ≤ _ := mul_le_mul_of_nonneg_right h (by positivity)
      nlinarith [mul_le_mul_of_nonneg_left h₁ hrad.le]
    calc
      _ ≤ (exp (-u/N)*exp (2*D/N))^(N/t) :=
        Real.rpow_le_rpow (abs_nonneg _) (hbase.trans hle) (by positivity)
      _ = exp (2*D/t)*exp (-u/t) := by
        rw [← exp_add, ← exp_mul, ← exp_add]
        congr 1
        field_simp [hN.ne',ht'.ne']
        <;> ring
      _ ≤ exp (2*D/a)*exp (-u/R) := by
        apply mul_le_mul
        · exact exp_le_exp.mpr (div_le_div_of_nonneg_left (by positivity) ha ht.1)
        · apply exp_le_exp.mpr
          rw [neg_div,neg_div]
          exact neg_le_neg (div_le_div_of_nonneg_left hu ht' ht.2)
        · positivity
        · positivity
      _ ≤ _ := le_add_of_nonneg_right (by positivity)
  · have hquarter : D/N≤1/4 := (div_le_iff₀ hN).2 (by linarith)
    have hsmall : |exp (-u/N)+d/N|≤3/4 := hbase.trans (by linarith)
    calc
      _ ≤ (3/4:ℝ)^(N/t) := Real.rpow_le_rpow (abs_nonneg _) hsmall (by positivity)
      _ ≤ (3/4:ℝ)^(N/R) := Real.rpow_le_rpow_of_exponent_ge (by norm_num) (by norm_num)
        (div_le_div_of_nonneg_left hN.le ht' ht.2)
      _ ≤ _ := le_add_of_nonneg_left (by positivity)

/-- The crossing contribution vanishes even after summing over all
observations in the sample. -/
theorem crossing_vanishes {R : ℝ} (hR : 0<R) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(3/4:ℝ)^((n:ℝ)/R)) atTop (𝓝 0) := by
  let b := -log (3/4:ℝ)/R
  have hb : 0<b := div_pos (neg_pos.mpr (log_neg (by norm_num) (by norm_num))) hR
  have h := (tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero 1 b hb).comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))
  apply h.congr
  intro n
  dsimp [b]
  rw [rpow_one,rpow_def_of_pos (by norm_num : 0<(3/4:ℝ))]
  congr 2
  ring

/-- Uniform sum bound for an arbitrary discarded subset of radial
marks. The discarded bulk and observations switching signs are
included rather than assuming the moving join never crosses data. -/
theorem displaced_tail_sum {n : ℕ} (hn : 0<n)
    (S : Finset (Fin n)) (u d : Fin n→ℝ) {D a R t : ℝ}
    (hD : 0≤D) (hND : 4*D≤n) (hu : ∀ i,0≤u i)
    (hd : ∀ i,|d i|≤D) (ha : 0<a) (ht : t∈Icc a R) :
    (∑ i ∈ S, |exp (-u i/n)+d i/n|^((n:ℝ)/t)) ≤
      exp (2*D/a)*(∑ i ∈ S,exp (-u i/R))+(n:ℝ)*(3/4:ℝ)^((n:ℝ)/R) := by
  have hN : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  calc
    _ ≤ ∑ i ∈ S, (exp (2*D/a)*exp (-u i/R)+(3/4:ℝ)^((n:ℝ)/R)) :=
      Finset.sum_le_sum fun i _ ↦ displaced_power_bound hN hD hND (hu i) (hd i) ha ht
    _ = exp (2*D/a)*(∑ i ∈ S,exp (-u i/R))+(S.card:ℝ)*(3/4:ℝ)^((n:ℝ)/R) := by
      rw [Finset.sum_add_distrib,Finset.mul_sum]
      simp
    _ ≤ _ := by
      apply add_le_add_right
      apply mul_le_mul_of_nonneg_right _ (by positivity)
      exact_mod_cast (S.card_le_univ.trans_eq (Fintype.card_fin n))

#print axioms crossing_vanishes
#print axioms displaced_tail_sum
#print axioms displaced_power_bound
end Asymptotics.Rate2MovingTail
