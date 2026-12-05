module

public import Asymptotics.Families.Disc2BBinomPoissonExpansion
import all Asymptotics.Families.Disc2BBinomPoissonExpansion
import all UnivariateML.Family.Discrete4BBinom
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real
namespace Asymptotics.Disc2BBinomPartition
open BetaBinomialPoissonEffective

noncomputable def weight (m d s : ℝ) (k : ℕ) :=
  ∏ j∈Finset.range k,chartRatio m d s j/((j:ℝ)+1)

/-- Exact partition identity in the effective chart, with no unproved
normalizer and no restriction on how close the two reciprocal labels are. -/
theorem normalized {N : ℕ} {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    let m := (N:ℝ)*a/(a+b)
    let q := effectiveChart m a⁻¹ (N:ℝ)⁻¹
    let W := weight q.1 q.2.1 q.2.2
    (∀ k≤N, UnivariateML.Discrete4BBinom.mass N k a b =
      UnivariateML.Discrete4BBinom.mass N 0 a b * W k) ∧
      UnivariateML.Discrete4BBinom.mass N 0 a b =
        (∑ k∈Finset.range (N+1), W k)⁻¹ := by
  dsimp only
  let m := (N:ℝ)*a/(a+b)
  let q := effectiveChart m a⁻¹ (N:ℝ)⁻¹
  let W := weight q.1 q.2.1 q.2.2
  let f := fun k ↦ UnivariateML.Discrete4BBinom.mass N k a b
  have h0 : 0<f 0 := UnivariateML.Discrete4BBinom.mass_pos (Nat.zero_le _) ha hb
  have hmass (k : ℕ) (hk : k≤N) : f k=f 0*W k := by
    induction k with
    | zero => simp [W,weight]
    | succ k ih =>
      have hk' : k<N := by omega
      have hp : 0<f k := UnivariateML.Discrete4BBinom.mass_pos hk'.le ha hb
      have he : chartRatio q.1 q.2.1 q.2.2 k = ((k:ℝ)+1)*(f (k+1)/f k) := by
        change chartRatio m (effectiveChart m a⁻¹ (N:ℝ)⁻¹).2.1
          (effectiveChart m a⁻¹ (N:ℝ)⁻¹).2.2 k = _
        rw [chartRatio_eq]
        exact Disc2BBinomPoissonExpansion.physical_ratio hk' ha hb
      have hW : W (k+1)=W k*(chartRatio q.1 q.2.1 q.2.2 k/(k+1)) := by
        unfold W weight; exact Finset.prod_range_succ _ _
      rw [hW,← mul_assoc,← ih hk'.le,he]
      field_simp [hp.ne',show (k:ℝ)+1≠0 by positivity]
  refine ⟨hmass,?_⟩
  have hS := BetaBinomialAtoms.mass_sum N ha hb
  change (∑ k∈Finset.range (N+1),f k)=1 at hS
  have he : (∑ k∈Finset.range (N+1),f k)=f 0*(∑ k∈Finset.range (N+1),W k) := by
    rw [Finset.mul_sum]
    exact Finset.sum_congr rfl (fun k hk ↦ hmass k (by have H := Finset.mem_range.mp hk; omega : k≤N))
  rw [he] at hS
  exact eq_inv_of_mul_eq_one_left hS

/-- The log-weight expansion is uniform over counts whose adjacent
factors are inside the Taylor collar. The normalization must still
be expanded to the same stochastic order. -/
theorem logWeight_expansion {m d s : ℝ} (hm : 0<m) (k : ℕ)
    (hx : ∀ j∈Finset.range k, |Disc2BBinomPoissonExpansion.X m d s j|≤1/2)
    (hy : ∀ j∈Finset.range k, |Disc2BBinomPoissonExpansion.Y m d s j|≤1/2) :
    |log (weight m d s k) -
       (∑ j∈Finset.range k,(log m-log ((j:ℝ)+1)+
        d*quadraticScoreDifference m j+s*cubicScoreDifference m j-
        (Disc2BBinomPoissonExpansion.X m d s j)^2/2+
        (Disc2BBinomPoissonExpansion.Y m d s j)^2/2))|≤
      ∑ j∈Finset.range k, (2*|Disc2BBinomPoissonExpansion.X m d s j|^3+
        2*|Disc2BBinomPoissonExpansion.Y m d s j|^3) := by
  have hpos (j : ℕ) (hj : j∈Finset.range k) : 0<chartRatio m d s j := by
    have hu : 0<1+Disc2BBinomPoissonExpansion.X m d s j := by linarith [(abs_le.mp (hx j hj)).1]
    have hv : 0<1+Disc2BBinomPoissonExpansion.Y m d s j := by linarith [(abs_le.mp (hy j hj)).1]
    have he : chartRatio m d s j=m*(1+Disc2BBinomPoissonExpansion.X m d s j)/
      (1+Disc2BBinomPoissonExpansion.Y m d s j) := by
      unfold chartRatio Disc2BBinomPoissonExpansion.X Disc2BBinomPoissonExpansion.Y
      congr 1 <;> ring
    rw [he]
    exact div_pos (mul_pos hm hu) hv
  unfold weight
  rw [log_prod (fun j hj ↦ (div_pos (hpos j hj) (by positivity)).ne')]
  have he : (∑ j∈Finset.range k, log (chartRatio m d s j/((j:ℝ)+1))) -
        ((∑ j∈Finset.range k, (log m-log ((j:ℝ)+1)+
        d*quadraticScoreDifference m j+s*cubicScoreDifference m j-
        (Disc2BBinomPoissonExpansion.X m d s j)^2/2+
        (Disc2BBinomPoissonExpansion.Y m d s j)^2/2))) =
       ∑ j∈Finset.range k, (log (chartRatio m d s j)-log m-
        (d*quadraticScoreDifference m j+s*cubicScoreDifference m j)+
        (Disc2BBinomPoissonExpansion.X m d s j)^2/2-
        (Disc2BBinomPoissonExpansion.Y m d s j)^2/2) := by
    rw [← Finset.sum_sub_distrib]
    apply Finset.sum_congr rfl
    intro j hj
    rw [log_div (hpos j hj).ne' (by positivity)]
    ring
  rw [he]
  exact (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum
    (fun j hj ↦ Disc2BBinomPoissonExpansion.ratio_log_expansion hm (hx j hj) (hy j hj)))

#print axioms normalized
#print axioms logWeight_expansion
end Asymptotics.Disc2BBinomPartition
end
