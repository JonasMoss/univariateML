module

public import Asymptotics.Families.BNBinomSingularRank
public import Asymptotics.Families.BNBinomLocal
import Mathlib.Analysis.SpecialFunctions.Gamma.Beta
import Mathlib.Analysis.PSeries
import Mathlib.Analysis.Calculus.SmoothSeries
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory

namespace Asymptotics.Disc2BNBinomSquared

/-- The zero-cell normalizer is the only nonrational part of the
squared-label chart. Euler's gamma product rewrites its symmetric
increment as a series smooth in the squared contrast. -/
theorem gamma_pair_limit {A d : ℝ} (hA : 0<A) (hd : |d|<A) :
    Tendsto (fun n : ℕ ↦ ∑ j∈Finset.range (n+1), -log (1-d^2/(A+(j:ℝ))^2))
      atTop (𝓝 (log (Gamma (A-d))+log (Gamma (A+d))-2*log (Gamma A))) := by
  have h₁ : 0<A-d := by linarith [(abs_lt.mp hd).2]
  have h₂ : 0<A+d := by linarith [(abs_lt.mp hd).1]
  have hlog (B : ℝ) (hB : 0<B) :
      Tendsto (fun n : ℕ ↦ log (GammaSeq B n)) atTop (𝓝 (log (Gamma B))) :=
    ((continuousAt_log (Gamma_pos_of_pos hB).ne').tendsto.comp (GammaSeq_tendsto_Gamma B))
  have H := ((hlog (A-d) h₁).add (hlog (A+d) h₂)).sub ((hlog A hA).const_mul 2)
  refine H.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hn' : 0<(n:ℝ) := by exact_mod_cast hn
  have he (B : ℝ) (hB : 0<B) :
      log (GammaSeq B n)=B*log n+log (n.factorial:ℝ)-
        ∑ j∈Finset.range (n+1),log (B+(j:ℝ)) := by
    unfold GammaSeq
    have hr : 0<(n:ℝ)^B := rpow_pos_of_pos hn' _
    have hf : 0<(n.factorial:ℝ) := by exact_mod_cast Nat.factorial_pos n
    have hp : 0<∏ j∈Finset.range (n+1),(B+(j:ℝ)) := Finset.prod_pos fun _ _ ↦ by positivity
    rw [log_div (mul_ne_zero hr.ne' hf.ne') hp.ne',log_mul hr.ne' hf.ne',log_rpow hn',
      Real.log_prod (f:=fun j : ℕ ↦ B+(j:ℝ)) (fun j _ ↦ (show 0<B+(j:ℝ) by positivity).ne')]
  simp only [he _ h₁,he _ h₂,he _ hA]
  have he' (j : ℕ) :
      -log (1-d^2/(A+(j:ℝ))^2) =
        2*log (A+(j:ℝ))-log (A-d+j)-log (A+d+j) := by
    have hP : 0<A+(j:ℝ) := by positivity
    have hL : 0<A-d+(j:ℝ) := by positivity
    have hR : 0<A+d+(j:ℝ) := by positivity
    rw [show 1-d^2/(A+(j:ℝ))^2 =
      ((A-d+(j:ℝ))*(A+d+(j:ℝ)))/(A+(j:ℝ))^2 by field_simp; ring,
      log_div (mul_ne_zero hL.ne' hR.ne') (pow_ne_zero _ hP.ne'),
      log_mul hL.ne' hR.ne',log_pow]
    norm_num
    ring
  simp_rw [he',Finset.sum_sub_distrib,← Finset.mul_sum]
  ring

theorem gamma_pair_squared_limit {A t : ℝ} (hA : 0<A) (ht : 0≤t) (htA : t<A^2) :
    Tendsto (fun n : ℕ ↦ ∑ j∈Finset.range (n+1), -log (1-t/(A+(j:ℝ))^2))
      atTop (𝓝 (log (Gamma (A-sqrt t))+log (Gamma (A+sqrt t))-2*log (Gamma A))) := by
  have h : |sqrt t|<A := by
    rw [abs_of_nonneg (sqrt_nonneg _)]
    by_contra! hh
    have := sq_sqrt ht
    nlinarith [mul_nonneg (sub_nonneg.mpr hh) (show 0≤sqrt t+A by positivity)]
  simpa only [sq_sqrt ht] using gamma_pair_limit hA h

noncomputable def pairTerm (A t : ℝ) (j : ℕ) : ℝ :=
  -log (1-t/(A+(j:ℝ))^2)

noncomputable def pairNormalizer (A t : ℝ) : ℝ := ∑' j : ℕ,pairTerm A t j

noncomputable def collar (A : ℝ) : Set ℝ := Ioo (-A^2/2) (A^2/2)

theorem term_deriv {A t : ℝ} (hA : 0<A) (ht : t∈collar A) (j : ℕ) :
    HasDerivAt (fun w ↦ pairTerm A w j) (1/((A+(j:ℝ))^2-t)) t := by
  have hD : 0<(A+(j:ℝ))^2-t := by
    have h : t<A^2/2 := ht.2
    nlinarith [Nat.cast_nonneg (α:=ℝ) j]
  have hN : 0<(A+(j:ℝ))^2 := by positivity
  have hP : 0<1-t/(A+(j:ℝ))^2 := by
    rw [sub_pos]
    exact (div_lt_one hN).mpr (by linarith)
  have h := (((hasDerivAt_id t).div_const ((A+(j:ℝ))^2)).const_sub 1).log hP.ne'
  convert h.neg using 1
  · rfl
  · simp
    field_simp [hN.ne',hP.ne',hD.ne']

theorem derivative_bound {A t : ℝ} (hA : 0<A) (ht : t∈collar A) (j : ℕ) :
    ‖1/((A+(j:ℝ))^2-t)‖ ≤ 2/(A+(j:ℝ))^2 := by
  have h : t<A^2/2 := ht.2
  have hD : 0<(A+(j:ℝ))^2-t := by nlinarith [Nat.cast_nonneg (α:=ℝ) j]
  have hN : 0<(A+(j:ℝ))^2 := by positivity
  rw [Real.norm_of_nonneg (by positivity : 0≤1/((A+(j:ℝ))^2-t))]
  apply (div_le_div_iff₀ hD hN).mpr
  nlinarith [Nat.cast_nonneg (α:=ℝ) j]

theorem bound_summable {A : ℝ} (hA : 0<A) :
    Summable (fun j : ℕ ↦ 2/(A+(j:ℝ))^2) := by
  have h := (Real.summable_one_div_nat_add_rpow A 2).mpr (by norm_num)
  have H := h.mul_left 2
  convert H using 1
  ext j
  rw [abs_of_pos (show 0<(j:ℝ)+A by positivity),Real.rpow_two]
  ring

theorem pair_summable {A t : ℝ} (hA : 0<A) (ht : t∈collar A) :
    Summable (fun j : ℕ ↦ pairTerm A t j) := by
  have hz : (0:ℝ)∈collar A := ⟨by change -A^2/2<0; nlinarith,by change 0<A^2/2; positivity⟩
  exact summable_of_summable_hasDerivAt_of_isPreconnected (bound_summable hA)
    isOpen_Ioo (convex_Ioo _ _).isPreconnected
    (fun j _ hw ↦ term_deriv hA hw j) (fun j _ hw ↦ derivative_bound hA hw j)
    hz (by simp [pairTerm]) ht

/-- C1 extension through the diagonal in the squared-contrast coordinate,
with its derivative expressed as an absolutely convergent p-series. -/
theorem pairNormalizer_deriv {A t : ℝ} (hA : 0<A) (ht : t∈collar A) :
    HasDerivAt (pairNormalizer A) (∑' j : ℕ,1/((A+(j:ℝ))^2-t)) t := by
  have hz : (0:ℝ)∈collar A := ⟨by change -A^2/2<0; nlinarith,by change 0<A^2/2; positivity⟩
  exact hasDerivAt_tsum_of_isPreconnected (bound_summable hA)
    isOpen_Ioo (convex_Ioo _ _).isPreconnected
    (fun j _ hw ↦ term_deriv hA hw j) (fun j _ hw ↦ derivative_bound hA hw j)
    hz (by simp [pairTerm]) ht

theorem pairNormalizer_eq {A t : ℝ} (hA : 0<A) (ht : 0≤t) (ht' : t∈collar A) :
    pairNormalizer A t=log (Gamma (A-sqrt t))+log (Gamma (A+sqrt t))-2*log (Gamma A) := by
  have h : t<A^2 := by have := ht'.2; nlinarith
  exact tendsto_nhds_unique
    ((pair_summable hA ht').hasSum.tendsto_sum_nat.comp (tendsto_add_atTop_nat 1))
    (gamma_pair_squared_limit hA ht h)

#print axioms pairNormalizer_deriv
#print axioms pairNormalizer_eq

/-- Transfer of the fourth-root label magnitude from any valid quotient
limit. This does not assume a sign convention or convergence of labels. -/
theorem fourth_root_transfer {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    (r b : ℕ→Ω→ℝ) (Z : Ω'→ℝ)
    (h : TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (n:ℝ)*((b n w-r n w)/2)^2)
      atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ sqrt (sqrt (n:ℝ))*|(b n w-r n w)/2|)
      atTop (sqrt ∘ Z) (fun _ ↦ P) Q := by
  have H := h.continuous_comp continuous_sqrt
  convert H using 1
  ext n w
  simp only [Function.comp_apply,sqrt_mul (sqrt_nonneg (n:ℝ)),sqrt_sq_eq_abs]

#print axioms gamma_pair_squared_limit
#print axioms fourth_root_transfer

end Asymptotics.Disc2BNBinomSquared
end
