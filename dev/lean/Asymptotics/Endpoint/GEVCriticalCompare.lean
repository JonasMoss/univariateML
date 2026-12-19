module

public import Asymptotics.Endpoint.GEVLocalization
public import Asymptotics.Endpoint.GEVCompare
public import Asymptotics.Endpoint.GEVCross
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.Endpoint.GEV
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Mixed-rate localization at the critical shape: no single observation is
near the oracle endpoint, but the inverse-square mass is of order `r^2`. -/
theorem critical_hybrid_localization {n : ℕ} (hn : 0 < n) (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) (hfeas : ∀ q ∈ K, 0 < q.2.2 ∧ ∀ i < n, 0 < q.1+d i)
    {r c R ε η k : ℝ} (hr : 0 < r) (hc : 0 < c) (hR : 0 < R) (hε : 0 < ε)
    (h η0 : Param) (hh : h ∈ K) (hm : η0 ∈ K)
    (hmax : (∑ i ∈ Finset.range n,localLog (d i) h) ≤ ∑ i ∈ Finset.range n,localLog (d i) η0)
    (hcurv : ∀ q ∈ K, ∀ p : Param,
      c*((∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) ≤
        ∑ i ∈ Finset.range n,lineCurvature (d i) q p)
    (hk : 0 < k)
    (hhR : r*|h.1| ≤ R)
    (hclear : ∀ i < n, (R+ε)/r ≤ d i)
    (hcrit : k*r^2/2 ≤ ∑ i ∈ Finset.range n,(d i)⁻¹^2)
    (hscore : ∀ p : Param, |∑ i ∈ Finset.range n,lineScore (d i) h p 0| ≤
      η*mixedNorm r (Real.sqrt n) p)
    (hsmall : η*ε < c*ε^2/(2*max 1 (8/k))) :
    mixedNorm r (Real.sqrt n) (η0-h) < ε := by
  refine hybrid_localization_of hn d K hK hfeas (L := max 1 (8/k)) hr hc hε (le_max_left _ _)
    h η0 hh hm hmax hcurv ?_ hscore hsmall
  intro q hq hq1
  let Q := ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2
  have hsum : (∑ i ∈ Finset.range n,(d i)⁻¹^2) ≤ 4*Q := by
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i hi
    have hi' := Finset.mem_range.mp hi
    have hd : 0<d i := (div_pos (by positivity : 0<R+ε) hr).trans_le (hclear i hi')
    have hqpos := (hfeas q hq).2 i hi'
    have hgap : q.1≤d i := by
      have h₁ := mul_le_mul_of_nonneg_left (le_abs_self h.1) hr.le
      have h₃ := (div_le_iff₀ hr).mp (hclear i hi')
      apply le_of_mul_le_mul_left (a:=r) _ hr
      nlinarith only [h₁,h₃,hhR,hq1]
    have hinv := (inv_le_inv₀ (show 0<2*d i by positivity) hqpos).mpr (by linarith only [hgap])
    have hs := pow_le_pow_left₀ (inv_nonneg.mpr (show 0≤2*d i by positivity)) hinv 2
    have he : 4*((2*d i)⁻¹)^2=(d i)⁻¹^2 := by field_simp [hd.ne']; ring
    rw [← he]
    exact mul_le_mul_of_nonneg_left hs (by norm_num)
  have hQ' : k*r^2/8≤Q := by linarith only [hcrit,hsum]
  have hL : 0 < max 1 (8/k) := zero_lt_one.trans_le (le_max_left _ _)
  have hh' : 1/max 1 (8/k)≤k/8 := by
    have h := (div_le_iff₀ hk).mp (le_max_right 1 (8/k))
    apply (div_le_iff₀ hL).mpr
    nlinarith only [h]
  have hh := mul_le_mul_of_nonneg_right hh' (sq_nonneg r)
  calc
    _ = (1/max 1 (8/k))*r^2 := by ring
    _ ≤ _ := by nlinarith only [hh,hQ']


end Asymptotics.Endpoint.GEV
end
