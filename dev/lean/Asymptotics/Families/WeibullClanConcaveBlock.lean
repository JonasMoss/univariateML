module

public import Asymptotics.Families.WeibullClanLaw
public import Asymptotics.Families.NIGQuasiUnimodal
public import Asymptotics.Wald.BlocksEnvelope
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Integral.IntervalIntegral.Basic

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory Real
open scoped ENNReal

namespace Asymptotics.WeibullClan

/-- A normalized log-concave density has a parameter-free pair envelope.
The reflected chord lets us avoid choosing the mode or bounding the scale. -/
theorem concave_log_pair_bound {L : ℝ → ℝ} (hc : ConcaveOn ℝ univ L)
    (hcont : Continuous L) (hi : Integrable (fun t ↦ exp (L t)))
    (hn : (∫ t, exp (L t))=1) {x y : ℝ} (hxy : x<y) :
    L x+L y≤ -2*log (y-x) := by
  let m := (L x+L y)/2
  have hchord (t : ℝ) (ht : t∈Icc x y) :
      L x+L y≤L t+L (x+y-t) := by
    let a := (y-t)/(y-x)
    let b := (t-x)/(y-x)
    have ha : 0≤a := div_nonneg (sub_nonneg.mpr ht.2) (sub_pos.mpr hxy).le
    have hb : 0≤b := div_nonneg (sub_nonneg.mpr ht.1) (sub_pos.mpr hxy).le
    have hab : a+b=1 := by unfold a b; field_simp; ring
    have h₁ := hc.2 (mem_univ x) (mem_univ y) ha hb hab
    have h₂ := hc.2 (mem_univ x) (mem_univ y) hb ha (by linarith : b+a=1)
    simp only [smul_eq_mul] at h₁ h₂
    have hval : a*x+b*y=t := by unfold a b; field_simp; ring
    have href : b*x+a*y=x+y-t := by unfold a b; field_simp; ring
    rw [hval] at h₁
    rw [href] at h₂
    nlinarith only [h₁,h₂,congrArg (fun z : ℝ ↦ z*(L x+L y)) hab]
  have hpoint (t : ℝ) (ht : t∈Icc x y) :
      2*exp m≤exp (L t)+exp (L (x+y-t)) := by
    have h₁ := mul_le_mul_of_nonneg_left (add_one_le_exp (L t-m)) (exp_pos m).le
    have h₂ := mul_le_mul_of_nonneg_left (add_one_le_exp (L (x+y-t)-m)) (exp_pos m).le
    rw [← exp_add,show m+(L t-m)=L t by ring] at h₁
    rw [← exp_add,show m+(L (x+y-t)-m)=L (x+y-t) by ring] at h₂
    have h := mul_le_mul_of_nonneg_left (hchord t ht) (exp_pos m).le
    dsimp [m] at h₁ h₂ h ⊢
    linarith only [h₁,h₂,h]
  have h₁ : IntervalIntegrable (fun t ↦ exp (L t)) volume x y := hi.intervalIntegrable
  have h₂ : IntervalIntegrable (fun t ↦ exp (L (x+y-t))) volume x y := by
    apply Continuous.intervalIntegrable
    fun_prop
  have h := intervalIntegral.integral_mono_on hxy.le intervalIntegrable_const (h₁.add h₂) hpoint
  rw [intervalIntegral.integral_const,smul_eq_mul,intervalIntegral.integral_add h₁ h₂,
    intervalIntegral.integral_comp_sub_left (fun t ↦ exp (L t)) (x+y)] at h
  rw [show x+y-y=x by ring,show x+y-x=y by ring] at h
  have hm : (∫ t in x..y, exp (L t))≤1 := by
    rw [intervalIntegral.integral_of_le hxy.le,← hn]
    exact setIntegral_le_integral hi (ae_of_all _ fun _ ↦ (exp_pos _).le)
  have hmul : (y-x)*exp m≤1 := by linarith
  have hlog := log_le_log (mul_pos (sub_pos.mpr hxy) (exp_pos m)) hmul
  rw [log_mul (sub_ne_zero.mpr hxy.ne') (exp_pos _).ne',log_exp,log_one] at hlog
  dsimp [m] at hlog
  linarith

theorem concave_log_pair_spike {L : ℝ → ℝ} (hc : ConcaveOn ℝ univ L)
    (hcont : Continuous L) (hi : Integrable (fun t ↦ exp (L t)))
    (hn : (∫ t, exp (L t))=1) {x y : ℝ} (hxy : x≠y) :
    L x+L y≤2*GenGamma.spike (y-x) := by
  rcases lt_or_gt_of_ne hxy with h|h
  · exact (concave_log_pair_bound hc hcont hi hn h).trans (by
      unfold GenGamma.spike
      linarith [le_max_right 0 (-log (y-x))])
  · have H := concave_log_pair_bound hc hcont hi hn h
    rw [add_comm] at H
    apply H.trans
    unfold GenGamma.spike
    rw [show y-x=-(x-y) by ring,log_neg_eq_log]
    linarith [le_max_right 0 (-log (x-y))]

/-- Summing pair envelopes over all ordered pairs gives a global bound
per observation that does not increase artificially with the block size. -/
theorem concave_log_block_bound {L : ℝ → ℝ} (hc : ConcaveOn ℝ univ L)
    (hcont : Continuous L) (hi : Integrable (fun t ↦ exp (L t)))
    (hn : (∫ t, exp (L t))=1) {n : ℕ} (hsize : 2≤n)
    (y : Fin n → ℝ) (hy : Function.Injective y) :
    (∑ i,L (y i))≤ (∑ i : Fin n,∑ j : Fin n,if i=j then 0 else GenGamma.spike (y j-y i))/(n-1:ℕ) := by
  have hpair (i j : Fin n) : (if i=j then 0 else L (y i)+L (y j))≤
      2*(if i=j then 0 else GenGamma.spike (y j-y i)) := by
    by_cases h : i=j
    · simp [h]
    · simp only [if_neg h]
      exact concave_log_pair_spike hc hcont hi hn (fun he ↦ h (hy he))
  have hsum := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦
    Finset.sum_le_sum (s:=Finset.univ) fun j _ ↦ hpair i j)
  simp only [← Finset.mul_sum] at hsum
  have he (i : Fin n) : (∑ j : Fin n, if i=j then 0 else L (y i)+L (y j)) =
      (n:ℝ)*L (y i)+(∑ j,L (y j))-2*L (y i) := by
    calc
      _ = ∑ j : Fin n, ((L (y i)+L (y j))-(if i=j then 2*L (y i) else 0)) := by
        apply Finset.sum_congr rfl
        intro j _
        by_cases h : i=j
        · subst j; simp; ring
        · simp [h]
      _ = _ := by
        simp [Finset.sum_sub_distrib,Finset.sum_add_distrib,eq_comm,nsmul_eq_mul]
  simp only [he,Finset.sum_sub_distrib,Finset.sum_add_distrib,← Finset.mul_sum,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hsum
  have hN : (0:ℝ)<(n-1:ℕ) := by exact_mod_cast (show 0<n-1 by omega)
  apply (le_div_iff₀ hN).mpr
  rw [Nat.cast_sub (by omega : 1≤n),Nat.cast_one]
  linarith

end Asymptotics.WeibullClan
end
