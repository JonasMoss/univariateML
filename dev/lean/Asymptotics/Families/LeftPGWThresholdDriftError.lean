module
public import Asymptotics.Families.LeftPGWThresholdWindowError

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftPGWThresholdDriftError
open LeftPGWThresholdLocal LeftPGWThresholdLinear LeftPGWThresholdDrift
open Twopiece4GedProfilePath PowerLayerExperiment LeftPGWThresholdTruth

theorem exp_diff {x y T : ℝ} (hx : x≤T) (hy : y≤T) :
    |exp x-exp y|≤exp T*|x-y| := by
  have h {u v : ℝ} (huv : u≤v) (hv : v≤T) :
      |exp v-exp u|≤exp T*|v-u| := by
    rw [abs_of_nonneg (sub_nonneg.mpr (exp_le_exp.mpr huv)),abs_of_nonneg (sub_nonneg.mpr huv)]
    have he : exp v-exp u=exp v*(1-exp (u-v)) := by
      rw [mul_sub,mul_one,← exp_add,show v+(u-v)=u by ring]
    rw [he]
    exact (mul_le_mul_of_nonneg_left (show 1-exp (u-v)≤v-u by linarith [add_one_le_exp (u-v)])
      (exp_pos v).le).trans (mul_le_mul_of_nonneg_right (exp_le_exp.mpr hv) (sub_nonneg.mpr huv))
  rcases le_total y x with h1|h1
  · exact h h1 hx
  · rw [abs_sub_comm (exp x),abs_sub_comm x]
    exact h h1 hy

theorem drift_error {n : ℕ} (hn : 0<n) {a k : ℝ} (ha : 0<a) (hk : 0<k) (hK : k≤2*a)
    (y : Fin n→ℝ) (hy : ∀ i,0≤y i) :
    |drift hn y k/((n:ℝ)*a)-1|≤
      2*(|((∑ i, (exp (a*y i)-1))/(n:ℝ))-1|+
      |k-a| *((∑ i,y i*exp (2*a*y i))/(n:ℝ))+
      k*first hn y*((∑ i,exp (2*a*y i))/(n:ℝ)))+|k-a| / a := by
  let M := first hn y
  have hm : 0≤M := by obtain ⟨i,hi⟩ := first_witness hn y; unfold M; rw [hi]; exact hy i
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let A := (∑ i, (exp (k*(y i-M))-1))/(n:ℝ)
  let B := (∑ i, (exp (a*y i)-1))/(n:ℝ)
  let C := (∑ i,y i*exp (2*a*y i))/(n:ℝ)
  let E := (∑ i,exp (2*a*y i))/(n:ℝ)
  have h : |A-B|≤|k-a| *C+k*M*E := by
    unfold A B C E
    rw [← sub_div,abs_div,abs_of_pos hnR,← Finset.sum_sub_distrib]
    apply (div_le_div_of_nonneg_right (Finset.abs_sum_le_sum_abs _ _) hnR.le).trans
    calc
      _ ≤ (∑ i,exp (2*a*y i)*(|k-a| *y i+k*M))/(n:ℝ) := by
        apply div_le_div_of_nonneg_right _ hnR.le
        apply Finset.sum_le_sum
        intro i _
        have hx : k*(y i-M)≤2*a*y i := (mul_le_mul_of_nonneg_left (sub_le_self _ hm) hk.le).trans
          (mul_le_mul_of_nonneg_right hK (hy i))
        have hY : a*y i≤2*a*y i := mul_le_mul_of_nonneg_right (by linarith) (hy i)
        rw [sub_sub_sub_cancel_right]
        apply (exp_diff hx hY).trans
        apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
        rw [show k*(y i-M)-a*y i=(k-a)*y i-k*M by ring]
        apply (abs_sub _ _).trans_eq
        rw [abs_mul,abs_of_nonneg (hy i),abs_of_nonneg (mul_nonneg hk.le hm)]
      _ = _ := by
        simp_rw [mul_add]
        rw [Finset.sum_add_distrib,add_div]
        simp_rw [show ∀ i : Fin n,exp (2*a*y i)*(|k-a| *y i)=|k-a| *(y i*exp (2*a*y i)) by intro i; ring,
          show ∀ i : Fin n,exp (2*a*y i)*(k*M)=k*M*exp (2*a*y i) by intro i; ring,
          ← Finset.mul_sum]
        ring
  have hA : drift hn y k/((n:ℝ)*a)-1=k/a*(A-B+(B-1))+(k-a)/a := by
    unfold drift A B M
    field_simp [ha.ne',hnR.ne']
    ring
  rw [hA]
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_of_nonneg (div_nonneg hk.le ha.le),abs_div,abs_of_pos ha]
  change _≤2*(|B-1|+|k-a| *C+k*M*E)+|k-a| / a
  have hr : k/a≤2 := (div_le_iff₀ ha).mpr (by linarith)
  have hh := (abs_add_le (A-B) (B-1)).trans (add_le_add_left h _)
  have hU := mul_le_mul hr hh (abs_nonneg _) (by norm_num : (0:ℝ)≤2)
  linarith only [hU]

#print axioms drift_error
end Asymptotics.LeftPGWThresholdDriftError
