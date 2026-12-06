module
public import Asymptotics.Families.Twopiece4GedProfilePath
public import Asymptotics.Families.Twopiece4UniformSoftmin

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.Rate2SoftminStability

variable {J : Type*} [Fintype J] [Nonempty J]

noncomputable def firstMark (x : J→ℝ) := Finset.univ.inf' Finset.univ_nonempty x

theorem firstMark_le (x : J→ℝ) (i : J) : firstMark x≤x i :=
  Finset.inf'_le _ (Finset.mem_univ _)

theorem firstMark_witness (x : J→ℝ) : ∃ i,firstMark x=x i := by
  obtain ⟨i,_,hi⟩ := Finset.exists_min_image (Finset.univ:Finset J) x Finset.univ_nonempty
  exact ⟨i,le_antisymm (firstMark_le x i) (Finset.le_inf' _ _ fun j hj ↦ hi j hj)⟩

noncomputable def softmin (x : J→ℝ) (t : ℝ) :=
  if t=0 then firstMark x else -t*log (∑ i,exp (-x i/t))

theorem softmin_zero (x : J→ℝ) : softmin x 0=firstMark x := by simp [softmin]

theorem positive_sum (x : J→ℝ) (t : ℝ) : 0<∑ i,exp (-x i/t) := by
  obtain ⟨i,hi⟩ := firstMark_witness x
  exact (exp_pos _).trans_le (Finset.single_le_sum (fun _ _ ↦ (exp_pos _).le) (Finset.mem_univ i))

/-- Markwise perturbation by at most d perturbs the entire soft
minimum by at most d, uniformly down to and including temperature zero.
Unlike the unnormalized shot-noise sum, the bound is independent of
the number of marks. -/
theorem softmin_lipschitz (x y : J→ℝ) {d t : ℝ} (hd : 0≤d) (ht : 0≤t)
    (hxy : ∀ i,|x i-y i|≤d) :
    |softmin x t-softmin y t|≤d := by
  by_cases hz : t=0
  · rw [hz,softmin_zero,softmin_zero,abs_le]
    obtain ⟨i,hi⟩ := firstMark_witness x
    obtain ⟨j,hj⟩ := firstMark_witness y
    have h1 := firstMark_le x j
    have h2 := firstMark_le y i
    rw [hi,hj] at *
    constructor <;> linarith [(abs_le.mp (hxy i)).1,(abs_le.mp (hxy j)).2]
  · have ht' : 0<t := lt_of_le_of_ne ht (Ne.symm hz)
    let A := ∑ i,exp (-x i/t)
    let B := ∑ i,exp (-y i/t)
    have hA : 0<A := positive_sum x t
    have hB : 0<B := positive_sum y t
    have hAB : A≤exp (d/t)*B := by
      unfold A B
      rw [Finset.mul_sum]
      apply Finset.sum_le_sum
      intro i _
      rw [←exp_add]
      apply exp_le_exp.mpr
      rw [←add_div]
      exact div_le_div_of_nonneg_right (by linarith [(abs_le.mp (hxy i)).1]) ht
    have hBA : B≤exp (d/t)*A := by
      unfold A B
      rw [Finset.mul_sum]
      apply Finset.sum_le_sum
      intro i _
      rw [←exp_add]
      apply exp_le_exp.mpr
      rw [←add_div]
      exact div_le_div_of_nonneg_right (by linarith [(abs_le.mp (hxy i)).2]) ht
    have h1 := log_le_log hA hAB
    have h2 := log_le_log hB hBA
    rw [log_mul (exp_pos _).ne' hB.ne',log_exp] at h1
    rw [log_mul (exp_pos _).ne' hA.ne',log_exp] at h2
    have h3 := mul_le_mul_of_nonneg_left h1 ht
    have h4 := mul_le_mul_of_nonneg_left h2 ht
    have hdt : t*(d/t)=d := by field_simp [ht'.ne']
    rw [mul_add,hdt] at h3 h4
    rw [softmin,softmin,ite_eq_right hz,ite_eq_right hz]
    change |-t*log A- -t*log B|≤d
    exact abs_le.mpr ⟨by linarith,by linarith⟩

/-- The normalized form remains continuous at the hard face. -/
theorem softmin_normalized (x : J→ℝ) {t : ℝ} (ht : 0<t) :
    softmin x t=firstMark x-t*log (∑ i,exp ((firstMark x-x i)/t)) := by
  let S := ∑ i,exp ((firstMark x-x i)/t)
  have hS : 0<S := by
    obtain ⟨i,hi⟩ := firstMark_witness x
    exact (exp_pos _).trans_le (Finset.single_le_sum (fun _ _ ↦ (exp_pos _).le) (Finset.mem_univ i))
  have he : (∑ i,exp (-x i/t))=exp (-firstMark x/t)*S := by
    unfold S
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i _
    rw [←exp_add]
    congr 1
    ring
  rw [softmin,ite_eq_right ht.ne',he,log_mul (exp_pos _).ne' hS.ne',log_exp]
  field_simp [ht.ne']
  dsimp [S]
  ring

theorem normalized_sum_bounds (x : J→ℝ) {t : ℝ} (ht : 0≤t) :
    1≤(∑ i,exp ((firstMark x-x i)/t)) ∧
    (∑ i,exp ((firstMark x-x i)/t))≤Fintype.card J := by
  obtain ⟨i,hi⟩ := firstMark_witness x
  constructor
  · have h0 : exp ((firstMark x-x i)/t)=1 := by simp [hi]
    rw [←h0]
    exact Finset.single_le_sum (f:=fun j ↦ exp ((firstMark x-x j)/t)) (fun _ _ ↦ (exp_pos _).le) (Finset.mem_univ i)
  · calc
      _ ≤ ∑ _ : J,(1:ℝ) := Finset.sum_le_sum fun i _ ↦
        exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (firstMark_le x i)) ht)
      _ = _ := by simp

theorem softmin_bounds (x : J→ℝ) {t : ℝ} (ht : 0≤t) :
    firstMark x-t*log (Fintype.card J)≤softmin x t ∧ softmin x t≤firstMark x := by
  rcases ht.eq_or_lt with h0|hp
  · simp [←h0,softmin_zero]
  · rw [softmin_normalized x hp]
    obtain ⟨h1,h2⟩ := normalized_sum_bounds x hp.le
    constructor
    · exact sub_le_sub_left (mul_le_mul_of_nonneg_left
        (log_le_log (by linarith) h2) hp.le) _
    · exact sub_le_self _ (mul_nonneg hp.le (log_nonneg h1))

#print axioms softmin_lipschitz
#print axioms softmin_bounds
end Asymptotics.Rate2SoftminStability
