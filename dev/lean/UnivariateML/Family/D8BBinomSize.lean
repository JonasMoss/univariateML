module

public import UnivariateML.Family.D7BBinom
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity

set_option linter.style.header false

/-!
## Deviations

The identifiable size-two branch has the explicit saturated fit and a
unique maximizer. The higher-size curvature tests and general finite
algebraic stationary set are separate claims.
-/

@[expose] public section

open Real Set
open scoped BigOperators

namespace UnivariateML.D8BBinomSize

open BetaBinomial

private noncomputable def mass2 (a b : ℝ) (j : ℕ) : ℝ :=
  (if j = 0 then b*(b+1) else if j = 1 then 2*a*b else a*(a+1)) / ((a+b)*(a+b+1))

private theorem mass2_pos {a b : ℝ} (ha : 0 < a) (hb : 0 < b) (j : ℕ) :
    0 < mass2 a b j := by unfold mass2; split_ifs <;> positivity

private theorem mass2_sum {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    ∑ j ∈ Finset.range 3, mass2 a b j = 1 := by
  norm_num [Finset.sum_range_succ,mass2]
  field_simp [(add_pos ha hb).ne', (show 0 < a+b+1 by positivity).ne']
  <;> ring

private theorem mass2_moments {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    mass2 a b 1/2+mass2 a b 2 = a/(a+b) ∧
      mass2 a b 1 = 2*(a/(a+b))*(1-a/(a+b))*((a+b)/(a+b+1)) := by
  constructor <;> norm_num [mass2] <;>
    field_simp [(add_pos ha hb).ne', (show 0 < a+b+1 by positivity).ne'] <;> ring

private theorem mass2_log (j : ℕ) (hj : j ≤ 2) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    log (mass2 a b j) =
      log ((2 : ℕ).choose j) + risingLog j a + risingLog (2-j) b - risingLog 2 (a+b) := by
  have hab : a+b ≠ 0 := (add_pos ha hb).ne'
  have h₂ : a+b+1 ≠ 0 := by positivity
  interval_cases j <;>
    norm_num [mass2,risingLog,Finset.sum_range_succ, Nat.choose] <;>
    rw [Real.log_div (by positivity) (by positivity), Real.log_mul hab h₂,
      Real.log_mul (by positivity) (by positivity)]
  rw [Real.log_mul (by norm_num : (2 : ℝ) ≠ 0) ha.ne']

/-- At size two, sufficient and necessary conditions for a finite maximum
are a positive frequency at one and strict excess variance. The formula
restores the unique positive shapes on the attained branch. -/
theorem size_two_maximizers {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) (hx : ∀ i, x i ≤ 2) :
    let p := proportion 2 x
    let w := ((Finset.univ.filter fun i ↦ x i = 1).card : ℝ)/n
    let t := w/(2*p*(1-p)-w)
    let L := fun q : ℝ × ℝ ↦ logLik 2 x q.1 q.2
    ((∃ q ∈ domain, IsMaxOn L domain q) ↔ 0 < w ∧ w < 2*p*(1-p)) ∧
    (∀ q ∈ domain, IsMaxOn L domain q ↔
      0 < w ∧ w < 2*p*(1-p) ∧ q = (p*t,(1-p)*t)) := by
  classical
  intro p w t L
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let f (j : ℕ) := ((Finset.univ.filter fun i ↦ x i = j).card : ℝ)/n
  have fold (g : ℕ → ℝ) :
      ∑ j ∈ Finset.range 3, f j*g j = (∑ i, g (x i))/n := by
    have hmap : ∀ i ∈ (Finset.univ : Finset (Fin n)), x i ∈ Finset.range 3 :=
      fun i _ ↦ Finset.mem_range.mpr (Nat.lt_succ_of_le (hx i))
    have he := Finset.sum_fiberwise_of_maps_to' hmap g
    simp only [Finset.sum_const,nsmul_eq_mul] at he
    rw [← he,Finset.sum_div]
    exact Finset.sum_congr rfl fun j _ ↦ by dsimp [f]; ring
  have hS : f 0+f 1+f 2 = 1 := by
    simpa [Finset.sum_range_succ,hn'.ne'] using fold (fun _ ↦ 1)
  have hM : f 1+2*f 2 = 2*p := by
    have H := fold (fun j ↦ (j : ℝ))
    norm_num [Finset.sum_range_succ] at H
    dsimp [p,proportion,mean,countSum]
    linarith only [H]
  have hF : f 1 = w := rfl
  have hS2 : squareSum x/n = f 1+4*f 2 := by
    have H := fold (fun j ↦ (j : ℝ)^2)
    norm_num [Finset.sum_range_succ] at H
    unfold squareSum
    linarith only [H]
  have hm : mean x = 2*p := by dsimp [p,proportion]; ring
  have hv : variance x = 4*p*(1-p)-w := by
    unfold variance
    simp_rw [sub_sq, Finset.sum_add_distrib,Finset.sum_sub_distrib,
      ← Finset.sum_mul, ← Finset.mul_sum]
    simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    have hs : (∑ i, (x i : ℝ)) = (n : ℝ)*mean x := by
      dsimp [mean,countSum]
      field_simp
    rw [hs,hm]
    have he : ∑ i, ((x i : ℝ))^2 = n*(f 1+4*f 2) := by
      rw [← hS2,squareSum]
      field_simp
    rw [he]
    field_simp [hn'.ne']
    nlinarith only [hM,hF]
  have hi : (∃ i, 0 < x i ∧ x i < 2) ↔ 0 < w := by
    dsimp [w]
    rw [div_pos_iff_of_pos_right hn', Nat.cast_pos, Finset.card_pos]
    constructor
    · rintro ⟨i,hi⟩
      exact ⟨i,Finset.mem_filter.mpr ⟨Finset.mem_univ _,by omega⟩⟩
    · rintro ⟨i,hi⟩
      have H := (Finset.mem_filter.mp hi).2
      exact ⟨i,by omega⟩
  have crit : (∃ q ∈ domain, IsMaxOn L domain q) ↔ 0 < w ∧ w < 2*p*(1-p) := by
    rw [(D7BBinom.held_size_criterion hn x hx).1,hi,hv]
    norm_num
    intro _
    change (2*p*(1-p) < 4*p*(1-p)-w) ↔ w < 2*p*(1-p)
    constructor <;> intro h <;> linarith only [h]
  refine ⟨crit,fun q hq ↦ ?_⟩
  by_cases hc : 0 < w ∧ w < 2*p*(1-p)
  · have hp : 0 < p := by
      have hf2 : 0 ≤ f 2 := by dsimp [f]; positivity
      nlinarith only [hM,hF,hc.1,hf2]
    have hqP : 0 < 1-p := by
      by_contra! H
      nlinarith only [mul_nonpos_of_nonneg_of_nonpos hp.le H,hc.1,hc.2]
    have ht : 0 < t := div_pos hc.1 (sub_pos.mpr hc.2)
    let z : ℝ × ℝ := (p*t,(1-p)*t)
    have hz : z ∈ domain := ⟨mul_pos hp ht,mul_pos hqP ht⟩
    have hzsum : z.1+z.2 = t := by dsimp [z]; ring
    have hzp : z.1/(z.1+z.2) = p := by rw [hzsum]; exact mul_div_cancel_right₀ _ ht.ne'
    have hw0 : 0 < f 0 := by
      nlinarith only [hS,hM,hF,hc.2,sq_nonneg (1-p)]
    have hw2 : 0 < f 2 := by
      nlinarith only [hM,hF,hc.2,sq_nonneg p]
    have hmass1 : mass2 z.1 z.2 1 = w := by
      rw [(mass2_moments hz.1 hz.2).2,hzp,hzsum]
      dsimp [t]
      have d := sub_pos.mpr hc.2
      have H : w/(2*p*(1-p)-w)+1 = (2*p*(1-p))/(2*p*(1-p)-w) := by
        field_simp [d.ne']
        ring
      rw [H]
      field_simp [d.ne', hp.ne', hqP.ne']
    have hmass2 : mass2 z.1 z.2 2 = f 2 := by
      have H := (mass2_moments hz.1 hz.2).1
      rw [hmass1,hzp] at H
      linarith only [H,hM,hF]
    have hm0 := mass2_sum hz.1 hz.2
    norm_num [Finset.sum_range_succ] at hm0
    rw [hmass1,hmass2] at hm0
    have hmass0 : mass2 z.1 z.2 0 = f 0 := by linarith only [hm0,hS,hF]
    have hzmatch (j : ℕ) (hj : j ∈ Finset.range 3) : mass2 z.1 z.2 j = f j := by
      have := Finset.mem_range.mp hj
      interval_cases j <;> simp_all
    let F (q : ℝ × ℝ) := ∑ j ∈ Finset.range 3, f j*log (mass2 q.1 q.2 j)
    have hLF {q : ℝ × ℝ} (hq : q ∈ domain) : L q = n*F q := by
      unfold F
      rw [fold]
      change logLik 2 x q.1 q.2 = n*((∑ i, log (mass2 q.1 q.2 (x i)))/n)
      rw [mul_comm,div_mul_cancel₀ _ hn'.ne']
      simp_rw [mass2_log _ (hx _) hq.1 hq.2]
      rfl
    have hpF (j : ℕ) (hj : j ∈ Finset.range 3) : 0 < f j :=
      hzmatch j hj ▸ mass2_pos hz.1 hz.2 j
    have hterm {q : ℝ × ℝ} (hq : q ∈ domain) (j : ℕ) (hj : j ∈ Finset.range 3) :
        f j*log (mass2 q.1 q.2 j)-f j*log (mass2 z.1 z.2 j) ≤
          mass2 q.1 q.2 j - f j := by
      have H := Real.log_le_sub_one_of_pos (div_pos (mass2_pos hq.1 hq.2 j) (hpF j hj))
      rw [log_div (mass2_pos hq.1 hq.2 j).ne' (hpF j hj).ne'] at H
      rw [hzmatch j hj]
      have H' := mul_le_mul_of_nonneg_left H (hpF j hj).le
      rw [show f j*(mass2 q.1 q.2 j/f j-1) = mass2 q.1 q.2 j-f j by
        field_simp [(hpF j hj).ne']] at H'
      linarith only [H']
    have comp {q : ℝ × ℝ} (hq : q ∈ domain) : F q ≤ F z := by
      have H := Finset.sum_le_sum (hterm hq)
      simp only [Finset.sum_sub_distrib,mass2_sum hq.1 hq.2] at H
      have H' : (∑ j ∈ Finset.range 3, f j) = 1 := by simpa [Finset.sum_range_succ] using hS
      rw [H',sub_self] at H
      exact sub_nonpos.mp H
    have fit : IsMaxOn L domain z := by
      intro r hr
      change L r ≤ L z
      rw [hLF hr,hLF hz]
      exact mul_le_mul_of_nonneg_left (comp hr) hn'.le
    refine ⟨fun h ↦ ⟨hc.1,hc.2,?_⟩,fun ⟨_,_,he⟩ ↦ he.symm ▸ fit⟩
    have he : F q = F z := le_antisymm (comp hq) (by
      have H : L z ≤ L q := h hz
      rw [hLF hz,hLF hq] at H
      exact (mul_le_mul_iff_of_pos_left hn').mp H)
    have match_q (j : ℕ) (hj : j ∈ Finset.range 3) : mass2 q.1 q.2 j = f j := by
      by_contra hnq
      have H := Real.log_lt_sub_one_of_pos (div_pos (mass2_pos hq.1 hq.2 j) (hpF j hj))
        (fun h ↦ hnq (by simpa using (div_eq_iff (hpF j hj).ne').mp h))
      rw [log_div (mass2_pos hq.1 hq.2 j).ne' (hpF j hj).ne'] at H
      have H' := mul_lt_mul_of_pos_left H (hpF j hj)
      rw [show f j*(mass2 q.1 q.2 j/f j-1) = mass2 q.1 q.2 j-f j by
        field_simp [(hpF j hj).ne']] at H'
      have H'' : f j*log (mass2 q.1 q.2 j)-f j*log (mass2 z.1 z.2 j) <
          mass2 q.1 q.2 j-f j := by rw [hzmatch j hj]; linarith only [H']
      have Hsum := Finset.sum_lt_sum (fun j hj ↦ hterm hq j hj) ⟨j,hj,H''⟩
      have hsumf : (∑ j ∈ Finset.range 3, f j) = 1 := by simpa [Finset.sum_range_succ] using hS
      simp only [Finset.sum_sub_distrib,mass2_sum hq.1 hq.2,hsumf,sub_self] at Hsum
      exact (sub_neg.mp Hsum).ne he
    have hq' : q.1/(q.1+q.2) = p := by
      rw [← (mass2_moments hq.1 hq.2).1,match_q 1 (by decide),match_q 2 (by decide)]
      linarith only [hM]
    have ht' : q.1+q.2 = t := by
      have H := (mass2_moments hq.1 hq.2).2
      rw [match_q 1 (by decide),hF,hq'] at H
      unfold t
      have hs : 0 < q.1+q.2+1 := add_pos (add_pos hq.1 hq.2) one_pos
      have he := (eq_div_iff hs.ne').mp (by simpa [mul_div_assoc] using H :
        w = (2*p*(1-p)*(q.1+q.2))/(q.1+q.2+1))
      exact (eq_div_iff (sub_pos.mpr hc.2).ne').mpr (by nlinarith only [he])
    have hA := (div_eq_iff (add_pos hq.1 hq.2).ne').mp hq'
    rw [ht'] at hA
    exact Prod.ext hA (by change q.2 = (1-p)*t; nlinarith only [ht',hA])
  · exact ⟨fun H ↦ (hc (crit.mp ⟨q,hq,H⟩)).elim,fun H ↦ (hc ⟨H.1,H.2.1⟩).elim⟩

end UnivariateML.D8BBinomSize
end
