module

public import UnivariateML.Family.AE10TukeyLambda
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Balanced samples at two real levels

For equal multiplicities the uniform on the observed range is the unique
all-free Tukey lambda maximum. The pair bound holds throughout the fitted
shape interval below one, including its lower endpoint.
-/

public section
namespace UnivariateML.TukeyBalanced
open Set LocScaleTukeyLambda AE1TukeyLambda AE10TukeyLambda TLHeldScale

variable {n : ℕ} {x : Fin n → ℝ}

private theorem uniform_value {k : ℝ} (hk : k = 1 ∨ k = 2) (s : ℝ)
    (q : ℝ × (Fin n → ℝ)) : graphLikelihood k s q = (k/2/s)^n := by
  simp [graphLikelihood,fun p ↦ uniform_weight p hk,div_pow]

/-- A pairing certificate is enough, independently of any rounding test. -/
theorem paired {p : Fin n → Fin n} {m d : ℝ}
    (hn : 0 < n) (pos : 0 < d) (inv : Function.Involutive p)
    (ends : ∀ i, (x i = m-d ∧ x (p i) = m+d) ∨ (x i = m+d ∧ x (p i) = m-d)) :
    ∃ r, (m,r) ∈ graph x 1 d ∧
      ∀ l ∈ Icc (-1 : ℝ) 1, ∀ t > (0 : ℝ), ∀ z q, (z,q) ∈ graph x l t →
        (z,t,l) ≠ (m,d,1) →
        graphLikelihood l t (z,q) < graphLikelihood 1 d (m,r) := by
  have cover (i) : |x i - m| ≤ d := by
    rw [abs_le]
    rcases ends i with h|h <;> constructor <;> linarith [h.1]
  obtain ⟨r,hr⟩ := (uniform_compatible pos).mpr cover
  refine ⟨r,hr,fun l hl t ht z q hq ne ↦ ?_⟩
  rw [uniform_value (Or.inl rfl)]
  rcases hl.2.eq_or_lt with rfl|hlt
  · have support := (uniform_compatible ht).mp ⟨q,hq⟩
    let i : Fin n := ⟨0,hn⟩
    have a := abs_le.mp (support i)
    have b := abs_le.mp (support (p i))
    have lt : d < t := by
      by_contra! bad
      apply ne
      rcases ends i with h|h <;> ext <;> linarith [h.1,h.2]
    rw [uniform_value (Or.inl rfl)]
    exact pow_lt_pow_left₀ (div_lt_div_of_pos_left (by norm_num) pos lt)
      (by positivity) hn.ne'
  let f (i : Fin n) := weight l (q i) / t
  let c : ℝ := 1/2/d
  have cp : 0 < c := by unfold c; positivity
  have ordered (i j : Fin n) (a : x i = m-d) (b : x j = m+d) :
      0 ≤ f i ∧ 0 ≤ f j ∧ f i * f j < c^2 := by
    have h := pair_lt hl.1 hlt ht hq (i := i) (j := j) (by linarith)
    rw [show 1 / (x j - x i) = c by
      rw [a,b,show m+d-(m-d) = 2*d by ring]; unfold c; rw [div_div]] at h
    exact h
  have bound (i) : 0 ≤ f i ∧ f i * f (p i) < c^2 := by
    rcases ends i with h|h
    · have a := ordered i (p i) h.1 h.2
      exact ⟨a.1,a.2.2⟩
    have a := ordered (p i) i h.2 h.1
    exact ⟨a.2.1,by rw [mul_comm]; exact a.2.2⟩
  change (∏ i, f i) < c^n
  by_cases zero : ∃ i, f i = 0
  · obtain ⟨i,hi⟩ := zero
    rw [Finset.prod_eq_zero (Finset.mem_univ i) hi]
    exact pow_pos cp _
  have fp (i) := lt_of_le_of_ne (bound i).1 (fun e ↦ zero ⟨i,e.symm⟩)
  let e : Equiv.Perm (Fin n) := ⟨p,p,inv,inv⟩
  have cmp : (∏ i, f i * f (e i)) < ∏ _ : Fin n, c^2 :=
    Finset.prod_lt_prod_of_nonempty₀ (fun i _ ↦ mul_pos (fp i) (fp (e i)))
      (fun i _ ↦ (bound i).2) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  rw [Finset.prod_mul_distrib,Equiv.prod_comp e f,← sq,Finset.prod_const,Finset.card_univ,
    Fintype.card_fin,← pow_mul,mul_comm, pow_mul] at cmp
  exact (sq_lt_sq₀ (Finset.prod_nonneg (fun i _ ↦ (bound i).1)) (pow_pos cp n).le).mp cmp
/-- Equal counts at two distinct levels force the unique fitted parameter
triple to be the midrange, half-range and shape one. -/
theorem balanced {a b : ℝ} (hn : 0 < n) (hab : a < b)
    (levels : ∀ i, x i = a ∨ x i = b)
    (counts : Nat.card {i // x i = a} = Nat.card {i // x i = b}) :
    ∃ r, ((a+b)/2,r) ∈ graph x 1 ((b-a)/2) ∧
      ∀ l ∈ Icc (-1 : ℝ) 1, ∀ t > (0 : ℝ), ∀ z q, (z,q) ∈ graph x l t →
        (z,t,l) ≠ ((a+b)/2,(b-a)/2,1) →
        graphLikelihood l t (z,q) < graphLikelihood 1 ((b-a)/2) ((a+b)/2,r) := by
  classical
  let A (i : Fin n) := x i = a
  have other (i) : ¬ A i ↔ x i = b :=
    ⟨fun h ↦ (levels i).resolve_left h,fun h e ↦ hab.ne (e.symm.trans h)⟩
  let e : {i // A i} ≃ {i // ¬ A i} :=
    (Fintype.equivOfCardEq (show Fintype.card {i // x i = a} = Fintype.card {i // x i = b}
      by simpa only [Nat.card_eq_fintype_card] using counts)).trans
      (Equiv.subtypeEquivRight other).symm
  let p (i : Fin n) : Fin n := if h : A i then e ⟨i,h⟩ else e.symm ⟨i,h⟩
  have left (i : {i // A i}) : p i = e i := by simp [p,i.property]
  have right (i : {i // ¬ A i}) : p i = e.symm i := by simp [p,i.property]
  apply paired (p := p) hn (by linarith)
  · intro i
    by_cases h : A i
    · rw [left ⟨i,h⟩,right,e.symm_apply_apply]
    · rw [right ⟨i,h⟩,left,e.apply_symm_apply]
  · intro i
    rw [show (a+b)/2 - (b-a)/2 = a by ring,show (a+b)/2 + (b-a)/2 = b by ring]
    by_cases h : A i
    · rw [left ⟨i,h⟩]
      exact .inl ⟨h,(other _).mp (e ⟨i,h⟩).property⟩
    · rw [right ⟨i,h⟩]
      exact .inr ⟨(other i).mp h,(e.symm ⟨i,h⟩).property⟩

end UnivariateML.TukeyBalanced
