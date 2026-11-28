module

public import UnivariateML.Family.Base8bCMB

import Mathlib.Data.Nat.Factorization.Defs
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Capped Conway–Maxwell–binomial maximizing sets

## Deviations

The saturation comparison uses normalized empirical frequencies and the
positive-odds chart. The rational comparison proves mathematical
characterizations of height and prime-exponent equality.
-/

@[expose] public section

namespace UnivariateML.D7CMB

open Set Real Discrete3CMB Discrete4CMB Base8bCMB
open scoped BigOperators

/-- The complete maximizing set at rational dispersion is determined by
algebraic heights on the capped size range. At zero dispersion only the
smallest compatible size can win on data containing a positive count.
At a real dispersion in (0,1), the specified histogram has a size tie. -/
theorem held_dispersion_maximizers {B n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let S : Set ℕ := {N | N ≤ B ∧ ∀ i, x i ≤ N}
    let D : Set (ℕ × ℝ) := {q | q.1 ∈ S ∧ q.2 ∈ Icc 0 1}
    let L := fun ν (q : ℕ × ℝ) ↦ sizeLikelihood x q.1 q.2 ν
    S.Finite ∧
    (∀ (d : ℕ), 0 < d → ∀ a : ℤ, ∃ H : ℕ → ℝ,
      (∀ N ∈ S, IsAlgebraic ℚ (H N) ∧
        (∃ p ∈ Icc 0 1, L ((a : ℝ)/d) (N,p) = H N) ∧
        ∀ p ∈ Icc 0 1, L ((a : ℝ)/d) (N,p) ≤ H N) ∧
      ∀ q ∈ D, IsMaxOn (L ((a : ℝ)/d)) D q ↔
        L ((a : ℝ)/d) q = H q.1 ∧ ∀ N ∈ S, H N ≤ H q.1) ∧
    (∀ (d : ℕ), 0 < d → ∀ (a : ℤ) (N : ℕ), N ∈ S →
      (∃ i, 0 < x i) → (∃ i, x i < N) →
      let ν := (a : ℝ)/d
      let w := fun k : Fin (N+1) ↦ exp (ν*height N k)
      let μ := (∑ i, (x i : ℝ))/n
      ∃ r > 0, IsAlgebraic ℚ r ∧
        (∑ k, ((k.val : ℝ)-μ)*w k*r^k.val) = 0 ∧
        ∀ p ∈ Icc (0 : ℝ) 1,
          IsMaxOn (fun q ↦ L ν (N,q)) (Icc 0 1) p ↔ p = r/(1+r)) ∧
    (∀ c : ℕ, c ≤ B → (∀ i, x i = c) → ∀ ν : ℝ, ∀ q ∈ D,
      IsMaxOn (L ν) D q ↔
        (q.1 = 0 ∧ c = 0) ∨ (q.2 = 0 ∧ c = 0) ∨ (q.2 = 1 ∧ q.1 = c)) ∧
    ((∀ i, x i ≤ B) → (∃ i, 0 < x i) →
      (∃ q ∈ D, IsMaxOn (L 0) D q) ∧
      ∀ q ∈ D, IsMaxOn (L 0) D q → q.1 = Finset.univ.sup x) ∧
    (∀ hB : 38 ≤ B,
      let y : Fin 3 → ℕ := ![7,8,13]
      let E : Set (ℕ × ℝ) := {q | q.1 ≤ B ∧ (∀ i, y i ≤ q.1) ∧ q.2 ∈ Icc 0 1}
      let F := fun ν (q : ℕ × ℝ) ↦ sizeLikelihood y q.1 q.2 ν
      let H := fun N ν ↦ sSup ((fun p ↦ sizeLikelihood y N p ν) '' Icc 0 1)
      let J := Finset.Icc 14 B
      let hJ : J.Nonempty := ⟨38,Finset.mem_Icc.mpr ⟨by decide,hB⟩⟩
      ∃ ν ∈ Ioo (0 : ℝ) 1,
        IsLeast {v ∈ Icc 0 1 | J.sup' hJ (fun N ↦ H N v) = H 13 v} ν ∧
        ∃ p, ∃ q ∈ E, 13 < q.1 ∧ (13,p) ∈ E ∧
          IsMaxOn (F ν) E (13,p) ∧ IsMaxOn (F ν) E q) := by
  intro S D L
  refine ⟨(Set.finite_Iic B).subset (fun _ h ↦ h.1),
    fun d hd a ↦ rational_dispersion_capped_argmax hn hd a x, ?_, ?_, ?_, ?_⟩
  · intro d hd a N hN h₀ h₁ ν w μ
    obtain ⟨r,hr,hAlg,hroot,_,_,hmax⟩ :=
      rational_dispersion_algebraic_profile hn hd a x hN.2 h₀ h₁
    let y (i : Fin n) : Fin (N+1) := ⟨x i,Nat.lt_succ_of_le (hN.2 i)⟩
    have hN' : 0 < N := by obtain ⟨i,hi⟩ := h₀; exact hi.trans_le (hN.2 i)
    have he : (fun q ↦ L ν (N,q)) = fun q ↦ closedLikelihood y q ν := by
      funext q
      simp [L,sizeLikelihood,hN.2,y]
    have hrp : r/(1+r) ∈ Icc (0 : ℝ) 1 :=
      ⟨by positivity,(div_le_one (by positivity)).mpr (by linarith)⟩
    change IsMaxOn (fun q ↦ L ν (N,q)) (Icc 0 1) (r/(1+r)) at hmax
    rw [he] at hmax
    obtain ⟨p₀,_,hUnique⟩ := (held_dispersion_size hn y ν).2 hN'
    refine ⟨r,hr,hAlg,hroot,fun p hp ↦ ?_⟩
    rw [he]
    exact ⟨fun hm ↦ (hUnique p ⟨hp,hm⟩).trans (hUnique _ ⟨hrp,hmax⟩).symm,
      fun hm ↦ by rw [hm]; exact hmax⟩
  · intro c hc hx ν q hq
    have H := (all_free_constant_maximizers hn hc x hx).2 (q.1,q.2,ν) ⟨hq.1.1,hq.2⟩
    refine ⟨fun h ↦ H.mp ?_, fun h r hr ↦ (H.mpr h) (a := (r.1,r.2,ν)) ⟨hr.1.1,hr.2⟩⟩
    have hfit : (c,1) ∈ D := ⟨⟨hc,fun i ↦ (hx i).le⟩,⟨by norm_num,le_rfl⟩⟩
    have hRef := ((all_free_constant_maximizers hn hc x hx).2 (c,1,ν)
      ⟨hc,⟨by norm_num,le_rfl⟩⟩).mpr (Or.inr (Or.inr ⟨rfl,rfl⟩))
    intro r hr
    exact (hRef hr).trans (h (a := (c,1)) hfit)
  · intro hx hpos
    have he : D = {q : ℕ × ℝ | q.1 ≤ B ∧ (∀ i, x i ≤ q.1) ∧ q.2 ∈ Icc 0 1} := by
      ext q
      exact and_assoc
    rw [he]
    exact ⟨held_dispersion_capped hn x 0 hx, held_zero_dispersion_size_unique hn x hpos⟩
  · exact held_dispersion_exact_tie

/-- Exact saturation at a feasible size with positive frequencies in
every cell. The endpoint ratio determines the odds, and all interior
frequency ratios must agree with the same dispersion. -/
theorem full_support_saturation {M : ℕ} (hM : 0 < M) (f : ℕ → ℝ)
    (hf : ∀ j ≤ M, 0 < f j) {r : ℝ} (hr : 0 < r) (ν : ℝ) :
    let W := fun j : ℕ ↦ r^j * (M.choose j : ℝ)^ν
    (∀ j ≤ M, W j / (∑ k ∈ Finset.range (M+1), W k) =
      f j / (∑ k ∈ Finset.range (M+1), f k)) ↔
      r^M = f M / f 0 ∧
        ∀ j, 0 < j → j < M → (f j / f 0) / r^j = (M.choose j : ℝ)^ν := by
  intro W
  let Z := ∑ k ∈ Finset.range (M+1), W k
  let F := ∑ k ∈ Finset.range (M+1), f k
  have hW (j : ℕ) (hj : j ≤ M) : 0 < W j :=
    mul_pos (pow_pos hr _) (rpow_pos_of_pos (Nat.cast_pos.mpr (Nat.choose_pos hj)) _)
  have hZ : 0 < Z := Finset.sum_pos
    (fun j hj ↦ hW j (Nat.le_of_lt_succ (Finset.mem_range.mp hj))) ⟨0,by simp⟩
  have hF : 0 < F := Finset.sum_pos
    (fun j hj ↦ hf j (Nat.le_of_lt_succ (Finset.mem_range.mp hj))) ⟨0,by simp⟩
  have hf₀ := hf 0 M.zero_le
  have hw₀ : W 0 = 1 := by simp [W]
  have hwM : W M = r^M := by simp [W]
  change (∀ j ≤ M, W j / Z = f j / F) ↔ _
  constructor
  · intro h
    have hzero : F = f 0 * Z := by
      have hz := h 0 M.zero_le
      rw [hw₀, div_eq_div_iff hZ.ne' hF.ne', one_mul] at hz
      exact hz
    have ratio (j : ℕ) (hj : j ≤ M) : W j = f j / f 0 := by
      have he := (div_eq_div_iff hZ.ne' hF.ne').mp (h j hj)
      rw [hzero, ← mul_assoc] at he
      exact (eq_div_iff hf₀.ne').mpr (mul_right_cancel₀ hZ.ne' he)
    refine ⟨hwM ▸ ratio M le_rfl,fun j hj hjM ↦ ?_⟩
    rw [← ratio j hjM.le]
    exact (div_eq_iff (pow_pos hr j).ne').mpr (mul_comm _ _)
  · rintro ⟨hEnd,hInt⟩
    have ratio (j : ℕ) (hj : j ≤ M) : W j = f j / f 0 := by
      rcases eq_or_lt_of_le hj with rfl | hlt
      · exact hwM.trans hEnd
      · rcases Nat.eq_zero_or_pos j with rfl | hpos
        · rw [hw₀,div_self hf₀.ne']
        · exact (mul_comm _ _).trans ((div_eq_iff (pow_pos hr j).ne').mp
            (hInt j hpos hlt)).symm
    have hZF : Z = F / f 0 := by
      unfold Z F
      rw [Finset.sum_div]
      exact Finset.sum_congr rfl
        (fun j hj ↦ ratio j (Nat.le_of_lt_succ (Finset.mem_range.mp hj)))
    intro j hj
    rw [ratio j hj,hZF]
    field_simp [hF.ne',hf₀.ne']

/-- On full support, a saturated profile is the sole free-size winner
in the positive-odds chart. The weights are the normalized empirical
frequencies. A larger size allocates positive mass to unobserved cells. -/
theorem saturated_maximizer {M B : ℕ} (hM : 2 ≤ M) (hB : M ≤ B) (f : ℕ → ℝ)
    (hf : ∀ j ≤ M, 0 < f j) (hSum : ∑ j ∈ Finset.range (M+1), f j = 1)
    {r ν : ℝ} (hr : 0 < r)
    (hEnd : r^M = f M/f 0)
    (hInt : ∀ j, 0 < j → j < M → (f j/f 0)/r^j = (M.choose j : ℝ)^ν) :
    let D : Set (ℕ × ℝ × ℝ) := {q | M ≤ q.1 ∧ q.1 ≤ B ∧ 0 < q.2.1}
    let W := fun (q : ℕ × ℝ × ℝ) (j : ℕ) ↦ q.2.1^j * (q.1.choose j : ℝ)^q.2.2
    let P := fun q j ↦ W q j / (∑ k ∈ Finset.range (q.1+1), W q k)
    let L := fun q ↦ ∑ j ∈ Finset.range (M+1), f j * log (P q j)
    ∀ q ∈ D, IsMaxOn L D q ↔ q = (M,r,ν) := by
  intro D W P L
  let v : ℕ × ℝ × ℝ := (M,r,ν)
  have hv : v ∈ D := ⟨le_rfl,hB,hr⟩
  have hm : 0 < M := by omega
  have hs (j : ℕ) (hj : j ≤ M) : P v j = f j := by
    have he := (full_support_saturation hm f hf hr ν).mpr ⟨hEnd,hInt⟩ j hj
    simpa [P,W,v,hSum] using he
  have hW {q : ℕ × ℝ × ℝ} (hq : q ∈ D) (j : ℕ) (hj : j ≤ q.1) :
      0 < W q j :=
    mul_pos (pow_pos hq.2.2 _) (rpow_pos_of_pos (Nat.cast_pos.mpr (Nat.choose_pos hj)) _)
  have hZ {q : ℕ × ℝ × ℝ} (hq : q ∈ D) :
      0 < ∑ j ∈ Finset.range (q.1+1), W q j :=
    Finset.sum_pos (fun j hj ↦ hW hq j (Nat.le_of_lt_succ (Finset.mem_range.mp hj)))
      ⟨0,by simp⟩
  have hP {q : ℕ × ℝ × ℝ} (hq : q ∈ D) (j : ℕ) (hj : j ≤ q.1) :
      0 < P q j := div_pos (hW hq j hj) (hZ hq)
  have hnorm {q : ℕ × ℝ × ℝ} (hq : q ∈ D) :
      ∑ j ∈ Finset.range (q.1+1), P q j = 1 := by
    unfold P
    rw [← Finset.sum_div, div_self (hZ hq).ne']
  have hmass {q : ℕ × ℝ × ℝ} (hq : q ∈ D) :
      ∑ j ∈ Finset.range (M+1), P q j ≤ 1 := by
    rw [← hnorm hq]
    exact Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_mono (Nat.succ_le_succ hq.1))
      (fun j hj _ ↦ (hP hq j (Nat.le_of_lt_succ (Finset.mem_range.mp hj))).le)
  have hstrict {q : ℕ × ℝ × ℝ} (hq : q ∈ D) (hN : M < q.1) :
      ∑ j ∈ Finset.range (M+1), P q j < 1 := by
    rw [← hnorm hq]
    apply Finset.sum_lt_sum_of_subset (i := M+1) (Finset.range_mono (Nat.succ_le_succ hq.1))
      (Finset.mem_range.mpr (Nat.succ_lt_succ hN)) (by simp) (hP hq _ hN)
    exact fun j hj _ ↦ (hP hq j (Nat.le_of_lt_succ (Finset.mem_range.mp hj))).le
  have compare {q : ℕ × ℝ × ℝ} (hq : q ∈ D) :
      L q ≤ L v ∧ (L q = L v → ∀ j ≤ M, P q j = f j) := by
    have term (j : ℕ) (hj : j ∈ Finset.range (M+1)) :
        f j * log (P q j) - f j * log (P v j) ≤ P q j - f j ∧
        (P q j ≠ f j → f j * log (P q j) - f j * log (P v j) < P q j - f j) := by
      have hjM := Nat.le_of_lt_succ (Finset.mem_range.mp hj)
      have hjq := hP hq j (hjM.trans hq.1)
      have hjf := hf j hjM
      have eq₁ : f j * log (P q j / f j) =
          f j * log (P q j) - f j * log (P v j) := by
        rw [hs j hjM,log_div hjq.ne' hjf.ne',mul_sub]
      have eq₂ : f j*(P q j/f j-1) = P q j-f j := by
        rw [mul_sub,mul_div_cancel₀ _ hjf.ne',mul_one]
      rw [← eq₁,← eq₂]
      exact ⟨mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos (div_pos hjq hjf)) hjf.le,
        fun he ↦ mul_lt_mul_of_pos_left (log_lt_sub_one_of_pos (div_pos hjq hjf)
          (fun h ↦ he (by simpa using (div_eq_iff hjf.ne').mp h))) hjf⟩
    have bound : (∑ j ∈ Finset.range (M+1), (P q j - f j)) ≤ 0 := by
      rw [Finset.sum_sub_distrib,hSum,sub_nonpos]
      exact hmass hq
    constructor
    · have h := (Finset.sum_le_sum (fun j hj ↦ (term j hj).1)).trans bound
      rwa [Finset.sum_sub_distrib,sub_nonpos] at h
    · intro he j hj
      by_contra! hne
      have h := (Finset.sum_lt_sum (fun j hj ↦ (term j hj).1)
        ⟨j,Finset.mem_range.mpr (Nat.lt_succ_of_le hj),
          (term j (Finset.mem_range.mpr (Nat.lt_succ_of_le hj))).2 hne⟩).trans_le bound
      rw [Finset.sum_sub_distrib,sub_neg] at h
      exact h.ne he
  intro q hq
  constructor
  · intro hmax
    have hEq := le_antisymm (compare hq).1 (hmax hv)
    have hqf := (compare hq).2 hEq
    obtain ⟨N,s,α⟩ := q
    have hNM : N = M := by
      by_contra hne
      have hlt := hstrict hq (lt_of_le_of_ne hq.1 (Ne.symm hne))
      have hsum : ∑ j ∈ Finset.range (M+1), P (N,s,α) j = 1 := by
        rw [← hSum]
        exact Finset.sum_congr rfl fun j hj ↦ hqf j (Nat.le_of_lt_succ (Finset.mem_range.mp hj))
      exact hlt.ne hsum
    subst N
    have sat : ∀ j ≤ M, P (M,s,α) j =
        f j/(∑ k ∈ Finset.range (M+1), f k) := by simpa [hSum] using hqf
    have H := (full_support_saturation hm f hf hq.2.2 α).mp sat
    have he : s = r := by
      have hrp := congrArg (fun z : ℝ ↦ z ^ ((M : ℝ)⁻¹)) (H.1.trans hEnd.symm)
      rwa [pow_rpow_inv_natCast hq.2.2.le hm.ne',pow_rpow_inv_natCast hr.le hm.ne'] at hrp
    subst s
    have hα := (H.2 1 (by decide) (by omega)).symm.trans (hInt 1 (by decide) (by omega))
    simp only [Nat.choose_one_right] at hα
    have hM' : 1 < (M : ℝ) := by exact_mod_cast (show 1 < M by omega)
    have heν : α = ν := (strictMono_rpow_of_base_gt_one hM').injective hα
    subst α
    rfl
  · rintro rfl q hq
    exact (compare hq).1

/-- The size-two and size-three CMB saturation equations in frequency
ratios. The positive ratios are taken with respect to the zero cell. -/
theorem saturation_small_sizes {u v w : ℝ} (hu : 0 < u) (hv : 0 < v) (_hw : 0 < w) :
    (∃ r > 0, ∃ ν : ℝ, u = r * (2 : ℝ) ^ ν ∧ v = r^2) ∧
    ((∃ r > 0, ∃ ν : ℝ, u = r * (3 : ℝ) ^ ν ∧
      v = r^2 * (3 : ℝ) ^ ν ∧ w = r^3) ↔ (v/u)^3 = w) := by
  have recover {b y : ℝ} (hb : 1 < b) (hy : 0 < y) :
      b ^ (log y / log b) = y := by
    rw [rpow_def_of_pos (zero_lt_one.trans hb)]
    rw [mul_div_cancel₀ _ (log_pos hb).ne', exp_log hy]
  refine ⟨?_, ?_⟩
  · let r := sqrt v
    have hr : 0 < r := sqrt_pos.mpr hv
    refine ⟨r,hr,log (u/r)/log 2,?_ , (sq_sqrt hv.le).symm⟩
    rw [recover (by norm_num : (1 : ℝ) < 2) (div_pos hu hr)]
    field_simp
  · constructor
    · rintro ⟨r,hr,ν,he₁,he₂,he₃⟩
      have hratio : v/u = r := by
        rw [he₁,he₂]
        field_simp [(rpow_pos_of_pos (by norm_num : (0 : ℝ) < 3) ν).ne']
      rw [hratio,he₃]
    · intro he
      let r := v/u
      have hr : 0 < r := div_pos hv hu
      refine ⟨r,hr,log (u/r)/log 3,?_,?_,he.symm⟩
      · rw [recover (by norm_num : (1 : ℝ) < 3) (div_pos hu hr)]
        field_simp
      · rw [recover (by norm_num : (1 : ℝ) < 3) (div_pos hu hr)]
        dsimp [r]
        field_simp

/-- A positive rational ratio equals an integer base to a rational
power exactly when the prime exponents agree after clearing the
positive root denominator. A signed numerator is `a - b`. -/
theorem rational_saturation_prime_exponents {u v C d a b : ℕ}
    (hu : 0 < u) (hv : 0 < v) (hC : 0 < C) (hd : 0 < d) :
    (u : ℝ)/v = (C : ℝ)^(((a : ℝ)-b)/d) ↔
      ∀ p, d*u.factorization p + b*C.factorization p =
        d*v.factorization p + a*C.factorization p := by
  have hu' : 0 < (u : ℝ) := Nat.cast_pos.mpr hu
  have hv' : 0 < (v : ℝ) := Nat.cast_pos.mpr hv
  have hC' : 0 < (C : ℝ) := Nat.cast_pos.mpr hC
  have hd' : (d : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr hd.ne'
  let x : ℝ := (u : ℝ)/v
  let y : ℝ := (C : ℝ)^(((a : ℝ)-b)/d)
  have hy : y^d * (C : ℝ)^b = (C : ℝ)^a := by
    dsimp [y]
    rw [← rpow_natCast _ d, ← rpow_mul hC'.le, div_mul_cancel₀ _ hd',
      ← rpow_natCast _ b, ← rpow_add hC', sub_add_cancel, rpow_natCast]
  have eq_pow : x = y ↔ x^d = y^d := by
    constructor
    · exact fun he ↦ congrArg (fun t : ℝ ↦ t^d) he
    · intro he
      have H := congrArg (fun t : ℝ ↦ t ^ ((d : ℝ)⁻¹)) he
      rwa [pow_rpow_inv_natCast (div_pos hu' hv').le hd.ne',
        pow_rpow_inv_natCast (rpow_pos_of_pos hC' _).le hd.ne'] at H
  have cross : x = y ↔ u^d*C^b = v^d*C^a := by
    rw [eq_pow]
    have hnonzero := (mul_pos (pow_pos hv' d) (pow_pos hC' b)).ne'
    have hMul : x^d * ((v : ℝ)^d * (C : ℝ)^b) = (u : ℝ)^d * (C : ℝ)^b := by
      dsimp [x]
      rw [div_pow]
      rw [← mul_assoc,div_mul_cancel₀ _ (pow_pos hv' d).ne']
    have hMul' : y^d * ((v : ℝ)^d * (C : ℝ)^b) = (v : ℝ)^d * (C : ℝ)^a := by
      rw [mul_left_comm,hy]
    constructor
    · intro he
      exact_mod_cast (hMul.symm.trans (congrArg (fun z : ℝ ↦ z*((v : ℝ)^d*(C : ℝ)^b))
        he)).trans hMul'
    · intro he
      have H : (u : ℝ)^d*(C : ℝ)^b = (v : ℝ)^d*(C : ℝ)^a := by exact_mod_cast he
      exact mul_right_cancel₀ hnonzero (hMul.trans (H.trans hMul'.symm))
  rw [show (u : ℝ)/v = (C : ℝ)^(((a : ℝ)-b)/d) ↔ u^d*C^b = v^d*C^a from cross]
  have left := mul_ne_zero (pow_ne_zero d hu.ne') (pow_ne_zero b hC.ne')
  have right := mul_ne_zero (pow_ne_zero d hv.ne') (pow_ne_zero a hC.ne')
  constructor
  · intro he p
    have H := congrArg (fun t : ℕ ↦ t.factorization p) he
    simpa [Nat.factorization_mul, Nat.factorization_pow, pow_ne_zero, hu.ne', hv.ne',
      hC.ne', nsmul_eq_mul] using H
  · intro h
    apply Nat.factorization_inj left right
    ext p
    simpa [Nat.factorization_mul, Nat.factorization_pow, pow_ne_zero, hu.ne', hv.ne',
      hC.ne', nsmul_eq_mul] using h p

private theorem rational_cell_saturation {M j z o u d a b : ℕ}
    (hM : 0 < M) (hj : j ≤ M) (hz : 0 < z) (ho : 0 < o) (hu : 0 < u) (hd : 0 < d)
    {r : ℝ} (hr : 0 < r) (hEnd : r^M = (o : ℝ)/z) :
    let ν := ((a : ℝ)-b)/(d*(M : ℝ))
    let A := u^M*z^j
    let B := z^M*o^j
    let C := M.choose j
    ((u : ℝ)/z)/r^j = (C : ℝ)^ν ↔
      ∀ p, d*A.factorization p + b*C.factorization p =
        d*B.factorization p + a*C.factorization p := by
  intro ν A B C
  have hC : 0 < C := Nat.choose_pos hj
  have hC' : 0 < (C : ℝ) := Nat.cast_pos.mpr hC
  have hz' : 0 < (z : ℝ) := Nat.cast_pos.mpr hz
  have ho' : 0 < (o : ℝ) := Nat.cast_pos.mpr ho
  have hu' : 0 < (u : ℝ) := Nat.cast_pos.mpr hu
  have hA : 0 < A := mul_pos (pow_pos hu _) (pow_pos hz _)
  have hB : 0 < B := mul_pos (pow_pos hz _) (pow_pos ho _)
  let X : ℝ := ((u : ℝ)/z)/r^j
  let Y : ℝ := (C : ℝ)^ν
  have left : X^M = (A : ℝ)/B := by
    dsimp [X,A,B]
    rw [div_pow, div_pow, ← pow_mul r, Nat.mul_comm j M, pow_mul r, hEnd, div_pow]
    push_cast
    field_simp [hz'.ne',ho'.ne']
  have right : Y^M = (C : ℝ)^(((a : ℝ)-b)/d) := by
    dsimp [Y]
    rw [← rpow_natCast _ M, ← rpow_mul hC'.le]
    congr 1
    dsimp [ν]
    field_simp
  have poweq : X = Y ↔ X^M = Y^M := by
    constructor
    · exact fun he ↦ congrArg (fun t : ℝ ↦ t^M) he
    · intro h
      have hX : 0 < X := div_pos (div_pos hu' hz') (pow_pos hr _)
      have hY : 0 < Y := rpow_pos_of_pos hC' _
      have he := congrArg (fun t : ℝ ↦ t ^ ((M : ℝ)⁻¹)) h
      rwa [pow_rpow_inv_natCast hX.le hM.ne',pow_rpow_inv_natCast hY.le hM.ne'] at he
  exact poweq.trans (by rw [left,right]; exact rational_saturation_prime_exponents hA hB hC hd)

private theorem saturated_sample_maximizer {n M B : ℕ} (hn : 0 < n)
    (hM : 2 ≤ M) (hB : M ≤ B) (x : Fin n → ℕ) (hx : ∀ i, x i ≤ M)
    (hc : ∀ j ≤ M, ∃ i, x i = j) {r ν : ℝ} (hr : 0 < r) :
    let f := fun j ↦ ((Finset.univ.filter fun i ↦ x i = j).card : ℝ) / n
    let E : Set (ℕ × ℝ × ℝ) := {q | q.1 ≤ B ∧ q.2.1 ∈ Icc 0 1}
    let L := fun q : ℕ × ℝ × ℝ ↦ sizeLikelihood x q.1 q.2.1 q.2.2
    r^M = f M/f 0 →
    (∀ j, 0 < j → j < M → (f j/f 0)/r^j = (M.choose j : ℝ)^ν) →
    ∀ q ∈ E, IsMaxOn L E q ↔ q = (M,r/(1+r),ν) := by
  intro f E L hEnd hInt
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hf (j : ℕ) (hj : j ≤ M) : 0 < f j := by
    obtain ⟨i,hi⟩ := hc j hj
    exact div_pos (Nat.cast_pos.mpr (Finset.card_pos.mpr
      ⟨i,Finset.mem_filter.mpr ⟨Finset.mem_univ _,hi⟩⟩)) hn'
  have fold (g : ℕ → ℝ) :
      ∑ j ∈ Finset.range (M+1), f j * g j = (∑ i, g (x i))/n := by
    have hmap : ∀ i ∈ (Finset.univ : Finset (Fin n)), x i ∈ Finset.range (M+1) :=
      fun i _ ↦ Finset.mem_range.mpr (Nat.lt_succ_of_le (hx i))
    have he := Finset.sum_fiberwise_of_maps_to' hmap g
    simp only [Finset.sum_const,nsmul_eq_mul] at he
    rw [← he,Finset.sum_div]
    exact Finset.sum_congr rfl fun j _ ↦ by dsimp [f]; ring
  have hSum : ∑ j ∈ Finset.range (M+1), f j = 1 := by
    simpa [hn'.ne'] using fold (fun _ ↦ 1)
  let D : Set (ℕ × ℝ × ℝ) := {q | M ≤ q.1 ∧ q.1 ≤ B ∧ 0 < q.2.1}
  let W := fun (q : ℕ × ℝ × ℝ) (j : ℕ) ↦ q.2.1^j * (q.1.choose j : ℝ)^q.2.2
  let P := fun q j ↦ W q j / (∑ k ∈ Finset.range (q.1+1), W q k)
  let F := fun q ↦ ∑ j ∈ Finset.range (M+1), f j * log (P q j)
  let v : ℕ × ℝ × ℝ := (M,r/(1+r),ν)
  have hvp : v.2.1 ∈ Ioo (0 : ℝ) 1 :=
    ⟨div_pos hr (by positivity),(div_lt_one (by positivity)).mpr (by linarith)⟩
  have hv : v ∈ E := ⟨hB,hvp.1.le,hvp.2.le⟩
  have hMax : IsMaxOn F D (M,r,ν) :=
    (saturated_maximizer hM hB f hf hSum hr hEnd hInt (M,r,ν) ⟨le_rfl,hB,hr⟩).mpr rfl
  have fit {N : ℕ} (hN : M ≤ N) {p d : ℝ} (hp : p ∈ Ioo 0 1) :
      let s := p/(1-p)
      0 < L (N,p,d) ∧ log (L (N,p,d)) = (n : ℝ) * F (N,s,d) := by
    intro s
    have hs : 0 < s := div_pos hp.1 (sub_pos.mpr hp.2)
    have hxN (i : Fin n) : x i ≤ N := (hx i).trans hN
    let y (i : Fin n) : Fin (N+1) := ⟨x i,Nat.lt_succ_of_le (hxN i)⟩
    have hW (j : Fin (N+1)) : weight N (log s) d j = W (N,s,d) j := by
      have hC : 0 < (N.choose j : ℝ) :=
        Nat.cast_pos.mpr (Nat.choose_pos (Nat.le_of_lt_succ j.isLt))
      rw [weight,exp_add,exp_mul,exp_log hs,rpow_natCast,height,mul_comm d,
        ← rpow_def_of_pos hC]
    have hZ : 0 < ∑ j : Fin (N+1), weight N (log s) d j :=
      Finset.sum_pos (fun _ _ ↦ exp_pos _) ⟨0,Finset.mem_univ _⟩
    have Lform : L (N,p,d) = ∏ i, P (N,s,d) (x i) := by
      have he : L (N,p,d) = likelihood y (log s) d := by
        simp only [L,sizeLikelihood,dite_eq_left hxN,closedLikelihood,
          ite_eq_right hp.1.ne',ite_eq_right hp.2.ne,y,s]
      rw [he,likelihood]
      simp_rw [hW,Fin.sum_univ_eq_sum_range (fun j ↦ W (N,s,d) j)]
      rfl
    have hP (i : Fin n) : 0 < P (N,s,d) (x i) := by
      have hz := hZ
      simp_rw [hW,Fin.sum_univ_eq_sum_range (fun j ↦ W (N,s,d) j)] at hz
      exact div_pos (mul_pos (pow_pos hs _) (rpow_pos_of_pos
        (Nat.cast_pos.mpr (Nat.choose_pos (hxN i))) _)) hz
    rw [Lform]
    refine ⟨Finset.prod_pos fun i _ ↦ hP i,?_⟩
    rw [log_prod (fun i _ ↦ (hP i).ne')]
    change _ = (n : ℝ) * ∑ j ∈ Finset.range (M+1), f j * log (P (N,s,d) j)
    rw [fold, mul_div_cancel₀ _ hn'.ne']
  have odds : v.2.1/(1-v.2.1) = r := by
    dsimp [v]
    field_simp [show 1+r ≠ 0 by positivity]
    ring
  have hvL := fit (N := M) le_rfl (d := ν) hvp
  have hvF : log (L v) = (n : ℝ)*F (M,r,ν) := by
    simpa only [odds] using hvL.2
  have compare (q : ℕ × ℝ × ℝ) (hq : q ∈ E) : L q ≤ L v ∧ (L q = L v → q = v) := by
    obtain ⟨N,p,d⟩ := q
    have elimZero (h : L (N,p,d) = 0) : L (N,p,d) ≤ L v ∧
        (L (N,p,d) = L v → (N,p,d) = v) :=
      ⟨h.symm ▸ hvL.1.le,fun he ↦ (hvL.1.ne' (he.symm.trans h)).elim⟩
    by_cases hN : M ≤ N
    · have hxN (i : Fin n) : x i ≤ N := (hx i).trans hN
      have he₁ : ¬ ∀ i, (⟨x i,Nat.lt_succ_of_le (hxN i)⟩ : Fin (N+1)) = Fin.last N := by
        obtain ⟨i,hi⟩ := hc 0 M.zero_le
        intro h
        have hzero : x i = N := congrArg Fin.val (h i)
        omega
      by_cases hp₀ : p = 0
      · have hex : ∃ i, x i ≠ 0 := by
          obtain ⟨i,hi⟩ := hc M le_rfl
          exact ⟨i,by omega⟩
        exact elimZero (by simp [L,sizeLikelihood,hxN,closedLikelihood,hp₀,hex])
      by_cases hp₁ : p = 1
      · exact elimZero (by simp [L,sizeLikelihood,hxN,closedLikelihood,hp₁,he₁])
      have hp : p ∈ Ioo (0 : ℝ) 1 := ⟨lt_of_le_of_ne hq.2.1 (Ne.symm hp₀),
        lt_of_le_of_ne hq.2.2 hp₁⟩
      let s := p/(1-p)
      have hs : 0 < s := div_pos hp.1 (sub_pos.mpr hp.2)
      have hqD : (N,s,d) ∈ D := ⟨hN,hq.1,hs⟩
      have hqL := fit (N := N) hN (d := d) hp
      refine ⟨(log_le_log_iff hqL.1 hvL.1).mp ?_,?_⟩
      · rw [hqL.2,hvF]
        exact mul_le_mul_of_nonneg_left (hMax (a := (N,s,d)) hqD) hn'.le
      · intro he
        have hh : F (N,s,d) = F (M,r,ν) := by
          have H := congrArg log he
          rw [hqL.2,hvF] at H
          exact mul_left_cancel₀ hn'.ne' H
        have hm : IsMaxOn F D (N,s,d) := fun q hq ↦ (hMax hq).trans_eq hh.symm
        have hqeq := (saturated_maximizer hM hB f hf hSum hr hEnd hInt (N,s,d) hqD).mp hm
        have hN' := congrArg Prod.fst hqeq
        have hS := congrArg (fun q : ℕ × ℝ × ℝ ↦ q.2.1) hqeq
        have hν := congrArg (fun q : ℕ × ℝ × ℝ ↦ q.2.2) hqeq
        have hP' : p = r/(1+r) := by
          change p/(1-p) = r at hS
          have H := (div_eq_iff (sub_pos.mpr hp.2).ne').mp hS
          exact (eq_div_iff (show 1+r ≠ 0 by positivity)).mpr (by linarith)
        exact Prod.ext hN' (Prod.ext hP' hν)
    · obtain ⟨i,hi⟩ := hc M le_rfl
      have hfit : ¬ ∀ j, x j ≤ N := fun h ↦ hN (hi ▸ h i)
      exact elimZero (by simp [L,sizeLikelihood,hfit])
  intro q hq
  exact ⟨fun hm ↦ (compare q hq).2 (le_antisymm (compare q hq).1 (hm hv)),
    fun he t ht ↦ he ▸ (compare t ht).1⟩

/-- The capped all-free maximizing set, with the constant, binary,
excluded two-point and identifiable profile branches. -/
theorem all_free_maximizers {n B : ℕ} (hn : 0 < n) (x : Fin n → ℕ) :
    let S : Set ℕ := {N | N ≤ B ∧ ∀ i, x i ≤ N}
    let P := Icc (0 : ℝ) 1 ×ˢ (univ : Set ℝ)
    let D : Set (ℕ × ℝ × ℝ) := {q | q.1 ∈ S ∧ q.2 ∈ P}
    let E : Set (ℕ × ℝ × ℝ) := {q | q.1 ≤ B ∧ q.2.1 ∈ Icc 0 1}
    let L := fun q : ℕ × ℝ × ℝ ↦ sizeLikelihood x q.1 q.2.1 q.2.2
    let Nonconstant := ∀ c : ℕ, ¬ ∀ i, x i = c
    let ExcludedPair := ∃ l u : ℕ, 2 ≤ u ∧ l < u ∧ (l = 0 ∨ u = l+1) ∧
      (∀ i, x i = l ∨ x i = u) ∧ (∃ i, x i = l) ∧ (∃ i, x i = u)
    (∀ c : ℕ, c ≤ B → (∀ i, x i = c) → ∀ q ∈ E,
      IsMaxOn L E q ↔
        (q.1 = 0 ∧ c = 0) ∨ (q.2.1 = 0 ∧ c = 0) ∨ (q.2.1 = 1 ∧ q.1 = c)) ∧
    (1 ≤ B → (∀ i, x i ≤ 1) → (∃ i, x i = 0) → (∃ i, x i = 1) →
      let z := (Finset.univ.filter fun i ↦ x i = 0).card
      let o := (Finset.univ.filter fun i ↦ x i = 1).card
      ∀ q ∈ E, IsMaxOn L E q ↔ q.1 = 1 ∧ q.2.1 = (o : ℝ)/(o+z)) ∧
    (S.Nonempty → ExcludedPair → ¬ ∃ q ∈ E, IsMaxOn L E q) ∧
    (Nonconstant → (∃ i, 2 ≤ x i) → ¬ ExcludedPair →
      ∃ best : ℕ → ℝ × ℝ,
        (∀ N ∈ S, ∀ q ∈ P, IsMaxOn (fun q : ℝ × ℝ ↦ L (N,q)) P q ↔ q = best N) ∧
        (∀ N ∈ S, best N ∈ P) ∧
        ∀ q ∈ D, IsMaxOn L D q ↔
          q.2 = best q.1 ∧ IsMaxOn (fun N ↦ L (N, best N)) S q.1) ∧
    (∀ M : ℕ, 2 ≤ M → M ≤ B → (∀ i, x i ≤ M) → (∀ j ≤ M, ∃ i, x i = j) →
      let count := fun j ↦ (Finset.univ.filter fun i ↦ x i = j).card
      let f := fun j ↦ (count j : ℝ)/n
      let Sat := fun r ν : ℝ ↦ 0 < r ∧ r^M = f M/f 0 ∧
        ∀ j, 0 < j → j < M → (f j/f 0)/r^j = (M.choose j : ℝ)^ν
      (∀ r ν, Sat r ν → ∀ q ∈ E, IsMaxOn L E q ↔ q = (M,r/(1+r),ν)) ∧
      (M = 2 → ∃ r ν, Sat r ν) ∧
      (M = 3 → ((∃ r ν, Sat r ν) ↔ (f 2/f 1)^3 = f 3/f 0)) ∧
      (∀ d : ℕ, 0 < d → ∀ (a b : ℕ) (r : ℝ), 0 < r → r^M = f M/f 0 →
        (Sat r (((a : ℝ)-b)/(d*(M : ℝ))) ↔
          ∀ j, 0 < j → j < M → ∀ p,
            d*(count j^M*count 0^j).factorization p + b*(M.choose j).factorization p =
            d*(count 0^M*count M^j).factorization p + a*(M.choose j).factorization p))) := by
  intro S P D E L Nonconstant ExcludedPair
  refine ⟨fun c hc hx ↦ (all_free_constant_maximizers hn hc x hx).2,
    fun hB hx hz ho ↦ mixed_binary_maximizers hn x hx hz ho hB, ?_,
    fun hnc hl hp ↦ all_free_maximizer_profiles hn x hnc hl hp, ?_⟩
  · rintro ⟨N,hN⟩ ⟨l,u,hu₂,hlu,he,hx,hl,hu⟩ ⟨q,hq,hm⟩
    obtain ⟨i,hi⟩ := hu
    have huB : u ≤ B := (hi ▸ hN.2 i : u ≤ N).trans hN.1
    have H := all_free_pair_failure hn huB x hx hlu hl ⟨i,hi⟩ he
    exact (H.2.1 hu₂ q hq).not_ge (H.1.2
      (by rintro _ ⟨r,hr,rfl⟩; exact hm hr))
  · intro M hM hB hx hSupp count f Sat
    have hc (j : ℕ) (hj : j ≤ M) : 0 < count j := by
      obtain ⟨i,hi⟩ := hSupp j hj
      exact Finset.card_pos.mpr ⟨i,Finset.mem_filter.mpr ⟨Finset.mem_univ _,hi⟩⟩
    have hf (j : ℕ) (hj : j ≤ M) : 0 < f j :=
      div_pos (Nat.cast_pos.mpr (hc j hj)) (Nat.cast_pos.mpr hn)
    refine ⟨fun r ν h ↦ saturated_sample_maximizer hn hM hB x hx hSupp h.1 h.2.1 h.2.2,
      ?_,?_,?_⟩
    · intro h
      subst M
      obtain ⟨r,hr,ν,h₁,h₂⟩ := (saturation_small_sizes
        (div_pos (hf 1 (by decide)) (hf 0 (by decide)))
        (div_pos (hf 2 (by decide)) (hf 0 (by decide))) (show 0 < (1 : ℝ) from one_pos)).1
      refine ⟨r,ν,hr,h₂.symm,fun j hj hjM ↦ ?_⟩
      have he : j = 1 := by omega
      subst j
      simpa only [pow_one,show Nat.choose 2 1 = 2 by decide,Nat.cast_ofNat] using
        (div_eq_iff hr.ne').mpr (by simpa [mul_comm] using h₁)
    · intro h
      subst M
      have H := (saturation_small_sizes
        (div_pos (hf 1 (by decide)) (hf 0 (by decide)))
        (div_pos (hf 2 (by decide)) (hf 0 (by decide)))
        (div_pos (hf 3 (by decide)) (hf 0 (by decide)))).2
      have ratio : (f 2/f 0)/(f 1/f 0) = f 2/f 1 := by
        field_simp [(hf 0 (by decide)).ne',(hf 1 (by decide)).ne']
      rw [← ratio,← H]
      constructor
      · rintro ⟨r,ν,hr,hEnd,hInt⟩
        refine ⟨r,hr,ν,?_,?_,hEnd.symm⟩
        · have H₁ := (div_eq_iff (pow_pos hr 1).ne').mp (hInt 1 (by decide) (by decide))
          simpa [mul_comm] using H₁
        · exact ((div_eq_iff (pow_pos hr 2).ne').mp
            (hInt 2 (by decide) (by decide))).trans (mul_comm _ _)
      · rintro ⟨r,hr,ν,h₁,h₂,hEnd⟩
        refine ⟨r,ν,hr,hEnd.symm,fun j hj hjM ↦ ?_⟩
        have he : j = 1 ∨ j = 2 := by omega
        rcases he with rfl | rfl
        · exact (div_eq_iff (pow_pos hr 1).ne').mpr (by simpa [mul_comm] using h₁)
        · exact (div_eq_iff (pow_pos hr 2).ne').mpr (h₂.trans (mul_comm _ _))
    · intro d hd a b r hr hEnd
      have hratio (j : ℕ) : f j/f 0 = (count j : ℝ)/count 0 := by
        dsimp [f]
        field_simp [(Nat.cast_pos.mpr hn : 0 < (n : ℝ)).ne',
          (Nat.cast_pos.mpr (hc 0 M.zero_le) : 0 < (count 0 : ℝ)).ne']
      have hEnd' : r^M = (count M : ℝ)/count 0 := hEnd.trans (hratio M)
      have hCell (j : ℕ) (hj : j < M) :=
        rational_cell_saturation (a := a) (b := b) (show 0 < M by omega) hj.le
          (hc 0 M.zero_le) (hc M le_rfl) (hc j hj.le) hd hr hEnd'
      exact ⟨fun h j hj hjM ↦ (hCell j hjM).mp ((hratio j) ▸ h.2.2 j hj hjM),
        fun h ↦ ⟨hr,hEnd,fun j hj hjM ↦ (hratio j).symm ▸ (hCell j hjM).mpr (h j hj hjM)⟩⟩

end UnivariateML.D7CMB
end
