module

public import UnivariateML.Family.Base7bHyper
public import UnivariateML.Family.D6HyperPoisson

import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Push
import Mathlib.Tactic.NormNum

import Mathlib.Tactic.FunProp

@[expose] public section

open Set Filter Real UnivariateML.Hypergeometric
open scoped Topology

namespace UnivariateML.MC2HyperExpansion

private theorem log_one_sub_le_cubic {z : ℝ} (hz : z ∈ Ico 0 1) :
    log (1-z) ≤ -z-z^2/2-z^3/3 := by
  let f (t : ℝ) := -log (1-t)-t-t^2/2-t^3/3
  have hder (t : ℝ) (ht : t < 1) :
      HasDerivAt f (t^3/(1-t)) t := by
    have h := ((hasDerivAt_id t).const_sub 1).log (sub_pos.mpr ht).ne'
    have h' := (((h.neg.sub (hasDerivAt_id t)).sub
      (((hasDerivAt_id t).pow 2).div_const 2)).sub
      (((hasDerivAt_id t).pow 3).div_const 3))
    convert h' using 1
    · rfl
    · simp only [id_eq, Pi.neg_apply, Nat.cast_ofNat]
      field_simp [(sub_pos.mpr ht).ne']
      <;> ring
  have hM : MonotoneOn f (Icc 0 z) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
      (fun t ht ↦ (hder t (ht.2.trans_lt hz.2)).continuousAt.continuousWithinAt)
      (fun t ht ↦ (hder t ((interior_subset ht).2.trans_lt hz.2)).differentiableAt.differentiableWithinAt)
    intro t ht
    rw [interior_Icc] at ht
    rw [(hder t (ht.2.trans hz.2)).deriv]
    exact div_nonneg (pow_nonneg ht.1.le _) (sub_nonneg.mpr ((ht.2.trans hz.2).le))
  have H := hM (left_mem_Icc.mpr hz.1) (right_mem_Icc.mpr hz.1) hz.1
  norm_num [f] at H
  linarith only [H]

private theorem depletion_log_term_bound {b t : ℝ} (hb : 0 ≤ b) (ht : t ∈ Ico 0 1)
    (hb1 : b/(1-t) < 1) :
    log (1-b/(1-t)) ≤ -b*(1+t+t^2)-b^2*(1+2*t)/2-b^3/3 := by
  have hd := sub_pos.mpr ht.2
  let w := b/(1-t)
  have hw : 0 ≤ w := div_nonneg hb hd.le
  have hlog := log_one_sub_le_cubic ⟨hw,hb1⟩
  have h₀ : b ≤ w := (le_div_iff₀ hd).mpr (by nlinarith [mul_nonneg hb ht.1])
  have h₁ : b*(1+t+t^2) ≤ w := (le_div_iff₀ hd).mpr (by
    nlinarith only [mul_nonneg hb (pow_nonneg ht.1 3)])
  have hmul : w * (1-t) = b := div_mul_cancel₀ _ hd.ne'
  have h₂ : b^2*(1+2*t) ≤ w^2 := by
    rw [← hmul, mul_pow]
    have H : (1-t)^2 * (1+2*t) ≤ 1 := by
      nlinarith only [mul_nonneg (sq_nonneg t) (show 0 ≤ 3-2*t by linarith [ht.2])]
    nlinarith only [mul_le_mul_of_nonneg_left H (sq_nonneg w)]
  have h₃ := pow_le_pow_left₀ hb h₀ 3
  linarith only [hlog,h₁,h₂,h₃]

private theorem sum_range_linear_real (k : ℕ) :
    (∑ i ∈ Finset.range k, (i : ℝ)) = (k : ℝ)*(k-1)/2 := by
  induction k with
  | zero => norm_num
  | succ k hk => rw [Finset.sum_range_succ, Nat.cast_succ, hk]; ring

private theorem sum_range_square_real (k : ℕ) :
    (∑ i ∈ Finset.range k, (i : ℝ)^2) = (k : ℝ)*(k-1)*(2*k-1)/6 := by
  induction k with
  | zero => norm_num
  | succ k hk => rw [Finset.sum_range_succ, Nat.cast_succ, hk]; ring

/-- The zero-cell logarithm has the quadratic Poisson expansion as
an upper bound with an explicit cubic error. This bound uses a one-sided
log estimate and consequently does not require a lower remainder bound. -/
theorem zero_mass_log_upper {K N k : ℕ} (hK : 0 < K) (hk : 0 < k) (hgap : K+k < N) :
    let u := (k : ℝ)⁻¹
    let v := (K : ℝ)⁻¹
    let r := (K : ℝ)*k/N
    log (mass K N k 0) ≤
      -r - r^2*(u+v)/2 + r^2*u*v/2 -
      r^3*((u^2+v^2)/3+u*v/2) + r^3*(u+v)^3/2 := by
  intro u v r
  have hk' : 0 < (k : ℝ) := Nat.cast_pos.mpr hk
  have hK' : 0 < (K : ℝ) := Nat.cast_pos.mpr hK
  have hN' : 0 < (N : ℝ) := Nat.cast_pos.mpr (by omega)
  have hgap' : (K : ℝ) + k < N := by exact_mod_cast hgap
  have hKn : K ≤ N := by omega
  have hkN : k ≤ N := by omega
  have h0 : Compatible K N k 0 := ⟨hKn,hkN,Nat.zero_le _,Nat.zero_le _,by omega⟩
  let b := (K : ℝ)/N
  have hb : 0 ≤ b := by positivity
  have hpos (j : ℕ) (hj : j ∈ Finset.range k) : 0 < 1-b/(1-(j : ℝ)/N) := by
    have h : (j : ℝ) < k := by exact_mod_cast Finset.mem_range.mp hj
    have hden : 0 < 1-(j : ℝ)/N := sub_pos.mpr ((div_lt_one hN').mpr (by linarith))
    apply sub_pos.mpr ((div_lt_one hden).mpr ?_)
    change (K : ℝ)/N < 1-(j : ℝ)/N
    rw [lt_sub_iff_add_lt, ← add_div, div_lt_one hN']
    linarith
  have hm : mass K N k 0 = ∏ j ∈ Finset.range k, (1-b/(1-(j : ℝ)/N)) := by
    rw [mass_choose h0, Nat.choose_zero_right, Nat.cast_one, one_mul, Nat.sub_zero]
    have he (a : ℕ) : (a.descFactorial k : ℝ) = (k.factorial : ℝ)*(a.choose k : ℝ) := by
      rw [Nat.descFactorial_eq_factorial_mul_choose, Nat.cast_mul]
    rw [← mul_div_mul_left _ _ (show (k.factorial : ℝ) ≠ 0 by positivity), ← he, ← he,
      Nat.descFactorial_eq_prod_range, Nat.descFactorial_eq_prod_range,
      Nat.cast_prod,Nat.cast_prod, ← Finset.prod_div_distrib]
    apply Finset.prod_congr rfl
    intro j hj
    have hj' := Finset.mem_range.mp hj
    have hjK : j ≤ N-K := by omega
    have hjN : j ≤ N := by omega
    have hjR : (j : ℝ) < N := by exact_mod_cast (hj'.trans_le hkN)
    rw [Nat.cast_sub hjK, Nat.cast_sub hKn, Nat.cast_sub hjN]
    dsimp [b]
    field_simp
    <;> ring
  rw [hm, log_prod (fun j hj ↦ (hpos j hj).ne')]
  have H (j : ℕ) (hj : j ∈ Finset.range k) :
      log (1-b/(1-(j : ℝ)/N)) ≤
        -b*(1+(j : ℝ)/N+((j : ℝ)/N)^2)-b^2*(1+2*((j : ℝ)/N))/2-b^3/3 := by
    apply depletion_log_term_bound hb
    · exact ⟨by positivity,(div_lt_one hN').mpr (by
        exact_mod_cast ((Finset.mem_range.mp hj).trans_le hkN))⟩
    · exact sub_pos.mp (hpos j hj)
  apply (Finset.sum_le_sum H).trans
  have hA : (∑ j ∈ Finset.range k,
      (-b*(1+(j : ℝ)/N+((j : ℝ)/N)^2)-b^2*(1+2*((j : ℝ)/N))/2-b^3/3)) =
      -r - r^2*(u+v)/2 + r^2*u*v/2 -
      r^3*((u^2+v^2)/3+u*v/2) +
        r^3*(u*v^2+u^2*v)/2 - r^3*u^2*v^2/6 := by
    have hterm (j : ℕ) :
        -b*(1+(j : ℝ)/N+((j : ℝ)/N)^2)-b^2*(1+2*((j : ℝ)/N))/2-b^3/3 =
        (-b-b^2/2-b^3/3)+(-b/N-b^2/N)*(j : ℝ)-(b/(N : ℝ)^2)*(j : ℝ)^2 := by
      ring
    simp_rw [hterm]
    simp only [Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum,
      Finset.sum_const, Finset.card_range, nsmul_eq_mul, sum_range_linear_real,
      sum_range_square_real]
    dsimp [r,u,v,b]
    field_simp
    <;> ring
  rw [hA]
  have hu : 0 ≤ u := by positivity
  have hv : 0 ≤ v := by positivity
  have hr : 0 ≤ r := by positivity
  have HC : u*v^2+u^2*v ≤ (u+v)^3 := by
    nlinarith only [pow_nonneg hu 3, pow_nonneg hv 3, mul_nonneg hu (sq_nonneg v),
      mul_nonneg hv (sq_nonneg u)]
  have HE := mul_le_mul_of_nonneg_left HC (pow_nonneg hr 3)
  nlinarith only [HE, mul_nonneg (pow_nonneg hr 3) (mul_nonneg (sq_nonneg u) (sq_nonneg v))]

private theorem neg_log_one_sub_le {z : ℝ} (hz : z ∈ Icc 0 (1/2)) :
    -log (1-z) ≤ z+z^2/2+z^3 := by
  let f (t : ℝ) := t+t^2/2+t^3+log (1-t)
  have hder (t : ℝ) (ht : t < 1) :
      HasDerivAt f (t^2*(2-3*t)/(1-t)) t := by
    have h := ((hasDerivAt_id t).const_sub 1).log (sub_pos.mpr ht).ne'
    have g := (((hasDerivAt_id t).add (((hasDerivAt_id t).pow 2).div_const 2)).add
      ((hasDerivAt_id t).pow 3)).add h
    convert g using 1
    · rfl
    · simp only [id_eq, Pi.neg_apply, Nat.cast_ofNat]
      field_simp [(sub_pos.mpr ht).ne']
      <;> ring
  have H (t : ℝ) (ht : t ∈ Icc 0 z) : t < 1 := by
    linarith [ht.2,hz.2]
  have hm : MonotoneOn f (Icc 0 z) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
      (fun t ht ↦ (hder t (H t ht)).continuousAt.continuousWithinAt)
      (fun t ht ↦ (hder t (H t (interior_subset ht))).differentiableAt.differentiableWithinAt)
    intro t ht
    rw [interior_Icc] at ht
    rw [(hder t (H t (Ioo_subset_Icc_self ht))).deriv]
    exact div_nonneg (mul_nonneg (sq_nonneg t) (by linarith [ht.2,hz.2]))
      (sub_nonneg.mpr (H t (Ioo_subset_Icc_self ht)).le)
  have hh := hm (left_mem_Icc.mpr hz.1) (right_mem_Icc.mpr hz.1) hz.1
  norm_num [f] at hh
  linarith only [hh]

private theorem mass_positive {K N k c : ℕ} (hgap : K+k < N) (hK : c ≤ K) (hk : c ≤ k) :
    0 < mass K N k c := by
  have hp : Compatible K N k c := ⟨by omega,by omega,hK,hk,by omega⟩
  rw [mass_choose hp]
  have ha : (0 : ℝ) < K.choose c := Nat.cast_pos.mpr (Nat.choose_pos hK)
  have hb : (0 : ℝ) < (N-K).choose (k-c) := Nat.cast_pos.mpr (Nat.choose_pos (by omega))
  have hC : (0 : ℝ) < N.choose k := Nat.cast_pos.mpr (Nat.choose_pos (by omega))
  exact div_pos (mul_pos ha hb) hC

private theorem raw_mass_ratio {K N k c : ℕ} (hgap : K+k < N) (hK : c < K) (hk : c < k) :
    mass K N k (c+1) =
      mass K N k c * (((K : ℝ)-c)*((k : ℝ)-c))/((c+1)*((N : ℝ)+c+1-K-k)) := by
  have h₀ : Compatible K N k c := ⟨by omega,by omega,hK.le,hk.le,by omega⟩
  have h₁ : Compatible K N k (c+1) := ⟨by omega,by omega,by omega,by omega,by omega⟩
  simp only [mass, if_pos h₀, if_pos h₁]
  rw [show K-c = K-(c+1)+1 by omega, show k-c = k-(c+1)+1 by omega,
    show N+(c+1)-K-k = N+c-K-k+1 by omega,
    Nat.factorial_succ, Nat.factorial_succ, Nat.factorial_succ, Nat.factorial_succ]
  push_cast
  have hKN : (K : ℝ)-(c : ℝ) = ((K-(c+1) : ℕ) : ℝ)+1 := by
    rw [← Nat.cast_sub hK.le, show K-c=K-(c+1)+1 by omega]
    simp
  have hkN : (k : ℝ)-(c : ℝ) = ((k-(c+1) : ℕ) : ℝ)+1 := by
    rw [← Nat.cast_sub hk.le, show k-c=k-(c+1)+1 by omega]
    simp
  have hNN : (N : ℝ)+c+1-K-k = ((N+c-K-k : ℕ) : ℝ)+1 := by
    push_cast [Nat.cast_sub (show k ≤ N+c-K by omega), Nat.cast_sub (show K ≤ N+c by omega)]
    ring
  rw [hKN,hkN,hNN]
  field_simp (discharger := positivity)

private noncomputable def countLogCorrection (u v lam : ℝ) (c : ℕ) : ℝ :=
  ∑ j ∈ Finset.range c, (log (1-(j : ℝ)*u) + log (1-(j : ℝ)*v) -
    log (1-lam*(u+v)+(j+1)*lam*u*v))

private theorem countLogCorrection_upper {u v lam : ℝ} {c : ℕ}
    (hu : 0 ≤ u) (hv : 0 ≤ v) (hl : 0 ≤ lam) (hsmall : lam*(u+v) ≤ 1/2)
    (hcu : (c : ℝ)*u ≤ 1) (hcv : (c : ℝ)*v ≤ 1)
    (hU : ∀ j : ℕ, j < c → (j : ℝ)*u < 1)
    (hV : ∀ j : ℕ, j < c → (j : ℝ)*v < 1) :
    countLogCorrection u v lam c ≤
      -(u+v)*(c*(c-1))/2 - (u^2+v^2)*(c*(c-1)*(2*c-1))/12 +
      c*lam*(u+v) - lam*u*v*(c*(c+1))/2 +
      c*lam^2*(u+v)^2/2 + c*lam^3*(u+v)^3 := by
  let h := u+v
  have hlh : 0 ≤ lam*h := mul_nonneg hl (add_nonneg hu hv)
  have H (j : ℕ) (hj : j ∈ Finset.range c) :
      log (1-(j : ℝ)*u)+log (1-(j : ℝ)*v)-
        log (1-lam*h+(j+1)*lam*u*v) ≤
      -(j : ℝ)*h - (j : ℝ)^2*(u^2+v^2)/2 + lam*h -
        (j+1)*lam*u*v + lam^2*h^2/2 + lam^3*h^3 := by
    have hj' := Finset.mem_range.mp hj
    have hjc : (j : ℝ)+1 ≤ c := by exact_mod_cast (Nat.succ_le_of_lt hj')
    let z := lam*h-(j+1)*lam*u*v
    have hju : ((j : ℝ)+1)*u ≤ 1 :=
      (mul_le_mul_of_nonneg_right hjc hu).trans hcu
    have hz : 0 ≤ z := by
      have H := mul_le_mul_of_nonneg_right hju (mul_nonneg hl hv)
      dsimp [z,h]
      nlinarith only [H,mul_nonneg hl hu]
    have hz' : z ≤ lam*h := by
      exact sub_le_self _ (by positivity)
    have hu' : 0 ≤ (j : ℝ)*u := by positivity
    have hv' : 0 ≤ (j : ℝ)*v := by positivity
    have h₂ := log_one_sub_le_cubic ⟨hu',hU j hj'⟩
    have h₃ := log_one_sub_le_cubic ⟨hv',hV j hj'⟩
    have h₄ := neg_log_one_sub_le ⟨hz,hz'.trans hsmall⟩
    have hz₂ := pow_le_pow_left₀ hz hz' 2
    have hz₃ := pow_le_pow_left₀ hz hz' 3
    rw [mul_pow] at hz₂ hz₃
    rw [show 1-lam*h+(j+1)*lam*u*v=1-z by dsimp [z]; ring]
    dsimp [z] at h₄
    nlinarith only [h₂,h₃,h₄,hz₂,hz₃,pow_nonneg hu' 3,pow_nonneg hv' 3]
  unfold countLogCorrection
  apply (Finset.sum_le_sum H).trans
  suffices he : (∑ j ∈ Finset.range c,
      (-(j : ℝ)*h - (j : ℝ)^2*(u^2+v^2)/2 + lam*h -
        (j+1)*lam*u*v + lam^2*h^2/2 + lam^3*h^3)) =
       -(u+v)*(c*(c-1))/2 - (u^2+v^2)*(c*(c-1)*(2*c-1))/12 +
       c*lam*(u+v) - lam*u*v*(c*(c+1))/2 +
       c*lam^2*(u+v)^2/2 + c*lam^3*(u+v)^3 from he.le
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.sum_mul,← Finset.sum_div,
    Finset.sum_const,Finset.card_range,nsmul_eq_mul,← Finset.sum_neg_distrib]
  rw [sum_range_linear_real, sum_range_square_real]
  simp only [Finset.sum_add_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul, mul_one,
    sum_range_linear_real, h]
  rw [Finset.sum_neg_distrib, sum_range_linear_real]
  ring

private theorem mass_log_factor {K N k c : ℕ} (hK : 0 < K) (hk : 0 < k)
    (hgap : K+k < N) (hcK : c ≤ K) (hck : c ≤ k) :
    let u := (k : ℝ)⁻¹
    let v := (K : ℝ)⁻¹
    let r := (K : ℝ)*k/N
    log (mass K N k c) =
      log (mass K N k 0) + (c : ℝ)*log r - log (c.factorial : ℝ) +
        countLogCorrection u v r c := by
  intro u v r
  have hK' : 0 < (K : ℝ) := Nat.cast_pos.mpr hK
  have hk' : 0 < (k : ℝ) := Nat.cast_pos.mpr hk
  have hN' : 0 < (N : ℝ) := Nat.cast_pos.mpr (by omega)
  have hr : 0 < r := by positivity
  have hgap' : (K : ℝ)+k < N := by exact_mod_cast hgap
  have hPop : r*(u+v) = ((K : ℝ)+k)/N := by
    dsimp [r,u,v]
    field_simp
    <;> ring
  revert hcK hck
  induction c with
  | zero => simp [countLogCorrection]
  | succ j ih =>
    intro hjK hjk
    have hjK' : j < K := hjK
    have hjk' : j < k := hjk
    have hjKℝ : (j : ℝ) < K := by exact_mod_cast hjK'
    have hjkℝ : (j : ℝ) < k := by exact_mod_cast hjk'
    have h₁ : 0 < 1-(j : ℝ)*u := sub_pos.mpr ((div_lt_one hk').mpr hjkℝ)
    have h₂ : 0 < 1-(j : ℝ)*v := sub_pos.mpr ((div_lt_one hK').mpr hjKℝ)
    have h₃ : 0 < 1-r*(u+v)+(j+1)*r*u*v := by
      have H : 0 < 1-r*(u+v) := by rw [hPop]; exact sub_pos.mpr ((div_lt_one hN').mpr hgap')
      exact add_pos_of_pos_of_nonneg H (by positivity)
    have hj' : 0 < (j : ℝ)+1 := by positivity
    have hmj := mass_positive hgap hjK'.le hjk'.le
    have he : mass K N k (j+1) =
        mass K N k j * (r/((j : ℝ)+1)) *
          (1-(j : ℝ)*u) * (1-(j : ℝ)*v) / (1-r*(u+v)+(j+1)*r*u*v) := by
      rw [raw_mass_ratio hgap hjK' hjk']
      have he : 1-r*(u+v)+(j+1)*r*u*v = ((N : ℝ)+j+1-K-k)/N := by
        rw [hPop]
        dsimp [r,u,v]
        field_simp
        <;> ring
      rw [he]
      dsimp [r,u,v]
      field_simp
      <;> ring
    rw [he, log_div (by positivity) h₃.ne', log_mul (by positivity) h₂.ne',
      log_mul (by positivity) h₁.ne', log_mul hmj.ne' (div_pos hr hj').ne',
      log_div hr.ne' hj'.ne', ih hjK'.le hjk'.le]
    rw [Nat.factorial_succ, Nat.cast_mul, Nat.cast_succ, log_mul hj'.ne' (by positivity)]
    simp only [countLogCorrection, Finset.sum_range_succ]
    ring

/-- The quadratic coefficient in the average log likelihood relative
to the Poisson log likelihood at the urn rate. -/
noncomputable def quadraticCorrection {h : ℕ} (x : Fin h → ℕ) (r u v : ℝ) : ℝ :=
  let μ := BinomialSize.mean x
  let f₂ := (∑ i, (x i : ℝ)*((x i : ℝ)-1))/h
  let f₃ := (∑ i, (x i : ℝ)*((x i : ℝ)-1)*((x i : ℝ)-2))/h
  r^2*u*v/2 - r^3*((u^2+v^2)/3+u*v/2) -
    (u^2+v^2)*(f₃/6+f₂/4) - r*u*v*(f₂/2+μ) + μ*r^2*(u+v)^2/2

/-- The Poisson log likelihood at a supplied positive rate. -/
noncomputable def poissonLogAt {h : ℕ} (x : Fin h → ℕ) (r : ℝ) : ℝ :=
  ∑ i, ((x i : ℝ)*log r-log ((x i).factorial : ℝ)-r)

private theorem mean_sum {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    (∑ i, (x i : ℝ)) = (h : ℝ)*BinomialSize.mean x := by
  unfold BinomialSize.mean
  field_simp

private theorem factorial_second {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ) :
    (∑ i, (x i : ℝ)*((x i : ℝ)-1)) =
      (h : ℝ)*(BinomialSize.variance x+(BinomialSize.mean x)^2-BinomialSize.mean x) := by
  let μ := BinomialSize.mean x
  have hpos : 0 < (h : ℝ) := Nat.cast_pos.mpr hh
  have hVar : (h : ℝ)*BinomialSize.variance x = ∑ i, ((x i : ℝ)-μ)^2 := by
    unfold BinomialSize.variance
    field_simp <;> rfl
  have H (i : Fin h) : ((x i : ℝ)-μ)^2 = (x i : ℝ)^2 - (2*μ)*(x i : ℝ)+μ^2 := by ring
  simp_rw [H, Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mean_sum hh x] at hVar
  simp_rw [mul_sub_one, ← pow_two, Finset.sum_sub_distrib, mean_sum hh x]
  linarith only [hVar, show (h : ℝ)*(BinomialSize.variance x+μ^2-μ) =
    h*BinomialSize.variance x+h*μ^2-h*μ by ring]

/-- The uniform cubic upper remainder for jointly growing design counts.
It applies once the sum of the design fractions is at most one half. -/
theorem log_likelihood_upper {h K N k : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hK : 0 < K) (hk : 0 < k) (hc : ∀ i, Compatible K N k (x i))
    (hsmall : ((K : ℝ)+k)/N ≤ 1/2) :
    let μ := BinomialSize.mean x
    let u := (k : ℝ)⁻¹
    let v := (K : ℝ)⁻¹
    let r := (K : ℝ)*k/N
    (log (likelihood K N k x) - poissonLogAt x r)/h ≤
      -(u+v)/2*((r-μ)^2+BinomialSize.variance x-μ) +
      quadraticCorrection x r u v + (1/2+μ)*r^3*(u+v)^3 := by
  intro μ u v r
  have hNpos : 0 < N := hK.trans_le (hc ⟨0,hh⟩).1
  have hN' : 0 < (N : ℝ) := Nat.cast_pos.mpr hNpos
  have hK' : 0 < (K : ℝ) := Nat.cast_pos.mpr hK
  have hk' : 0 < (k : ℝ) := Nat.cast_pos.mpr hk
  have hh' : 0 < (h : ℝ) := Nat.cast_pos.mpr hh
  have hu : 0 ≤ u := by positivity
  have hv : 0 ≤ v := by positivity
  have hr : 0 ≤ r := by positivity
  have hp : r*(u+v) = ((K : ℝ)+k)/N := by
    dsimp [r,u,v]
    field_simp
    <;> ring
  have hrate : r*(u+v) ≤ 1/2 := hp ▸ hsmall
  have hgap : K+k < N := by
    have H := (div_le_iff₀ hN').mp hsmall
    exact_mod_cast (show (K : ℝ)+k < N by linarith)
  have hz : log (mass K N k 0) ≤
      -r - r^2*(u+v)/2 + r^2*u*v/2 - r^3*((u^2+v^2)/3+u*v/2) +
        r^3*(u+v)^3/2 := zero_mass_log_upper hK hk hgap
  let Z := -r^2*(u+v)/2 + r^2*u*v/2 - r^3*((u^2+v^2)/3+u*v/2) +
        r^3*(u+v)^3/2
  let T (c : ℝ) := Z -
      (u+v)*(c*(c-1))/2 - (u^2+v^2)*(c*(c-1)*(2*c-1))/12 +
      c*r*(u+v) - r*u*v*(c*(c+1))/2 +
      c*r^2*(u+v)^2/2 + c*r^3*(u+v)^3
  have hcell (i : Fin h) :
      log (mass K N k (x i)) - ((x i : ℝ)*log r-log ((x i).factorial : ℝ)-r)
        ≤ T (x i) := by
    have hcK : x i ≤ K := (hc i).2.2.1
    have hck : x i ≤ k := (hc i).2.2.2.1
    rw [mass_log_factor hK hk hgap hcK hck]
    have H := countLogCorrection_upper hu hv hr hrate
      ((div_le_one hk').mpr (by exact_mod_cast hck))
      ((div_le_one hK').mpr (by exact_mod_cast hcK))
      (fun j hj ↦ (div_lt_one hk').mpr (by exact_mod_cast hj.trans_le hck))
      (fun j hj ↦ (div_lt_one hK').mpr (by exact_mod_cast hj.trans_le hcK))
    dsimp [T,Z]
    linarith only [hz,H]
  unfold likelihood poissonLogAt
  rw [log_prod (fun i _ ↦ (mass_positive hgap (hc i).2.2.1 (hc i).2.2.2.1).ne'),
    ← Finset.sum_sub_distrib]
  apply (div_le_div_of_nonneg_right (Finset.sum_le_sum fun i _ ↦ hcell i) hh'.le).trans
  have hform (c : ℝ) : T c =
      Z + (-(u+v)/2-(u^2+v^2)/4-r*u*v/2)*(c*(c-1)) -
        (u^2+v^2)/6*(c*(c-1)*(c-2)) +
        (r*(u+v)-r*u*v+r^2*(u+v)^2/2+r^3*(u+v)^3)*c := by
    unfold T
    ring
  apply le_of_eq
  simp_rw [hform]
  simp only [Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  rw [mean_sum hh x]
  unfold quadraticCorrection
  dsimp only
  have hs2 := factorial_second hh x
  dsimp [μ] at hs2 ⊢
  field_simp
  unfold Z
  nlinarith only [congrArg (fun w : ℝ ↦ (u+v)*w) hs2]

private theorem likelihood_le_one {h K N k : ℕ} {x : Fin h → ℕ}
    (hx : ∀ i, Compatible K N k (x i)) : likelihood K N k x ≤ 1 := by
  unfold likelihood
  refine Finset.prod_le_one₀ (fun i _ ↦ ?_) (fun i _ ↦ ?_)
  · rw [mass_choose (hx i)]
    positivity
  · have hc := hx i
    rw [mass_choose hc, div_le_iff₀ (Nat.cast_pos.mpr (Nat.choose_pos hc.2.1)), one_mul]
    have hm : (x i, k-x i) ∈ Finset.antidiagonal k := by
      rw [Finset.mem_antidiagonal, Nat.add_sub_of_le hc.2.2.2.1]
    have he : K + (N-K) = N := Nat.add_sub_of_le hc.1
    exact_mod_cast (show K.choose (x i) * (N-K).choose (k-x i) ≤ N.choose k from by
      conv_rhs => rw [← he, Nat.add_choose_eq]
      exact Finset.single_le_sum
        (f := fun ij : ℕ × ℕ ↦ K.choose ij.1 * (N-K).choose ij.2)
        (fun _ _ ↦ Nat.zero_le _) hm)

private theorem poisson_exp {h : ℕ} (x : Fin h → ℕ) {r : ℝ} (hr : 0 < r) :
    exp (poissonLogAt x r) = ∏ i, r^x i / (x i).factorial * exp (-r) := by
  unfold poissonLogAt
  rw [exp_sum]
  apply Finset.prod_congr rfl
  intro i _
  rw [exp_sub,exp_sub,exp_nat_mul,exp_log hr,exp_log (by positivity : 0 < ((x i).factorial : ℝ)),
    exp_neg,div_eq_mul_inv]

private theorem poisson_strict {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    {r : ℝ} (hr : 0 < r) (hμ : 0 < BinomialSize.mean x) :
    poissonLogAt x r ≤ poissonLogAt x (BinomialSize.mean x) ∧
    (r ≠ BinomialSize.mean x → poissonLogAt x r < poissonLogAt x (BinomialSize.mean x)) := by
  let μ := BinomialSize.mean x
  have hlog := log_le_sub_one_of_pos (div_pos hr hμ)
  have ht (hn : r ≠ μ) : log (r/μ) < r/μ-1 :=
    log_lt_sub_one_of_pos (div_pos hr hμ) (by
      intro H
      exact hn ((div_eq_iff hμ.ne').mp H |>.trans (one_mul _)))
  have he : poissonLogAt x r - poissonLogAt x μ =
      h*μ*(log (r/μ)-(r/μ-1)) := by
    unfold poissonLogAt
    rw [← Finset.sum_sub_distrib]
    have hcons (j : Fin h) :
        (x j : ℝ)*log r - log ((x j).factorial : ℝ) - r -
          ((x j : ℝ)*log μ-log ((x j).factorial : ℝ)-μ) =
        (x j : ℝ)*(log r-log μ)-(r-μ) := by ring
    simp_rw [hcons]
    simp only [Finset.sum_sub_distrib,← Finset.sum_mul,Finset.sum_const,Finset.card_univ,
      Fintype.card_fin,nsmul_eq_mul,mean_sum hh x]
    change (h : ℝ)*μ*(log r-log μ)-(h*r-h*μ) = h*μ*(log (r/μ)-(r/μ-1))
    rw [log_div hr.ne' (show μ ≠ 0 from hμ.ne')]
    field_simp [show μ ≠ 0 from hμ.ne']
    <;> ring
  have hcoef : 0 < (h : ℝ)*μ := mul_pos (Nat.cast_pos.mpr hh) hμ
  exact ⟨sub_nonpos.mp (he.symm ▸ mul_nonpos_of_nonneg_of_nonpos hcoef.le (sub_nonpos.mpr hlog)),
    fun hn ↦ sub_neg.mp (he.symm ▸ mul_neg_of_pos_of_neg hcoef (sub_neg.mpr (ht hn)))⟩

private theorem quadratic_tendsto {h : ℕ} (x : Fin h → ℕ)
    {u v : ℕ → ℝ} {a b : ℝ}
    (hu : Tendsto u atTop (𝓝 a)) (hv : Tendsto v atTop (𝓝 b)) :
    Tendsto (fun t ↦ quadraticCorrection x (u t) (v t) (1-v t)) atTop
      (𝓝 (quadraticCorrection x a b (1-b))) := by
  let q : ℝ × ℝ → ℝ := fun z ↦ quadraticCorrection x z.1 z.2 (1-z.2)
  have hc : Continuous q := by
    unfold q quadraticCorrection
    fun_prop
  have hd : ContinuousAt q (a,b) := hc.continuousAt
  have huv : Tendsto (fun t ↦ (u t,v t)) atTop (𝓝 (a,b)) := hu.prodMk_nhds hv
  exact Tendsto.comp (f := fun t ↦ (u t,v t)) (g := q) hd huv

set_option maxHeartbeats 700000 in
/-- At or above Poisson dispersion, the entire jointly growing corner
is eventually strictly below the fitted Poisson height. -/
theorem poisson_corner_cutoff {h : ℕ} (hh : 0 < h) (x : Fin h → ℕ)
    (hX : 0 < ∑ i, x i) (hV : BinomialSize.mean x ≤ BinomialSize.variance x) :
    let μ := BinomialSize.mean x
    let P := ∏ i, μ^x i / (x i).factorial * exp (-μ)
    ∃ S : ℕ, ∀ K N k : ℕ, S ≤ K → S ≤ k →
      (∀ i, Compatible K N k (x i)) → likelihood K N k x < P := by
  classical
  intro μ P
  have hμ : 0 < μ := div_pos (by exact_mod_cast hX) (Nat.cast_pos.mpr hh)
  have hP : 0 < P := by dsimp [P]; positivity
  by_contra! h
  choose K N k hK hk hc hL using fun t : ℕ ↦ h (t+1)
  have hKtop : Tendsto K atTop atTop :=
    tendsto_atTop_mono (fun t ↦ (Nat.le_succ t).trans (hK t)) tendsto_id
  have hktop : Tendsto k atTop atTop :=
    tendsto_atTop_mono (fun t ↦ (Nat.le_succ t).trans (hk t)) tendsto_id
  have hNtop : Tendsto N atTop atTop :=
    tendsto_atTop_mono (fun t ↦ (hc t ⟨0,hh⟩).1) hKtop
  have hI (t : ℕ) : likelihood (K t) (N t) (k t) x ∈ Icc P 1 :=
    ⟨hL t,likelihood_le_one (hc t)⟩
  obtain ⟨L,hLi,f,hf,hlim⟩ := isCompact_Icc.tendsto_subseq hI
  have hLp : 0 < L := hP.trans_le hLi.1
  have H := Base7bHyper.positive_population_escape hh x (K ∘ f) (N ∘ f) (k ∘ f)
    (fun t i ↦ hc (f t) i) (hNtop.comp hf.tendsto_atTop) hLp hlim
  rcases H with ⟨d,hd,p,hp,g,hg,hdesign,hheight,_⟩ |
    ⟨r,hr,g,hg,hKg,hkg,hrg,hr',hheight,_⟩
  · rcases hdesign with ⟨hconst,_⟩ | ⟨hconst,_⟩
    · have H := (hktop.comp (hf.tendsto_atTop.comp hg)).eventually_ge_atTop (d+1)
      obtain ⟨t,ht⟩ := H.exists
      have HH := hconst t
      change k (f (g t)) = d at HH
      change d+1 ≤ k (f (g t)) at ht
      omega
    · have H := (hKtop.comp (hf.tendsto_atTop.comp hg)).eventually_ge_atTop (d+1)
      obtain ⟨t,ht⟩ := H.exists
      have HH := hconst t
      change K (f (g t)) = d at HH
      change d+1 ≤ K (f (g t)) at ht
      omega
  have hrp : 0 < r := hr' hX
  have hrμ : r = μ := by
    by_contra hne
    have H := exp_lt_exp.mpr ((poisson_strict hh x hrp hμ).2 hne)
    rw [poisson_exp x hrp,poisson_exp x hμ,← hheight] at H
    exact H.not_ge hLi.1
  subst r
  let j (t : ℕ) := f (g t)
  let U (t : ℕ) := ((k (j t) : ℕ) : ℝ)⁻¹
  let V (t : ℕ) := ((K (j t) : ℕ) : ℝ)⁻¹
  let R (t : ℕ) : ℝ := (K (j t) : ℝ)*k (j t)/N (j t)
  let T (t : ℕ) := U t+V t
  have hU : Tendsto U atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop.comp hkg)
  have hV' : Tendsto V atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop.comp hKg)
  have hR : Tendsto R atTop (𝓝 μ) := hrg
  have hT : Tendsto T atTop (𝓝 0) := by simpa only [zero_add] using hU.add hV'
  have hTp (t : ℕ) : 0 < T t := by
    have hk' : 0 < k (j t) := (Nat.zero_lt_succ _).trans_le (hk (j t))
    have hK' : 0 < K (j t) := (Nat.zero_lt_succ _).trans_le (hK (j t))
    dsimp [T,U,V]
    positivity
  let A (t : ℕ) := U t/T t
  have hA (t : ℕ) : A t ∈ Icc 0 1 :=
    ⟨by dsimp [A,U]; positivity, (div_le_one (hTp t)).mpr
      (le_add_of_nonneg_right (by dsimp [V]; positivity))⟩
  obtain ⟨b,hb,e,he,hab⟩ := isCompact_Icc.tendsto_subseq hA
  have hRt : Tendsto (fun t : ℕ ↦ R (e t)) atTop (𝓝 μ) := hR.comp he.tendsto_atTop
  have hTt : Tendsto (fun t : ℕ ↦ T (e t)) atTop (𝓝 0) := hT.comp he.tendsto_atTop
  let Q (t : ℕ) := quadraticCorrection x (R (e t)) (A (e t)) (1-A (e t))
  have hQ : Tendsto Q atTop (𝓝 (quadraticCorrection x μ b (1-b))) :=
    quadratic_tendsto x (u := fun t ↦ R (e t)) (v := fun t ↦ A (e t)) hRt hab
  have hQeq (t : ℕ) :
      quadraticCorrection x (R (e t)) (U (e t)) (V (e t)) = (T (e t))^2 * Q t := by
    have hta : T (e t)*A (e t) = U (e t) := by dsimp [A]; field_simp [(hTp (e t)).ne']
    have htb : T (e t)*(1-A (e t)) = V (e t) := by
      rw [mul_sub,mul_one,hta]
      simp [T]
    conv_lhs => rw [← hta,← htb]
    dsimp [quadraticCorrection,Q]
    ring
  let C (t : ℕ) := (1/2+μ)*R (e t)^3
  have hC : Tendsto C atTop (𝓝 ((1/2+μ)*μ^3)) := (hRt.pow 3).const_mul _
  have hsmall : ∀ᶠ t in atTop, R (e t)*T (e t) ≤ 1/2 := by
    have H : Tendsto (fun t ↦ R (e t)*T (e t)) atTop (𝓝 0) := by
      simpa only [mul_zero] using hRt.mul hTt
    exact (H.eventually_lt_const (by norm_num : (0 : ℝ) < 1/2)).mono fun _ h ↦ h.le
  have hupper : ∀ᶠ t in atTop,
      0 ≤ -T (e t)/2*((R (e t)-μ)^2+BinomialSize.variance x-μ) +
        T (e t)^2*Q t+C t*T (e t)^3 := by
    filter_upwards [hsmall] with t ht
    let a := j (e t)
    have hKa : 0 < K a := (Nat.zero_lt_succ _).trans_le (hK a)
    have hka : 0 < k a := (Nat.zero_lt_succ _).trans_le (hk a)
    have hNa : 0 < N a := hKa.trans_le (hc a ⟨0,hh⟩).1
    have hRpos : 0 < R (e t) := by
      exact div_pos (mul_pos (Nat.cast_pos.mpr hKa) (Nat.cast_pos.mpr hka)) (Nat.cast_pos.mpr hNa)
    have hRateEq : R (e t)*T (e t) = ((K a : ℝ)+k a)/N a := by
      change ((K a : ℝ)*k a/N a) * ((k a : ℝ)⁻¹+(K a : ℝ)⁻¹) = _
      field_simp [show (K a : ℝ) ≠ 0 by positivity,show (k a : ℝ) ≠ 0 by positivity]
      <;> ring
    have H := log_likelihood_upper hh x hKa hka (hc a) (hRateEq ▸ ht)
    change _ ≤ -T (e t)/2*((R (e t)-μ)^2+BinomialSize.variance x-μ)+
      quadraticCorrection x (R (e t)) (U (e t)) (V (e t))+C t*T (e t)^3 at H
    rw [hQeq] at H
    apply le_trans _ H
    apply div_nonneg _ (Nat.cast_nonneg _)
    apply sub_nonneg.mpr
    have hPois := (poisson_strict hh x hRpos hμ).1
    have hLL : poissonLogAt x μ ≤ log (likelihood (K a) (N a) (k a) x) := by
      rw [← log_exp (poissonLogAt x μ),poisson_exp x hμ]
      exact log_le_log hP (hL a)
    exact hPois.trans hLL
  have hbad : ∀ᶠ t in atTop,
      -T (e t)/2*((R (e t)-μ)^2+BinomialSize.variance x-μ) +
        T (e t)^2*Q t+C t*T (e t)^3 < 0 := by
    rcases hV.eq_or_lt with hV | hV
    · have hquad : quadraticCorrection x μ b (1-b) < 0 := by
        have H := D6HyperPoisson.equidispersion_quadratic_bound hh x hV.symm hb.1
          (sub_nonneg.mpr hb.2)
        have H' : quadraticCorrection x μ b (1-b) ≤ -(μ^2*(b+(1-b))^2)/12 := by
          dsimp [quadraticCorrection] at ⊢
          dsimp only at H
          convert H using 1 <;> ring
        rw [show (b+(1-b))^2=1 by ring] at H'
        have hμpos : 0 < μ^2 := sq_pos_of_pos hμ
        linarith only [H', hμpos]
      have hlim : Tendsto (fun t ↦ Q t+C t*T (e t)) atTop
          (𝓝 (quadraticCorrection x μ b (1-b))) := by
        simpa only [mul_zero,add_zero] using hQ.add (hC.mul hTt)
      filter_upwards [hlim.eventually_lt_const hquad] with t ht
      have hneg := mul_neg_of_pos_of_neg (sq_pos_of_pos (hTp (e t))) ht
      have hnon := mul_nonneg (div_nonneg (hTp (e t)).le (by norm_num : (0 : ℝ) ≤ 2))
        (sq_nonneg (R (e t)-μ))
      have hvEq : BinomialSize.variance x = μ := hV.symm
      rw [hvEq]
      nlinarith only [hneg,hnon]
    · have hlim : Tendsto (fun t ↦ -(BinomialSize.variance x-μ)/2+T (e t)*Q t+
          C t*T (e t)^2) atTop (𝓝 (-(BinomialSize.variance x-μ)/2)) := by
        simpa only [zero_mul,zero_pow (by decide : 2 ≠ 0),mul_zero,add_zero] using
          (tendsto_const_nhds.add (hTt.mul hQ)).add (hC.mul (hTt.pow 2))
      filter_upwards [hlim.eventually_lt_const (by linarith : -(BinomialSize.variance x-μ)/2 < 0)]
        with t ht
      have hneg := mul_neg_of_pos_of_neg (hTp (e t)) ht
      have hnon := mul_nonneg (div_nonneg (hTp (e t)).le (by norm_num : (0 : ℝ) ≤ 2))
        (sq_nonneg (R (e t)-μ))
      nlinarith only [hneg,hnon]
  obtain ⟨t,ht₁,ht₂⟩ := (hupper.and hbad).exists
  exact ht₂.not_ge ht₁

end UnivariateML.MC2HyperExpansion
end
