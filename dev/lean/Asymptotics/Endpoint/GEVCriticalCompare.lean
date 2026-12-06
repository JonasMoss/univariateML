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

theorem crossScore_sum_bound_below_three {n : ℕ} (d : ℕ → ℝ) (q : Param)
    (hβ : 0 ≤ q.2.2) (hβ2 : q.2.2 ≤ 3)
    (hf : ∀ i < n, 0 < q.1+d i) (y z : ℝ) :
    let S := ∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)
    let R := ∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)*
      |Real.log (q.1+d i)-q.2.1|
    let V := ∑ i ∈ Finset.range n,(q.1+d i)⁻¹
    |∑ i ∈ Finset.range n,crossScoreLog (d i) q y z| ≤ (V+10*S+3*R)*(|y|+|z|) := by
  let β := q.2.2
  let D (i : ℕ) := q.1+d i
  let A (i : ℕ) := Real.log (D i)-q.2.1
  let T (i : ℕ) := Real.exp (β*A i)
  have hpoint (i : ℕ) (hi : i < n) :
      |crossScoreLog (d i) q y z| ≤ ((D i)⁻¹+10*(T i/D i)+3*(T i/D i*|A i|))*(|y|+|z|) := by
    have hD : 0 < D i := hf i hi
    have hT : 0 ≤ T i := (Real.exp_pos _).le
    have hS : 0 ≤ T i/D i := div_nonneg hT hD.le
    have hV : 0 ≤ (D i)⁻¹ := inv_nonneg.mpr hD.le
    have hR : 0 ≤ T i/D i*|A i| := by positivity
    have heq : crossScoreLog (d i) q y z =
        (β^2*(T i/D i))*y+((D i)⁻¹-T i/D i-β*(T i/D i)*A i)*z := by
      change (z*(1-T i)-β*T i*(-β*y+z*A i))/D i = _
      ring
    rw [heq]
    have hB : |β^2*(T i/D i)| ≤ 9*(T i/D i) := by
      rw [abs_of_nonneg (mul_nonneg (sq_nonneg _) hS)]
      exact mul_le_mul_of_nonneg_right (show β^2 ≤ 9 by nlinarith only [hβ,hβ2]) hS
    have hC : |(D i)⁻¹-T i/D i-β*(T i/D i)*A i| ≤ (D i)⁻¹+T i/D i+3*(T i/D i*|A i|) := by
      calc
        _ ≤ |(D i)⁻¹-T i/D i|+|β*(T i/D i)*A i| := abs_sub _ _
        _ ≤ (D i)⁻¹+T i/D i+3*(T i/D i*|A i|) := by
          have hh := abs_sub ((D i)⁻¹) (T i/D i)
          rw [abs_of_nonneg hV,abs_of_nonneg hS] at hh
          have hh' : |β*(T i/D i)*A i| ≤ 3*(T i/D i*|A i|) := by
            rw [abs_mul,abs_of_nonneg (mul_nonneg hβ hS)]
            have h := mul_le_mul_of_nonneg_right hβ2 hR
            nlinarith only [h]
          linarith only [hh,hh']
    calc
      _ ≤ |β^2*(T i/D i)*y|+|((D i)⁻¹-T i/D i-β*(T i/D i)*A i)*z| := abs_add_le _ _
      _ ≤ 9*(T i/D i)*|y|+((D i)⁻¹+T i/D i+3*(T i/D i*|A i|))*|z| := by
        simpa only [abs_mul] using add_le_add (mul_le_mul_of_nonneg_right hB (abs_nonneg y))
          (mul_le_mul_of_nonneg_right hC (abs_nonneg z))
      _ ≤ _ := by
        let C := (D i)⁻¹+10*(T i/D i)+3*(T i/D i*|A i|)
        have h1 : 9*(T i/D i) ≤ C := by dsimp [C]; linarith only [hS,hV,hR]
        have h2 : (D i)⁻¹+T i/D i+3*(T i/D i*|A i|) ≤ C := by dsimp [C]; linarith only [hS]
        calc
          _ ≤ C*|y|+C*|z| := add_le_add (mul_le_mul_of_nonneg_right h1 (abs_nonneg _))
            (mul_le_mul_of_nonneg_right h2 (abs_nonneg _))
          _ = _ := by unfold C; ring
  dsimp only
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  calc
    _ ≤ ∑ i ∈ Finset.range n,((D i)⁻¹+10*(T i/D i)+3*(T i/D i*|A i|))*(|y|+|z|) :=
      Finset.sum_le_sum fun i hi ↦ hpoint i (Finset.mem_range.mp hi)
    _ = _ := by
      rw [← Finset.sum_mul,Finset.sum_add_distrib,Finset.sum_add_distrib,
        ← Finset.mul_sum,← Finset.mul_sum]

theorem reciprocal_sum_at_stationary_below_three {n : ℕ} (d : ℕ → ℝ) (q : Param)
    {γ C : ℝ} (hγ : 0 < γ) (hb : 1+γ ≤ q.2.2) (hb2 : q.2.2 ≤ 3) (hC : 0 ≤ C)
    (hf : ∀ i < n, 0 < q.1+d i)
    (hS : (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)) ≤ C*(n:ℝ))
    (hzero : ∑ i ∈ Finset.range n,endpointScoreLog (d i) q = 0) :
    (∑ i ∈ Finset.range n,(q.1+d i)⁻¹) ≤ (3*C/γ)*(n:ℝ) := by
  let V := ∑ i ∈ Finset.range n,(q.1+d i)⁻¹
  let S := ∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)
  have hV : 0 ≤ V := Finset.sum_nonneg fun i hi ↦ inv_nonneg.mpr (hf i (Finset.mem_range.mp hi)).le
  have hS0 : 0 ≤ S := Finset.sum_nonneg fun i hi ↦ div_nonneg (Real.exp_pos _).le (hf i (Finset.mem_range.mp hi)).le
  have heq : ∑ i ∈ Finset.range n,endpointScoreLog (d i) q = (q.2.2-1)*V-q.2.2*S := by
    unfold endpointScoreLog V S
    simp only [div_eq_mul_inv,Finset.sum_sub_distrib,mul_assoc,← Finset.mul_sum]
  rw [heq] at hzero
  have hh := mul_le_mul_of_nonneg_right (show γ≤q.2.2-1 by linarith only [hb]) hV
  have hh' := mul_le_mul hb2 hS hS0 (by norm_num : 0≤(3:ℝ))
  have hle : V*γ ≤ 3*C*(n:ℝ) := by nlinarith only [hh,hh',hzero]
  calc
    V ≤ (3*C*(n:ℝ))/γ := (le_div_iff₀ hγ).mpr hle
    _ = _ := by ring


theorem hybrid_residual_bound_below_three {n : ℕ} (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) {γ C C0 : ℝ} (hγ : 0 < γ) (hC : 0 ≤ C) (hC0 : 0 ≤ C0)
    (hfeas : ∀ q ∈ K, (1+γ ≤ q.2.2 ∧ q.2.2 ≤ 3) ∧ ∀ i < n, 0 < q.1+d i)
    (hS : ∀ q ∈ K,
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)) ≤ C*(n:ℝ) ∧
      (∑ i ∈ Finset.range n,Real.exp (q.2.2*(Real.log (q.1+d i)-q.2.1))/(q.1+d i)*
        |Real.log (q.1+d i)-q.2.1|) ≤ C*(n:ℝ))
    (b w0 β0 wv βv : ℝ) (hb : (b,w0,β0) ∈ K) (hv : (0,wv,βv) ∈ K)
    (hh : (b,wv,βv) ∈ K)
    (hV0 : ∑ i ∈ Finset.range n,(d i)⁻¹ ≤ C0*(n:ℝ))
    (hE : ∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,w0,β0) = 0)
    (hN : ∀ y z : ℝ, ∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (0,wv,βv) y z = 0)
    (p : Param) :
    |∑ i ∈ Finset.range n,lineScore (d i) (b,wv,βv) p 0| ≤
      (C0+3*C/γ+13*C)*(n:ℝ)*
      (|p.1| *(|wv-w0|+|βv-β0|)+|b| *(|p.2.1|+|p.2.2|)) := by
  let L := C0+3*C/γ+13*C
  have hL : 0 ≤ L := by dsimp [L]; positivity
  have hVb := reciprocal_sum_at_stationary_below_three d (b,w0,β0) hγ (hfeas _ hb).1.1 (hfeas _ hb).1.2 hC
    (hfeas _ hb).2 (hS _ hb).1 hE
  have hbfeas : ∀ i < n, 0 < b+d i := (hfeas _ hb).2
  have h0feas : ∀ i < n, 0 < d i := fun i hi ↦ by simpa using (hfeas _ hv).2 i hi
  have hV (e : ℝ) (he : min 0 b ≤ e) :
      ∑ i ∈ Finset.range n,(e+d i)⁻¹ ≤ (C0+3*C/γ)*(n:ℝ) := by
    have he' : 0 ≤ e ∨ b ≤ e := by
      rcases min_cases (0:ℝ) b with h|h
      · left; linarith only [he,h.1]
      · right; linarith only [he,h.1]
    rcases he' with he'|he'
    · have hle : ∑ i ∈ Finset.range n,(e+d i)⁻¹ ≤ ∑ i ∈ Finset.range n,(d i)⁻¹ := by
        apply Finset.sum_le_sum
        intro i hi
        have hd := h0feas i (Finset.mem_range.mp hi)
        exact (inv_le_inv₀ (add_pos_of_nonneg_of_pos he' hd) hd).mpr (by linarith only [he'])
      have hx := mul_nonneg (show 0 ≤ 3*C/γ by positivity) (Nat.cast_nonneg n : 0 ≤ (n:ℝ))
      linarith only [hle,hV0,hx]
    · have hle : ∑ i ∈ Finset.range n,(e+d i)⁻¹ ≤ ∑ i ∈ Finset.range n,(b+d i)⁻¹ := by
        apply Finset.sum_le_sum
        intro i hi
        have hd := hbfeas i (Finset.mem_range.mp hi)
        exact (inv_le_inv₀ (by linarith only [he',hd]) hd).mpr (by linarith only [he'])
      have hx := mul_nonneg hC0 (Nat.cast_nonneg n : 0 ≤ (n:ℝ))
      linarith only [hle,hVb,hx]
  have hcross (q : Param) (hq : q ∈ K) (he : min 0 b ≤ q.1) (y z : ℝ) :
      |∑ i ∈ Finset.range n,crossScoreLog (d i) q y z| ≤ L*(n:ℝ)*(|y|+|z|) := by
    have hh := crossScore_sum_bound_below_three d q (by linarith [(hfeas q hq).1.1]) (hfeas q hq).1.2 (hfeas q hq).2 y z
    dsimp only at hh
    refine hh.trans (mul_le_mul_of_nonneg_right ?_ (by positivity))
    have hV := hV q.1 he
    have hS := hS q hq
    dsimp [L]
    linarith only [hV,hS.1,hS.2]
  have hpath1 (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : (b,w0+t*(wv-w0),β0+t*(βv-β0)) ∈ K := by
    have he : (b,w0+t*(wv-w0),β0+t*(βv-β0)) = (1-t) • (b,w0,β0)+t • (b,wv,βv) := by
      ext <;> simp <;> ring
    rw [he]
    exact hK hb hh (by linarith [ht.2]) ht.1 (by ring)
  have hpath2 (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : (t*b,wv,βv) ∈ K := by
    have he : (t*b,wv,βv) = (1-t) • (0,wv,βv)+t • (b,wv,βv) := by
      ext <;> simp <;> ring
    rw [he]
    exact hK hv hh (by linarith [ht.2]) ht.1 (by ring)
  have hE' := endpointScore_diff_bound d (b,w0,β0) (wv-w0) (βv-β0)
    (L*(n:ℝ)*(|wv-w0|+|βv-β0|)) hbfeas
    (fun t ht ↦ hcross _ (hpath1 t ht) (min_le_right _ _) _ _)
  simp only [add_sub_cancel, add_sub_cancel_left, hE, sub_zero] at hE'
  have hE'' : |∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,wv,βv)| ≤ L*(n:ℝ)*(|wv-w0|+|βv-β0|) := by
    have hew : w0+(wv-w0)=wv := by ring
    have heb : β0+(βv-β0)=βv := by ring
    simpa only [hew,heb,hE,sub_zero] using hE'
  have hN' := nuisanceScore_diff_bound d (0,wv,βv) b p.2.1 p.2.2
    (L*(n:ℝ)*(|p.2.1|+|p.2.2|))
    (fun t ht i hi ↦ by simpa only [zero_add] using (hfeas _ (hpath2 t ht)).2 i hi)
    (fun t ht ↦ by
      have he : min 0 b ≤ t*b := by
        by_cases hb' : 0 ≤ b
        · rw [min_eq_left hb']; exact mul_nonneg ht.1 hb'
        · rw [min_eq_right (le_of_not_ge hb')]
          have hh := mul_le_mul_of_nonpos_right ht.2 (le_of_not_ge hb')
          linarith only [hh]
      simpa only [zero_add] using hcross _ (hpath2 t ht) he p.2.1 p.2.2)
  simp only [zero_add,hN,sub_zero] at hN'
  rw [show (∑ i ∈ Finset.range n,lineScore (d i) (b,wv,βv) p 0) =
      p.1*(∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,wv,βv))+
      ∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (b,wv,βv) p.2.1 p.2.2 by
      simp only [lineScore_zero,Finset.sum_add_distrib,← Finset.mul_sum]]
  calc
    _ ≤ |p.1| *|∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,wv,βv)|+
        |∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (b,wv,βv) p.2.1 p.2.2| := by
      simpa only [abs_mul] using abs_add_le
        (p.1*(∑ i ∈ Finset.range n,endpointScoreLog (d i) (b,wv,βv)))
        (∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (b,wv,βv) p.2.1 p.2.2)
    _ ≤ |p.1| *(L*(n:ℝ)*(|wv-w0|+|βv-β0|))+|b| *(L*(n:ℝ)*(|p.2.1|+|p.2.2|)) :=
      add_le_add (mul_le_mul_of_nonneg_left hE'' (abs_nonneg _)) hN'
    _ = _ := by unfold L; ring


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
  let N := Real.sqrt (n:ℝ)
  let D := mixedNorm r N (η0-h)
  have hN : 0 < N := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hN2 : N^2 = (n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg n)
  by_contra! hbad
  have hD : 0 < D := hε.trans_le hbad
  let t := ε/D
  have ht : 0 < t := div_pos hε hD
  have ht1 : t ≤ 1 := (div_le_iff₀ hD).mpr (by simpa using hbad)
  let p := t • (η0-h)
  have hp : mixedNorm r N p = ε := by
    rw [mixedNorm_smul ht.le]
    change (ε/D)*D = ε
    exact div_mul_cancel₀ _ hD.ne'
  have hcoords := mixedNorm_coords (r:=r) (N:=N) p
  rw [hp] at hcoords
  have hsegment (u : ℝ) (hu : u ∈ Icc (0:ℝ) 1) : h+u • p ∈ K := by
    have hut : 0 ≤ u*t := mul_nonneg hu.1 ht.le
    have hut1 : u*t ≤ 1 := by nlinarith only [mul_le_mul hu.2 ht1 ht.le (by norm_num : 0≤(1:ℝ))]
    have he : h+u • p = (1-u*t) • h+(u*t) • η0 := by
      dsimp [p]
      module
    rw [he]
    exact hK hh hm (sub_nonneg.mpr hut1) hut (by ring)
  let L := max 1 (8/k)
  have hL : 0 < L := zero_lt_one.trans_le (le_max_left _ _)
  have hL1 : 1 ≤ L := le_max_left _ _
  have hLE : 8/k ≤ L := le_max_right _ _
  let κ := c*ε^2/L
  have hbound (u : ℝ) (hu : u ∈ Icc (0:ℝ) 1) :
      κ ≤ ∑ i ∈ Finset.range n,lineCurvature (d i) (h+u • p) p := by
    let q := h+u • p
    let Q := ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2
    have hq := hsegment u hu
    have hQ : r^2/L ≤ Q := by
      have hsum : (∑ i ∈ Finset.range n,(d i)⁻¹^2) ≤ 4*Q := by
        rw [Finset.mul_sum]
        apply Finset.sum_le_sum
        intro i hi
        have hi' := Finset.mem_range.mp hi
        have hd : 0<d i := (div_pos (by positivity : 0<R+ε) hr).trans_le (hclear i hi')
        have hqpos := (hfeas q hq).2 i hi'
        have hp' : u*p.1 ≤ |p.1| := by
          calc
            _ ≤ u*|p.1| := mul_le_mul_of_nonneg_left (le_abs_self _) hu.1
            _ ≤ _ := by nlinarith only [mul_le_mul_of_nonneg_right hu.2 (abs_nonneg p.1)]
        have hgap : q.1≤d i := by
          have h₁ := mul_le_mul_of_nonneg_left (le_abs_self h.1) hr.le
          have h₂ := mul_le_mul_of_nonneg_left hp' hr.le
          have h₃ := (div_le_iff₀ hr).mp (hclear i hi')
          apply le_of_mul_le_mul_left (a:=r) _ hr
          change r*(h.1+u*p.1)≤r*d i
          nlinarith only [h₁,h₂,h₃,hhR,hcoords.1]
        have hinv := (inv_le_inv₀ (show 0<2*d i by positivity) hqpos).mpr (by linarith only [hgap])
        have hs := pow_le_pow_left₀ (inv_nonneg.mpr (show 0≤2*d i by positivity)) hinv 2
        have he : 4*((2*d i)⁻¹)^2=(d i)⁻¹^2 := by field_simp [hd.ne']; ring
        rw [← he]
        exact mul_le_mul_of_nonneg_left hs (by norm_num)
      have hQ' : k*r^2/8≤Q := by linarith only [hcrit,hsum]
      have hh' : 1/L≤k/8 := by
        have h := (div_le_iff₀ hk).mp hLE
        apply (div_le_iff₀ hL).mpr
        nlinarith only [h]
      have hh := mul_le_mul_of_nonneg_right hh' (sq_nonneg r)
      calc
        _ = (1/L)*r^2 := by ring
        _ ≤ _ := by nlinarith only [hh,hQ']
    have hQ0 : 0 ≤ Q := Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
    have hnorm2 : ε^2 ≤ r^2*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2) := by
      unfold mixedNorm at hp
      have ha1 : 0 ≤ r^2*p.1^2 := by positivity
      have ha2 : 0 ≤ (n:ℝ)*p.2.1^2 := by positivity
      have ha3 : 0 ≤ (n:ℝ)*p.2.2^2 := by positivity
      rcases max_cases (r*|p.1|) (max (N*|p.2.1|) (N*|p.2.2|)) with ha|ha
      · have he : r*|p.1| = ε := ha.1.symm.trans hp
        have he2 := congrArg (fun x : ℝ ↦ x^2) he
        rw [mul_pow,sq_abs] at he2
        nlinarith only [he2,ha2,ha3]
      · rcases max_cases (N*|p.2.1|) (N*|p.2.2|) with hb|hb
        · have he : N*|p.2.1| = ε := hb.1.symm.trans (ha.1.symm.trans hp)
          have he2 := congrArg (fun x : ℝ ↦ x^2) he
          rw [mul_pow,sq_abs,hN2] at he2
          nlinarith only [he2,ha1,ha3]
        · have he : N*|p.2.2| = ε := hb.1.symm.trans (ha.1.symm.trans hp)
          have he2 := congrArg (fun x : ℝ ↦ x^2) he
          rw [mul_pow,sq_abs,hN2] at he2
          nlinarith only [he2,ha1,ha2]
    have hqL : r^2 ≤ Q*L := (div_le_iff₀ hL).mp hQ
    have hx := mul_le_mul_of_nonneg_right hqL (sq_nonneg p.1)
    have hy := mul_le_mul_of_nonneg_right hL1 (show 0 ≤ (n:ℝ)*(p.2.1^2+p.2.2^2) by positivity)
    have hsmall' : ε^2 ≤ L*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) := by
      nlinarith only [hnorm2,hx,hy]
    have hh' : κ ≤ c*(Q*p.1^2+(n:ℝ)*(p.2.1^2+p.2.2^2)) := by
      unfold κ
      apply (div_le_iff₀ hL).mpr
      have h := mul_le_mul_of_nonneg_left hsmall' hc.le
      nlinarith only [h]
    exact hh'.trans (hcurv q hq p)
  have hsmall' : ∑ i ∈ Finset.range n,lineScore (d i) h p 0 < κ/2 := by
    have h := hscore p
    rw [hp] at h
    have hh := (le_abs_self _).trans h
    unfold κ
    have he : c*ε^2/L/2 = c*ε^2/(2*L) := by ring
    rw [he]
    exact hh.trans_lt hsmall
  have hdrop := line_drop_of_curvature d h p κ
    (fun u hu ↦ hfeas _ (hsegment u hu)) hbound hsmall'
  have hconcave : ConcaveOn ℝ K (fun q ↦ ∑ i ∈ Finset.range n,localLog (d i) q) := by
    apply StrictConcaveOn.concaveOn
    apply strictConcave_of_lineCurvature d K hK hfeas
    intro q hq v hv
    have hQ : 0 < ∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2 :=
      Finset.sum_pos (fun i hi ↦ sq_pos_of_pos (inv_pos.mpr ((hfeas _ hq).2 i (Finset.mem_range.mp hi))))
        ⟨0,Finset.mem_range.mpr hn⟩
    have hv' : v.1 ≠ 0 ∨ v.2.1 ≠ 0 ∨ v.2.2 ≠ 0 := by
      by_contra! h
      exact hv (Prod.ext h.1 (Prod.ext h.2.1 h.2.2))
    have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
    have hpos : 0 < (∑ i ∈ Finset.range n,((q.1+d i)⁻¹)^2)*v.1^2+(n:ℝ)*(v.2.1^2+v.2.2^2) := by
      rcases hv' with h|h|h
      · exact add_pos_of_pos_of_nonneg (mul_pos hQ (sq_pos_of_ne_zero h)) (by positivity)
      · exact add_pos_of_nonneg_of_pos (by positivity) (mul_pos hn' (add_pos_of_pos_of_nonneg (sq_pos_of_ne_zero h) (sq_nonneg _)))
      · exact add_pos_of_nonneg_of_pos (by positivity) (mul_pos hn' (add_pos_of_nonneg_of_pos (sq_nonneg _) (sq_pos_of_ne_zero h)))
    exact (mul_pos hc hpos).trans_le (hcurv _ hq v)
  have hle := hconcave.2 hh hm (show 0 ≤ 1-t by linarith) ht.le (by ring : 1-t+t=1)
  have he : h+p = (1-t) • h+t • η0 := by dsimp [p]; module
  rw [← he] at hle
  change (1-t)*(∑ i ∈ Finset.range n,localLog (d i) h)+t*(∑ i ∈ Finset.range n,localLog (d i) η0)
    ≤ ∑ i ∈ Finset.range n,localLog (d i) (h+p) at hle
  have hh' := mul_le_mul_of_nonneg_left hmax ht.le
  linarith only [hle,hdrop,hh']


end Asymptotics.Endpoint.GEV
end
