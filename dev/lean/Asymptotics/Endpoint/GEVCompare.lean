module

public import Asymptotics.Endpoint.GEVCross

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Threshold.JumpJoint
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.MeasureTheory.Measure.Real
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Asymptotics.LogLocScale.Weibull
import all Asymptotics.LogLocScale.Weibull
import all Asymptotics.LocScale.Gumbel
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.JoinsGEV
import all UnivariateML.Family.EVGEV

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Endpoint-score comparison along a nuisance-coordinate line. -/
theorem endpointScore_diff_bound {n : ℕ} (d : ℕ → ℝ) (q : Param) (y z C : ℝ)
    (hf : ∀ i < n, 0 < q.1+d i)
    (hbound : ∀ t ∈ Icc (0:ℝ) 1,
      |∑ i ∈ Finset.range n,crossScoreLog (d i) (q.1,q.2.1+t*y,q.2.2+t*z) y z|
        ≤ C) :
    |(∑ i ∈ Finset.range n,endpointScoreLog (d i) (q.1,q.2.1+y,q.2.2+z))-
      ∑ i ∈ Finset.range n,endpointScoreLog (d i) q| ≤ C := by
  let F (t : ℝ) := ∑ i ∈ Finset.range n,endpointScoreLog (d i) (q.1,q.2.1+t*y,q.2.2+t*z)
  let G (t : ℝ) := ∑ i ∈ Finset.range n,crossScoreLog (d i) (q.1,q.2.1+t*y,q.2.2+t*z) y z
  have hf' (t : ℝ) : HasDerivAt F (G t) t :=
    HasDerivAt.fun_sum (u:=Finset.range n) fun i hi ↦ endpointScoreLog_deriv_nuisance (hf i (Finset.mem_range.mp hi))
  have hh := norm_image_sub_le_of_norm_deriv_le_segment_01'
    (f:=F) (f':=G) (C:=C) (fun t ht ↦ (hf' t).hasDerivWithinAt)
    (fun t ht ↦ by rw [Real.norm_eq_abs]; exact hbound t (Ico_subset_Icc_self ht))
  rw [Real.norm_eq_abs] at hh
  simpa [F] using hh

/-- Nuisance-score comparison along an endpoint-coordinate line. -/
theorem nuisanceScore_diff_bound {n : ℕ} (d : ℕ → ℝ) (q : Param) (x y z C : ℝ)
    (hf : ∀ t ∈ Icc (0:ℝ) 1, ∀ i < n, 0 < q.1+t*x+d i)
    (hbound : ∀ t ∈ Icc (0:ℝ) 1,
      |∑ i ∈ Finset.range n,crossScoreLog (d i) (q.1+t*x,q.2.1,q.2.2) y z|
        ≤ C) :
    |(∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (q.1+x,q.2.1,q.2.2) y z)-
      ∑ i ∈ Finset.range n,nuisanceScoreLog (d i) q y z| ≤ |x| * C := by
  let F (t : ℝ) := ∑ i ∈ Finset.range n,nuisanceScoreLog (d i) (q.1+t*x,q.2.1,q.2.2) y z
  let G (t : ℝ) := x*∑ i ∈ Finset.range n,crossScoreLog (d i) (q.1+t*x,q.2.1,q.2.2) y z
  have hf' (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : HasDerivAt F (G t) t := by
    dsimp [F,G]
    rw [Finset.mul_sum]
    refine HasDerivAt.fun_sum (u:=Finset.range n) fun i hi ↦ ?_
    have hh := nuisanceScoreLog_deriv_endpoint (q:=q) (y:=y) (z:=z)
        (t:=t*x) (hf t ht i (Finset.mem_range.mp hi))
    simpa [Function.comp_def,mul_comm] using hh.comp t ((hasDerivAt_id t).mul_const x)
  have hh := norm_image_sub_le_of_norm_deriv_le_segment_01'
    (f:=F) (f':=G) (C:=|x| * C) (fun t ht ↦ (hf' t ht).hasDerivWithinAt)
    (fun t ht ↦ by
      rw [Real.norm_eq_abs]
      unfold G
      rw [abs_mul]
      exact mul_le_mul_of_nonneg_left (hbound t (Ico_subset_Icc_self ht)) (abs_nonneg _))
  rw [Real.norm_eq_abs] at hh
  simpa [F] using hh

/-- A local maximizer in the feasible chart has zero directional score. -/
theorem stationary_of_localMax {n : ℕ} (d : ℕ → ℝ) (q p : Param)
    (hb : 0 < q.2.2) (hf : ∀ i < n, 0 < q.1+d i)
    (hm : IsLocalMax (fun q ↦ ∑ i ∈ Finset.range n,localLog (d i) q) q) :
    p.1*(∑ i ∈ Finset.range n,endpointScoreLog (d i) q)+
      (∑ i ∈ Finset.range n,nuisanceScoreLog (d i) q p.2.1 p.2.2) = 0 := by
  let Q (t : ℝ) : Param := q+t • p
  have hQ0 : Q 0 = q := by simp [Q]
  have hQ : Continuous Q := by unfold Q; fun_prop
  have hm' : IsLocalMax (fun t ↦ ∑ i ∈ Finset.range n,localLog (d i) (Q t)) 0 := by
    have hh : IsLocalMax (fun q ↦ ∑ i ∈ Finset.range n,localLog (d i) q) (Q 0) := hQ0 ▸ hm
    exact hh.comp_continuous hQ.continuousAt
  have hd : HasDerivAt (fun t ↦ ∑ i ∈ Finset.range n,localLog (d i) (Q t))
      (∑ i ∈ Finset.range n,lineScore (d i) q p 0) 0 :=
    HasDerivAt.fun_sum (u:=Finset.range n) fun i hi ↦
      lineScore_deriv (by simpa using hf i (Finset.mem_range.mp hi)) (by simpa using hb)
  have hz := hm'.hasDerivAt_eq_zero hd
  simpa only [lineScore_zero,Finset.sum_add_distrib,← Finset.mul_sum] using hz

/-- A uniform directional curvature margin and a small initial score force
a likelihood drop at unit distance along the line. -/
theorem line_drop_of_curvature {n : ℕ} (d : ℕ → ℝ) (q p : Param) (κ : ℝ)
    (hf : ∀ t ∈ Icc (0:ℝ) 1, (0 < (q+t • p).2.2) ∧
      ∀ i < n, 0 < (q+t • p).1+d i)
    (hcurv : ∀ t ∈ Icc (0:ℝ) 1, κ ≤ ∑ i ∈ Finset.range n,lineCurvature (d i) (q+t • p) p)
    (hscore : ∑ i ∈ Finset.range n,lineScore (d i) q p 0 < κ/2) :
    (∑ i ∈ Finset.range n,localLog (d i) (q+p)) <
      ∑ i ∈ Finset.range n,localLog (d i) q := by
  let F (t : ℝ) := ∑ i ∈ Finset.range n,localLog (d i) (q+t • p)
  let G (t : ℝ) := ∑ i ∈ Finset.range n,lineScore (d i) q p t
  let Q (t : ℝ) := ∑ i ∈ Finset.range n,lineCurvature (d i) (q+t • p) p
  have hF (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : HasDerivAt F (G t) t :=
    HasDerivAt.fun_sum (u:=Finset.range n) fun i hi ↦
      lineScore_deriv ((hf t ht).2 i (Finset.mem_range.mp hi)) (hf t ht).1
  have hG (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : HasDerivAt G (-Q t) t := by
    unfold G Q
    rw [← Finset.sum_neg_distrib]
    exact HasDerivAt.fun_sum (u:=Finset.range n) fun i hi ↦
      lineCurvature_deriv ((hf t ht).2 i (Finset.mem_range.mp hi)) (hf t ht).1
  let H (t : ℝ) := G t+κ*t
  have hH (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : HasDerivAt H (-Q t+κ) t :=
    (hG t ht).add (by simpa using (hasDerivAt_id t).const_mul κ)
  have hanti : AntitoneOn H (Icc 0 1) := by
    apply antitoneOn_of_deriv_nonpos (convex_Icc _ _)
    · exact fun t ht ↦ (hH t ht).continuousAt.continuousWithinAt
    · exact fun t ht ↦ (hH t (interior_subset ht)).differentiableAt.differentiableWithinAt
    · intro t ht
      rw [(hH t (interior_subset ht)).deriv]
      have hh := hcurv t (interior_subset ht)
      change κ ≤ Q t at hh
      linarith only [hh]
  have hbound (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : G t-G 0+κ*t ≤ 0 := by
    have hh := hanti (show (0:ℝ) ∈ Icc 0 1 by norm_num) ht ht.1
    simp only [H,mul_zero,add_zero] at hh
    linarith only [hh]
  let J (t : ℝ) := F t-G 0*t+κ*t^2/2
  have hJ (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : HasDerivAt J (G t-G 0+κ*t) t := by
    convert ((hF t ht).sub ((hasDerivAt_id t).const_mul (G 0))).add
      ((((hasDerivAt_id t).pow 2).const_mul κ).div_const 2) using 1
    · funext u
      simp [J]
    · simp only [id_eq,Pi.pow_apply]
      ring
  have hJanti : AntitoneOn J (Icc 0 1) := by
    apply antitoneOn_of_deriv_nonpos (convex_Icc _ _)
    · exact fun t ht ↦ (hJ t ht).continuousAt.continuousWithinAt
    · exact fun t ht ↦ (hJ t (interior_subset ht)).differentiableAt.differentiableWithinAt
    · intro t ht
      rw [(hJ t (interior_subset ht)).deriv]
      exact hbound t (interior_subset ht)
  have h := hJanti (show (0:ℝ) ∈ Icc 0 1 by norm_num) (show (1:ℝ) ∈ Icc 0 1 by norm_num) (by norm_num)
  simp only [J,mul_zero,mul_one,one_pow,zero_pow (by norm_num : (2:ℕ)≠0),div_zero,zero_div,sub_zero,add_zero] at h
  have hh : F 1 < F 0 := by
    change G 0 < κ/2 at hscore
    linarith only [h,hscore]
  simpa [F] using hh

/-- Mixed score at the hybrid oracle. Reciprocal sums at the two endpoint
values are controlled separately, so no uniform bound at the support
boundary is smuggled into this estimate. -/
theorem hybrid_residual_bound {n : ℕ} (d : ℕ → ℝ) (K : Set Param)
    (hK : Convex ℝ K) {γ C C0 : ℝ} (hγ : 0 < γ) (hC : 0 ≤ C) (hC0 : 0 ≤ C0)
    (hfeas : ∀ q ∈ K, (1+γ ≤ q.2.2 ∧ q.2.2 ≤ 2) ∧ ∀ i < n, 0 < q.1+d i)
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
      (C0+2*C/γ+7*C)*(n:ℝ)*
      (|p.1| *(|wv-w0|+|βv-β0|)+|b| *(|p.2.1|+|p.2.2|)) := by
  let L := C0+2*C/γ+7*C
  have hL : 0 ≤ L := by dsimp [L]; positivity
  have hVb := reciprocal_sum_at_stationary d (b,w0,β0) hγ (hfeas _ hb).1.1 (hfeas _ hb).1.2 hC
    (hfeas _ hb).2 (hS _ hb).1 hE
  have hbfeas : ∀ i < n, 0 < b+d i := (hfeas _ hb).2
  have h0feas : ∀ i < n, 0 < d i := fun i hi ↦ by simpa using (hfeas _ hv).2 i hi
  have hV (e : ℝ) (he : min 0 b ≤ e) :
      ∑ i ∈ Finset.range n,(e+d i)⁻¹ ≤ (C0+2*C/γ)*(n:ℝ) := by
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
      have hx := mul_nonneg (show 0 ≤ 2*C/γ by positivity) (Nat.cast_nonneg n : 0 ≤ (n:ℝ))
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
    have hh := crossScore_sum_bound d q (by linarith [(hfeas q hq).1.1]) (hfeas q hq).1.2 (hfeas q hq).2 y z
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


end Asymptotics.Endpoint.GEV

end
