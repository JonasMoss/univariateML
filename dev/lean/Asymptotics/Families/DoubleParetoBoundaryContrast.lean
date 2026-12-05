module
public import UnivariateML.Family.DoublePareto
import all UnivariateML.Family.DoublePareto
import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
public section
open Real Filter Topology Set
namespace Asymptotics.DoubleParetoBoundary
open UnivariateML.DoublePareto

/-- Integrated count in the n-scaled log-edge window. -/
noncomputable def edgeSum {n : ℕ} (x : Fin n→ℝ) (v : ℝ) :=
  ∑ i,max (v-(n:ℝ)*x i) 0

theorem local_left_exact {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (v : ℝ) :
    left x (v/n)=edgeSum x v/(n:ℝ)^2 := by
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  unfold left mean edgeSum
  have he (i : Fin n) : max (v-(n:ℝ)*x i) 0=(n:ℝ)*max (v/n-x i) 0 := by
    rw [mul_max_of_nonneg _ _ hn0.le,mul_zero]
    congr 1
    field_simp [hn0.ne']
  simp_rw [he,←Finset.mul_sum]
  field_simp [hn0.ne']

theorem local_right_exact {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (v : ℝ) :
    right x (v/n)=mean x-v/n+edgeSum x v/(n:ℝ)^2 := by
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  rw [←local_left_exact hn x]
  unfold right left mean
  have he (i : Fin n) : max (x i-v/n) 0=x i-v/n+max (v/n-x i) 0 := by
    by_cases h : x i≤v/n
    · rw [max_eq_right (by linarith),max_eq_left (by linarith)]
      ring
    · rw [max_eq_left (by linarith),max_eq_right (by linarith)]
      ring
  simp_rw [he,Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  field_simp [hn0.ne']

/-- A local trial with leaking left rate n*A and held right rate b.
The normalized likelihood contrast is exact, before any point-process
limit or localization is invoked. -/
theorem heldRight_local_contrast_exact {n : ℕ} (hn : 0<n) (x : Fin n→ℝ)
    {A b : ℝ} (hA : 0<A) (hb : 0<b) (v : ℝ) :
    (n:ℝ)*(logLik x (v/n) ((n:ℝ)*A) b-(log b-b*mean x)) =
      b*v-A*edgeSum x v-b*edgeSum x v/n-(n:ℝ)*log (1+b/((n:ℝ)*A)) := by
  have hN : 0<(n:ℝ)*A := mul_pos (Nat.cast_pos.mpr hn) hA
  unfold logLik objective
  rw [local_left_exact hn,local_right_exact hn]
  have he : (n:ℝ)*A*b/((n:ℝ)*A+b)=b/(1+b/((n:ℝ)*A)) := by
    have h : 0<1+b/((n:ℝ)*A) := by positivity
    field_simp [hN.ne',(add_pos hN hb).ne',h.ne']
  rw [he,log_div hb.ne' (by positivity : (1+b/((n:ℝ)*A))≠0)]
  field_simp [Nat.cast_ne_zero.mpr hn.ne']
  ring

/-- Deterministic continuity transfer of the local held-rate contrast.
T is the limiting integrated count; its law is not assumed Gaussian. -/
theorem heldRight_local_contrast_limit {X : (n:ℕ)→Fin n→ℝ} {v A b T : ℝ}
    (hA : 0<A) (hb : 0<b)
    (hT : Tendsto (fun n ↦ edgeSum (X n) v) atTop (𝓝 T)) :
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*(logLik (X n) (v/n) ((n:ℝ)*A) b-(log b-b*mean (X n))))
      atTop (𝓝 (b*v-A*T-b/A)) := by
  have h := (Real.tendsto_mul_log_one_add_div_atTop (b/A)).comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hlog : Tendsto (fun n : ℕ ↦ (n:ℝ)*log (1+b/((n:ℝ)*A))) atTop (𝓝 (b/A)) := by
    refine h.congr fun n ↦ ?_
    change (n:ℝ)*log (1+(b/A)/(n:ℝ))=_
    rw [div_div,mul_comm A]
  have hnInv := tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have h0 := (hT.const_mul b).mul hnInv
  rw [mul_zero] at h0
  have H := (((hT.const_mul A).const_sub (b*v)).sub h0).sub hlog
  rw [sub_zero] at H
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [heldRight_local_contrast_exact hn (X n) hA hb v]
  rfl

/-- Maximization of the limiting leaking-rate coordinate. Its
optimization gives the square-root penalty in the shape-profile
experiment. -/
theorem heldRight_local_penalty {b T : ℝ} (hb : 0<b) (hT : 0<T) :
    let A := sqrt (b/T)
    0<A ∧ (∀ z>0, -z*T-b/z≤ -A*T-b/A) ∧ A*T+b/A=2*sqrt (b*T) := by
  let A := sqrt (b/T)
  have hA : 0<A := sqrt_pos.mpr (div_pos hb hT)
  have hAs : A^2=b/T := sq_sqrt (div_nonneg hb.le hT.le)
  have hAt : A^2*T=b := (eq_div_iff hT.ne').mp hAs
  have hAB : b/A=A*T := by
    apply (div_eq_iff hA.ne').mpr
    nlinarith [hAt]
  have hroot : A*T=sqrt (b*T) := by
    apply (sq_eq_sq₀ (by positivity : 0≤A*T) (sqrt_nonneg _)).mp
    rw [mul_pow,sq_sqrt (mul_nonneg hb.le hT.le)]
    nlinarith [congrArg (fun x : ℝ ↦ x*T) hAt]
  refine ⟨hA,?_,by rw [hAB,hroot]; ring⟩
  intro z hz
  have h := mul_nonneg (sq_nonneg (z-A)) hT.le
  have hineq : 0≤z*T+b/z-2*A*T := by
    apply (nonneg_of_mul_nonneg_left ?_ hz)
    rw [sub_mul,add_mul,div_mul_cancel₀ _ hz.ne']
    nlinarith only [h,hAt,show (z-A)^2*T=z^2*T-2*z*A*T+A^2*T by ring]
  rw [hAB]
  linarith

/-- All-free local profile contrast on the actual existence-library
radius profile. The limiting benchmark is relative to the Pareto
face at the true threshold, not a presumed finite fit. -/
theorem allFree_local_profile_limit {X : (n:ℕ)→Fin n→ℝ} {v T M : ℝ}
    (hM : 0<M) (hT : Tendsto (fun n ↦ edgeSum (X n) v) atTop (𝓝 T))
    (hMean : Tendsto (fun n ↦ mean (X n)) atTop (𝓝 M)) :
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*(profile (X n) (v/n)-height 0 (mean (X n))))
      atTop (𝓝 (v/M-2*sqrt T/sqrt M)) := by
  let E (n : ℕ) := edgeSum (X n) v
  let m (n : ℕ) := mean (X n)
  let R (n : ℕ) := m n-v/n+E n/(n:ℝ)^2
  have hnInv : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
  have hE : ∀ n,0≤E n := fun n ↦ Finset.sum_nonneg fun _ _ ↦ le_max_right _ _
  have hE0 : 0≤T := ge_of_tendsto hT (Eventually.of_forall hE)
  have hR : Tendsto R atTop (𝓝 M) := by
    have h := ((hMean.sub (hnInv.const_mul v)).add (hT.mul (hnInv.pow 2)))
    simpa only [mul_zero,zero_pow (by norm_num : (2:ℕ)≠0),sub_zero,add_zero,div_eq_mul_inv,inv_pow,R,E,m] using h
  let Z (n : ℕ) := (sqrt (E n)+(-v+E n/n)/(sqrt (R n)+sqrt (m n)))/sqrt (m n)
  have hZ : Tendsto Z atTop (𝓝 ((sqrt T+(-v)/(sqrt M+sqrt M))/sqrt M)) := by
    have hs := sqrt_pos.mpr hM
    have hS := (hT.sqrt.add (((hT.mul hnInv).const_add (-v)).div (hR.sqrt.add hMean.sqrt) (add_pos hs hs).ne')).div
      hMean.sqrt hs.ne'
    simp only [mul_zero,add_zero] at hS
    apply hS.congr
    intro n
    change (sqrt (edgeSum (X n) v)+(-v+edgeSum (X n) v*(n:ℝ)⁻¹)/(sqrt (R n)+sqrt (mean (X n))))/sqrt (mean (X n))=_
    unfold Z E m
    rw [div_eq_mul_inv (edgeSum (X n) v)]
  have hlog : Tendsto (fun n : ℕ ↦ (n:ℝ)*log (1+Z n/n)) atTop
      (𝓝 ((sqrt T+(-v)/(sqrt M+sqrt M))/sqrt M)) := by
    apply Real.tendsto_nat_mul_log_one_add_of_tendsto
    refine hZ.congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    field_simp [Nat.cast_ne_zero.mpr hn.ne']
  have H := hlog.const_mul (-2)
  have he : -2*((sqrt T+(-v)/(sqrt M+sqrt M))/sqrt M)=v/M-2*sqrt T/sqrt M := by
    have hs := sqrt_pos.mpr hM
    rw [show sqrt M+sqrt M=2*sqrt M by ring]
    have hsq : sqrt M*sqrt M=M := mul_self_sqrt hM.le
    calc
      _ = v/(sqrt M*sqrt M)-2*sqrt T/sqrt M := by ring
      _ = _ := by rw [hsq]
  rw [he] at H
  apply H.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ), hR.eventually (Ioi_mem_nhds hM),
    hMean.eventually (Ioi_mem_nhds hM)] with n hn hRp hmp
  have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hRs : 0<sqrt (R n) := sqrt_pos.mpr hRp
  have hms : 0<sqrt (m n) := sqrt_pos.mpr hmp
  have hdiff : sqrt (R n)-sqrt (m n)=(R n-m n)/(sqrt (R n)+sqrt (m n)) := by
    apply (eq_div_iff (add_pos hRs hms).ne').mpr
    nlinarith [sq_sqrt hRp.le,sq_sqrt hmp.le]
  have hS : sqrt (E n/(n:ℝ)^2)=sqrt (E n)/n := by rw [sqrt_div (hE n),sqrt_sq hn0.le]
  have hratio : (sqrt (E n/(n:ℝ)^2)+sqrt (R n))/sqrt (m n)=1+Z n/n := by
    rw [hS]
    apply (div_eq_iff hms.ne').mpr
    have he : R n-m n= -v/n+E n/(n:ℝ)^2 := by unfold R; ring
    have hD : sqrt (R n)-sqrt (m n)=((-v+E n/n)/(sqrt (R n)+sqrt (m n)))/n := by
      rw [hdiff,he]
      ring
    have hZ' : Z n/n*sqrt (m n)=(sqrt (E n)+(-v+E n/n)/(sqrt (R n)+sqrt (m n)))/n := by
      unfold Z
      rw [div_div]
      field_simp [hms.ne',hn0.ne']
    rw [add_mul,one_mul,hZ']
    rw [add_div]
    linarith only [hD]
  unfold profile height radius
  rw [local_left_exact hn,local_right_exact hn]
  change -2*((n:ℝ)*log (1+Z n/n)) =
    (n:ℝ)*(-1-2*log (sqrt (E n/(n:ℝ)^2)+sqrt (R n))-(-1-2*log (sqrt 0+sqrt (m n))))
  rw [←hratio,log_div (add_pos_of_nonneg_of_pos (sqrt_nonneg _) hRs).ne' hms.ne',sqrt_zero,zero_add]
  ring

/-- Rates at a local interior trial: finite tail intensity and
n-order leaking rate. The hypothesis T>0 excludes the exact
zero-deviation escape, whose likelihood is already a supremum. -/
theorem allFree_local_rates_limit {X : (n:ℕ)→Fin n→ℝ} {v T M : ℝ}
    (hM : 0<M) (hT0 : 0<T) (hT : Tendsto (fun n ↦ edgeSum (X n) v) atTop (𝓝 T))
    (hMean : Tendsto (fun n ↦ mean (X n)) atTop (𝓝 M)) :
    Tendsto (fun (n : ℕ) ↦ leftRate (left (X n) (v/n)) (right (X n) (v/n))/n) atTop
      (𝓝 ((sqrt T*sqrt M)⁻¹)) ∧
    Tendsto (fun (n : ℕ) ↦ rightRate (left (X n) (v/n)) (right (X n) (v/n))) atTop (𝓝 M⁻¹) := by
  let E (n : ℕ) := edgeSum (X n) v
  let R (n : ℕ) := mean (X n)-v/n+E n/(n:ℝ)^2
  have hnInv : Tendsto (fun n : ℕ ↦ (n:ℝ)⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop
  have hR : Tendsto R atTop (𝓝 M) := by
    have h := ((hMean.sub (hnInv.const_mul v)).add (hT.mul (hnInv.pow 2)))
    simpa only [mul_zero,zero_pow (by norm_num : (2:ℕ)≠0),sub_zero,add_zero,div_eq_mul_inv,inv_pow,R,E] using h
  have hL : Tendsto (fun n ↦ sqrt (E n)/(n:ℝ)) atTop (𝓝 0) := by
    simpa only [div_eq_mul_inv,mul_zero,E] using hT.sqrt.mul hnInv
  have hrad := hL.add hR.sqrt
  rw [zero_add] at hrad
  have hleft := (hT.sqrt.mul hrad).inv₀ (mul_pos (sqrt_pos.mpr hT0) (sqrt_pos.mpr hM)).ne'
  have hright := (hR.sqrt.mul hrad).inv₀ (mul_pos (sqrt_pos.mpr hM) (sqrt_pos.mpr hM)).ne'
  rw [←pow_two,sq_sqrt hM.le] at hright
  constructor
  · apply hleft.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ),hT.eventually (Ioi_mem_nhds hT0),
      hR.eventually (Ioi_mem_nhds hM)] with n hn hEp hRp
    have hn0 : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hE : 0<sqrt (E n) := sqrt_pos.mpr hEp
    have hs : 0<sqrt (E n)/n+sqrt (R n) := add_pos (div_pos hE hn0) (sqrt_pos.mpr hRp)
    unfold leftRate radius
    rw [local_left_exact hn,local_right_exact hn]
    change (sqrt (E n)*(sqrt (E n)/n+sqrt (R n)))⁻¹ =
      (sqrt (E n/(n:ℝ)^2)*(sqrt (E n/(n:ℝ)^2)+sqrt (R n)))⁻¹/n
    rw [sqrt_div hEp.le,sqrt_sq hn0.le]
    field_simp [hn0.ne',hE.ne',hs.ne']
    rfl
  · apply hright.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ),hT.eventually (Ioi_mem_nhds hT0)] with n hn hEp
    unfold rightRate radius
    rw [local_left_exact hn,local_right_exact hn]
    change _=(sqrt (R n)*(sqrt (E n/(n:ℝ)^2)+sqrt (R n)))⁻¹
    rw [sqrt_div hEp.le,sqrt_sq (Nat.cast_nonneg _)]

/-- Reflection exchanges the two log-Pareto tails exactly, not just in the
limit. Thus the boundary contrast can be used on either power face. -/
theorem reflected_logLik {n : ℕ} (x : Fin n→ℝ) (c a b : ℝ) :
    logLik (fun i ↦ -x i) (-c) b a = logLik x c a b := by
  have hL : left (fun i ↦ -x i) (-c)=right x c := by
    unfold left right
    congr 1
    funext i
    congr 1
    ring
  have hR : right (fun i ↦ -x i) (-c)=left x c := by
    unfold left right
    congr 1
    funext i
    congr 1
    ring
  unfold logLik
  rw [hL,hR,objective_swap]

theorem reflected_profile {n : ℕ} (x : Fin n→ℝ) (c : ℝ) :
    profile (fun i ↦ -x i) (-c)=profile x c := by
  have hL : left (fun i ↦ -x i) (-c)=right x c := by
    unfold left right
    congr 1
    funext i
    congr 1
    ring
  have hR : right (fun i ↦ -x i) (-c)=left x c := by
    unfold left right
    congr 1
    funext i
    congr 1
    ring
  unfold profile
  rw [hL,hR,height_swap]

end Asymptotics.DoubleParetoBoundary
end
