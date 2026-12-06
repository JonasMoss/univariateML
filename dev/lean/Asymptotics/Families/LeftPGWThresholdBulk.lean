module
public import Asymptotics.Families.LeftPGWThresholdScore
import all UnivariateML.Family.PGWEnvelope

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdBulk
open LeftPGWThresholdLocal LeftPGWThresholdSelect LeftPGWThresholdScore
open LeftPGWThresholdTruth PowerLayerExperiment WeibullClan Twopiece4GedProfilePath
open UnivariateML.PGWEnvelope (softplus loss)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def rate (q : PGW.Param) := if q.1=0 then q.2.2 else q.1*q.2.2
theorem rate_meas : Measurable rate := measurable_snd.snd.ite (measurableSet_eq_fun measurable_fst measurable_const) (measurable_fst.mul measurable_snd.snd)

noncomputable def transformed {n : ℕ} (y : Fin n→ℝ) (q : PGW.Param) (i : Fin n) :=
    if q.1=0 then y i-q.2.1 else softplus (q.1*(y i-q.2.1))/q.1

theorem score_deriv {n : ℕ} (d : Fin n→ℝ) {k : ℝ} (hk : 0<k) :
    HasDerivAt (fun A ↦ ∑ i,(log A+loss (A*d i))) (∑ i,score k (d i)) k := by
  apply HasDerivAt.fun_sum
  intro i _
  have h := ((hasDerivAt_log hk.ne').add (((hasDerivAt_id k).mul_const (d i)).add_const 1 |>.sub
    ((hasDerivAt_id k).mul_const (d i)).exp))
  convert h using 1
  · rfl
  · unfold score
    simp only [id_eq]
    ring

theorem score_eq {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {q : PGW.Param}
    (hq : closedDomain hn y q) (hmax : IsLUB (F y '' chartDomain) (value y q)) :
    0<rate q ∧ (∑ i,score (rate q) (transformed y q i))=0 := by
  rcases hq with hq|hq
  · let k := q.1*q.2.2
    have hk : 0<k := mul_pos hq.1 hq.2
    have hB : rate q=k := by simp [rate,hq.1.ne',k]
    have he (A : ℝ) (hA : 0<A) :
        F y (q.1,q.2.1,A/q.1)=(∑ i,(log A+loss (A*transformed y q i)))-
          ∑ i,GB2LayerCommon.softplus (q.1*(q.2.1-y i)) := by
      have hp : (q.1,q.2.1,A/q.1)∈chartDomain := ⟨hq.1,div_pos hA hq.1⟩
      unfold F
      simp_rw [point_split _ hp,transformed,ite_eq_right hq.1.ne']
      have he (i : Fin n) : A/q.1*GB2LayerCommon.softplus (q.1*(y i-q.2.1))=
          A*(softplus (q.1*(y i-q.2.1))/q.1) := by change A/q.1*softplus _=_; ring
      simp_rw [show q.1*(A/q.1)=A by field_simp [hq.1.ne'],he]
      change (∑ i,(log A-GB2LayerCommon.softplus (q.1*(q.2.1-y i))+loss (A*(softplus (q.1*(y i-q.2.1))/q.1))))=_
      rw [← Finset.sum_sub_distrib]
      apply Finset.sum_congr rfl
      intro i _
      ring
    have hmax' : IsMaxOn (fun A ↦ ∑ i,(log A+loss (A*transformed y q i))) (Ioi 0) k := by
      intro A hA
      have hm := hmax.1 ⟨(q.1,q.2.1,A/q.1),⟨hq.1,div_pos hA hq.1⟩,rfl⟩
      have hq' : (q.1,q.2.1,k/q.1)=q := by unfold k; congr 2; field_simp [hq.1.ne']
      have hv : F y q=(∑ i,(log k+loss (k*transformed y q i)))-∑ i,GB2LayerCommon.softplus (q.1*(q.2.1-y i)) :=
        (congrArg (F y) hq'.symm).trans (he k hk)
      rw [value,ite_eq_right hq.1.ne',he A hA,hv] at hm
      change (∑ i,(log A+loss (A*transformed y q i)))≤∑ i,(log k+loss (k*transformed y q i))
      simpa only [hq'] using (sub_le_sub_iff_right _).mp hm
    refine ⟨hB ▸ hk,?_⟩
    rw [hB]
    exact (hmax'.isLocalMax (Ioi_mem_nhds hk)).hasDerivAt_eq_zero (score_deriv _ hk)
  · have hk : 0<q.2.2 := hq.2.2
    have hmax' : IsMaxOn (fun A ↦ ∑ i,(log A+loss (A*transformed y q i))) (Ioi 0) q.2.2 := by
      intro A hA
      have H := sharp_dominated hn y hmax.1 hA
      rw [value,ite_eq_left hq.1,hq.2.1] at H
      change (∑ i,(log A+loss (A*transformed y q i)))≤∑ i,(log q.2.2+loss (q.2.2*transformed y q i))
      simpa only [transformed,hq.1,ite_eq_left,hq.2.1,sharp,UnivariateML.PGWEnvelope.thresholdProduct] using H
    rw [rate,ite_eq_left hq.1]
    exact ⟨hk,(hmax'.isLocalMax (Ioi_mem_nhds hk)).hasDerivAt_eq_zero (score_deriv _ hk)⟩

#print axioms score_eq


theorem transformed_nonneg {n : ℕ} {hn : 0<n} (y : Fin n→ℝ) {q : PGW.Param}
    (hq : closedDomain hn y q) (i : Fin n) : 0≤transformed y q i := by
  rcases hq with hq|hq
  · rw [transformed,ite_eq_right hq.1.ne']
    exact div_nonneg (UnivariateML.PGWEnvelope.softplus_pos _).le hq.1.le
  · rw [transformed,ite_eq_left hq.1,hq.2.1]
    exact sub_nonneg.mpr (first_le hn y i)

theorem transformed_bound {n : ℕ} (y : Fin n→ℝ) (hy : ∀ i,0≤y i) {q : PGW.Param}
    (hb0 : 0≤q.1) (i : Fin n) :
    |transformed y q i-y i|≤|q.2.1|+q.1⁻¹ := by
  by_cases hb : q.1=0
  · simp [transformed,hb,show y i-q.2.1-y i= -q.2.1 by ring]
  · by_cases hB : 0<q.1
    · have h := GB2LayerCommon.softplus_split (q.1*(y i-q.2.1))
      have H := GB2LayerCommon.residual_bounds (q.1*(y i-q.2.1))
      have hR : log (1+exp (-|q.1*(y i-q.2.1)|))≤1 :=
         H.2.trans (exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg _)))
      rw [transformed,ite_eq_right hb]
      change |GB2LayerCommon.softplus (q.1*(y i-q.2.1))/q.1-y i|≤_
      have hmax : max (q.1*(y i-q.2.1)) 0=q.1*max (y i-q.2.1) 0 := by rw [mul_max_of_nonneg _ _ hB.le,mul_zero]
      rw [h,hmax,add_div,mul_div_cancel_left₀ _ hb]
      have hD : |max (y i-q.2.1) 0-y i|≤|q.2.1| := by
        by_cases h : 0≤y i-q.2.1
        · rw [max_eq_left h,show y i-q.2.1-y i= -q.2.1 by ring,abs_neg]
        · rw [max_eq_right (le_of_not_ge h),zero_sub,abs_neg,abs_of_nonneg (hy i)]
          linarith [le_abs_self q.2.1]
      have h' := (abs_add_le (max (y i-q.2.1) 0-y i) (log (1+exp (-|q.1*(y i-q.2.1)|))/q.1))
      rw [abs_of_nonneg (div_nonneg H.1 hB.le)] at h'
      rw [show max (y i-q.2.1) 0+log (1+exp (-|q.1*(y i-q.2.1)|))/q.1-y i =
        (max (y i-q.2.1) 0-y i)+log (1+exp (-|q.1*(y i-q.2.1)|))/q.1 by ring]
      exact h'.trans (add_le_add hD (by rw [← one_div]; exact div_le_div_of_nonneg_right hR hB.le))
    · -- This bound is only used on the feasible chart.
      exfalso
      exact hB (lt_of_le_of_ne hb0 (Ne.symm hb))

#print axioms transformed_nonneg


noncomputable def scoreEnvelope (a y : ℝ) := (1+a)*exp ((a+1)*(y+1))

theorem score_lip (ha : 0<a) {x y : ℝ} (hx : 0≤x) (hy : 0≤y) (hd : |x-y|≤1) :
    |score a x-score a y|≤scoreEnvelope a y*|x-y| := by
  have H (t : ℝ) : HasDerivAt (score a) (1-exp (a*t)-a*t*exp (a*t)) t := by
    unfold score
    have h := ((hasDerivAt_id t).mul (((hasDerivAt_id t).const_mul a).exp.const_sub 1)).const_add a⁻¹
    convert h using 1
    · funext u; simp
    · simp; ring
  have hbound (t : ℝ) (ht : t∈Icc (0:ℝ) (y+1)) :
      ‖1-exp (a*t)-a*t*exp (a*t)‖≤scoreEnvelope a y := by
    have ht0 := ht.1
    have hnon : 1-exp (a*t)-a*t*exp (a*t)≤0 := by
      have hE := one_le_exp_iff.mpr (mul_nonneg ha.le ht0)
      have hP := mul_nonneg (mul_nonneg ha.le ht0) (exp_pos (a*t)).le
      linarith
    rw [Real.norm_eq_abs,abs_of_nonpos hnon]
    have hE : 1+a*t≤(1+a)*exp t := by
      have H := mul_le_mul_of_nonneg_left (show t≤exp t by linarith [add_one_le_exp t]) ha.le
      linarith [one_le_exp_iff.mpr ht.1]
    have h := mul_le_mul_of_nonneg_right hE (exp_pos (a*t)).le
    rw [mul_assoc,← exp_add,show t+a*t=(a+1)*t by ring] at h
    have hEt := mul_le_mul_of_nonneg_left (exp_le_exp.mpr (mul_le_mul_of_nonneg_left ht.2 (by positivity : 0≤a+1))) (by positivity : 0≤1+a)
    unfold scoreEnvelope
    nlinarith only [h,hEt]
  have hx' : x∈Icc (0:ℝ) (y+1) := ⟨hx,by linarith [(abs_le.mp hd).2]⟩
  have hy' : y∈Icc (0:ℝ) (y+1) := ⟨hy,by linarith⟩
  exact (convex_Icc _ _).norm_image_sub_le_of_norm_hasDerivWithin_le
    (fun t _ ↦ (H t).hasDerivWithinAt) hbound hy' hx' |>.trans_eq (by simp only [Real.norm_eq_abs])

theorem envelope_integrable (ha : 0<a) : Integrable (scoreEnvelope a) (conditionalLaw a) := by
  unfold scoreEnvelope
  apply ((exp_moment ha (a+1)).const_mul ((1+a)*exp (a+1))).congr
  apply ae_of_all
  intro d
  change (1+a)*exp (a+1)*exp ((a+1)*d)=(1+a)*exp ((a+1)*(d+1))
  rw [mul_assoc,← exp_add]
  congr 2
  ring

theorem score_rate_separation {n : ℕ} (hn : 0<n) {a k : ℝ} (ha : 0<a) (hk : 0<k)
    (hK : k≤2*a) (d : Fin n→ℝ) (hd : ∀ i,0≤d i) (hzero : (∑ i,score k (d i))=0) :
    (n:ℝ)*|k-a|≤(2*a^2)*|(∑ i,score a (d i))| := by
  have hb (x y : ℝ) (hx : 0<x) (hxy : x≤y) (z : ℝ) (hz : 0≤z) :
      x⁻¹-y⁻¹≤score x z-score y z := by
    unfold score
    have H := mul_le_mul_of_nonneg_left (exp_le_exp.mpr (mul_le_mul_of_nonneg_right hxy hz)) hz
    linarith
  have hnR := Nat.cast_nonneg (α:=ℝ) n
  rcases le_total a k with h|h
  · have H := Finset.sum_le_sum (s:=Finset.univ) (fun i (_ : i∈Finset.univ) ↦ hb a k ha h (d i) (hd i))
    rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,hzero,sub_zero] at H
    simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at H
    have he : a*k*(a⁻¹-k⁻¹)=k-a := by field_simp [ha.ne',hk.ne']
    have H' := mul_le_mul_of_nonneg_left H (mul_nonneg ha.le hk.le)
    have H'' : (n:ℝ)*(k-a)≤a*k*(∑ i,score a (d i)) := by
      rw [← he]
      nlinarith only [H']
    rw [abs_of_nonneg (sub_nonneg.mpr h)]
    exact H''.trans (mul_le_mul (by nlinarith only [mul_le_mul_of_nonneg_left hK ha.le]) (le_abs_self _)
      (by
        have H := mul_nonneg hnR (sub_nonneg.mpr ((inv_le_inv₀ hk ha).2 h))
        linarith) (by positivity))
  · have H := Finset.sum_le_sum (s:=Finset.univ) (fun i (_ : i∈Finset.univ) ↦ hb k a hk h (d i) (hd i))
    rw [Finset.sum_sub_distrib,Finset.sum_sub_distrib,hzero,zero_sub] at H
    simp only [Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at H
    have he : a*k*(k⁻¹-a⁻¹)=a-k := by field_simp [ha.ne',hk.ne']
    have H' := mul_le_mul_of_nonneg_left H (mul_nonneg ha.le hk.le)
    have H'' : (n:ℝ)*(a-k)≤a*k*(-∑ i,score a (d i)) := by rw [← he]; nlinarith only [H']
    rw [abs_of_nonpos (sub_nonpos.mpr h)]
    have hE : -(k-a)=a-k := by ring
    rw [hE]
    exact H''.trans (mul_le_mul (by nlinarith only [mul_le_mul_of_nonneg_left hK ha.le]) (neg_le_abs _)
      (by
        have H := mul_nonneg hnR (sub_nonneg.mpr ((inv_le_inv₀ ha hk).2 h))
        linarith) (by positivity))

theorem rootN_bound {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) (y : Fin n→ℝ) (hy : ∀ i,0≤y i)
    {q : PGW.Param} (hq : closedDomain hn y q) (hmax : IsLUB (F y '' chartDomain) (value y q))
    (hK : rate q≤2*a) {C : ℝ} (hC : 0≤C) (hC1 : C≤n)
    (hnear : (n:ℝ)*(|q.2.1|+q.1⁻¹)≤C) :
    (n:ℝ)*|rate q-a|≤2*a^2*(|(∑ i,score a (y i))|+(C/n)*(∑ i,scoreEnvelope a (y i))) := by
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  obtain ⟨hk,hzero⟩ := score_eq hn y hq hmax
  have hb : 0≤q.1 := hq.elim (fun h ↦ h.1.le) (fun h ↦ le_of_eq h.1.symm)
  have hP (i : Fin n) : |transformed y q i-y i|≤C/n :=
    (transformed_bound y hy hb i).trans ((le_div_iff₀ hnR).2 (by nlinarith only [hnear]))
  have hsum : |(∑ i,score a (transformed y q i))-(∑ i,score a (y i))|≤
      (C/n)*(∑ i,scoreEnvelope a (y i)) := by
    rw [← Finset.sum_sub_distrib,Finset.mul_sum]
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    apply Finset.sum_le_sum
    intro i _
    have h := score_lip ha (transformed_nonneg y hq i) (hy i)
      ((hP i).trans ((div_le_one hnR).2 hC1))
    unfold scoreEnvelope at *
    exact h.trans (by nlinarith only [mul_le_mul_of_nonneg_left (hP i) (show 0≤(1+a)*exp ((a+1)*(y i+1)) by positivity)])
  have H := score_rate_separation hn ha hk hK (transformed y q) (transformed_nonneg y hq) hzero
  have H' := abs_add_le ((∑ i,score a (transformed y q i))-(∑ i,score a (y i))) (∑ i,score a (y i))
  rw [sub_add_cancel] at H'
  exact H.trans (mul_le_mul_of_nonneg_left (H'.trans (by linarith)) (by positivity))

#print axioms rootN_bound


theorem score_cont (a : ℝ) : Continuous (score a) := by unfold score; fun_prop

noncomputable def scoreSample (s : IIDSample P (conditionalLaw a)) : IIDSample P ((conditionalLaw a).map (score a)) :=
  s.mapObservations (score_cont a).measurable

theorem sample_score_limit (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    TendstoInDistribution (fun (n : ℕ) w ↦ (sqrt (n:ℝ))⁻¹*∑ i∈Finset.range n,score a (s.obs i w))
      atTop id (fun _ ↦ P) (gaussianReal 0 (info a).toNNReal) := by
  let _ := conditionalLaw_probability ha
  let t := scoreSample s
  have hL : HasLaw (score a ∘ s.obs 0) ((conditionalLaw a).map (score a)) P := t.law 0
  have hI : MemLp (score a ∘ s.obs 0) 2 P := (s.law 0).memLp_comp (score_memLp ha)
  have hm : (∫ w,score a (s.obs 0 w) ∂P)=0 :=
    ((s.law 0).integral_comp ((score_memLp ha).integrable (by norm_num)).aestronglyMeasurable).trans (score_centered ha)
  have hV : Var[score a ∘ s.obs 0;P]=info a := by
    rw [variance_eq_integral hL.aemeasurable]
    change (∫ w,(score a (s.obs 0 w)-(∫ w,score a (s.obs 0 w) ∂P))^2 ∂P)=_
    rw [hm]
    simp only [sub_zero]
    exact (s.law 0).integral_comp ((memLp_two_iff_integrable_sq (score_cont a).aestronglyMeasurable).1 (score_memLp ha)).aestronglyMeasurable
  have hg : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[score a ∘ s.obs 0;P].toNNReal)
      (gaussianReal 0 (info a).toNNReal) := ⟨measurable_id.aemeasurable,by simp [hV]⟩
  have H := tendstoInDistribution_inv_sqrt_mul_sum_sub (X:=t.obs) hg hI t.independent (fun i ↦ t.identDistrib i 0)
  have hm' : (∫ w,t.obs 0 w ∂P)=0 := hm
  rw [hm'] at H
  exact H.congr (fun n ↦ ae_of_all _ fun w ↦ by simp [t,scoreSample,IIDSample.mapObservations,Function.comp_def])
    (ae_of_all _ fun _ ↦ rfl)

#print axioms sample_score_limit
end Asymptotics.LeftPGWThresholdBulk
