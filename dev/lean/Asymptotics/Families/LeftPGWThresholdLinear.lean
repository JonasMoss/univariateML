module
public import Asymptotics.Families.LeftPGWThresholdFitRate

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdLinear
open LeftPGWThresholdFitRate LeftPGWThresholdBulk LeftPGWThresholdScore
open LeftPGWThresholdLocal LeftPGWThresholdSelect LeftPGWThresholdTruth PowerLayerExperiment WeibullClan
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def J (a d : ℝ) := a⁻¹^2+hessCore a d
noncomputable def Jenv (a d : ℝ) := 16/a^3+d^3*exp (2*a*d)

theorem J_deriv {a : ℝ} (ha : 0<a) (d : ℝ) : HasDerivAt (fun k ↦ score k d) (-J a d) a := by
  have H := ((hasDerivAt_id a).inv ha.ne').add (((hasDerivAt_id a).mul_const d).exp.const_sub 1 |>.const_mul d)
  convert H using 1
  · rfl
  · unfold J hessCore
    simp only [id_eq]
    ring

theorem J_lip {a k : ℝ} (ha : 0<a) (hk : k∈Icc (a/2) (2*a)) {d : ℝ} (hd : 0≤d) :
    |J k d-J a d|≤Jenv a d*|k-a| := by
  have H (x : ℝ) (hx : x∈Icc (a/2) (2*a)) :
      HasDerivWithinAt (fun t ↦ J t d) (-2*x⁻¹^3+d^3*exp (x*d)) (Icc (a/2) (2*a)) x := by
    have hx0 := (half_pos ha).trans_le hx.1
    have h := (((hasDerivAt_id x).inv hx0.ne').pow 2).add
      (((hasDerivAt_id x).mul_const d).exp.const_mul (d^2))
    unfold J hessCore
    apply h.hasDerivWithinAt.congr_deriv
    simp only [id_eq,Pi.inv_apply]
    field_simp [hx0.ne']
    simp only [Nat.cast_ofNat, Nat.reduceSub, pow_one]
    field_simp [hx0.ne']
  have hb (x : ℝ) (hx : x∈Icc (a/2) (2*a)) :
      ‖-2*x⁻¹^3+d^3*exp (x*d)‖≤Jenv a d := by
    rw [Real.norm_eq_abs]
    apply (abs_add_le _ _).trans
    have hx0 := (half_pos ha).trans_le hx.1
    rw [abs_of_nonpos (by nlinarith [pow_nonneg (inv_nonneg.mpr hx0.le) 3]),abs_of_nonneg (by positivity)]
    have hI : x⁻¹≤2/a := by rw [show 2/a=(a/2)⁻¹ by field_simp [ha.ne']]; exact (inv_le_inv₀ hx0 (half_pos ha)).2 hx.1
    have H := pow_le_pow_left₀ (inv_nonneg.mpr hx0.le) hI 3
    have he : 2*(2/a)^3=16/a^3 := by ring
    have hE := mul_le_mul_of_nonneg_left (exp_le_exp.mpr (mul_le_mul_of_nonneg_right hx.2 hd)) (pow_nonneg hd 3)
    unfold Jenv
    linarith [mul_le_mul_of_nonneg_left H (show 0≤(2:ℝ) by norm_num),he]
  have ha' : a∈Icc (a/2) (2*a) := ⟨by linarith,by linarith⟩
  simpa only [Real.norm_eq_abs] using (convex_Icc _ _).norm_image_sub_le_of_norm_hasDerivWithin_le H hb ha' hk

theorem score_taylor {a k : ℝ} (ha : 0<a) (hk : k∈Icc (a/2) (2*a)) {d : ℝ} (hd : 0≤d) :
    |score k d-score a d+J a d*(k-a)|≤Jenv a d*|k-a|^2 := by
  let f (x : ℝ) := score x d+J a d*(x-a)
  let K := Icc (min a k) (max a k)
  have hs : K⊆Icc (a/2) (2*a) := by
    intro x hx
    exact ⟨(le_min (by linarith) hk.1).trans hx.1,hx.2.trans (max_le (by linarith) hk.2)⟩
  have hK (x : ℝ) (hx : x∈K) : |x-a|≤|k-a| := by
    rcases le_total a k with h|h
    · rw [abs_of_nonneg (sub_nonneg.mpr h),abs_of_nonneg (sub_nonneg.mpr (by simpa [K,min_eq_left h] using hx.1))]
      have H : x≤k := by simpa [K,max_eq_right h] using hx.2
      linarith
    · rw [abs_of_nonpos (sub_nonpos.mpr h),abs_of_nonpos (sub_nonpos.mpr (by simpa [K,max_eq_left h] using hx.2))]
      have H : k≤x := by simpa [K,min_eq_right h] using hx.1
      linarith
  have H (x : ℝ) (hx : x∈K) : HasDerivWithinAt f (-J x d+J a d) K x := by
    have h := (J_deriv ((half_pos ha).trans_le (hs hx).1) d).add (((hasDerivAt_id x).sub_const a).const_mul (J a d))
    exact h.hasDerivWithinAt.congr_deriv (by simp) |>.congr (fun t ht ↦ by simp [f,Pi.add_apply]) (by simp [f,Pi.add_apply])
  have hb (x : ℝ) (hx : x∈K) : ‖-J x d+J a d‖≤Jenv a d*|k-a| := by
    rw [Real.norm_eq_abs,show -J x d+J a d=-(J x d-J a d) by ring,abs_neg]
    exact (J_lip ha (hs hx) hd).trans (mul_le_mul_of_nonneg_left (hK x hx) (by unfold Jenv; positivity))
  have hh := (convex_Icc _ _).norm_image_sub_le_of_norm_hasDerivWithin_le H hb
    (show a∈K from ⟨min_le_left _ _,le_max_left _ _⟩) (show k∈K from ⟨min_le_right _ _,le_max_right _ _⟩)
  rw [Real.norm_eq_abs,Real.norm_eq_abs] at hh
  unfold f at hh
  convert hh using 1
  all_goals try simp only [sub_self,mul_zero,add_zero]
  all_goals ring

theorem J_integrable (ha : 0<a) : Integrable (J a) (conditionalLaw a) := by
  let _ := conditionalLaw_probability ha
  exact (integrable_const _).add (hess_integrable ha)

theorem Jenv_integrable (ha : 0<a) : Integrable (Jenv a) (conditionalLaw a) := by
  let _ := conditionalLaw_probability ha
  apply (integrable_const (16/a^3)).add ?_
  apply ((exp_moment ha (5*a)).const_mul (a⁻¹^3)).mono'
    (show Continuous (fun d ↦ d^3*exp (2*a*d)) by fun_prop).aestronglyMeasurable
  filter_upwards [support_ae a] with d hd
  have hD : d≤a⁻¹*exp (a*d) := by
    rw [← div_eq_inv_mul]
    exact (le_div_iff₀ ha).2 (by linarith [add_one_le_exp (a*d)])
  have H := mul_le_mul_of_nonneg_right (pow_le_pow_left₀ hd hD 3) (exp_pos (2*a*d)).le
  rw [Real.norm_of_nonneg (by positivity)]
  apply H.trans_eq
  rw [mul_pow,mul_assoc,← exp_nat_mul,← exp_add]
  congr 2
  norm_num
  ring

#print axioms score_taylor


theorem linearization_bound {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) (y : Fin n→ℝ) (hy : ∀ i,0≤y i)
    {q : PGW.Param} (hq : closedDomain hn y q) (hmax : IsLUB (F y '' chartDomain) (value y q))
    (hK : rate q∈Icc (a/2) (2*a)) {C : ℝ} (hC : 0≤C) (hCn : C≤n)
    (hnear : (n:ℝ)*(|q.2.1|+q.1⁻¹)≤C) :
    |(rate q-a)*(∑ i,J a (y i))-(∑ i,score a (y i))|≤
      (C/n)*(∑ i,scoreEnvelope (2*a) (y i))+|rate q-a|^2*(∑ i,Jenv a (y i)) := by
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  obtain ⟨hk,hzero⟩ := score_eq hn y hq hmax
  have hb : 0≤q.1 := hq.elim (fun h ↦ h.1.le) (fun h ↦ h.1.symm.le)
  let k := rate q
  have hP (i : Fin n) : |transformed y q i-y i|≤C/n :=
    (transformed_bound y hy hb i).trans ((le_div_iff₀ hnR).2 (by nlinarith only [hnear]))
  have he (i : Fin n) : scoreEnvelope k (y i)≤scoreEnvelope (2*a) (y i) := by
    unfold scoreEnvelope
    exact mul_le_mul (by linarith [hK.2]) (exp_le_exp.mpr (mul_le_mul_of_nonneg_right
      (by linarith [hK.2] : k+1≤2*a+1) (by linarith [hy i]))) (exp_pos _).le (by positivity)
  have hsum : |(∑ i,score k (y i))|≤(C/n)*(∑ i,scoreEnvelope (2*a) (y i)) := by
    rw [← sub_zero (∑ i,score k (y i)),← hzero,← Finset.sum_sub_distrib,Finset.mul_sum]
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    apply Finset.sum_le_sum
    intro i _
    rw [abs_sub_comm]
    have h := score_lip hk (transformed_nonneg y hq i) (hy i)
      ((hP i).trans ((div_le_one hnR).2 hCn))
    exact h.trans (by nlinarith only [mul_le_mul (he i) (hP i) (abs_nonneg _) (show 0≤scoreEnvelope (2*a) (y i) by unfold scoreEnvelope; positivity)])
  have hT : |(∑ i,score k (y i))-(∑ i,score a (y i))+(k-a)*(∑ i,J a (y i))|≤
      |k-a|^2*(∑ i,Jenv a (y i)) := by
    rw [← Finset.sum_sub_distrib,Finset.mul_sum,← Finset.sum_add_distrib,Finset.mul_sum]
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    apply Finset.sum_le_sum
    intro i _
    have H := score_taylor ha hK (hy i)
    simpa only [mul_comm (k-a),mul_comm (|k-a|^2)] using H
  let U := (k-a)*(∑ i,J a (y i))-(∑ i,score a (y i))
  let V := ∑ i,score k (y i)
  have hE : U=(V+U)-V := by ring
  change |U|≤_
  rw [hE]
  have H := abs_sub (V+U) V
  have hT' : |V+U|≤|k-a|^2*∑ i,Jenv a (y i) := by unfold V U; convert hT using 1 <;> ring
  exact H.trans (by linarith)

theorem J_mean (ha : 0<a) : (∫ d,J a d ∂conditionalLaw a)=info a := by
  let _ := conditionalLaw_probability ha
  unfold J
  rw [integral_add (integrable_const _) (hess_integrable ha),integral_const,probReal_univ,one_smul,info_identity ha]

theorem info_pos (ha : 0<a) : 0 < info a := by
  rw [info_identity ha]
  exact add_pos_of_pos_of_nonneg (by positivity) (integral_nonneg fun d ↦ by unfold hessCore; positivity)

#print axioms linearization_bound


theorem scoreEnvelope_integrable (ha : 0<a) (b : ℝ) :
    Integrable (scoreEnvelope b) (conditionalLaw a) := by
  unfold scoreEnvelope
  apply ((exp_moment ha (b+1)).const_mul ((1+b)*exp (b+1))).congr
  apply ae_of_all
  intro d
  change (1+b)*exp (b+1)*exp ((b+1)*d)=(1+b)*exp ((b+1)*(d+1))
  rw [mul_assoc,← exp_add]
  congr 2
  ring

noncomputable def normalizedScore (s : IIDSample P (conditionalLaw a)) (n : ℕ) (w : Ω) :=
    (sqrt (n:ℝ))⁻¹*∑ i∈Finset.range n,score a (s.obs i w)

theorem mean_event {f : ℝ→ℝ} (s : IIDSample P (conditionalLaw a)) (hf : Measurable f)
    (hi : Integrable f (conditionalLaw a)) {e : ℝ} (he : 0<e) :
    Tendsto (fun n ↦ P ({w | |empiricalMean s f n w-∫ d,f d ∂conditionalLaw a|<e}:Set Ω)ᶜ) atTop (𝓝 0) := by
  apply nullEvent_failure (G:=fun n ↦ {w | |empiricalMean s f n w-∫ d,f d ∂conditionalLaw a|<e})
  · intro n
    exact nullMeasurableSet_lt
      ((show Measurable (fun x : ℝ ↦ |x|) by fun_prop).comp_aemeasurable (((Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)).sub_const _))
      aemeasurable_const
  · filter_upwards [s.empiricalMean_tendsto_ae hf hi] with w hw
    have H := (hw.sub_const (∫ d,f d ∂conditionalLaw a)).abs
    simpa using H.eventually (Iio_mem_nhds (show |(∫ d,f d ∂conditionalLaw a)-(∫ d,f d ∂conditionalLaw a)|<e by simp [he]))

theorem linearization (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ info a*rootNError (fun n w ↦ rate (m.estimate n w)) a n w-normalizedScore s n w)
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun b hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos hη.ne' (by norm_num)
  have hη4 : 0<η/2/2 := ENNReal.div_pos hη2.ne' (by norm_num)
  obtain ⟨C,hC,hCt⟩ := fit_bounds_event ha s m hm (η/2/2) hη4
  obtain ⟨R,hR,hRt⟩ := rootN_tight ha s m hm (η/2/2) hη4
  let U := |∫ d,scoreEnvelope (2*a) d ∂conditionalLaw a|+|∫ d,Jenv a d ∂conditionalLaw a|+1
  have hU : 0<U := by unfold U; positivity
  let G (n : ℕ) := {w | |empiricalMean s (scoreEnvelope (2*a)) n w-∫ d,scoreEnvelope (2*a) d ∂conditionalLaw a|<1}
  let H (n : ℕ) := {w | |empiricalMean s (Jenv a) n w-∫ d,Jenv a d ∂conditionalLaw a|<1}
  let K (n : ℕ) := {w | |empiricalMean s (J a) n w-info a|<ε/(2*(R+1))}
  let I (n : ℕ) := {w | |rate (m.estimate n w)-a|<a/2}
  have hg : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := mean_event s (f:=scoreEnvelope (2*a)) (by unfold scoreEnvelope; fun_prop) (scoreEnvelope_integrable ha _) one_pos
  have hh : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := mean_event s (by unfold Jenv; fun_prop) (Jenv_integrable ha) one_pos
  have hk : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := by
    have h := mean_event s (show Measurable (J a) by unfold J hessCore; fun_prop) (J_integrable ha) (div_pos hε (by positivity : 0<2*(R+1)))
    simpa [K,J_mean ha] using h
  have hi : Tendsto (fun n ↦ P (I n)ᶜ) atTop (𝓝 0) := by
    have h := tendstoInMeasure_iff_norm.mp (fit_rate_consistent ha s m hm) (a/2) (half_pos ha)
    simpa [I,Real.norm_eq_abs,Set.compl_setOf,not_lt] using h
  let D (n : ℕ) := ((G n∩H n)∩K n)∩I n
  have hD := GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hg hh) hk) hi
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop := tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hCt,hRt,hD.eventually (Iio_mem_nhds hη2),
    eventually_ge_atTop (max 1 (Nat.ceil C)),
    hs.eventually (eventually_gt_atTop (2*(C*U+R^2*U)/ε))] with n hnC hnR hnD hn hlarge
  have hn0 : 0<n := by omega
  have hnpos : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  have hCn : C≤(n:ℝ) := (Nat.le_ceil _).trans (Nat.cast_le.mpr ((le_max_right _ _).trans hn))
  let A := {w | ¬(fitEvent s m n w ∧ (∀ i : Fin n,0≤s.obs i w) ∧ rate (m.estimate n w)≤2*a ∧
      (n:ℝ)*(|(m.estimate n w).2.1|+(m.estimate n w).1⁻¹)≤C)}
  let B := {w | R<‖rootNError (fun n w ↦ rate (m.estimate n w)) a n w‖}
  have hsub : {w | ε≤‖info a*rootNError (fun n w ↦ rate (m.estimate n w)) a n w-normalizedScore s n w-0‖}⊆A∪B∪(D n)ᶜ := by
    intro w hw
    by_contra! hbad
    have hgood : fitEvent s m n w ∧ (∀ i : Fin n,0≤s.obs i w) ∧ rate (m.estimate n w)≤2*a ∧
      (n:ℝ)*(|(m.estimate n w).2.1|+(m.estimate n w).1⁻¹)≤C := not_not.mp (fun h ↦ hbad (Or.inl (Or.inl h)))
    have hD' : w∈D n := by by_contra h; exact hbad (Or.inr h)
    have hB : ‖rootNError (fun n w ↦ rate (m.estimate n w)) a n w‖≤R := le_of_not_gt (fun h ↦ hbad (Or.inl (Or.inr h)))
    let q := m.estimate n w
    let y : Fin n→ℝ := fun i ↦ s.obs i w
    obtain ⟨hn',hq,hmax⟩ := hgood.1
    have hI : |rate q-a|<a/2 := hD'.2
    have hK' : rate q∈Icc (a/2) (2*a) := ⟨by linarith [(abs_lt.mp hI).1],hgood.2.2.1⟩
    have hlin := linearization_bound hn0 ha y hgood.2.1 hq hmax hK' hC.le hCn hgood.2.2.2
    have hG : empiricalMean s (scoreEnvelope (2*a)) n w≤U := by
      have h : |empiricalMean s (scoreEnvelope (2*a)) n w-∫ d,scoreEnvelope (2*a) d ∂conditionalLaw a|<1 := hD'.1.1.1
      unfold U
      linarith [(abs_lt.mp h).2,le_abs_self (∫ d,scoreEnvelope (2*a) d ∂conditionalLaw a),abs_nonneg (∫ d,Jenv a d ∂conditionalLaw a)]
    have hH : empiricalMean s (Jenv a) n w≤U := by
      have h : |empiricalMean s (Jenv a) n w-∫ d,Jenv a d ∂conditionalLaw a|<1 := hD'.1.1.2
      unfold U
      linarith [(abs_lt.mp h).2,le_abs_self (∫ d,Jenv a d ∂conditionalLaw a),abs_nonneg (∫ d,scoreEnvelope (2*a) d ∂conditionalLaw a)]
    have hG' : (∑ i,scoreEnvelope (2*a) (y i))≤(n:ℝ)*U := by
      unfold empiricalMean at hG
      rw [← Fin.sum_univ_eq_sum_range,smul_eq_mul,← div_eq_inv_mul] at hG
      simpa [y,mul_comm] using (div_le_iff₀ hnpos).mp hG
    have hH' : (∑ i,Jenv a (y i))≤(n:ℝ)*U := by
      unfold empiricalMean at hH
      rw [← Fin.sum_univ_eq_sum_range,smul_eq_mul,← div_eq_inv_mul] at hH
      simpa [y,mul_comm] using (div_le_iff₀ hnpos).mp hH
    have hB' : sqrt (n:ℝ)*|rate q-a|≤R := by
      change ‖sqrt (n:ℝ) • (rate q-a)‖≤R at hB
      rwa [norm_smul,Real.norm_of_nonneg (sqrt_nonneg _),Real.norm_eq_abs] at hB
    have hB2 : (n:ℝ)*|rate q-a|^2≤R^2 := by
      have H := pow_le_pow_left₀ (mul_nonneg (sqrt_nonneg _) (abs_nonneg _)) hB' 2
      rwa [mul_pow,sq_sqrt hnpos.le] at H
    have hlin' : |(rate q-a)*(∑ i,J a (y i))-(∑ i,score a (y i))|≤C*U+R^2*U := by
      have H₁ := mul_le_mul_of_nonneg_left hG' (div_nonneg hC.le hnpos.le)
      have H₂ := mul_le_mul_of_nonneg_left hH' (sq_nonneg |rate q-a|)
      have H₃ := mul_le_mul_of_nonneg_right hB2 hU.le
      rw [show C/(n:ℝ)*((n:ℝ)*U)=C*U by field_simp [hnpos.ne']] at H₁
      nlinarith only [hlin,H₁,H₂,H₃]
    let T := rootNError (fun n w ↦ rate (m.estimate n w)) a n w
    have hE : (sqrt (n:ℝ))⁻¹*((rate q-a)*(∑ i,J a (y i))-(∑ i,score a (y i)))=
      empiricalMean s (J a) n w*T-normalizedScore s n w := by
      unfold T rootNError normalizedScore empiricalMean
      simp only [smul_eq_mul,← Fin.sum_univ_eq_sum_range]
      change _=(n:ℝ)⁻¹*(∑ i,J a (y i))*(sqrt (n:ℝ)*(rate q-a))-(sqrt (n:ℝ))⁻¹*∑ i,score a (y i)
      field_simp [hnpos.ne',(sqrt_pos.mpr hnpos).ne']
      rw [sq_sqrt hnpos.le]
      ring
    have hsmall : |empiricalMean s (J a) n w*T-normalizedScore s n w|<ε/2 := by
      rw [← hE,abs_mul,abs_of_nonneg (inv_nonneg.mpr (sqrt_nonneg _)),← div_eq_inv_mul]
      apply (div_lt_iff₀ (sqrt_pos.mpr hnpos)).2
      have H := (div_lt_iff₀ hε).mp hlarge
      linarith
    have hK'' : |empiricalMean s (J a) n w-info a|<ε/(2*(R+1)) := hD'.1.2
    have he : info a*T-normalizedScore s n w=
      (empiricalMean s (J a) n w*T-normalizedScore s n w)+(info a-empiricalMean s (J a) n w)*T := by ring
    change ε≤‖info a*T-normalizedScore s n w-0‖ at hw
    rw [sub_zero,Real.norm_eq_abs,he] at hw
    have H := abs_add_le (empiricalMean s (J a) n w*T-normalizedScore s n w) ((info a-empiricalMean s (J a) n w)*T)
    rw [abs_mul,abs_sub_comm (info a)] at H
    have hT : |T|≤R := by simpa [T,Real.norm_eq_abs] using hB
    have hD'' := mul_le_mul hK''.le hT (abs_nonneg _) (by positivity : 0≤ε/(2*(R+1)))
    have hhh : ε/(2*(R+1))*R≤ε/2 := by apply (le_of_mul_le_mul_right (a:=2*(R+1)) _ (by positivity)); field_simp; nlinarith
    linarith only [hw,H,hD'',hhh,hsmall]
  calc
    _ ≤ P (A∪B∪(D n)ᶜ) := measure_mono hsub
    _ ≤ P A+P B+P (D n)ᶜ := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ < η/2/2+η/2/2+η/2 := ENNReal.add_lt_add (ENNReal.add_lt_add hnC hnR) hnD
    _ = η := by rw [ENNReal.add_halves,ENNReal.add_halves]

#print axioms linearization


theorem bulk_limit (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ rate (m.estimate n w)) a) atTop id
      (fun _ ↦ P) (gaussianReal 0 ((info a)⁻¹).toNNReal) := by
  have h : TendstoInDistribution (fun n w ↦ info a*rootNError (fun n w ↦ rate (m.estimate n w)) a n w)
      atTop id (fun _ ↦ P) (gaussianReal 0 (info a).toNNReal) := by
    apply limit_of_sub_tendstoInMeasure (sample_score_limit ha s)
    · intro n
      exact ((((rate_meas.comp (m.measurable_estimate n)).sub_const a).const_smul (sqrt (n:ℝ))).const_mul (info a)).aemeasurable
    · exact linearization ha s m hm
  have H := h.continuous_comp (show Continuous (fun z : ℝ ↦ (info a)⁻¹*z) by fun_prop)
  have hinfo := info_pos ha
  have h' : TendstoInDistribution (rootNError (fun n w ↦ rate (m.estimate n w)) a) atTop
      (fun z : ℝ ↦ (info a)⁻¹*z) (fun _ ↦ P) (gaussianReal 0 (info a).toNNReal) :=
    H.congr (fun n ↦ ae_of_all _ fun w ↦ by rw [Function.comp_apply,← mul_assoc,inv_mul_cancel₀ hinfo.ne',one_mul])
      (ae_of_all _ fun _ ↦ rfl)
  refine ⟨h'.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (gaussianReal 0 (info a).toNNReal).map (fun z : ℝ ↦ (info a)⁻¹*z)=gaussianReal 0 ((info a)⁻¹).toNNReal := by
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    simp [Real.toNNReal_of_nonneg, hinfo.le, sq_nonneg, inv_nonneg.mpr hinfo.le]
    field_simp [hinfo.ne']
  simpa only [Measure.map_id,he,Function.comp_def,id_eq] using h'.tendsto

theorem exists_closed_bulk_limit (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    ∃ m : EstimatorSequence Ω PGW.Param,Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      TendstoInDistribution (rootNError (fun n w ↦ rate (m.estimate n w)) a) atTop id
        (fun _ ↦ P) (gaussianReal 0 ((info a)⁻¹).toNNReal) ∧
      BoundedInProbability P (fun n w ↦ (n:ℝ)*(|(m.estimate n w).2.1|+(m.estimate n w).1⁻¹)) := by
  obtain ⟨m,hm,_,ht⟩ := exists_closed_rates ha s
  exact ⟨m,hm,bulk_limit ha s m hm,ht⟩

#print axioms exists_closed_bulk_limit
end Asymptotics.LeftPGWThresholdLinear
