module
public import Asymptotics.Families.HalfNormalProfileLimit
public import Asymptotics.Families.HalfWindowPayload

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfNormalMLE
open SgedHalfFaceExperiment HalfNormalProfileRate HalfNormalProfileLimit HalfFaceNormalProfile HalfFacePathLaw
open HalfWindowPayload
open HalfHeldCrossingRate (toInward toPhysical translatedLaw inward_measurable physical_measurable inward_physical)
open UnivariateML.TwoPieceNormal (leftSquares rightSquares modeProfile)
abbrev K := Metric.closedBall (0:ℝ) 1
abbrev V := ℝ×ℝ×ℝ

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem leftMean_measurable {b : ℝ} (s : IIDSample P (halfLaw 2 b)) (n : ℕ)
    {d : Ω→ℝ} (hd : AEMeasurable d P) :
    AEMeasurable (fun ω ↦ empiricalMean s (L (d ω)) n ω) P := by
  unfold empiricalMean L
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ ((hd.sub (s.law i).aemeasurable).max aemeasurable_const).pow_const 2).const_smul (n:ℝ)⁻¹

theorem rightMean_measurable {b : ℝ} (s : IIDSample P (halfLaw 2 b)) (n : ℕ)
    {d : Ω→ℝ} (hd : AEMeasurable d P) :
    AEMeasurable (fun ω ↦ empiricalMean s (R (d ω)) n ω) P := by
  unfold empiricalMean R
  exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ (((s.law i).aemeasurable.sub hd).max aemeasurable_const).pow_const 2).const_smul (n:ℝ)⁻¹

theorem profileMean_measurable {b : ℝ} (s : IIDSample P (halfLaw 2 b)) (n : ℕ)
    {d : Ω→ℝ} (hd : AEMeasurable d P) :
    AEMeasurable (fun ω ↦ profileMean s n ω (d ω)) P :=
  (root_continuous.measurable.comp_aemeasurable (leftMean_measurable s n hd)).add
    (root_continuous.measurable.comp_aemeasurable (rightMean_measurable s n hd))

theorem profileFraction_measurable {b : ℝ} (s : IIDSample P (halfLaw 2 b)) (n : ℕ)
    {d : Ω→ℝ} (hd : AEMeasurable d P) :
    AEMeasurable (fun ω ↦ profileFraction s n ω (d ω)) P :=
  (root_continuous.measurable.comp_aemeasurable (leftMean_measurable s n hd)).div
    (profileMean_measurable s n hd)

theorem profileTotal_measurable {b : ℝ} (s : IIDSample P (halfLaw 2 b)) (n : ℕ)
    {d : Ω→ℝ} (hd : AEMeasurable d P) :
    AEMeasurable (fun ω ↦ profileTotal s n ω (d ω)) P :=
  continuous_sqrt.measurable.comp_aemeasurable ((profileMean_measurable s n hd).pow_const 3)

noncomputable def trial {b R : ℝ} (hR : 0<R) (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω) :=
  R*(coord hR s est n ω:ℝ)/(n:ℝ)

theorem trial_measurable {b R : ℝ} (hR : 0<R) (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ) (n : ℕ) : AEMeasurable (trial hR s est n) P :=
  ((measurable_subtype_coe.comp_aemeasurable (coord_measurable hR s est n)).const_mul R).div_const _

theorem trial_tendsto {b R : ℝ} (hR : 0<R) (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ) (ω : Ω) :
    Tendsto (fun n ↦ trial hR s est n ω) atTop (𝓝 0) := by
  have h : Tendsto (fun n : ℕ ↦ R/(n:ℝ)) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul R
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (by simpa using h.neg) h
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have ht := (coord hR s est n ω).prop
    rw [mem_closedBall,Real.dist_eq,sub_zero,abs_le] at ht
    unfold trial
    rw [← neg_div]
    apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg n)
    nlinarith [mul_le_mul_of_nonneg_left ht.1 hR.le]
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have ht := (coord hR s est n ω).prop
    rw [mem_closedBall,Real.dist_eq,sub_zero,abs_le] at ht
    unfold trial
    apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg n)
    exact mul_le_of_le_one_right hR.le ht.2

/-- Uniformly bounded local mode trials do not change the leading
normalized profiled width. In particular this applies at the
data-dependent compact-window maximizer. -/
theorem trial_profile_tendsto {b R : ℝ} (hb : 0<b) (hR : 0<R)
    (s : IIDSample P (halfLaw 2 b)) (est : EstimatorSequence Ω ℝ) :
    ∀ᵐ ω ∂P,Tendsto (fun n ↦ profileMean s n ω (trial hR s est n ω)) atTop (𝓝 (root (q b))) := by
  let _ := half_probability (v:=2) (by norm_num) hb
  have hobs : ∀ᵐ ω ∂P,∀ i,0≤s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := half_support (v:=2) (b:=b)
    rw [← (s.law i).map_eq] at h
    exact (ae_of_ae_map (s.law i).aemeasurable h).mono (fun _ h ↦ h.le)
  filter_upwards [hobs,s.empiricalMean_tendsto_ae (show Measurable (fun x : ℝ ↦ x) from measurable_id) (x_integrable hb),
    s.empiricalMean_tendsto_ae (show Measurable (fun x : ℝ ↦ x^2) by fun_prop) (square_integrable hb)] with ω hx hM hQ
  rw [moment_one hb] at hM
  rw [moment_two hb] at hQ
  let d (n : ℕ) := trial hR s est n ω
  have hd : Tendsto d atTop (𝓝 0) := trial_tendsto hR s est ω
  have hL : Tendsto (fun n ↦ empiricalMean s (L (d n)) n ω) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using hd.pow 2)
    · exact Eventually.of_forall fun n ↦ mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ L_nonneg _ _)
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      by_cases hd0 : 0≤d n
      · exact empirical_left_bound s hn ω hx hd0
      · have hzero : empiricalMean s (L (d n)) n ω=0 := by
          unfold empiricalMean L
          rw [Finset.sum_eq_zero (fun i _ ↦ by rw [max_eq_right (by linarith [hx i]),zero_pow (by norm_num)]),smul_zero]
        rw [hzero]
        positivity
  have hR' : Tendsto (fun n ↦ empiricalMean s (HalfNormalProfileRate.R (d n)) n ω) atTop (𝓝 (q b)) := by
    have h := ((hQ.sub ((hd.const_mul 2).mul hM)).add (hd.pow 2)).sub hL
    simp only [mul_zero,zero_mul,sub_zero,zero_pow (by norm_num : (2:ℕ)≠0),add_zero] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have he := squared_split_mean s hn ω (d n)
    unfold firstMean quadraticMean at he
    linarith
  have h := (root_continuous.continuousAt.tendsto.comp hL).add
    (root_continuous.continuousAt.tendsto.comp hR')
  simpa [profileMean,d,show root 0=0 by norm_num [root,Real.zero_rpow (by norm_num : (1/3:ℝ)≠0)]] using h

theorem inv_profile_tendsto {b R : ℝ} (hb : 0<b) (hR : 0<R)
    (s : IIDSample P (halfLaw 2 b)) (est : EstimatorSequence Ω ℝ) :
    TendstoInMeasure P (fun n ω ↦ (profileMean s n ω (trial hR s est n ω))⁻¹)
      atTop (fun _ ↦ (root (q b))⁻¹) := by
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact (profileMean_measurable s n (trial_measurable hR s est n)).inv.aestronglyMeasurable
  · have hq : 0<q b := by unfold q; positivity
    filter_upwards [trial_profile_tendsto hb hR s est] with ω hω
    exact hω.inv₀ (rpow_pos_of_pos hq _).ne'

theorem scaled_fraction_eq {b R : ℝ} (hR : 0<R) (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω) :
    (n:ℝ)*profileFraction s n ω (trial hR s est n ω)=
      root (markPath s (mark R) n ω (coord hR s est n ω))*
        (profileMean s n ω (trial hR s est n ω))⁻¹ := by
  by_cases hn : n=0
  · subst n
    simp [markPath,show root 0=0 by norm_num [root,Real.zero_rpow (by norm_num : (1/3:ℝ)≠0)]]
  have hn' : 0<n := Nat.pos_of_ne_zero hn
  rw [markPath_eval]
  have he : empiricalMean s (L (trial hR s est n ω)) n ω=
      leftSquares (fun i : Fin n ↦ s.obs i ω) (R*(coord hR s est n ω:ℝ)/(n:ℝ))/(n:ℝ) := by
    unfold trial empiricalMean leftSquares L
    rw [Fin.sum_univ_eq_sum_range (fun i ↦ (max (R*(coord hR s est n ω:ℝ)/(n:ℝ)-s.obs i ω) 0)^2) n]
    simp [smul_eq_mul,div_eq_mul_inv,mul_comm]
  unfold profileFraction
  rw [div_eq_mul_inv,← mul_assoc,he,scaled_left_root hn']
  
noncomputable def payload {b : ℝ} (R : ℝ) (s : IIDSample P (halfLaw 2 b)) (n : ℕ) (ω : Ω) :=
  (markPath s (mark R) n ω,normalizedScore s (HalfFaceGedBulk.score 2 b) n ω)

noncomputable def windowVector {b R : ℝ} (hR : 0<R) (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω) : V :=
  (R*(coord hR s est n ω:ℝ),(n:ℝ)*profileFraction s n ω (trial hR s est n ω),
    normalizedScore s (HalfFaceGedBulk.score 2 b) n ω)

noncomputable def limitValue (b R : ℝ) (z : C(K,ℝ)×ℝ) : V :=
  let u := selector (profileMap b R z.1)
  (R*(u:ℝ),root (z.1 u)*(root (q b))⁻¹,z.2)

theorem limitValue_measurable (b R : ℝ) : Measurable (limitValue b R) := by
  have hu : Measurable (fun z : C(K,ℝ)×ℝ ↦ selector (profileMap b R z.1)) :=
    selector_measurable.comp ((profileMap_cont b R).measurable.comp measurable_fst)
  have he : Measurable (fun z : C(K,ℝ)×ℝ ↦ z.1 (selector (profileMap b R z.1))) :=
    continuous_eval.measurable.comp (measurable_fst.prodMk hu)
  exact ((measurable_subtype_coe.comp hu).const_mul R).prodMk
    (((root_continuous.measurable.comp he).mul_const _).prodMk measurable_snd)

set_option maxHeartbeats 1000000 in
theorem window_joint_limit {b R : ℝ} (hb : 0<b) (hR : GoodRadius b R)
    (s : IIDSample P (halfLaw 2 b)) (est : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬modeFit s n ω (est.estimate n ω)}) atTop (𝓝 0)) :
    let _ := markLaw_probability (b:=b) hR.1
    TendstoInDistribution (windowVector hR.1 s est) atTop (limitValue b R) (fun _ ↦ P)
      ((markLaw b R).prod (gaussianReal 0 (2/b^2).toNNReal)) := by
  let _ := markLaw_probability (b:=b) hR.1
  let Q := (markLaw b R).prod (gaussianReal 0 (2/b^2).toNNReal)
  let G (z : C(K,ℝ)×ℝ) := profileMap b R z.1
  have hG : Continuous G := (profileMap_cont b R).comp continuous_fst
  have hZ : TendstoInDistribution (payload R s) atTop id (fun _ ↦ P) Q := mark_joint_limit hb hR.1 s
  have hu : ∀ᵐ z ∂Q,∀ t : K,IsMaxOn (G z) univ t→t=selector (G z) := by
    have h : ∀ᵐ z ∂Q,∀ s t : K,IsMaxOn (G z) univ s→IsMaxOn (G z) univ t→s=t := by
      let pred (p : C(K,ℝ)) : Prop := ∀ s t : K, IsMaxOn (profileMap b R p) univ s → IsMaxOn (profileMap b R p) univ t → s=t
      have hp : ∀ᵐ p ∂markLaw b R,pred p := criterion_unique hR
      have hm : Measure.map Prod.fst Q=markLaw b R := by simp [Q,Measure.map_fst_prod]
      have hp' : ∀ᵐ p ∂Measure.map Prod.fst Q,pred p := hm.symm ▸ hp
      exact ae_of_ae_map (μ:=Q) (f:=Prod.fst) measurable_fst.aemeasurable (p:=pred) hp'
    filter_upwards [h] with z hz t ht
    exact hz t _ ht (selector_max _)
  have H := approx_payload_limit (payload R s) G hG hZ (coord hR.1 s est)
    (fun z ↦ selector (G z)) (coord_measurable hR.1 s est) (selector_measurable.comp hG.measurable)
    (fun ε hε ↦ approx_argmax hb hR.1 s est hfit hε) hu
  let g (z : K×(C(K,ℝ)×ℝ)) : V := (R*(z.1:ℝ),root (z.2.1 z.1),z.2.2)
  have hg : Continuous g :=
    ((continuous_subtype_val.comp continuous_fst).const_mul R).prodMk
      ((root_continuous.comp (continuous_eval.comp (continuous_snd.fst.prodMk continuous_fst))).prodMk
        continuous_snd.snd)
  have H' := H.continuous_comp hg
  let f (z : V×ℝ) : V := (z.1.1,z.1.2.1*z.2,z.1.2.2)
  have hf : Continuous f := by unfold f; fun_prop
  have hd := inv_profile_tendsto hb hR.1 s est
  have h := H'.continuous_comp_prodMk_of_tendstoInMeasure_const (g:=f) hf hd
    (fun n ↦ (profileMean_measurable s n (trial_measurable hR.1 s est n)).inv)
  apply h.congr
  · intro n
    exact ae_of_all _ fun ω ↦ by
      change (R*(coord hR.1 s est n ω:ℝ),root (markPath s (mark R) n ω (coord hR.1 s est n ω))*(profileMean s n ω (trial hR.1 s est n ω))⁻¹,normalizedScore s (HalfFaceGedBulk.score 2 b) n ω)=windowVector hR.1 s est n ω
      exact congrArg (fun x : ℝ ↦ (R*(coord hR.1 s est n ω:ℝ),x,normalizedScore s (HalfFaceGedBulk.score 2 b) n ω)) (scaled_fraction_eq hR.1 s est n ω).symm
  · exact ae_of_all _ fun z ↦ rfl

noncomputable def fitVector {b : ℝ} (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω) : V :=
  ((n:ℝ)*est.estimate n ω,(n:ℝ)*profileFraction s n ω (est.estimate n ω),
    normalizedScore s (HalfFaceGedBulk.score 2 b) n ω)

theorem tight_prod {E F : Type*} [NormedAddCommGroup E] [NormedAddCommGroup F]
    (X : ℕ→Ω→E) (Y : ℕ→Ω→F) (hX : BoundedInProbability P X) (hY : BoundedInProbability P Y) :
    BoundedInProbability P (fun n ω ↦ (X n ω,Y n ω)) := by
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨A,hA,ha⟩ := hX e he
  obtain ⟨B,hB,hb⟩ := hY e he
  refine ⟨max A B,hA.trans (le_max_left _ _),?_⟩
  filter_upwards [ha,hb] with n hn hn'
  have hsub : {ω | max A B<‖(X n ω,Y n ω)‖}⊆{ω | A<‖X n ω‖}∪{ω | B<‖Y n ω‖} := by
    intro ω hω
    change max A B<‖(X n ω,Y n ω)‖ at hω
    rw [Prod.norm_def,lt_max_iff] at hω
    exact hω.elim (fun h ↦ Or.inl ((le_max_left _ _).trans_lt h))
      (fun h ↦ Or.inr ((le_max_right _ _).trans_lt h))
  apply (measure_mono hsub).trans_lt
  calc
    _ ≤ P {ω | A<‖X n ω‖}+P {ω | B<‖Y n ω‖} := measure_union_le _ _
    _ < e+e := ENNReal.add_lt_add hn hn'
    _ ≤ η := by change min η 1/2+min η 1/2≤η; rw [ENNReal.add_halves]; exact min_le_left _ _

noncomputable def windowLaw (b R : ℝ) (hR : GoodRadius b R) : ProbabilityMeasure V :=
  let _ := markLaw_probability (b:=b) hR.1
  ⟨((markLaw b R).prod (gaussianReal 0 (2/b^2).toNNReal)).map (limitValue b R),
    (Measure.isProbabilityMeasure_map_iff (limitValue_measurable b R).aemeasurable).mpr inferInstance⟩

/-- Actual global SNORM MLE, on the mixed n-rate edge coordinates and
the ordinary surviving-side score. The limiting law is identified
explicitly as the increasing-window compound-Poisson argmax and
evaluated crossing loss, coupled to the independent Gaussian score.
Good deterministic radii are cofinal; uniqueness is proved on those
windows rather than assumed at arbitrary boundaries. -/
theorem global_score_limit {b : ℝ} (hb : 0<b) (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬modeFit s n ω (est.estimate n ω)}) atTop (𝓝 0)) :
    ∃ Q : ProbabilityMeasure V,
      TendstoInDistribution (fitVector s est) atTop id (fun _ ↦ P) (Q : Measure V) ∧
      Tendsto (fun A : ℝ ↦ windowLaw b (goodRadius b hb A) (goodRadius_spec hb A).2) atTop (𝓝 Q) := by
  have hcomp := modeFit_competitive s est hfit
  obtain ⟨hmode,hfrac,hwidth⟩ := profiled_joint_rate hb s est hcomp
  have hscore := HalfFaceGedBulk.score_clt (v:=2) (by norm_num) hb s
  have hst := boundedInProbability_of_limit hscore
  have ht : BoundedInProbability P (fitVector s est) :=
    tight_prod _ _ hmode (tight_prod _ _ hfrac hst)
  have hm (n : ℕ) : AEMeasurable (fitVector s est n) P :=
    ((est.measurable_estimate n).aemeasurable.const_mul (n:ℝ)).prodMk
      (((profileFraction_measurable s n (est.measurable_estimate n).aemeasurable).const_mul (n:ℝ)).prodMk
        (hscore.forall_aemeasurable n))
  let Y (A : ℝ) := windowVector (goodRadius_spec hb A).2.1 s est
  let Q (A : ℝ) := windowLaw b (goodRadius b hb A) (goodRadius_spec hb A).2
  have hY (A : ℝ) (hA : 0<A) : TendstoInDistribution (Y A) atTop id (fun _ ↦ P) (Q A : Measure V) := by
    let _ := markLaw_probability (b:=b) (goodRadius_spec hb A).2.1
    have h := window_joint_limit hb (goodRadius_spec hb A).2 s est hfit
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    have he : (⟨(Q A : Measure V).map id,inferInstance⟩ : ProbabilityMeasure V)=Q A := Subtype.ext Measure.map_id
    rw [he]
    exact h.tendsto
  apply vector_limit_of_windows (fitVector s est) hm ht Y Q hY
  intro ε hε
  obtain ⟨B,hB,hBt⟩ := hmode (ENNReal.ofReal ε) (ENNReal.ofReal_pos.mpr hε)
  filter_upwards [eventually_ge_atTop B] with A hA
  filter_upwards [hBt,eventually_gt_atTop (0:ℕ)] with n hn hn0
  apply (measure_mono (t:={ω | B<‖(n:ℝ)*est.estimate n ω‖}) ?_).trans hn.le
  intro ω hω
  by_contra hbad
  change ¬B<‖(n:ℝ)*est.estimate n ω‖ at hbad
  have h : |(n:ℝ)*est.estimate n ω|≤goodRadius b hb A :=
    (by rw [← Real.norm_eq_abs]; exact not_lt.mp hbad : |(n:ℝ)*est.estimate n ω|≤B).trans
      (hA.trans (goodRadius_spec hb A).1.le)
  have he := coord_exact (goodRadius_spec hb A).2.1 s est n ω h
  have ht' : trial (goodRadius_spec hb A).2.1 s est n ω=est.estimate n ω := by
    unfold trial
    rw [he,mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr hn0.ne')]
  apply hω
  unfold fitVector Y windowVector
  rw [he,ht']


/-- Exact conversion from the surviving GED width score to the
empirical second moment. -/
theorem score_moment {b : ℝ} (hb : 0<b) (s : IIDSample P (halfLaw 2 b))
    {n : ℕ} (hn : 0<n) (ω : Ω) :
    sqrt n*(quadraticMean s n ω-q b)=b^3/2*normalizedScore s (HalfFaceGedBulk.score 2 b) n ω := by
  have hsum : ∑ i ∈ Finset.range n, HalfFaceGedBulk.score 2 b (s.obs i ω) =
      (2/b^3)*(∑ i ∈ Finset.range n,(s.obs i ω)^2)-(n:ℝ)/b := by
    simp only [HalfFaceGedBulk.score, Real.rpow_two]
    simp_rw [show ∀ x : ℝ, (2*(x/b)^2-1)/b=(2/b^3)*x^2-1/b by intro x; field_simp <;> ring]
    rw [Finset.sum_sub_distrib,← Finset.mul_sum]
    simp [div_eq_mul_inv]
  unfold quadraticMean empiricalMean q normalizedScore
  rw [hsum]
  simp only [smul_eq_mul]
  have hs := Real.sq_sqrt (Nat.cast_nonneg (α:=ℝ) n)
  have hn0 : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn.ne'
  have hs0 : sqrt (n:ℝ)≠0 := (sqrt_pos.mpr (Nat.cast_pos.mpr hn)).ne'
  field_simp
  rw [hs]

theorem sqrt_tight_vanishes (X : ℕ→Ω→ℝ)
    (hX : BoundedInProbability P (fun n ω ↦ (n:ℝ)*X n ω)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ sqrt n*X n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  refine tendsto_order.2 ⟨fun y hy ↦ Eventually.of_forall fun _ ↦ hy.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨R, _, hR⟩ := hX η hη
  have hs : Tendsto (fun n : ℕ ↦ sqrt n) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hR, hs.eventually (eventually_gt_atTop (R / ε))] with n hn hns
  refine (measure_mono ?_).trans_lt hn
  intro ω hω
  change ε ≤ ‖sqrt n * X n ω - 0‖ at hω
  change R < ‖(n : ℝ) * X n ω‖
  rw [sub_zero] at hω
  have hh : (n : ℝ) * X n ω = sqrt n * (sqrt n * X n ω) := by
    rw [← mul_assoc, ← pow_two, Real.sq_sqrt (Nat.cast_nonneg _)]
  rw [hh, norm_mul, Real.norm_of_nonneg (Real.sqrt_nonneg _)]
  exact ((div_lt_iff₀ he).mp hns).trans_le (mul_le_mul_of_nonneg_left hω (Real.sqrt_nonneg _))

noncomputable def physicalVector {b : ℝ} (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω) : V :=
  ((n:ℝ)*est.estimate n ω,(n:ℝ)*profileFraction s n ω (est.estimate n ω),
    sqrt n*(profileTotal s n ω (est.estimate n ω)-sqrt (q b)))

noncomputable def scoreToWidth (b : ℝ) (z : V) : V :=
  (z.1,z.2.1,b^3/(4*sqrt (q b))*z.2.2)

/-- Global mixed-rate estimator limit for all three free normal
half-face coordinates (inward mode, leakage fraction, total width).
The law Q is characterized by explicit finite Poisson windows. -/
theorem global_physical_limit {b : ℝ} (hb : 0<b) (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬modeFit s n ω (est.estimate n ω)}) atTop (𝓝 0)) :
    ∃ Q : ProbabilityMeasure V,
      TendstoInDistribution (physicalVector s est) atTop (scoreToWidth b) (fun _ ↦ P) (Q : Measure V) ∧
      Tendsto (fun A : ℝ ↦ windowLaw b (goodRadius b hb A) (goodRadius_spec hb A).2) atTop (𝓝 Q) := by
  obtain ⟨Q,hQ,hwindow⟩ := global_score_limit hb s est hfit
  refine ⟨Q,?_,hwindow⟩
  have hq : 0<q b := by unfold q; positivity
  let D (n : ℕ) (ω : Ω) := (sqrt (quadraticMean s n ω)+sqrt (q b))⁻¹
  have hm (n : ℕ) : AEMeasurable (D n) P :=
    ((continuous_sqrt.measurable.comp_aemeasurable (empirical_measurable s (by fun_prop : Measurable (fun x : ℝ ↦ x^2)) n)).add_const _).inv
  have hd : TendstoInMeasure P D atTop (fun _ ↦ (2*sqrt (q b))⁻¹) := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).aestronglyMeasurable)
    let _ := half_probability (v:=2) (by norm_num) hb
    filter_upwards [s.empiricalMean_tendsto_ae (show Measurable (fun x : ℝ ↦ x^2) by fun_prop) (square_integrable hb)] with ω hω
    rw [moment_two hb] at hω
    have h := ((continuous_sqrt.continuousAt.tendsto.comp hω).add_const (sqrt (q b))).inv₀ (by positivity)
    simpa [D,quadraticMean,two_mul] using h
  let f (z : V×ℝ) : V := (z.1.1,z.1.2.1,b^3/2*z.1.2.2*z.2)
  have hf : Continuous f := by unfold f; fun_prop
  have H := hQ.continuous_comp_prodMk_of_tendstoInMeasure_const (g:=f) hf hd hm
  let W (n : ℕ) (ω : Ω) : V :=
    ((n:ℝ)*est.estimate n ω,(n:ℝ)*profileFraction s n ω (est.estimate n ω),
      sqrt n*(sqrt (quadraticMean s n ω)-sqrt (q b)))
  have he : TendstoInDistribution W atTop (scoreToWidth b) (fun _ ↦ P) (Q : Measure V) := by
    apply H.congr
    · intro n
      exact ae_of_all _ fun ω ↦ by
        by_cases hn : n=0
        · subst n; simp [f,fitVector,W,normalizedScore]
        have hn' := Nat.pos_of_ne_zero hn
        have hnon : 0≤quadraticMean s n ω := by
          unfold quadraticMean empiricalMean
          exact mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ sq_nonneg _)
        have hpos : 0<sqrt (quadraticMean s n ω)+sqrt (q b) := by positivity
        have hsq : (sqrt (quadraticMean s n ω)-sqrt (q b))*
            (sqrt (quadraticMean s n ω)+sqrt (q b))=quadraticMean s n ω-q b := by
          nlinarith [sq_sqrt hnon,sq_sqrt hq.le]
        have h := score_moment hb s hn' ω
        have hh : b^3/2*normalizedScore s (HalfFaceGedBulk.score 2 b) n ω*D n ω=
            sqrt n*(sqrt (quadraticMean s n ω)-sqrt (q b)) := by
          unfold D
          rw [← h,← hsq]
          field_simp
        exact congrArg (fun x : ℝ ↦ ((n:ℝ)*est.estimate n ω,(n:ℝ)*profileFraction s n ω (est.estimate n ω),x)) hh
    · exact ae_of_all _ fun z ↦ by
        unfold f scoreToWidth
        simp only [id_eq]
        congr 2
        ring
  obtain ⟨_,_,hw⟩ := profiled_joint_rate hb s est (modeFit_competitive s est hfit)
  have herr := sqrt_tight_vanishes _ hw
  have hdiff : TendstoInMeasure P (fun n ω ↦ physicalVector s est n ω-W n ω) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm] at herr ⊢
    intro ε hε
    convert herr ε hε using 3
    ext ω
    simp [physicalVector,W,Prod.sub_def,Prod.norm_def]
    rw [← mul_sub]
    simp [abs_mul,sub_sub_sub_cancel_right]
  apply tendstoInDistribution_of_tendstoInMeasure_sub _ _ he hdiff
  intro n
  exact ((est.measurable_estimate n).aemeasurable.const_mul (n:ℝ)).prodMk
    (((profileFraction_measurable s n (est.measurable_estimate n).aemeasurable).const_mul (n:ℝ)).prodMk
      (((profileTotal_measurable s n (est.measurable_estimate n).aemeasurable).sub_const _).const_mul _))

theorem inward_profile {n : ℕ} (right : Bool) (e : ℝ) (x : Fin n→ℝ) (d : ℝ) :
    modeProfile (fun i ↦ toInward right e (x i)) (toInward right e d)=modeProfile x d := by
  cases right
  · have hL : leftSquares (fun i ↦ toInward false e (x i)) (toInward false e d)=rightSquares x d := by
      unfold leftSquares rightSquares
      congr 1
      funext i
      simp [toInward,show e-d-(e-x i)=x i-d by ring]
    have hR : rightSquares (fun i ↦ toInward false e (x i)) (toInward false e d)=leftSquares x d := by
      unfold leftSquares rightSquares
      congr 1
      funext i
      simp [toInward,show e-x i-(e-d)=d-x i by ring]
    unfold modeProfile
    rw [hL,hR,add_comm]
  · have hL : leftSquares (fun i ↦ toInward true e (x i)) (toInward true e d)=leftSquares x d := by
      unfold leftSquares
      congr 1
      funext i
      simp [toInward,show d-e-(x i-e)=d-x i by ring]
    have hR : rightSquares (fun i ↦ toInward true e (x i)) (toInward true e d)=rightSquares x d := by
      unfold rightSquares
      congr 1
      funext i
      simp [toInward,show x i-e-(d-e)=x i-d by ring]
    unfold modeProfile
    rw [hL,hR]

noncomputable def inwardSample (right : Bool) (e b : ℝ)
    (s : IIDSample P (translatedLaw right e 2 b)) : IIDSample P (halfLaw 2 b) := by
  have hmap : (translatedLaw right e 2 b).map (toInward right e)=halfLaw 2 b := by
    unfold translatedLaw
    rw [Measure.map_map (inward_measurable right e) (physical_measurable right e)]
    have he : toInward right e ∘ toPhysical right e=id := funext (inward_physical right e)
    rw [he,Measure.map_id]
  exact {
    obs := fun i ω ↦ toInward right e (s.obs i ω)
    independent := s.independent.comp (fun _ ↦ toInward right e) (fun _ ↦ inward_measurable right e)
    law := fun i ↦ by
      have h := (s.mapObservations (inward_measurable right e)).law i
      change HasLaw (fun ω ↦ toInward right e (s.obs i ω)) ((translatedLaw right e 2 b).map (toInward right e)) P at h
      rw [hmap] at h
      exact h }

noncomputable def inwardEstimator (right : Bool) (e : ℝ) (est : EstimatorSequence Ω ℝ) :
    EstimatorSequence Ω ℝ where
  estimate := fun n ω ↦ toInward right e (est.estimate n ω)
  measurable_estimate := fun n ↦ (inward_measurable right e).comp (est.measurable_estimate n)

/-- Both translated half-normal faces: the original sample mode is
globally profiled, then the three fitted coordinates are expressed
in the inward orientation. -/
theorem translated_global_physical_limit (right : Bool) (e : ℝ) {b : ℝ} (hb : 0<b)
    (s : IIDSample P (translatedLaw right e 2 b)) (est : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬IsMinOn (modeProfile (fun i : Fin n ↦ s.obs i ω)) univ (est.estimate n ω)}) atTop (𝓝 0)) :
    ∃ Q : ProbabilityMeasure V,
      TendstoInDistribution (physicalVector (inwardSample right e b s) (inwardEstimator right e est))
        atTop (scoreToWidth b) (fun _ ↦ P) (Q : Measure V) ∧
      Tendsto (fun A : ℝ ↦ windowLaw b (goodRadius b hb A) (goodRadius_spec hb A).2) atTop (𝓝 Q) := by
  apply global_physical_limit hb
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hbad hgood
  apply hbad
  intro y hy
  change modeProfile (fun i : Fin n ↦ toInward right e (s.obs i ω)) (toInward right e (est.estimate n ω)) ≤
    modeProfile (fun i : Fin n ↦ toInward right e (s.obs i ω)) y
  rw [inward_profile,← inward_physical right e y,inward_profile]
  exact hgood (mem_univ (toPhysical right e y))

/-- Exact original-data graph for the reflected or unreflected
MLE. The inward fraction is the vanishing-side cube root divided
by the sum of the two cube roots. -/
theorem translated_profile_graph (right : Bool) (e : ℝ) {b : ℝ}
    (s : IIDSample P (translatedLaw right e 2 b)) {n : ℕ} (hn : 0<n) (ω : Ω) (d : ℝ) :
    let x := fun i : Fin n ↦ s.obs i ω
    let l := root (leftSquares x d)
    let r := root (rightSquares x d)
    profileFraction (inwardSample right e b s) n ω (toInward right e d) =
      (if right then l else r)/(l+r) ∧
    profileTotal (inwardSample right e b s) n ω (toInward right e d) =
      sqrt (modeProfile x d/(n:ℝ)) := by
  dsimp only
  obtain ⟨hf,ht⟩ := profile_graph_eq (inwardSample right e b s) hn ω (toInward right e d)
  have ho (i : ℕ) : (inwardSample right e b s).obs i ω=toInward right e (s.obs i ω) := rfl
  simp_rw [ho] at hf ht
  refine ⟨?_,ht.trans (congrArg (fun z : ℝ ↦ sqrt (z/(n:ℝ))) (inward_profile right e _ _))⟩
  rw [hf]
  unfold UnivariateML.TwoPieceNormal.modeFraction root leftSquares rightSquares
  cases right
  · simp [toInward,show ∀ i : Fin n,e-d-(e-s.obs i ω)=s.obs i ω-d by intro i; ring,
      show ∀ i : Fin n,e-s.obs i ω-(e-d)=d-s.obs i ω by intro i; ring,add_comm]
  · simp [toInward,show ∀ i : Fin n,d-e-(s.obs i ω-e)=d-s.obs i ω by intro i; ring,
      show ∀ i : Fin n,s.obs i ω-e-(d-e)=s.obs i ω-d by intro i; ring]

end Sample
#print axioms translated_profile_graph
#print axioms translated_global_physical_limit
#print axioms global_physical_limit
#print axioms global_score_limit
#print axioms window_joint_limit
end Asymptotics.HalfNormalMLE
end
