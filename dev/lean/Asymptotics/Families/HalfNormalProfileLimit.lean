module
public import Asymptotics.Families.HalfNormalProfileRate
public import Asymptotics.Families.HalfNormalPoissonUnique
public import Asymptotics.Families.HalfPoissonFiniteLaw
public import Asymptotics.Families.RateupApproxArgmax
public import Asymptotics.Uniform.Coverage

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfNormalProfileLimit
open SgedHalfFaceExperiment HalfNormalProfileRate HalfFaceNormalProfile HalfFacePathLaw
open HalfPoissonFiniteLaw
open UnivariateML.TwoPieceNormal (leftSquares rightSquares modeProfile)
abbrev K := Metric.closedBall (0:ℝ) 1

noncomputable def drift (b : ℝ) := 2*m b/(3*(root (q b))^2)

theorem drift_pos {b : ℝ} (hb : 0<b) : 0<drift b := by
  unfold drift
  have hm : 0<m b := by unfold m; positivity
  have hq : 0<q b := by unfold q; positivity
  exact div_pos (mul_pos (by norm_num) hm) (mul_pos (by norm_num) (sq_pos_of_pos (rpow_pos_of_pos hq _)))

noncomputable def mark (R x : ℝ) : C(K,ℝ) :=
  ⟨fun t ↦ (max (R*(t:ℝ)-x) 0)^2,
    (((continuous_subtype_val.const_mul R).sub continuous_const).max continuous_const).pow 2⟩

theorem mark_cont (R : ℝ) : Continuous (mark R) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  change Continuous (fun z : ℝ×K ↦ (max (R*(z.2:ℝ)-z.1) 0)^2)
  exact ((((continuous_subtype_val.comp continuous_snd).const_mul R).sub continuous_fst).max continuous_const).pow 2

theorem mark_zero {R x : ℝ} (hR : 0<R) (hx : R<x) : mark R x=0 := by
  ext t
  have ht : (t:ℝ)≤1 := by
    have h := t.prop
    rw [mem_closedBall,Real.dist_eq,sub_zero] at h
    exact (le_abs_self _).trans h
  change (max (R*(t:ℝ)-x) 0)^2=0
  rw [max_eq_right (sub_nonpos.mpr ((mul_le_of_le_one_right hR.le ht).trans hx.le))]
  norm_num

noncomputable def markLaw (b R : ℝ) : Measure C(K,ℝ) :=
  compound (peak 2 b) R (mark R)

theorem markLaw_probability {b R : ℝ} (hR : 0<R) : IsProbabilityMeasure (markLaw b R) :=
  compound_probability hR (mark_cont R).measurable

noncomputable def profileMap (b R : ℝ) (f : C(K,ℝ)) : C(K,ℝ) :=
  ⟨fun t ↦ drift b*(R*(t:ℝ))-root (f t),
    (continuous_subtype_val.const_mul R |>.const_mul (drift b)).sub (root_continuous.comp f.continuous)⟩

theorem profileMap_cont (b R : ℝ) : Continuous (profileMap b R) := by
  let L : C(K,ℝ) := ⟨fun t ↦ drift b*(R*(t:ℝ)),continuous_subtype_val.const_mul R |>.const_mul _⟩
  let g : C(ℝ,ℝ) := ⟨root,root_continuous⟩
  have hc := g.continuous_postcomp (X:=K)
  change Continuous (fun f : C(K,ℝ) ↦ L-g.comp f)
  exact continuous_const.sub hc

theorem profileMap_marks {k : ℕ} (b R : ℝ) (u : Fin k→ℝ) :
    profileMap b R (sumMarks (mark R) u)=HalfNormalPoissonUnique.criterion (drift b) (R,u) := by
  ext t
  change drift b*(R*(t:ℝ))-root ((sumMarks (mark R) u) t)=_
  simp [sumMarks,mark,HalfNormalPoissonUnique.criterion,ContinuousMap.sum_apply,mul_assoc]

def GoodRadius (b R : ℝ) : Prop :=
  0<R ∧ ∀ k : ℕ,∀ᵐ u : Fin k→ℝ ∂volume,
    ∀ s t : K,IsMaxOn (HalfNormalPoissonUnique.criterion (drift b) (R,u)) univ s→
      IsMaxOn (HalfNormalPoissonUnique.criterion (drift b) (R,u)) univ t→s=t

theorem exists_good_radius {b : ℝ} (hb : 0<b) (A : ℝ) : ∃ R>A,GoodRadius b R := by
  let I := Ioo (max A 0) (max A 0+1)
  have hm : MeasurableSet I := measurableSet_Ioo
  have hpos : 0<volume I := by dsimp [I]; rw [Real.volume_Ioo]; simp
  let μ : Measure ℝ := volume.restrict I
  have hμ : μ≠0 := by intro h; have hh := congrArg (fun μ : Measure ℝ ↦ μ univ) h; dsimp [μ] at hh; rw [Measure.restrict_apply_univ] at hh; simpa using hpos.ne' hh
  let _ : NeBot (ae μ) := ae_neBot.mpr hμ
  have h := (HalfNormalPoissonUnique.ae_radius_unique (drift_pos hb)).filter_mono
    (show ae μ≤ae (volume:Measure ℝ) from ae_mono Measure.restrict_le_self)
  obtain ⟨R,hR,hU⟩ := ((ae_restrict_mem (μ:=volume) hm).and h).exists
  have hR0 : 0<R := (le_max_right A 0).trans_lt hR.1
  refine ⟨R,(le_max_left A 0).trans_lt hR.1,hR0,?_⟩
  intro k
  filter_upwards [hU k] with u hu s t hs ht
  exact hu hR0 s t hs ht

noncomputable def goodRadius (b : ℝ) (hb : 0<b) (A : ℝ) := Classical.choose (exists_good_radius hb A)

theorem goodRadius_spec {b : ℝ} (hb : 0<b) (A : ℝ) :
    A<goodRadius b hb A ∧ GoodRadius b (goodRadius b hb A) :=
  Classical.choose_spec (exists_good_radius hb A)

theorem criterion_unique {b R : ℝ} (hR : GoodRadius b R) :
    ∀ᵐ f ∂markLaw b R,∀ s t : K,
      IsMaxOn (profileMap b R f) univ s→IsMaxOn (profileMap b R f) univ t→s=t := by
  let B := {f : C(K,ℝ) | ¬∃ s t : K,s≠t ∧ IsMaxOn (profileMap b R f) univ s ∧ IsMaxOn (profileMap b R f) univ t}
  have hb : MeasurableSet B :=
    (RateupArgmaxUnique.measurable_nonunique_max.preimage (profileMap_cont b R).measurable).compl
  have h := compound_ae (c:=peak 2 b) hR.1 (mark_cont R).measurable hb (by
    intro k
    filter_upwards [hR.2 k] with u hu
    intro hbad
    obtain ⟨s,t,hne,hs,ht⟩ := hbad
    rw [profileMap_marks] at hs ht
    exact hne (hu s t hs ht))
  filter_upwards [h] with f hf s t hs ht
  by_contra hne
  exact hf ⟨s,t,hne,hs,ht⟩

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def approxPath {b : ℝ} (R : ℝ) (s : IIDSample P (halfLaw 2 b)) (n : ℕ) (ω : Ω) :=
  profileMap b R (markPath s (mark R) n ω)

noncomputable def actualPath {n : ℕ} (R : ℝ) (x : Fin n→ℝ) : C(K,ℝ) where
  toFun t := -localProfile x (R*(t:ℝ))
  continuous_toFun := by unfold localProfile leftSquares rightSquares root; fun_prop

theorem actualPath_cont {n : ℕ} (R : ℝ) : Continuous (actualPath (n:=n) R) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  change Continuous (fun z : (Fin n→ℝ)×K ↦ -localProfile z.1 (R*(z.2:ℝ)))
  unfold localProfile leftSquares rightSquares root
  fun_prop

theorem markPath_eval {b : ℝ} (R : ℝ) (s : IIDSample P (halfLaw 2 b)) (n : ℕ) (ω : Ω) (t : K) :
    markPath s (mark R) n ω t=markSum (fun i : Fin n ↦ s.obs i ω) (R*(t:ℝ)) := by
  unfold markPath markSum
  simp [ContinuousMap.sum_apply,mark]

theorem det_uniform_error (x : (n:ℕ)→Fin n→ℝ) (hx : ∀ n i,0≤x n i)
    {b : ℝ} (hb : 0<b) (R : ℝ) (hR : 0<R)
    (hM : Tendsto (fun n ↦ (∑ i,x n i)/(n:ℝ)) atTop (𝓝 (m b)))
    (hQ : Tendsto (fun n ↦ (∑ i,(x n i)^2)/(n:ℝ)) atTop (𝓝 (q b))) :
    TendstoUniformlyOn (fun n d ↦ localProfile (x n) d-root (markSum (x n) d)+drift b*d)
      (fun _ ↦ 0) atTop (Icc (-R) R) := by
  apply Uniform.uniformOn_of_drifting isCompact_Icc
  intro d d₀ hd hd₀ ht
  have hq : 0<q b := by unfold q; positivity
  have h := (moving_linearization x hx hq hM hQ d ht).add (ht.const_mul (drift b))
  convert h using 1
  unfold drift
  ring

theorem sample_uniform_error {b : ℝ} (hb : 0<b) (R : ℝ) (hR : 0<R)
    (s : IIDSample P (halfLaw 2 b)) {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun n ↦ P {ω | ε<‖approxPath R s n ω-actualPath R (fun i : Fin n ↦ s.obs i ω)‖})
      atTop (𝓝 0) := by
  let _ := half_probability (v:=2) (by norm_num) hb
  let x (n : ℕ) (ω : Ω) (i : Fin n) := s.obs i ω
  let A (n : ℕ) : Set Ω := {ω | ‖approxPath R s n ω-actualPath R (x n ω)‖≤ε}
  have hm (n : ℕ) : AEMeasurable (approxPath R s n) P :=
    (profileMap_cont b R).measurable.comp_aemeasurable
      (Finset.aemeasurable_fun_sum _ fun i _ ↦ (mark_cont R).measurable.comp_aemeasurable
        ((s.law i).aemeasurable.const_mul (n:ℝ)))
  have ha (n : ℕ) : AEMeasurable (fun ω ↦ actualPath R (x n ω)) P :=
    (actualPath_cont R).measurable.comp_aemeasurable (AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable)
  have hA : Tendsto (fun n ↦ P (A n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact nullMeasurableSet_le ((hm n).sub (ha n)).norm aemeasurable_const
    · have hobs : ∀ᵐ ω ∂P,∀ i,0≤s.obs i ω := by
        apply ae_all_iff.mpr
        intro i
        have h := half_support (v:=2) (b:=b)
        rw [← (s.law i).map_eq] at h
        exact (ae_of_ae_map (s.law i).aemeasurable h).mono (fun _ h ↦ h.le)
      filter_upwards [hobs,s.empiricalMean_tendsto_ae (show Measurable (fun x : ℝ ↦ x) from measurable_id) (x_integrable hb),
        s.empiricalMean_tendsto_ae (show Measurable (fun x : ℝ ↦ x^2) by fun_prop) (square_integrable hb)] with ω hx hM hQ
      rw [moment_one hb] at hM
      rw [moment_two hb] at hQ
      have hM' : Tendsto (fun n ↦ (∑ i : Fin n,x n ω i)/(n:ℝ)) atTop (𝓝 (m b)) := by
        apply hM.congr
        intro n
        unfold empiricalMean x
        rw [Fin.sum_univ_eq_sum_range (fun i ↦ s.obs i ω) n]
        simp [smul_eq_mul,div_eq_mul_inv,mul_comm]
      have hQ' : Tendsto (fun n ↦ (∑ i : Fin n,(x n ω i)^2)/(n:ℝ)) atTop (𝓝 (q b)) := by
        apply hQ.congr
        intro n
        unfold empiricalMean x
        rw [Fin.sum_univ_eq_sum_range (fun i ↦ (s.obs i ω)^2) n]
        simp [smul_eq_mul,div_eq_mul_inv,mul_comm]
      have h := det_uniform_error (fun n ↦ x n ω) (fun n i ↦ hx i) hb R hR hM' hQ'
      rw [Metric.tendstoUniformlyOn_iff] at h
      filter_upwards [h ε hε] with n hn
      change ‖approxPath R s n ω-actualPath R (x n ω)‖≤ε
      rw [ContinuousMap.norm_le _ hε.le]
      intro t
      have ht := t.prop
      rw [mem_closedBall,Real.dist_eq,sub_zero,abs_le] at ht
      have ht' : R*(t:ℝ)∈Icc (-R) R := by
        constructor <;> nlinarith [mul_le_mul_of_nonneg_left ht.1 hR.le,mul_le_mul_of_nonneg_left ht.2 hR.le]
      have hh := hn (R*(t:ℝ)) ht'
      simp only [Real.dist_eq,zero_sub,abs_neg,sub_zero] at hh
      change |drift b*(R*(t:ℝ))-root (markPath s (mark R) n ω t)-(-localProfile (x n ω) (R*(t:ℝ)))|≤ε
      rw [markPath_eval]
      dsimp [x] at *
      have he : drift b*(R*(t:ℝ))-root (markSum (fun i : Fin n ↦ s.obs i ω) (R*(t:ℝ)))-
          (-localProfile (fun i : Fin n ↦ s.obs i ω) (R*(t:ℝ)))=
          localProfile (fun i : Fin n ↦ s.obs i ω) (R*(t:ℝ))-root (markSum (fun i : Fin n ↦ s.obs i ω) (R*(t:ℝ)))+drift b*(R*(t:ℝ)) := by ring
      rw [he]
      exact hh.le
  change Tendsto (fun n ↦ P {ω | ‖approxPath R s n ω-actualPath R (fun i : Fin n ↦ s.obs i ω)‖>ε}) atTop (𝓝 0)
  have he (n : ℕ) : {ω | ‖approxPath R s n ω-actualPath R (fun i : Fin n ↦ s.obs i ω)‖>ε}=(A n)ᶜ := by ext ω; simp [A,x,not_le]
  simp_rw [he]
  exact hA

theorem mark_joint_limit {b R : ℝ} (hb : 0<b) (hR : 0<R) (s : IIDSample P (halfLaw 2 b)) :
    let _ := markLaw_probability (b:=b) hR
    TendstoInDistribution (fun n ω ↦ (markPath s (mark R) n ω,
      normalizedScore s (HalfFaceGedBulk.score 2 b) n ω))
      atTop id (fun _ ↦ P) ((markLaw b R).prod (gaussianReal 0 (2/b^2).toNNReal)) := by
  classical
  let _ := half_probability (v:=2) (by norm_num) hb
  let _ := markLaw_probability (b:=b) hR
  let N : ProbabilityMeasure ℝ := ⟨gaussianReal 0 (2/b^2).toNNReal,inferInstance⟩
  have hc : Continuous (halfDensity 2 b) := by unfold halfDensity; fun_prop
  have hpc : halfDensity 2 b 0=peak 2 b := by simp [halfDensity,Real.zero_rpow (by norm_num : (2:ℝ)≠0)]
  have hbound (x : ℝ) (hx : 0<x) : halfDensity 2 b x≤peak 2 b := by
    unfold halfDensity
    exact mul_le_of_le_one_right (peak_pos (v:=2) (by norm_num) hb).le
      (exp_le_one_iff.mpr (neg_nonpos.mpr (rpow_nonneg (div_nonneg hx.le hb.le) _)))
  obtain ⟨Q,hQ,hchar⟩ := marked_path_score_limit (ν:=halfLaw 2 b) (p:=halfDensity 2 b) (c:=peak 2 b) (D:=R)
    hc (halfDensity_nonneg (v:=2) (by norm_num) hb) (peak_pos (v:=2) (by norm_num) hb) hpc hbound
    hR rfl s (mark R) (mark_cont R).measurable (mark_cont R).continuousOn
    (fun x hx ↦ mark_zero hR hx)
    (HalfFaceGedBulk.score_measurable 2 b) (HalfFaceGedBulk.score_memLp (by norm_num) hb)
    N (HalfFaceGedBulk.score_clt (by norm_num) hb s)
  have he : (Q : Measure C(K,ℝ))=markLaw b R := by
    apply ext_projection
    intro I a
    rw [hchar,markLaw,compound_char (peak_pos (v:=2) (by norm_num) hb) hR (mark_cont R).measurable]
  have he' : Q=(⟨markLaw b R,markLaw_probability hR⟩ : ProbabilityMeasure C(K,ℝ)) := Subtype.ext he
  rw [he'] at hQ
  exact hQ

noncomputable def selector : C(K,ℝ)→K :=
  Classical.choose RateupWindowArgmax.compact_selector_exists

theorem selector_measurable : Measurable selector :=
  (Classical.choose_spec RateupWindowArgmax.compact_selector_exists).1

theorem selector_max (f : C(K,ℝ)) : IsMaxOn (f:K→ℝ) univ (selector f) :=
  (Classical.choose_spec RateupWindowArgmax.compact_selector_exists).2 f

noncomputable def modeFit {b : ℝ} (s : IIDSample P (halfLaw 2 b)) (n : ℕ) (ω : Ω) (d : ℝ) : Prop :=
  IsMinOn (modeProfile (fun i : Fin n ↦ s.obs i ω)) univ d

theorem modeFit_competitive {b : ℝ} (s : IIDSample P (halfLaw 2 b)) (est : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬modeFit s n ω (est.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬fitEvent s n ω (est.estimate n ω)}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun ω h hf ↦ h (hf (mem_univ 0)))

theorem local_order {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {d a : ℝ}
    (hf : IsMinOn (modeProfile x) univ d) :
    localProfile x ((n:ℝ)*d)≤localProfile x a := by
  have h := root_profile_min x hf (mem_univ (a/(n:ℝ)))
  have he (c : ℝ) : root (leftSquares x c/(n:ℝ))+root (rightSquares x c/(n:ℝ))=
      (n:ℝ)^(-(1/3:ℝ))*(root (leftSquares x c)+root (rightSquares x c)) := by
    unfold root
    rw [div_rpow (squares_nonneg x c).1 (Nat.cast_nonneg n),
      div_rpow (squares_nonneg x c).2 (Nat.cast_nonneg n),rpow_neg (Nat.cast_nonneg n)]
    ring
  unfold localProfile
  rw [mul_div_cancel_left₀ _ (Nat.cast_ne_zero.mpr hn.ne')]
  apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg n)
  apply sub_le_sub_right
  rw [he,he]
  exact mul_le_mul_of_nonneg_left h (rpow_nonneg (Nat.cast_nonneg n) _)

noncomputable def coord {b R : ℝ} (hR : 0<R) (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω) : K :=
  if h : |(n:ℝ)*est.estimate n ω|≤R then
    ⟨(n:ℝ)*est.estimate n ω/R,by
      rw [mem_closedBall,Real.dist_eq,sub_zero,abs_div,abs_of_pos hR]
      exact (div_le_one hR).mpr h⟩
  else selector (approxPath R s n ω)

theorem approxPath_measurable {b : ℝ} (R : ℝ) (s : IIDSample P (halfLaw 2 b)) (n : ℕ) :
    AEMeasurable (approxPath R s n) P :=
  (profileMap_cont b R).measurable.comp_aemeasurable
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ (mark_cont R).measurable.comp_aemeasurable
      ((s.law i).aemeasurable.const_mul (n:ℝ)))

theorem coord_measurable {b R : ℝ} (hR : 0<R) (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ) (n : ℕ) : AEMeasurable (coord hR s est n) P := by
  let X (ω : Ω) := (n:ℝ)*est.estimate n ω
  have hm : Measurable X := (est.measurable_estimate n).const_mul (n:ℝ)
  let A := {ω | |X ω|≤R}
  have hA : NullMeasurableSet A P := nullMeasurableSet_le (continuous_abs.measurable.comp_aemeasurable hm.aemeasurable) aemeasurable_const
  have he : (fun ω ↦ (coord hR s est n ω:ℝ))=A.piecewise (fun ω ↦ X ω/R)
      (fun ω ↦ (selector (approxPath R s n ω):ℝ)) := by
    ext ω
    by_cases h : |X ω|≤R
    · rw [coord,dite_eq_left (show |(n:ℝ)*est.estimate n ω|≤R from h)]
      rw [Set.piecewise_eq_of_mem A _ _ (show ω∈A from h)]
    · rw [coord,dite_eq_right (show ¬|(n:ℝ)*est.estimate n ω|≤R from h)]
      rw [Set.piecewise_eq_of_notMem A _ _ (show ω∉A from h)]
  have h : AEMeasurable (fun ω ↦ (coord hR s est n ω:ℝ)) P := by
    rw [he]
    exact ((hm.div_const R).aestronglyMeasurable.restrict.piecewise hA
      (measurable_subtype_coe.comp_aemeasurable (selector_measurable.comp_aemeasurable
        (approxPath_measurable R s n))).aestronglyMeasurable.restrict).aemeasurable
  exact h.subtype_mk

theorem coord_exact {b R : ℝ} (hR : 0<R) (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω)
    (h : |(n:ℝ)*est.estimate n ω|≤R) :
    R*(coord hR s est n ω:ℝ)=(n:ℝ)*est.estimate n ω := by
  rw [coord,dite_eq_left h]
  change R*((n:ℝ)*est.estimate n ω/R)=(n:ℝ)*est.estimate n ω
  field_simp [hR.ne']

theorem approx_argmax {b R : ℝ} (hb : 0<b) (hR : 0<R) (s : IIDSample P (halfLaw 2 b))
    (est : EstimatorSequence Ω ℝ)
    (hfit : Tendsto (fun n ↦ P {ω | ¬modeFit s n ω (est.estimate n ω)}) atTop (𝓝 0))
    {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun n ↦ P {ω | ∃ t : K,approxPath R s n ω (coord hR s est n ω)+ε<approxPath R s n ω t})
      atTop (𝓝 0) := by
  have herror := sample_uniform_error hb R hR s (ε:=ε/2) (half_pos hε)
  have ht : Tendsto (fun n ↦ P {ω | ¬modeFit s n ω (est.estimate n ω)}+
      P {ω | ε/2<‖approxPath R s n ω-actualPath R (fun i : Fin n ↦ s.obs i ω)‖}) atTop (𝓝 0) := by
    simpa only [add_zero] using hfit.add herror
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply (measure_mono (t:={ω | ¬modeFit s n ω (est.estimate n ω)}∪
    {ω | ε/2<‖approxPath R s n ω-actualPath R (fun i : Fin n ↦ s.obs i ω)‖}) ?_).trans (measure_union_le _ _)
  rintro ω ⟨t,ht⟩
  by_contra hbad
  have hf : modeFit s n ω (est.estimate n ω) := not_not.mp (fun h ↦ hbad (Or.inl h))
  have hE : ‖approxPath R s n ω-actualPath R (fun i : Fin n ↦ s.obs i ω)‖≤ε/2 :=
    le_of_not_gt (fun h ↦ hbad (Or.inr h))
  by_cases h : |(n:ℝ)*est.estimate n ω|≤R
  · have hcoord := coord_exact hR s est n ω h
    have hcomp := local_order hn (fun i : Fin n ↦ s.obs i ω) hf (a:=R*(t:ℝ))
    have hA : actualPath R (fun i : Fin n ↦ s.obs i ω) t≤
        actualPath R (fun i : Fin n ↦ s.obs i ω) (coord hR s est n ω) := by
      change -localProfile _ (R*(t:ℝ))≤-localProfile _ (R*(coord hR s est n ω:ℝ))
      rw [hcoord]
      exact neg_le_neg hcomp
    have e (u : K) : |approxPath R s n ω u-actualPath R (fun i : Fin n ↦ s.obs i ω) u|≤ε/2 :=
      (ContinuousMap.norm_coe_le_norm (approxPath R s n ω-actualPath R (fun i : Fin n ↦ s.obs i ω)) u).trans hE
    have h1 := abs_le.mp (e t)
    have h2 := abs_le.mp (e (coord hR s est n ω))
    linarith
  · have he : coord hR s est n ω=selector (approxPath R s n ω) := by rw [coord,dite_eq_right h]
    rw [he] at ht
    have hh := selector_max (approxPath R s n ω) (mem_univ t)
    change approxPath R s n ω t≤approxPath R s n ω (selector (approxPath R s n ω)) at hh
    linarith

end Sample

#print axioms approx_argmax
#print axioms criterion_unique
#print axioms sample_uniform_error
#print axioms mark_joint_limit
end Asymptotics.HalfNormalProfileLimit
end
