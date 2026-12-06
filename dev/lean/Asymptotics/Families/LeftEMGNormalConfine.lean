module
public import Asymptotics.Families.LeftEMGNormalCubic
public import Asymptotics.Families.NIGContinuationNormalConfine
public import Asymptotics.Families.WeibullClanCompactKL
import all Asymptotics.Families.EMGRegular
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.LeftEMGNormalConfine
open EMGRegular UnivariateML.SkewLSGaussian

noncomputable def truthLog (x : ℝ) := -log (2*π)/2-x^2/2

theorem truth_eq (x : ℝ) : truthLog x=log (normalDensity 0 1 x) := by
  rw [normal_logDensity_formula 0 one_pos]
  unfold truthLog
  rw [phi_formula]
  norm_num
  rw [log_mul (by norm_num : (2:ℝ)≠0) Real.pi_ne_zero,log_mul (by positivity [Real.pi_pos]) (by positivity),log_inv,log_inv,log_sqrt Real.pi_pos.le,log_sqrt (by norm_num : 0≤(2:ℝ))]
  ring

theorem truth_density (x : ℝ) : exp (truthLog x)=gaussianPDFReal 0 1 x := by
  rw [truth_eq,exp_log (normalDensity_pos 0 one_pos x)]
  simp [normalDensity,φ]

theorem truth_law : gaussianReal 0 1=volume.withDensity (fun x ↦ ENNReal.ofReal (exp (truthLog x))) := by
  rw [gaussianReal_of_var_ne_zero _ (by norm_num)]
  simp_rw [truth_density]
  rfl

theorem truth_cont : Continuous truthLog := by unfold truthLog; fun_prop

theorem truth_integrable : Integrable truthLog (gaussianReal 0 1) :=
  (integrable_const _).sub ((Face.StudentT.gaussian_power_integrable 2).div_const 2)

local notation "lawN" => gaussianReal 0 1
local notation "Q" => Measure.pi (fun _ : Fin 2 ↦ lawN)

noncomputable def pairUpper (x : Fin 2→ℝ) := log (4*pairConst)+2*GenGamma.spike (x 1-x 0)

theorem pair_upper_integrable : Integrable pairUpper Q := by
  have hν : lawN=volume.withDensity (fun x ↦ ENNReal.ofReal (gaussianPDFReal 0 1 x)) := by rw [gaussianReal_of_var_ne_zero _ one_ne_zero]; rfl
  have h := NIGDistinctEscape.pair_spike_integrable (f:=gaussianPDFReal 0 1)
    (measurable_gaussianPDFReal _ _) (gaussianPDFReal_nonneg _ _)
    (K:=1/sqrt (2*π)) NIGContinuationNormalConfine.d_bound (ν:=lawN) hν
  have H := (integrable_const (log (4*pairConst))).add (h.const_mul 2)
  exact (measurePreserving_finTwoArrow lawN).integrable_comp_of_integrable H


theorem pair_upper : ∀ᵐ x ∂Q,∀ p∈domain,finLogLikelihood logDensity x p≤pairUpper x := by
  letI := nullSingletonClass_gaussianReal (μ:=0) (show (1:ℝ≥0)≠0 by norm_num)
  filter_upwards [WeibullClan.block_ae_injective (ν:=lawN) (n:=2) (fun x ↦ measure_singleton x)] with x hx p hp
  have hne : x 0≠x 1 := fun h ↦ (by decide : (0:Fin 2)≠1) (hx h)
  have h := pair_bound hp x hne
  have hlog := log_le_log (mul_pos (density_pos hp _) (density_pos hp _)) h
  rw [log_mul (density_pos hp _).ne' (density_pos hp _).ne',log_div (by positivity [pairConst_pos])
      (pow_ne_zero _ (abs_pos.mpr (sub_ne_zero.mpr hne.symm)).ne'),log_pow,log_abs] at hlog
  unfold pairUpper GenGamma.spike finLogLikelihood logDensity
  simp only [Fin.sum_univ_two]
  norm_num at hlog
  linarith [le_max_right (0:ℝ) (-log (x 1-x 0))]

noncomputable def target : ℝ := ∫ x : Fin 2→ℝ,truthLog (x 0)+truthLog (x 1) ∂Q

theorem pair_integral {f : ℝ→ℝ} (hf : Measurable f) (hi : Integrable f lawN) :
    (∫ x : Fin 2→ℝ,f (x 0)+f (x 1) ∂Q)=2*(∫ x,f x ∂lawN) := by
  have hI (i : Fin 2) : Integrable (fun x : Fin 2→ℝ ↦ f (x i)) Q :=
    (measurePreserving_eval (fun _ : Fin 2 ↦ lawN) i).integrable_comp_of_integrable hi
  have he (i : Fin 2) : (∫ x : Fin 2→ℝ,f (x i) ∂Q)=∫ x,f x ∂lawN := by
    have h := measurePreserving_eval (fun _ : Fin 2 ↦ lawN) i
    have H := integral_map (μ:=Q) (φ:=Function.eval i) (f:=f) h.measurable.aemeasurable hf.aestronglyMeasurable
    rw [h.map_eq] at H
    exact H.symm
  rw [integral_add (hI 0) (hI 1),he 0,he 1]
  ring

def envelope (z : Fin 3→EReal) : Prop :=
    ∃ (U : Set (Fin 3→EReal)) (g : (Fin 2→ℝ)→ℝ),IsOpen U ∧ z∈U ∧ Measurable g ∧
      Integrable g Q ∧ (∀ᵐ x ∂Q,∀ p∈domain∩compactify ⁻¹' U,finLogLikelihood logDensity x p≤g x) ∧
      (∫ x,g x ∂Q)<target

theorem envelope_of_zero {z : Fin 3→EReal}
    (h : ∀ᵐ x ∂Q,∀ C : ℝ,∃ W∈𝓝 z,∀ p∈domain∩compactify ⁻¹' W,finLogLikelihood logDensity x p≤C) :
    envelope z := by
  let C := target-1
  apply exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
    pair_continuousOn (measurable_const (a:=C)) (integrable_const C) pair_upper_integrable pair_upper _ (by simp [C])
  filter_upwards [h] with x hx ε hε
  obtain ⟨W,hW,hb⟩ := hx C
  exact ⟨W,hW,fun p hp ↦ (hb p hp).trans (le_add_of_nonneg_right hε.le)⟩

theorem envelope_of_log_limit {z : Fin 3→EReal} {G : ℝ→ℝ}
    (hG : Continuous G) (hGi : Integrable (fun x ↦ exp (G x))) (hGn : (∫ x,exp (G x))=1)
    (hne : ∃ x,truthLog x≠G x)
    (hlim : ∀ x : ℝ,Tendsto (fun p ↦ logDensity x p) (boundaryFilter z) (𝓝 (G x))) :
    envelope z := by
  have hLi : Integrable (fun x ↦ exp (truthLog x)) := by simp_rw [truth_density]; exact integrable_gaussianPDFReal _ _
  have hLn : (∫ x,exp (truthLog x))=1 := by simp_rw [truth_density]; exact integral_gaussianPDFReal_eq_one _ one_ne_zero
  obtain ⟨floor,hfm,hfi,hfb,hfg⟩ := WeibullClan.strict_kl_floor truth_cont hG hne hLi hLn hGi hGn (truth_law ▸ truth_integrable)
  rw [← truth_law] at hfi hfg
  let g (x : Fin 2→ℝ) := floor (x 0)+floor (x 1)
  have hm : Measurable g := (hfm.comp (measurable_pi_apply _)).add (hfm.comp (measurable_pi_apply _))
  have hi (i : Fin 2) : Integrable (fun x : Fin 2→ℝ ↦ floor (x i)) Q :=
    (measurePreserving_eval (fun _ : Fin 2 ↦ lawN) i).integrable_comp_of_integrable hfi
  have hgap : (∫ x,g x ∂Q)<target := by
    unfold g target
    rw [pair_integral hfm hfi,pair_integral truth_cont.measurable truth_integrable]
    linarith
  apply exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
    pair_continuousOn hm ((hi 0).add (hi 1)) pair_upper_integrable pair_upper _ hgap
  refine ae_of_all _ fun x ε hε ↦ ?_
  have H := (hlim (x 0)).add (hlim (x 1))
  apply boundary_nhds
  filter_upwards [H.eventually_lt_const (show G (x 0)+G (x 1)<g x+ε by unfold g; linarith [hfb (x 0),hfb (x 1)])] with p hp
  simpa [finLogLikelihood,Fin.sum_univ_two] using hp.le

theorem normal_distinct {m s : ℝ} (hs : 0<s) (hne : m≠0∨s≠1) :
    ∃ x,truthLog x≠log (normalDensity m s x) := by
  by_contra! h
  have h0 := h 0
  have h1 := h 1
  have h2 := h (-1)
  simp only [truth_eq,normal_logDensity_formula 0 one_pos,normal_logDensity_formula m hs] at h0 h1 h2
  norm_num at h0 h1 h2
  have hm : m=0 := by
    have H := congrArg (fun v : ℝ ↦ v*(2*s^2)) (h1.symm.trans h2)
    field_simp [hs.ne'] at H
    nlinarith
  rw [hm] at h0 h1 h2
  norm_num at h0 h1 h2
  have H0 : (1:ℝ)/2=(s^2)⁻¹*(1/2) := by linarith
  have H := congrArg (fun v : ℝ ↦ v*(2*s^2)) H0
  field_simp [hs.ne'] at H
  have hS : s=1 := by nlinarith [sq_nonneg s]
  exact hne.elim (fun h ↦ h hm) (fun h ↦ h hS)

theorem envelope_normal {z : Fin 3→EReal} {m s : ℝ}
    (hm : z 0=(m:EReal)) (hs : z 1=(s:EReal)) (hs0 : 0<s) (hr : z 2=⊤)
    (hne : m≠0∨s≠1) : envelope z := by
  let G (x : ℝ) := log (normalDensity m s x)
  have he (x : ℝ) : exp (G x)=normalDensity m s x := exp_log (normalDensity_pos m hs0 x)
  apply envelope_of_log_limit (G:=G) ((normalDensity_continuous m s).log (fun x ↦ (normalDensity_pos m hs0 x).ne'))
    (by simp_rw [he]; exact normalDensity_integrable m hs0)
    (by simp_rw [he]; exact normalDensity_normalized m hs0) (normal_distinct hs0 hne)
  intro x
  exact (continuousAt_log (normalDensity_pos m hs0 x).ne').tendsto.comp
    (normal_joint_limit (eventually_domain z) (coordinate_finite z 0 m hm)
      (coordinate_finite z 1 s hs) hs0 (coordinate_top z 2 hr) x)

theorem envelope_finite {z : Fin 3→EReal} {m s r : ℝ}
    (hm : z 0=(m:EReal)) (hs : z 1=(s:EReal)) (hr : z 2=(r:EReal))
    (hs0 : 0<s) (hr0 : 0<r) : envelope z := by
  let p := LeftEMGNormalMgf.par m s r
  have hp : p∈domain := LeftEMGNormalMgf.par_mem hs0 hr0
  let G (x : ℝ) := logDensity x p
  have hG (x : ℝ) : exp (G x)=density p x := exp_log (density_pos hp x)
  have hne : ∃ x,truthLog x≠G x := by
    obtain ⟨x,hx⟩ := not_normal hp 0 one_pos
    refine ⟨x,?_⟩
    intro h
    apply hx
    rw [← hG,← h,truth_eq,exp_log (normalDensity_pos 0 one_pos x)]
  apply envelope_of_log_limit (G:=G) ((density_continuous p).log (fun x ↦ (density_pos hp x).ne'))
    (by simp_rw [hG]; exact density_integrable hp) (by simp_rw [hG]; exact density_normalized hp) hne
  intro x
  have hmu := coordinate_finite z 0 m hm
  have hsig := coordinate_finite z 1 s hs
  have hrate := coordinate_finite z 2 r hr
  have hz := ((hmu.const_sub x).div hsig hs0.ne').sub (hrate.mul hsig)
  have H := (((hrate.log hr0.ne').add (((hrate.mul hsig).pow 2).div_const 2)).sub (hrate.mul (hmu.const_sub x))).add
    ((cdf_continuous.continuousAt.tendsto.comp hz).log (cdf_pos _).ne')
  have he : log r+(r*s)^2/2-r*(x-m)+log (Φ ((x-m)/s-r*s))=G x := (logDensity_formula hp x).symm
  rw [he] at H
  apply H.congr'
  filter_upwards [eventually_domain z] with w hw
  exact (logDensity_formula hw x).symm

theorem envelope_exponential {z : Fin 3→EReal} {m r : ℝ}
    (hm : z 0=(m:EReal)) (hs : z 1=0) (hr : z 2=(r:EReal)) (hr0 : 0<r) :
    envelope z := by
  let A : Set (Fin 2→ℝ) := {x | x 0<m}
  have hA : MeasurableSet A := measurableSet_lt (measurable_pi_apply 0) measurable_const
  have hprob : 0<(Q).real A := by
    have h := (measurePreserving_eval (fun _ : Fin 2 ↦ lawN) 0).measure_preimage
      (measurableSet_Iio : MeasurableSet (Iio m)).nullMeasurableSet
    change Q A=lawN (Iio m) at h
    rw [measureReal_def,h]
    have hpos : 0<lawN (Iic (m-1)) := by
      have H := cdf_pos (m-1)
      unfold Φ at H
      rw [cdf_eq_real,measureReal_def] at H
      exact pos_iff_ne_zero.mpr (fun h ↦ by rw [h,ENNReal.toReal_zero] at H; exact (lt_irrefl _ H))
    have hne : lawN (Iio m)≠0 := (hpos.trans_le (measure_mono (show Iic (m-1)⊆Iio m from fun x hx ↦ lt_of_le_of_lt hx (by linarith)))).ne'
    exact ENNReal.toReal_pos hne (measure_ne_top _ _)
  let C := 2*log (r+1)
  let D := (|C|+|target|+1)/((Q).real A)
  have hD : 0<D := by unfold D; positivity
  let floor (x : Fin 2→ℝ) := C-D*A.indicator (fun _ ↦ (1:ℝ)) x
  have hf : Measurable floor := measurable_const.sub (measurable_const.mul (measurable_const.indicator hA))
  have hi := (integrable_const (1:ℝ) (μ:=Q)).indicator hA
  have hfi : Integrable floor Q := (integrable_const C).sub (hi.const_mul D)
  have hfint : (∫ x,floor x ∂Q)=C-D*(Q).real A := by
    unfold floor
    rw [integral_sub (integrable_const C) (hi.const_mul D),integral_const,probReal_univ,one_smul,
      integral_const_mul,integral_indicator hA,integral_const,smul_eq_mul,measureReal_def,Measure.restrict_apply_univ,
      mul_one,← measureReal_def]
  have hgap : (∫ x,floor x ∂Q)<target := by
    rw [hfint]
    have H : D*(Q).real A=|C|+|target|+1 := by unfold D; field_simp [hprob.ne']
    rw [H]
    linarith [le_abs_self C,neg_abs_le target]
  apply exists_integrable_neighborhood_envelope (fun w _ ↦ pair_measurable w)
    pair_continuousOn hf hfi pair_upper_integrable pair_upper _ hgap
  refine ae_of_all _ fun x ε hε ↦ ?_
  by_cases hx : x∈A
  · obtain ⟨W,hW,hb⟩ := pair_zero_to_floor x (exponential_left_zero hm hs hr x hx) (floor x)
    exact ⟨W,hW,fun w hw ↦ (hb w hw).trans (le_add_of_nonneg_right hε.le)⟩
  · have hh : floor x=C := by simp [floor,indicator_of_notMem hx]
    apply boundary_nhds
    filter_upwards [eventually_domain z,(coordinate_finite z 2 r hr).eventually_lt_const (lt_add_of_pos_right r zero_lt_one)] with w hw hwr
    have H := mul_le_mul (density_peak_rate hw (x 0)) (density_peak_rate hw (x 1)) (density_pos hw _).le hw.2.le
    have H' := pow_le_pow_left₀ hw.2.le hwr.le 2
    have hprod : density w (x 0)*density w (x 1)≤exp C := by
      unfold C
      rw [show (2:ℝ)*log (r+1)=((2:ℕ):ℝ)*log (r+1) by norm_num,exp_nat_mul,exp_log (by positivity)]
      exact H.trans (by simpa [pow_two] using H')
    rw [hh]
    exact (pairLog_le_of_product hw x hprod).trans (le_add_of_nonneg_right hε.le)

noncomputable def normalPoint : Fin 3→EReal := ![0,1,⊤]

theorem boundary_envelope (z : Fin 3→EReal) (hz : z≠normalPoint) : envelope z := by
  by_cases hm : z 0=⊤∨z 0=⊥
  · exact envelope_of_zero (ae_of_all _ fun x C ↦ pair_zero_to_floor x (pair_zero_location hm x) C)
  by_cases hs : z 1=⊤
  · exact envelope_of_zero (ae_of_all _ fun x C ↦ pair_zero_to_floor x (pair_zero_scale hs x) C)
  by_cases hr : z 2=0
  · exact envelope_of_zero (ae_of_all _ fun x C ↦ pair_zero_to_floor x (pair_zero_rate hr x) C)
  by_cases hneg : z 1<0∨z 2<0
  · apply envelope_of_zero
    exact ae_of_all _ fun x C ↦ by
      apply boundary_nhds
      rcases hneg with hneg|hneg
      · filter_upwards [eventually_domain z,(coordinate_tendsto z 1).eventually_lt_const hneg] with w hw hn
        exact False.elim (not_lt_of_ge (EReal.coe_nonneg.mpr hw.1.le) hn)
      · filter_upwards [eventually_domain z,(coordinate_tendsto z 2).eventually_lt_const hneg] with w hw hn
        exact False.elim (not_lt_of_ge (EReal.coe_nonneg.mpr hw.2.le) hn)
  have hm0 : z 0=((z 0).toReal:EReal) := (EReal.coe_toReal (not_or.mp hm).1 (not_or.mp hm).2).symm
  have hsnon : 0≤z 1 := le_of_not_gt (not_or.mp hneg).1
  have hrpos : 0<z 2 := lt_of_le_of_ne (le_of_not_gt (not_or.mp hneg).2) (Ne.symm hr)
  have hs0 : z 1=((z 1).toReal:EReal) := (EReal.coe_toReal hs (ne_bot_of_gt ((EReal.bot_lt_coe (0:ℝ)).trans_le hsnon))).symm
  have hsn : 0≤(z 1).toReal := EReal.coe_nonneg.mp (hs0 ▸ hsnon)
  by_cases hrTop : z 2=⊤
  · by_cases hsZero : z 1=0
    · apply envelope_of_zero
      letI := nullSingletonClass_gaussianReal (μ:=0) (show (1:ℝ≥0)≠0 by norm_num)
      have H : ∀ᵐ x ∂Q,x 0≠(z 0).toReal := by
        have h := measurePreserving_eval (fun _ : Fin 2 ↦ lawN) 0
        exact ae_of_ae_map (p:=fun x ↦ x≠(z 0).toReal) h.measurable.aemeasurable
          (h.map_eq.symm ▸ (lawN).ae_ne (z 0).toReal)
      filter_upwards [H] with x hx C
      exact pair_zero_to_floor x (pair_zero_collapse hm0 hsZero hrTop x hx) C
    · have hspos : 0<(z 1).toReal := lt_of_le_of_ne hsn (by intro h; apply hsZero; rw [hs0,← h]; rfl)
      have hne : (z 0).toReal≠0∨(z 1).toReal≠1 := by
        by_contra! h
        apply hz
        funext i
        fin_cases i
        · change z 0=normalPoint 0
          rw [hm0,h.1]; rfl
        · change z 1=normalPoint 1
          rw [hs0,h.2]; rfl
        · exact hrTop
      exact envelope_normal hm0 hs0 hspos hrTop hne
  · have hr0 : z 2=((z 2).toReal:EReal) := (EReal.coe_toReal hrTop (ne_bot_of_gt hrpos)).symm
    have hrp : 0<(z 2).toReal := EReal.coe_pos.mp (hr0 ▸ hrpos)
    by_cases hsZero : z 1=0
    · exact envelope_exponential hm0 hsZero hr0 hrp
    · have hspos : 0<(z 1).toReal := lt_of_le_of_ne hsn (by intro h; apply hsZero; rw [hs0,← h]; rfl)
      exact envelope_finite hm0 hs0 hr0 hspos hrp

noncomputable def compare (x : ℝ) : Option Parameter→ℝ
  | none => truthLog x
  | some p => logDensity x p

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- All compactified EMG escape paths other than the standardized
normal face are uniformly excluded under the actual normal truth. -/
theorem excludes_outside (sample : IIDSample P lawN) {U : Set (Fin 3→EReal)}
    (hU : IsOpen U) (h0 : normalPoint∈U) :
    ∃ δ>0,Excludes P (meanGap sample compare none)
      {q | ∃ p∈domain, q=some p ∧ compactify p∉U} δ := by
  let A := Uᶜ
  have hA : IsCompact A := hU.isClosed_compl.isCompact
  have h (z : A) : envelope z := boundary_envelope z (fun he ↦ z.2 (he ▸ h0))
  choose V g ho hz hm hi hb hg using h
  obtain ⟨F,hF⟩ := hA.elim_finite_subcover V ho (fun z hz' ↦ mem_iUnion.mpr ⟨⟨z,hz'⟩,hz _⟩)
  let S (i : A) : Set (Option Parameter) := {q | ∃ p∈domain∩compactify ⁻¹' (V i),q=some p}
  obtain ⟨δ,hδ,hE⟩ := excludes_finite (P:=P) F S (fun i _ ↦ by
    apply excludes_of_block_envelope (sample:=sample) (k:=2) (L:=compare) (truth:=none)
      (by decide : 0<2) truth_cont.measurable truth_integrable (hm i) (hi i)
    · filter_upwards [hb i] with x hx q hq
      obtain ⟨p,hp,rfl⟩ := hq
      exact hx p hp
    · have H := hg i
      unfold target at H
      rw [pair_integral truth_cont.measurable truth_integrable] at H
      simpa [compare] using H)
  refine ⟨δ,hδ,hE.mono ?_ le_rfl⟩
  intro q hq
  obtain ⟨p,hp,rfl,hpU⟩ := hq
  have hmem := hF (show compactify p∈A from hpU)
  simp only [mem_iUnion] at hmem
  obtain ⟨i,hiF,hiV⟩ := hmem
  exact mem_iUnion.mpr ⟨i,mem_iUnion.mpr ⟨hiF,p,⟨hp,hiV⟩,rfl⟩⟩

/-- Every sequence of interior likelihood fits that beats the
normal truth with probability tending to one enters the normal
collar. No condition on its rate or eventual smoothness is assumed. -/
theorem collar_entry (sample : IIDSample P lawN) (m : EstimatorSequence Ω Parameter)
    (hfit : Tendsto (fun n ↦ P {w | ¬(m.estimate n w∈domain ∧
      (∑ i∈Finset.range n,truthLog (sample.obs i w))≤
        ∑ i∈Finset.range n,logDensity (sample.obs i w) (m.estimate n w))}) atTop (𝓝 0))
    {U : Set (Fin 3→EReal)} (hU : IsOpen U) (h0 : normalPoint∈U) :
    Tendsto (fun n ↦ P {w | compactify (m.estimate n w)∉U}) atTop (𝓝 0) := by
  obtain ⟨δ,hδ,G,hG,hB⟩ := excludes_outside sample hU h0
  have H := hG.add hfit
  rw [add_zero] at H
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
  · exact Eventually.of_forall fun _ ↦ bot_le
  · apply Eventually.of_forall
    intro n
    let B := {w | ¬(m.estimate n w∈domain ∧
      (∑ i∈Finset.range n,truthLog (sample.obs i w))≤
        ∑ i∈Finset.range n,logDensity (sample.obs i w) (m.estimate n w))}
    calc
      _ ≤ P ((G n)ᶜ∪B) := measure_mono (by
        intro w hw
        by_contra h
        have hwG : w∈G n := by
          by_contra hh
          exact h (Or.inl hh)
        have hwF : m.estimate n w∈domain ∧
          (∑ i∈Finset.range n,truthLog (sample.obs i w))≤
            ∑ i∈Finset.range n,logDensity (sample.obs i w) (m.estimate n w) := by
            by_contra hh
            exact h (Or.inr hh)
        have he := hB n w hwG (some (m.estimate n w)) ⟨m.estimate n w,hwF.1,rfl,hw⟩
        unfold meanGap empiricalMean at he
        simp only [compare,smul_eq_mul] at he
        have H := mul_le_mul_of_nonneg_left hwF.2 (inv_nonneg.mpr (Nat.cast_nonneg n))
        linarith)
      _ ≤ _ := measure_union_le _ _

#print axioms collar_entry
#print axioms excludes_outside
#print axioms envelope_exponential
#print axioms envelope_finite
#print axioms envelope_of_log_limit
end Asymptotics.LeftEMGNormalConfine
