module
public import Asymptotics.Families.Twopiece4GedHeldArgmax
import all UnivariateML.Family.TwoPieceGED
import all UnivariateML.Family.TwoPiece2GED
import all Asymptotics.Families.SgedReportedChart
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog

set_option linter.style.header false
set_option linter.unusedSectionVars false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece4GedHeldMLE
open Twopiece4GedHeldArgmax Twopiece4GedProfilePath Twopiece4GedPathLaw Twopiece4GedGlobalPoisson
open Twopiece4GedMarkProfile Threshold UnivariateML.TwoPieceGED

/-- Feasible closed-model log likelihood. The hard branch is used only
when the sample is contained in the candidate uniform support. -/
noncomputable def value {n : ℕ} (x : Fin n→ℝ) (μ b t : ℝ) :=
  if t=0 then -(n:ℝ)*log (2*b) else kernelLogLik t⁻¹ x μ b

/-- Actual comparison against all feasible finite shapes and all hard
uniform widths. This permits the uniform escape as a returned closure
fit; it does not require a finite MLE to exist. -/
def closedFit {n : ℕ} (x : Fin n→ℝ) (μ b t : ℝ) : Prop :=
  0<b ∧ t∈Icc (0:ℝ) 1 ∧
  (t=0 → ∀ i,|x i-μ|≤b) ∧
  (∀ a>0,∀ v≥1,kernelLogLik v x μ a≤value x μ b t) ∧
  (∀ a>0,(∀ i,|x i-μ|≤a)→ -(n:ℝ)*log (2*a)≤value x μ b t)

theorem hard_profile {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {μ ρ : ℝ}
    (hρ : 0<ρ) (hx : ∀ i,x i≠μ) {j : Fin n} (hj : ∀ i,|x i-μ|≤|x j-μ|) :
    criterion hn (mark x μ ρ) 0= -(n:ℝ)*log (2*|x j-μ|)+(n:ℝ)*log (2*ρ) := by
  obtain ⟨he,hm⟩ := hard_value hn x hρ hx j hj
  rw [criterion_zero,first_eq hn _ hm,← he]

theorem finite_profile_max {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {μ ρ b t : ℝ}
    (hρ : 0<ρ) (hx : ∀ i,x i≠μ) (hf : closedFit x μ b t) (ht : 0<t) :
    criterion hn (mark x μ ρ) ((n:ℝ)*t)=value x μ b t+(n:ℝ)*log (2*ρ) := by
  have hn' : (0:ℝ)<n := Nat.cast_pos.mpr hn
  have hτ : 0<(n:ℝ)*t := mul_pos hn' ht
  rw [actual_profile hn x hρ hτ hx,show (n:ℝ)/((n:ℝ)*t)=t⁻¹ by field_simp [hn'.ne',ht.ne']]
  have hv : 1≤t⁻¹ := by
    rw [← one_div]
    exact (le_div_iff₀ ht).2 (by simpa using hf.2.1.2)
  obtain ⟨ha,he,hm⟩ := freeSdProfile_scales hn (zero_lt_one.trans_le hv) (x:=x) (μ:=μ) ⟨⟨0,hn⟩,hx ⟨0,hn⟩⟩
  have hl := hf.2.2.2.1 _ ha _ hv
  rw [← he] at hl
  have hval : value x μ b t=kernelLogLik t⁻¹ x μ b := by simp [value,ht.ne']
  rw [hval] at hl ⊢
  exact congrArg (fun r : ℝ ↦ r+(n:ℝ)*log (2*ρ)) (le_antisymm hl (hm b hf.1))

/-- Exact actual closed-fit transfer to the compact sample profile,
and the identity for its natural log-width coordinate. -/
theorem closedFit_profile {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {μ ρ b t : ℝ}
    (hρ : 0<ρ) (hx : ∀ i,x i≠μ) (hf : closedFit x μ b t) :
    let τ := (n:ℝ)*t
    τ∈Icc (0:ℝ) n ∧ IsMaxOn (criterion hn (mark x μ ρ)) (Icc (0:ℝ) n) τ ∧
      (n:ℝ)*log (b/ρ)=gammaTerm n τ-τ-criterion hn (mark x μ ρ) τ := by
  let τ := (n:ℝ)*t
  have hn' : (0:ℝ)<n := Nat.cast_pos.mpr hn
  have hτ : τ∈Icc (0:ℝ) n := ⟨mul_nonneg hn'.le hf.2.1.1,
    by simpa [τ] using mul_le_mul_of_nonneg_left hf.2.1.2 hn'.le⟩
  obtain ⟨j,_,hj⟩ := Finset.exists_max_image (Finset.univ:Finset (Fin n))
    (fun i ↦ |x i-μ|) (by exact ⟨⟨0,hn⟩,Finset.mem_univ _⟩)
  let a := |x j-μ|
  have ha : 0<a := abs_pos.mpr (sub_ne_zero.mpr (hx j))
  have hhard := hard_profile hn x hρ hx (fun i ↦ hj i (Finset.mem_univ i))
  have hval := hf.2.2.2.2 a ha (fun i ↦ hj i (Finset.mem_univ i))
  have he : criterion hn (mark x μ ρ) τ=value x μ b t+(n:ℝ)*log (2*ρ) := by
    rcases hf.2.1.1.eq_or_lt with hz|ht
    · have ht0 : t=0 := hz.symm
      have hb : a≤b := hf.2.2.1 ht0 j
      have hbb : b≤a := by
        by_contra! hlt
        have hh := log_lt_log (mul_pos (by norm_num) ha) (show 2*a<2*b by linarith)
        rw [value,ite_eq_left ht0] at hval
        nlinarith [mul_pos hn' (sub_pos.mpr hh)]
      have hab : a=b := le_antisymm hb hbb
      rw [show τ=0 by simp [τ,ht0],hhard,value,ite_eq_left ht0]
      change -(n:ℝ)*log (2*a)+(n:ℝ)*log (2*ρ)=_
      rw [hab]
    · exact finite_profile_max hn x hρ hx hf ht
  refine ⟨hτ,?_,?_⟩
  · intro q hq
    change criterion hn (mark x μ ρ) q≤criterion hn (mark x μ ρ) τ
    rcases hq.1.eq_or_lt with hq0|hqp
    · rw [← hq0,hhard,he]
      exact add_le_add_left hval _
    · have hv : 1≤(n:ℝ)/q := (le_div_iff₀ hqp).2 (by simpa using hq.2)
      obtain ⟨hb',he',hm⟩ := freeSdProfile_scales hn (zero_lt_one.trans_le hv) (x:=x) (μ:=μ) ⟨⟨0,hn⟩,hx ⟨0,hn⟩⟩
      rw [actual_profile hn x hρ hqp hx,he',he]
      exact add_le_add_left (hf.2.2.2.1 _ hb' _ hv) _
  · change (n:ℝ)*log (b/ρ)=gammaTerm n τ-τ-criterion hn (mark x μ ρ) τ
    rw [he]
    rcases hf.2.1.1.eq_or_lt with hz|ht
    · rw [show τ=0 by simp [τ,← hz],gammaTerm,value,ite_eq_left hz.symm]
      simp only [zero_div,add_zero,Gamma_one,log_one,mul_zero,sub_zero]
      rw [log_div hf.1.ne' hρ.ne',log_mul (by norm_num : (2:ℝ)≠0) hf.1.ne',
        log_mul (by norm_num : (2:ℝ)≠0) hρ.ne']
      ring
    · have hv : 1≤t⁻¹ := by rw [← one_div]; exact (le_div_iff₀ ht).2 (by simpa using hf.2.1.2)
      have hp : 0<t⁻¹ := inv_pos.mpr ht
      have hmax : ∀ c>0,kernelLogLik t⁻¹ x μ c≤kernelLogLik t⁻¹ x μ b := by
        intro c hc
        simpa [value,ht.ne'] using hf.2.2.2.1 c hc _ hv
      have hpen := Twopiece3FreeUniformCoordinates.penalty_at_width_max hn x hp hf.1 hmax
      rw [div_inv_eq_mul] at hpen
      rw [value,ite_eq_right ht.ne',kernelLogLik,hpen,gammaTerm,
        show τ/n=t by dsimp [τ]; field_simp [hn'.ne'],div_inv_eq_mul,one_mul,
        log_mul (mul_pos (by norm_num) hf.1).ne' (Gamma_pos_of_pos (by positivity)).ne',
        log_mul (by norm_num : (2:ℝ)≠0) hf.1.ne',log_mul (by norm_num : (2:ℝ)≠0) hρ.ne',
        log_div hf.1.ne' hρ.ne']
      dsimp [τ]
      ring


section Estimation
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ ρ : ℝ}

def closedEvent (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) (w : Ω) : Prop :=
  closedFit (fun i : Fin n ↦ s.obs i w) μ (m.estimate n w).1 (m.estimate n w).2

noncomputable def shapeEstimator (m : EstimatorSequence Ω (ℝ×ℝ)) : EstimatorSequence Ω ℝ :=
  ⟨fun n w ↦ (n:ℝ)*(m.estimate n w).2,fun n ↦ measurable_const.mul (m.measurable_estimate n).snd⟩

noncomputable def naturalTuple (ρ : ℝ) (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) (w : Ω) :=
  ((n:ℝ)*(m.estimate n w).2,(n:ℝ)*log ((m.estimate n w).1/ρ))

theorem naturalTuple_measurable (ρ : ℝ) (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) :
    Measurable (naturalTuple ρ m n) :=
  (measurable_const.mul (m.measurable_estimate n).snd).prodMk
    (measurable_const.mul (((m.measurable_estimate n).fst.div_const ρ).log))

theorem sample_closed_profile (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ)) {n : ℕ} (hn : 0<n) :
    ∀ᵐ w ∂P,closedEvent s m n w →
      fitEvent s (shapeEstimator m) n w ∧
      (naturalTuple ρ m n w).2=gammaTerm n (shapeEstimator m |>.estimate n w)-
        (shapeEstimator m |>.estimate n w)-criterion hn (sampleMarks s n w) (shapeEstimator m |>.estimate n w) := by
  filter_upwards [Twopiece2HeldUniformDepth.observations_ae hρ s] with w hw hf
  let x : Fin n→ℝ := fun i ↦ s.obs i w
  have hx : ∀ i,x i≠μ := by
    intro i hi
    have hh := (hw i.val).1
    change 0 < |x i-μ|/ρ at hh
    rw [hi,sub_self,abs_zero,zero_div] at hh
    exact hh.false
  have h := closedFit_profile hn x hρ hx hf
  exact ⟨fun _ ↦ ⟨h.1,h.2.1⟩,h.2.2⟩

theorem shape_fit_probability (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hf : Tendsto (fun n ↦ P {w | ¬closedEvent s m n w}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | ¬fitEvent s (shapeEstimator m) n w}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono_ae
  filter_upwards [sample_closed_profile hρ s m hn] with w hw
  exact fun hbad h ↦ hbad (hw h).1

theorem natural_error (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hf : Tendsto (fun n ↦ P {w | ¬closedEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ naturalTuple ρ m n w-fittedTuple s (shapeEstimator m) n w)
      atTop (fun _ ↦ 0) := by
  let M := shapeEstimator m
  have hfit := shape_fit_probability hρ s m hf
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B,hB,hprob⟩ := fit_tight hρ s M hfit e he
  let R := B+1
  have hR : 0<R := by dsimp [R]; linarith
  have hG := (Metric.tendstoUniformlyOn_iff.mp (gammaTerm_uniform hR)) δ hδ
  filter_upwards [eventually_gt_atTop (0:ℕ),hprob,hG,hf.eventually (Iio_mem_nhds he)] with n hn htail hgamma hF
  let A := {w | B<‖M.estimate n w‖}
  let F := {w | ¬closedEvent s m n w}
  have hsub : ∀ᵐ w ∂P,w∈{w | δ≤‖naturalTuple ρ m n w-fittedTuple s M n w-0‖}→w∈A∪F := by
    filter_upwards [sample_closed_profile hρ s m hn] with w hw hbad
    by_contra! hnot
    have hfitw : closedEvent s m n w := not_not.mp (fun h ↦ hnot (Or.inr h))
    obtain ⟨hM,hwidth⟩ := hw hfitw
    have ht := (hM hn).1
    have hB' : ‖M.estimate n w‖≤B := le_of_not_gt fun h ↦ hnot (Or.inl h)
    rw [Real.norm_eq_abs,abs_of_nonneg ht.1] at hB'
    have htR : M.estimate n w∈Icc (0:ℝ) R := ⟨ht.1,hB'.trans (by dsimp [R]; linarith)⟩
    have hgam := hgamma (M.estimate n w) htR
    have heq : naturalTuple ρ m n w-fittedTuple s M n w=
        (0,gammaTerm n (M.estimate n w)-eulerMascheroniConstant*(M.estimate n w)) := by
      rw [fittedTuple,dite_eq_left hn,windowFitTuple,windowShape,dite_eq_left ht,
        samplePath,path_eval hn]
      apply Prod.ext
      · simp [naturalTuple,M,shapeEstimator]
      · simp only [Prod.snd_sub]
        rw [hwidth]
        ring
    change δ≤‖naturalTuple ρ m n w-fittedTuple s M n w-0‖ at hbad
    rw [sub_zero,heq,Prod.norm_def,norm_zero,Real.norm_eq_abs,max_eq_right (abs_nonneg _)] at hbad
    rw [Real.dist_eq,abs_sub_comm] at hgam
    exact (not_lt_of_ge hbad) hgam
  have hsum : P (A∪F)<e+e := (measure_union_le _ _).trans_lt (ENNReal.add_lt_add htail hF)
  have heq : e+e=min η 1 := by rw [← two_mul,ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
  exact (measure_mono_ae hsub).trans_lt (hsum.trans_le (heq ▸ min_le_left _ _))

/-- GED at the uniform face with held mean and free SD and shape,
including the hard uniform escape. Both coefficients have joint
n-rate, with the actual globally unique Poisson profile optimizer. -/
theorem mle_natural_limit (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hf : Tendsto (fun n ↦ P {w | ¬closedEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (naturalTuple ρ m) atTop globalTuple (fun _ ↦ P) law := by
  have h := fittedTuple_limit hρ s (shapeEstimator m) (shape_fit_probability hρ s m hf)
  exact tendstoInDistribution_of_tendstoInMeasure_sub _ _ h (natural_error hρ s m hf)
    (fun n ↦ (naturalTuple_measurable ρ m n).aemeasurable)


/-- Reported SD, extending the ordinary GED coefficient continuously
to inverse shape zero. -/
noncomputable def reportedSD (b t : ℝ) :=
  b/sqrt 3*exp (-GedUniformHeldMoments.widthLog t)

theorem reportedSD_zero (b : ℝ) : reportedSD b 0=b/sqrt 3 := by
  simp [reportedSD,GedUniformHeldMoments.widthLog,Gamma_one]

theorem reportedSD_finite {b t : ℝ} (hb : 0<b) (ht : 0<t) :
    reportedSD b t=b*UnivariateML.Ged.sdFactor t⁻¹ := by
  have hσ : 0<reportedSD b t := by unfold reportedSD; positivity
  have h := UnivariateML.TwoPiece2GED.held_kernel_width (p:=t⁻¹) (σ:=reportedSD b t) (inv_pos.mpr ht) hσ
  rw [inv_inv] at h
  have he : sqrt 3*reportedSD b t*exp (UnivariateML.TwoPiece2GED.logGammaWidth t)=b := by
    change sqrt 3*(b/sqrt 3*exp (-GedUniformHeldMoments.widthLog t))*
      exp (GedUniformHeldMoments.widthLog t)=b
    rw [exp_neg]
    field_simp [(exp_pos _).ne',show sqrt 3≠0 by positivity]
  rw [he] at h
  exact h.symm

theorem reported_log_eq {b ρ t : ℝ} (hb : 0<b) (hρ : 0<ρ) :
    log (reportedSD b t/(ρ/sqrt 3))=log (b/ρ)-GedUniformHeldMoments.widthLog t := by
  have h3 : 0<sqrt (3:ℝ) := by positivity
  have he : reportedSD b t/(ρ/sqrt 3)=(b/ρ)*exp (-GedUniformHeldMoments.widthLog t) := by
    unfold reportedSD
    field_simp [h3.ne',hρ.ne']
  rw [he,log_mul (div_pos hb hρ).ne' (exp_pos _).ne',log_exp]
  ring

noncomputable def reportedTuple (ρ : ℝ) (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) (w : Ω) :=
  ((n:ℝ)*(m.estimate n w).2,(n:ℝ)*log (reportedSD (m.estimate n w).1 (m.estimate n w).2/(ρ/sqrt 3)))

theorem reportedTuple_measurable (ρ : ℝ) (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) :
    Measurable (reportedTuple ρ m n) := by
  have hG : Measurable Gamma := SgedRegular.gamma_measurable
  have hW : Measurable GedUniformHeldMoments.widthLog := by
    unfold GedUniformHeldMoments.widthLog
    exact (((hG.comp (by fun_prop : Measurable (fun t : ℝ ↦ 1+t))).log).sub
      ((hG.comp (by fun_prop : Measurable (fun t : ℝ ↦ 1+3*t))).log)).div_const 2
  have hm := m.measurable_estimate n
  have hsd : Measurable (fun w ↦ reportedSD (m.estimate n w).1 (m.estimate n w).2) :=
    (hm.fst.div_const _).mul ((hW.comp hm.snd).neg.exp)
  exact (measurable_const.mul hm.snd).prodMk
    (measurable_const.mul ((hsd.div_const _).log))

noncomputable def reportedLinear (q : ℝ×ℝ) := (q.1,q.2-eulerMascheroniConstant*q.1)

theorem reportedLinear_continuous : Continuous reportedLinear := by unfold reportedLinear; fun_prop

theorem widthLog_uniform {R : ℝ} (hR : 0<R) :
    TendstoUniformlyOn (fun (n : ℕ) τ ↦ (n:ℝ)*GedUniformHeldMoments.widthLog (τ/n))
      (fun τ ↦ eulerMascheroniConstant*τ) atTop (Icc 0 R) := by
  rw [Metric.tendstoUniformlyOn_iff]
  intro ε hε
  have h := (Metric.tendstoUniformlyOn_iff.mp (gammaTerm_uniform (show 0<3*R by positivity))) ε hε
  filter_upwards [h] with n hn τ ht
  have h1 := hn τ ⟨ht.1,by linarith [ht.2]⟩
  have h2 := hn (3*τ) ⟨by positivity [ht.1],by linarith [ht.2]⟩
  rw [Real.dist_eq,abs_sub_comm] at h1 h2
  have he : (n:ℝ)*GedUniformHeldMoments.widthLog (τ/n)-eulerMascheroniConstant*τ=
      ((gammaTerm n (3*τ)-eulerMascheroniConstant*(3*τ))-
        (gammaTerm n τ-eulerMascheroniConstant*τ))/2 := by
    unfold GedUniformHeldMoments.widthLog gammaTerm
    rw [show 3*(τ/(n:ℝ))=3*τ/n by ring]
    ring
  rw [dist_comm,Real.dist_eq,he,abs_div,abs_of_pos (by norm_num : (0:ℝ)<2)]
  apply (div_lt_iff₀ (by norm_num : (0:ℝ)<2)).2
  have htri := abs_sub_le (gammaTerm n (3*τ)-eulerMascheroniConstant*(3*τ)) 0
    (gammaTerm n τ-eulerMascheroniConstant*τ)
  rw [sub_zero,zero_sub,abs_neg] at htri
  linarith

theorem reported_error (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hf : Tendsto (fun n ↦ P {w | ¬closedEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ reportedTuple ρ m n w-reportedLinear (naturalTuple ρ m n w))
      atTop (fun _ ↦ 0) := by
  let M := shapeEstimator m
  have hfit := shape_fit_probability hρ s m hf
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B,hB,hprob⟩ := fit_tight hρ s M hfit e he
  let R := B+1
  have hR : 0<R := by dsimp [R]; linarith
  have hG := (Metric.tendstoUniformlyOn_iff.mp (widthLog_uniform hR)) δ hδ
  filter_upwards [eventually_gt_atTop (0:ℕ),hprob,hG,hf.eventually (Iio_mem_nhds he)] with n hn htail hgamma hF
  let A := {w | B<‖M.estimate n w‖}
  let F := {w | ¬closedEvent s m n w}
  have hsub : {w | δ≤‖reportedTuple ρ m n w-reportedLinear (naturalTuple ρ m n w)-0‖}⊆A∪F := by
    intro w hbad
    by_contra! hnot
    have hfitw : closedEvent s m n w := not_not.mp (fun h ↦ hnot (Or.inr h))
    have ht : 0≤M.estimate n w := mul_nonneg (Nat.cast_nonneg n) hfitw.2.1.1
    have hB' : ‖M.estimate n w‖≤B := le_of_not_gt fun h ↦ hnot (Or.inl h)
    rw [Real.norm_eq_abs,abs_of_nonneg ht] at hB'
    have htR : M.estimate n w∈Icc (0:ℝ) R := ⟨ht,hB'.trans (by dsimp [R]; linarith)⟩
    have hgam := hgamma (M.estimate n w) htR
    have hn' : (0:ℝ)<n := Nat.cast_pos.mpr hn
    have htEq : M.estimate n w/n=(m.estimate n w).2 := by dsimp [M,shapeEstimator]; field_simp [hn'.ne']
    rw [htEq] at hgam
    have heq : reportedTuple ρ m n w-reportedLinear (naturalTuple ρ m n w)=
        (0,eulerMascheroniConstant*(M.estimate n w)-
          (n:ℝ)*GedUniformHeldMoments.widthLog (m.estimate n w).2) := by
      apply Prod.ext
      · simp [reportedTuple,reportedLinear,naturalTuple]
      · simp only [reportedTuple,reportedLinear,naturalTuple,Prod.snd_sub]
        rw [reported_log_eq hfitw.1 hρ]
        dsimp [M,shapeEstimator]
        ring
    change δ≤‖reportedTuple ρ m n w-reportedLinear (naturalTuple ρ m n w)-0‖ at hbad
    rw [sub_zero,heq,Prod.norm_def,norm_zero,Real.norm_eq_abs,max_eq_right (abs_nonneg _)] at hbad
    rw [Real.dist_eq] at hgam
    exact (not_lt_of_ge hbad) hgam
  have hsum : P (A∪F)<e+e := (measure_union_le _ _).trans_lt (ENNReal.add_lt_add htail hF)
  have heq : e+e=min η 1 := by rw [← two_mul,ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
  exact (measure_mono hsub).trans_lt (hsum.trans_le (heq ▸ min_le_left _ _))

/-- Joint limit in reported log-SD and inverse-shape coordinates.
The Gamma correction cancels, leaving (τ*, −τ*−profile(τ*)). -/
theorem mle_reported_limit (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hf : Tendsto (fun n ↦ P {w | ¬closedEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (reportedTuple ρ m) atTop
      (fun z ↦ (globalShape z,-globalShape z-globalProfile z (globalShape z))) (fun _ ↦ P) law := by
  have h := (mle_natural_limit hρ s m hf).continuous_comp reportedLinear_continuous
  have h' := tendstoInDistribution_of_tendstoInMeasure_sub _ _ h (reported_error hρ s m hf)
    (fun n ↦ (reportedTuple_measurable ρ m n).aemeasurable)
  apply h'.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl)
  apply ae_of_all
  intro z
  simp only [Function.comp_apply,reportedLinear,globalTuple]
  congr 1
  ring


/-- Uniform exponential tangent on bounded fast-scale windows. -/
theorem exp_tangent_uniform {R : ℝ} (hR : 0<R) :
    TendstoUniformlyOn (fun (n : ℕ) (d : ℝ) ↦ (n:ℝ)*(exp (d/n)-1))
      id atTop (Icc (-R) R) := by
  have hd := (Real.hasDerivAt_exp 0).tendsto_slope_zero
  have hr : Tendsto (fun t : ℝ ↦ (exp t-1)/t) (𝓝[≠] 0) (𝓝 1) := by
    simpa [exp_zero,smul_eq_mul,div_eq_mul_inv,mul_comm] using hd
  rw [Metric.tendstoUniformlyOn_iff]
  intro ε hε
  have h := hr.eventually (Metric.ball_mem_nhds _ (show 0<ε/R by positivity))
  rw [nhdsWithin] at h
  obtain ⟨U,hU,V,hV,hUV⟩ := Filter.mem_inf_iff.mp h
  obtain ⟨a,ha,haU⟩ := Metric.mem_nhds_iff.mp hU
  filter_upwards [eventually_gt_atTop (0:ℕ),tendsto_natCast_atTop_atTop.eventually
    (eventually_gt_atTop (R/a))] with n hn hN d hd
  by_cases hz : d=0
  · simp [hz,hε]
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hbound : |d|≤R := abs_le.mpr hd
  have hsmall : |d/(n:ℝ)|<a := by
    rw [abs_div,abs_of_pos hn']
    exact (div_lt_iff₀ hn').2 (hbound.trans_lt (by
      have hh := (div_lt_iff₀ ha).mp hN
      nlinarith))
  have hmem : d/(n:ℝ)∈U∩V := ⟨haU (by
      change dist (d/(n:ℝ)) 0<a
      rw [Real.dist_eq,sub_zero]
      exact hsmall),
    (Filter.mem_principal.mp hV) (show d/(n:ℝ)∈({0}:Set ℝ)ᶜ from div_ne_zero hz hn'.ne')⟩
  rw [← hUV] at hmem
  have he := hmem
  change dist ((exp (d/n)-1)/(d/n)) 1<ε/R at he
  rw [Real.dist_eq] at he
  rw [dist_comm,Real.dist_eq,show id d=d from rfl,
    show (n:ℝ)*(exp (d/n)-1)-d=d*((exp (d/n)-1)/(d/n)-1) by field_simp [hn'.ne',hz],abs_mul]
  calc
    _ < |d| * (ε/R) := mul_lt_mul_of_pos_left he (abs_pos.mpr hz)
    _ ≤ ε := by
      calc
        _ ≤ R*(ε/R) := mul_le_mul_of_nonneg_right hbound (by positivity)
        _ = _ := by field_simp [hR.ne']

noncomputable def physicalTuple (ρ : ℝ) (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) (w : Ω) :=
  ((n:ℝ)*(m.estimate n w).2,(n:ℝ)*(reportedSD (m.estimate n w).1 (m.estimate n w).2-ρ/sqrt 3))

noncomputable def physicalLinear (ρ : ℝ) (q : ℝ×ℝ) := (q.1,ρ/sqrt 3*q.2)

theorem physicalTuple_measurable (ρ : ℝ) (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) :
    Measurable (physicalTuple ρ m n) := by
  have hW : Measurable GedUniformHeldMoments.widthLog := by
    unfold GedUniformHeldMoments.widthLog
    exact (((SgedRegular.gamma_measurable.comp (by fun_prop : Measurable (fun t : ℝ ↦ 1+t))).log).sub
      ((SgedRegular.gamma_measurable.comp (by fun_prop : Measurable (fun t : ℝ ↦ 1+3*t))).log)).div_const 2
  have hm := m.measurable_estimate n
  have hs : Measurable (fun w ↦ reportedSD (m.estimate n w).1 (m.estimate n w).2) :=
    (hm.fst.div_const _).mul ((hW.comp hm.snd).neg.exp)
  exact (measurable_const.mul hm.snd).prodMk (measurable_const.mul (hs.sub measurable_const))

theorem physical_error (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hf : Tendsto (fun n ↦ P {w | ¬closedEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ physicalTuple ρ m n w-physicalLinear ρ (reportedTuple ρ m n w))
      atTop (fun _ ↦ 0) := by
  have h := mle_reported_limit hρ s m hf
  have hσ : 0<ρ/sqrt 3 := by positivity
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  let e := min η 1/2
  have he : 0<e := ENNReal.div_pos (lt_min hη one_pos).ne' (by norm_num)
  obtain ⟨B,hB,hprob⟩ := boundedInProbability_of_limit h e he
  let R := B+1
  have hR : 0<R := by dsimp [R]; linarith
  have hU := (Metric.tendstoUniformlyOn_iff.mp (exp_tangent_uniform hR)) (δ/(ρ/sqrt 3)) (div_pos hδ hσ)
  filter_upwards [eventually_gt_atTop (0:ℕ),hprob,hU,hf.eventually (Iio_mem_nhds he)] with n hn htail hU hF
  let A := {w | B<‖reportedTuple ρ m n w‖}
  let F := {w | ¬closedEvent s m n w}
  have hsub : {w | δ≤‖physicalTuple ρ m n w-physicalLinear ρ (reportedTuple ρ m n w)-0‖}⊆A∪F := by
    intro w hbad
    by_contra! hnot
    have hfitw : closedEvent s m n w := not_not.mp (fun h ↦ hnot (Or.inr h))
    let d := (reportedTuple ρ m n w).2
    have hd : |d|≤B := by
      rw [← Real.norm_eq_abs]
      exact (norm_snd_le _).trans (le_of_not_gt fun hh ↦ hnot (Or.inl hh))
    have hdR : d∈Icc (-R) R := abs_le.mp (hd.trans (by dsimp [R]; linarith))
    have hsmall := hU d hdR
    have hsd : 0<reportedSD (m.estimate n w).1 (m.estimate n w).2 := by
      unfold reportedSD; positivity [hfitw.1]
    have hn' : (0:ℝ)<n := Nat.cast_pos.mpr hn
    have hde : d/n=log (reportedSD (m.estimate n w).1 (m.estimate n w).2/(ρ/sqrt 3)) := by
      dsimp [d,reportedTuple]; field_simp [hn'.ne']
    have heq : physicalTuple ρ m n w-physicalLinear ρ (reportedTuple ρ m n w)=
        (0,(ρ/sqrt 3)*((n:ℝ)*(exp (d/n)-1)-d)) := by
      apply Prod.ext
      · simp [physicalTuple,physicalLinear,reportedTuple]
      · simp only [physicalTuple,physicalLinear,Prod.snd_sub]
        change (n:ℝ)*(reportedSD (m.estimate n w).1 (m.estimate n w).2-ρ/sqrt 3)-(ρ/sqrt 3)*d=_
        rw [hde,exp_log (div_pos hsd hσ)]
        field_simp [hσ.ne',show sqrt 3≠0 by positivity,hρ.ne']
    change δ≤‖physicalTuple ρ m n w-physicalLinear ρ (reportedTuple ρ m n w)-0‖ at hbad
    rw [sub_zero,heq,Prod.norm_def,norm_zero,Real.norm_eq_abs,max_eq_right (abs_nonneg _),abs_mul,
      abs_of_pos hσ] at hbad
    rw [Real.dist_eq,abs_sub_comm] at hsmall
    exact (not_lt_of_ge hbad) ((mul_lt_mul_of_pos_left hsmall hσ).trans_eq (by field_simp [hσ.ne']))
  have hsum : P (A∪F)<e+e := (measure_union_le _ _).trans_lt (ENNReal.add_lt_add htail hF)
  have heq : e+e=min η 1 := by rw [← two_mul,ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
  exact (measure_mono hsub).trans_lt (hsum.trans_le (heq ▸ min_le_left _ _))

theorem mle_physical_limit (hρ : 0<ρ) (s : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hf : Tendsto (fun n ↦ P {w | ¬closedEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (physicalTuple ρ m) atTop
      (fun z ↦ (globalShape z,(ρ/sqrt 3)*(-globalShape z-globalProfile z (globalShape z)))) (fun _ ↦ P) law := by
  have hc : Continuous (physicalLinear ρ) := by unfold physicalLinear; fun_prop
  have h := (mle_reported_limit hρ s m hf).continuous_comp hc
  exact tendstoInDistribution_of_tendstoInMeasure_sub _ _ h (physical_error hρ s m hf)
    (fun n ↦ (physicalTuple_measurable ρ m n).aemeasurable)

end Estimation

#print axioms mle_physical_limit
#print axioms mle_reported_limit
#print axioms reportedSD_finite
#print axioms mle_natural_limit
#print axioms closedFit_profile
end Asymptotics.Twopiece4GedHeldMLE
