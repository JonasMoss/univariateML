module
public import Asymptotics.Families.SgedSubunitConfine
public import Asymptotics.Inference.Variance

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width loss logDensity density law logDensity_measurable density_measurable)
theorem logDensity_identifiable {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain)
    (h : ∀ x, logDensity x p = logDensity x w) : p = w := by
  have h_peak (a : Parameter) (ha : a ∈ domain) (x : ℝ) (hx : x ≠ a.2.1) :
      logDensity x a < logDensity a.2.1 a := by
    unfold logDensity
    rw [loss_at_join ha]
    linarith [loss_pos_off_join ha hx]
  have hm : p.2.1 = w.2.1 := by
    by_contra hn
    have h₁ := h_peak p hp w.2.1 (Ne.symm hn)
    have h₂ := h_peak w hw p.2.1 hn
    rw [h w.2.1,h p.2.1] at h₁
    linarith
  have hconst := h p.2.1
  unfold logDensity at hconst
  rw [loss_at_join hp,hm,loss_at_join hw] at hconst
  have he (x : ℝ) : loss x p = loss x w := by
    have hx := h x
    unfold logDensity at hx
    linarith
  have hl : p.2.2.1 = w.2.2.1 := by
    have hh := he (p.2.1-p.2.2.1)
    rw [loss_left hp (by linarith [hp.2.1]),
      loss_left hw (by linarith [hp.2.1,hm]),← hm] at hh
    rw [show p.2.1-(p.2.1-p.2.2.1) = p.2.2.1 by ring,div_self hp.2.1.ne',one_rpow] at hh
    have h' := (rpow_left_inj (div_nonneg hp.2.1.le hw.2.1.le) zero_le_one
      (by linarith [hw.1] : w.1 ≠ 0)).mp (hh.symm.trans (one_rpow w.1).symm)
    exact (div_eq_one_iff_eq hw.2.1.ne').mp h'
  have hr : p.2.2.2 = w.2.2.2 := by
    have hh := he (p.2.1+p.2.2.2)
    rw [loss_right hp (by linarith [hp.2.2]),
      loss_right hw (by linarith [hp.2.2,hm]),← hm,add_sub_cancel_left,
      div_self hp.2.2.ne',one_rpow] at hh
    have h' := (rpow_left_inj (div_nonneg hp.2.2.le hw.2.2.le) zero_le_one
      (by linarith [hw.1] : w.1 ≠ 0)).mp (hh.symm.trans (one_rpow w.1).symm)
    exact (div_eq_one_iff_eq hw.2.2.ne').mp h'
  have hv : p.1 = w.1 := by
    have hh := he (p.2.1+2*p.2.2.2)
    rw [loss_right hp (by linarith [hp.2.2]),loss_right hw (by linarith [hp.2.2,hm]),
      ← hm,add_sub_cancel_left,← hr,mul_div_cancel_right₀ _ hp.2.2.ne'] at hh
    exact (rpow_right_inj (by norm_num : (0:ℝ) < 2) (by norm_num)).mp hh
  exact Prod.ext hv (Prod.ext hm (Prod.ext hl hr))

theorem continuousOn_logDensity_param (x : ℝ) : ContinuousOn (logDensity x) domain := by
  intro p hp
  have hv : 0 < p.1 := hp.1
  have h0 : ContinuousAt (fun q : Parameter ↦ q.1) p := continuous_fst.continuousAt
  have hm : ContinuousAt (fun q : Parameter ↦ q.2.1) p := (continuous_fst.comp continuous_snd).continuousAt
  have hl : ContinuousAt (fun q : Parameter ↦ q.2.2.1) p :=
    (continuous_fst.comp (continuous_snd.comp continuous_snd)).continuousAt
  have hr : ContinuousAt (fun q : Parameter ↦ q.2.2.2) p :=
    (continuous_snd.comp (continuous_snd.comp continuous_snd)).continuousAt
  have hW : ContinuousAt width p := hl.add hr
  have hGarg : ContinuousAt (fun q : Parameter ↦ 1+1/q.1) p :=
    continuousAt_const.add (continuousAt_const.div h0 hv.ne')
  have hG : ContinuousAt (fun q : Parameter ↦ Gamma (1+1/q.1)) p :=
    (hasDerivAt_Gamma_of_pos (show 0 < 1+1/p.1 by positivity)).continuousAt.comp
      (f := fun q : Parameter ↦ 1+1/q.1) (x := p) hGarg
  have hL : ContinuousAt (fun q : Parameter ↦ (max (q.2.1-x) 0/q.2.2.1)^q.1) p :=
    (((hm.sub continuousAt_const).max continuousAt_const).div hl hp.2.1.ne').rpow h0 (Or.inr hv)
  have hR : ContinuousAt (fun q : Parameter ↦ (max (x-q.2.1) 0/q.2.2.2)^q.1) p :=
    (((continuousAt_const.sub hm).max continuousAt_const).div hr hp.2.2.ne').rpow h0 (Or.inr hv)
  exact ((hW.log (width_pos hp).ne').neg.sub
    (hG.log (Gamma_pos_of_pos (by positivity : 0 < 1+1/p.1)).ne')).sub (hL.add hR) |>.continuousWithinAt

theorem joint_integral_logDensity_lt {p w : Parameter} (hp : p ∈ domain)
    (hw : w ∈ domain) (hne : w ≠ p) :
    (∫ x, logDensity x w ∂law p) < ∫ x, logDensity x p ∂law p := by
  let f := density p
  let r := density w
  let F := fun x ↦ r x - f x - f x*(logDensity x w-logDensity x p)
  have hf (x : ℝ) : 0 < f x := exp_pos _
  have hr (x : ℝ) : 0 < r x := exp_pos _
  have hF : Continuous F :=
    ((continuous_exp.comp (continuous_logDensity_obs hw)).sub
      (continuous_exp.comp (continuous_logDensity_obs hp))).sub
      ((continuous_exp.comp (continuous_logDensity_obs hp)).mul
        ((continuous_logDensity_obs hw).sub (continuous_logDensity_obs hp)))
  have hweight : Integrable (fun x ↦ f x*(logDensity x w-logDensity x p)) := by
    have h := (integrable_logDensity hp hw).sub (integrable_logDensity hp hp)
    rw [law,integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
    have he (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
      ENNReal.toReal_ofReal (hf x).le
    simpa only [he,smul_eq_mul,Pi.sub_apply,f] using h
  have hfi : Integrable f :=
    Integrable.of_integral_ne_zero ((integral_density hp).trans_ne one_ne_zero)
  have hri : Integrable r :=
    Integrable.of_integral_ne_zero ((integral_density hw).trans_ne one_ne_zero)
  have he (x : ℝ) : F x = f x*(r x/f x-1-log (r x/f x)) := by
    unfold F
    rw [log_div (hr x).ne' (hf x).ne']
    change r x-f x-f x*(logDensity x w-logDensity x p) =
      f x*(r x/f x-1-(log (exp (logDensity x w))-log (exp (logDensity x p))))
    rw [log_exp,log_exp]
    field_simp [(hf x).ne']
  have hn (x : ℝ) : 0 ≤ F x := by
    rw [he]
    exact mul_nonneg (hf x).le (sub_nonneg.mpr (log_le_sub_one_of_pos (div_pos (hr x) (hf x))))
  obtain ⟨y,hy⟩ : ∃ y, f y ≠ r y := by
    by_contra! h
    apply hne
    symm
    apply logDensity_identifiable hp hw
    intro x
    exact exp_injective (h x)
  have hstrict : 0 < F y := by
    rw [he]
    have hd : r y/f y ≠ 1 := by
      intro h
      exact hy ((div_eq_one_iff_eq (hf y).ne').mp h).symm
    exact mul_pos (hf y) (sub_pos.mpr (log_lt_sub_one_of_pos (div_pos (hr y) (hf y)) hd))
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF ((hri.sub hfi).sub hweight)
    hn (x := y) hstrict.ne'
  have hLaw : (∫ x, logDensity x w-logDensity x p ∂law p) =
      ∫ x, f x*(logDensity x w-logDensity x p) := by
    rw [law,integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    have he' (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
      ENNReal.toReal_ofReal (hf x).le
    simp only [he',smul_eq_mul]
    rfl
  rw [show (∫ x,F x) = (∫ x,r x-f x) - ∫ x,f x*(logDensity x w-logDensity x p) from
    integral_sub (hri.sub hfi) hweight,integral_sub hri hfi,
    show (∫ x,r x) = 1 from integral_density hw,
    show (∫ x,f x) = 1 from integral_density hp,← hLaw,
    integral_sub (integrable_logDensity hp hw) (integrable_logDensity hp hp)] at hpos
  linarith


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform Wald separation on any compact fixed-shape search. -/
theorem fixed_compact_excludes {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {K : Set Parameter} (hK : IsCompact K)
    (hKD : K ⊆ fixedDomain p.1) (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (K ∩ {θ | ε ≤ dist θ p}) δ := by
  let := probability hp
  let A := K ∩ {θ : Parameter | ε ≤ dist θ p}
  have hA : IsCompact A := hK.inter_right
    (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p ∉ A := by
    intro hh
    have he : ε ≤ dist p p := hh.2
    simp at he
    linarith
  apply compact_excludes_of_continuous sample hA inter_subset_left hpA
    (logDensity_measurable p) (integrable_logDensity hp hp)
    (fun q _ ↦ logDensity_measurable q) (fun q hq ↦ integrable_logDensity hp (hKD hq).1)
    (fun x ↦ (continuousOn_logDensity_param x).mono (fun q hq ↦ (hKD hq).1)) _
    (fun q hq hn ↦ joint_integral_logDensity_lt hp (hKD hq).1 hn)
  intro q hq
  let a := width q/2
  have ha : 0<a := half_pos (width_pos (hKD hq).1)
  let W : Set Parameter := {u | a<width u}
  have hW : IsOpen W := isOpen_lt continuous_const
    ((continuous_fst.comp (continuous_snd.comp continuous_snd)).add
      (continuous_snd.comp (continuous_snd.comp continuous_snd)))
  refine ⟨W,fun _ ↦ -log a-log (Gamma (1+1/p.1)),hW,?_,integrable_const _,?_⟩
  · change a<width q
    dsimp [a]
    linarith [width_pos (hKD hq).1]
  · filter_upwards [] with x
    intro u hu
    have hpeak := fixed_peak hp (hKD hu.1) ha (show a≤width u from hu.2.le)
    unfold logDensity
    linarith [loss_nonneg (hKD hu.1).1 x]

/-- The separation holds simultaneously over the entire fixed-shape model. -/
theorem fixed_excludes_away {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (fixedDomain p.1 ∩ {θ | ε ≤ dist θ p}) δ := by
  obtain ⟨K,hK,hKD,a,ha,hE⟩ := fixed_confines hp sample
  obtain ⟨b,hb,h⟩ := fixed_compact_excludes hp sample hK hKD ε hε
  refine ⟨min a b,lt_min ha hb,(hE.union h).mono ?_ le_rfl⟩
  rintro q ⟨hq,he⟩
  by_cases hq' : q ∈ K
  · exact Or.inr ⟨hq',he⟩
  · exact Or.inl ⟨hq,hq'⟩

theorem fixed_consistent_near {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ fixedDomain p.1 ∧
      meanGap sample logDensity p n ω (m.estimate n ω) ≤ slack n ω)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  let := probability hp
  obtain ⟨K,hK,hKD,hE⟩ := fixed_confines hp sample
  apply consistent_of_positive_excludes m hE _ hs hfit
  exact fixed_compact_excludes hp sample hK hKD

theorem fixed_consistent {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) {D : Set Parameter} (hD : D⊆fixedDomain p.1)
    (hpD : p∈D) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity D m) :
    Consistent P m.estimate p := by
  apply fixed_consistent_near hp sample m (slack := fun _ _ ↦ 0)
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [not_le.mpr hε]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hbad hgood
    apply hbad
    refine ⟨hD hgood.1,?_⟩
    have h := hgood.2 hpD
    apply sub_nonpos.mpr
    exact mul_le_mul_of_nonneg_left h (by positivity : 0≤(n:ℝ)⁻¹)
end Asymptotics.SgedSubunit
end
