module

public import Asymptotics.Families.SgedSubunitMoments
public import Asymptotics.Families.GedSubunitMoments
public import Asymptotics.Families.SgedKernelConsistency
import Mathlib.MeasureTheory.Measure.WithDensity

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width totalChart loss logDensity density law density_pos density_measurable
  logDensity_measurable law_null_iff)

theorem totalChart_mem_pos {q : Parameter} (hq : q ∈ domain) : totalChart q ∈ GedSubunit.domain :=
  ⟨width_pos hq,hq.1⟩

theorem total_loss_bound {q : Parameter} (hq : q ∈ domain) (x : ℝ) :
    (|x-q.2.1|/width q)^q.1 ≤ loss x q := by
  by_cases hx : x ≤ q.2.1
  · rw [loss_left hq hx,abs_of_nonpos (sub_nonpos.mpr hx),neg_sub]
    exact rpow_le_rpow (div_nonneg (sub_nonneg.mpr hx) (width_pos hq).le)
      (div_le_div_of_nonneg_left (sub_nonneg.mpr hx) hq.2.1 (by unfold width; linarith [hq.2.2]))
      (by linarith [hq.1])
  · have h := (lt_of_not_ge hx).le
    rw [loss_right hq h,abs_of_nonneg (sub_nonneg.mpr h)]
    exact rpow_le_rpow (div_nonneg (sub_nonneg.mpr h) (width_pos hq).le)
      (div_le_div_of_nonneg_left (sub_nonneg.mpr h) hq.2.2 (by unfold width; linarith [hq.2.1]))
      (by linarith [hq.1])

/-- A single comparison controls the two-piece model by GED with total
width, at the cost of log 2 in the log peak. -/
theorem logDensity_le_ged {q : Parameter} (hq : q ∈ domain) (x : ℝ) :
    logDensity x q ≤ Ged.logDensity x (totalChart q)+log 2 := by
  have hG := Gamma_pos_of_pos (show 0 < 1+1/q.1 by have := hq.1; positivity)
  have hW := width_pos hq
  have h := total_loss_bound hq x
  unfold logDensity Ged.logDensity totalChart
  simp only [Prod.fst,Prod.snd]
  rw [log_mul (mul_ne_zero (by norm_num) hW.ne') hG.ne',
    log_mul (by norm_num) hW.ne']
  linarith

theorem law_le_ged {p : Parameter} (hp : p ∈ domain) :
    law p ≤ (2:ℝ≥0∞) • Ged.law (totalChart p) := by
  unfold law Ged.law
  rw [← withDensity_smul _ (Ged.measurable_density _).ennreal_ofReal]
  apply withDensity_mono
  filter_upwards [] with x
  have h := exp_le_exp.mpr (logDensity_le_ged hp x)
  rw [exp_add,exp_log (by norm_num : 0 < (2:ℝ))] at h
  change density p x ≤ Ged.density (totalChart p) x * 2 at h
  have hh := ENNReal.ofReal_le_ofReal h
  rw [ENNReal.ofReal_mul (show 0 ≤ Ged.density (totalChart p) x from (exp_pos _).le)] at hh
  simpa [mul_comm] using hh

theorem left_right_loss_integrable {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain) :
    Integrable (fun x ↦ loss x w) (law p) := by
  let t : Ged.Parameter := (w.2.1,min w.2.2.1 w.2.2.2,w.1)
  have ht : t ∈ GedSubunit.domain := ⟨lt_min hw.2.1 hw.2.2,hw.1⟩
  have hi : Integrable (fun x ↦ (|x-t.1|/t.2.1)^t.2.2) (Ged.law (totalChart p)) := by
    haveI := GedSubunit.law_isProbabilityMeasure (totalChart_mem_pos hp)
    have h := (integrable_const (-log (2*t.2.1*Gamma (1+1/t.2.2)))).sub
      (GedSubunit.integrable_logDensity (totalChart_mem_pos hp) ht)
    apply h.congr
    filter_upwards [] with x
    unfold GedSubunit.logDensity Ged.logDensity
    simp
  have hi' : Integrable (fun x ↦ (|x-t.1|/t.2.1)^t.2.2) (law p) :=
    ((integrable_smul_measure (by norm_num : (2:ℝ≥0∞) ≠ 0) (by simp)).mpr hi).mono_measure (law_le_ged hp)
  apply hi'.mono' (by unfold loss; fun_prop)
  filter_upwards [] with x
  rw [Real.norm_of_nonneg (loss_nonneg hw _)]
  by_cases hx : x ≤ w.2.1
  · rw [loss_left hw hx]
    change _ ≤ (|x-w.2.1|/min w.2.2.1 w.2.2.2)^w.1
    rw [abs_of_nonpos (sub_nonpos.mpr hx),neg_sub]
    exact rpow_le_rpow (div_nonneg (sub_nonneg.mpr hx) hw.2.1.le)
      (div_le_div_of_nonneg_left (sub_nonneg.mpr hx) (lt_min hw.2.1 hw.2.2) (min_le_left _ _))
      (by linarith [hw.1])
  · have h := (lt_of_not_ge hx).le
    rw [loss_right hw h]
    change _ ≤ (|x-w.2.1|/min w.2.2.1 w.2.2.2)^w.1
    rw [abs_of_nonneg (sub_nonneg.mpr h)]
    exact rpow_le_rpow (div_nonneg (sub_nonneg.mpr h) hw.2.2.le)
      (div_le_div_of_nonneg_left (sub_nonneg.mpr h) (lt_min hw.2.1 hw.2.2) (min_le_right _ _))
      (by linarith [hw.1])

theorem integrable_logDensity {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain) :
    Integrable (fun x ↦ logDensity x w) (law p) := by
  letI := probability hp
  exact (integrable_const _).sub (left_right_loss_integrable hp hw)

theorem loss_mode {p : Parameter} (hp : p ∈ domain) : loss p.2.1 p = 0 := by
  rw [loss_left hp le_rfl,sub_self,zero_div,zero_rpow (by linarith [hp.1])]

theorem loss_pos {p : Parameter} (hp : p ∈ domain) {x : ℝ} (hx : x ≠ p.2.1) :
    0 < loss x p := by
  rcases lt_or_gt_of_ne hx with h|h
  · rw [loss_left hp h.le]
    exact rpow_pos_of_pos (div_pos (sub_pos.mpr h) hp.2.1) _
  · rw [loss_right hp h.le]
    exact rpow_pos_of_pos (div_pos (sub_pos.mpr h) hp.2.2) _

theorem logDensity_identifiable {p w : Parameter} (hp : p ∈ domain) (hw : w ∈ domain)
    (h : ∀ x, logDensity x p = logDensity x w) : p = w := by
  have h_peak (a : Parameter) (ha : a ∈ domain) (x : ℝ) (hx : x ≠ a.2.1) :
      logDensity x a < logDensity a.2.1 a := by
    unfold logDensity
    rw [loss_mode ha]
    linarith [loss_pos ha hx]
  have hm : p.2.1 = w.2.1 := by
    by_contra hn
    have h₁ := h_peak p hp w.2.1 (Ne.symm hn)
    have h₂ := h_peak w hw p.2.1 hn
    rw [h w.2.1,h p.2.1] at h₁
    linarith
  have hconst := h p.2.1
  unfold logDensity at hconst
  rw [loss_mode hp,hm,loss_mode hw] at hconst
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

theorem continuous_logDensity_obs {p : Parameter} (hp : p ∈ domain) :
    Continuous (fun x ↦ logDensity x p) := by
  unfold logDensity loss
  have h₁ : Continuous (fun x : ℝ ↦ (max (p.2.1-x) 0/p.2.2.1)^p.1) :=
    ((continuous_const.sub continuous_id).max continuous_const).div_const _ |>.rpow_const
      (fun _ ↦ Or.inr (by linarith [hp.1]))
  have h₂ : Continuous (fun x : ℝ ↦ (max (x-p.2.1) 0/p.2.2.2)^p.1) :=
    ((continuous_id.sub continuous_const).max continuous_const).div_const _ |>.rpow_const
      (fun _ ↦ Or.inr (by linarith [hp.1]))
  exact continuous_const.sub (h₁.add h₂)

theorem integral_logDensity_lt {p w : Parameter} (hp : p ∈ domain)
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

/-- With width and shape fixed, there is only a location escape, and a
fixed positive-probability interval makes its log likelihood diverge
uniformly to minus infinity. -/
theorem join_confines {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) :
    ∃ M>0, ∃ δ>0, Excludes P (meanGap sample
      (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) p.2.1)
      (univ \ Icc (-M) M) δ := by
  let := probability hp
  let K := -log (width p)-log (Gamma (1+1/p.1))
  let E := ∫ x, logDensity x p ∂law p
  let A := Icc (-1:ℝ) 1
  let Q := (law p).real A
  have hQ : 0<Q := by
    apply ENNReal.toReal_pos
    · intro h
      have he := (law_null_iff p A).mp h
      rw [Real.volume_Icc] at he
      norm_num [A] at he
    · exact measure_ne_top _ _
  obtain ⟨R,hR,hRbig⟩ := ((eventually_gt_atTop (0:ℝ)).and
    ((tendsto_rpow_atTop hp.1).eventually_gt_atTop ((K-E+1)/Q))).exists
  let M := 1+width p*R
  have hw := width_pos hp
  have hM : 0<M := by dsimp [M]; positivity
  let g := fun x : ℝ ↦ K-A.indicator (fun _ ↦ R^p.1) x
  have hg : Measurable g := measurable_const.sub (measurable_const.indicator measurableSet_Icc)
  have hgi : Integrable g (law p) :=
    (integrable_const _).sub ((integrable_const _).indicator measurableSet_Icc)
  refine ⟨M,hM,?_⟩
  apply excludes_of_envelope sample (L := fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) (truth := p.2.1)
    (logDensity_measurable p) (integrable_logDensity hp hp) hg hgi
  · apply ae_of_all
    intro x t ht
    have ht' : M < |t| := by
      have h := ht.2
      by_contra! hh
      exact h (abs_le.mp hh)
    let q : Parameter := (p.1,t,p.2.2.1,p.2.2.2)
    have hq : q∈domain := hp
    change K-loss x q ≤ g x
    have hbound : (|x-t|/width p)^p.1≤loss x q := total_loss_bound hq x
    by_cases hx : x∈A
    · have hx' : |x|≤1 := abs_le.mpr hx
      have hdist := abs_sub_le t x 0
      simp only [sub_zero,abs_sub_comm t x] at hdist
      have hr : R≤|x-t|/width p := (le_div_iff₀ hw).mpr (by dsimp [M] at ht'; nlinarith only [ht',hx',hdist])
      have hpow := rpow_le_rpow hR.le hr hp.1.le
      dsimp [g]
      rw [indicator_of_mem hx]
      linarith
    · dsimp [g]
      rw [indicator_of_notMem hx]
      linarith [loss_nonneg hq x]
  · unfold g
    rw [integral_sub (integrable_const _) ((integrable_const _).indicator measurableSet_Icc),
      integral_const,integral_indicator measurableSet_Icc,integral_const]
    simp only [smul_eq_mul,measureReal_def,Measure.restrict_apply_univ,measure_univ,ENNReal.toReal_one,one_mul]
    have h := (div_lt_iff₀ hQ).mp hRbig
    change K-Q*R^p.1<E
    linarith [mul_comm Q (R^p.1)]

/-- Global consistency with both scale and shape held, even below
shape one. Compact separation uses the positive-shape law, not the
shape-clamped all-free chart. -/
theorem join_consistent {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω ℝ)
    (hm : MaximizesInProbability sample
      (fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)) univ m) :
    Consistent P m.estimate p.2.1 := by
  let := probability hp
  obtain ⟨M,hM,δ,hδ,hconf⟩ := join_confines hp sample
  let K := Icc (-M) M
  let L := fun x t ↦ logDensity x (p.1,t,p.2.2.1,p.2.2.2)
  have htruth : Integrable (fun x ↦ L x p.2.1) (law p) := integrable_logDensity hp hp
  have hmeas (t : ℝ) : Measurable (fun x ↦ L x t) := logDensity_measurable _
  have hInt (t : ℝ) : Integrable (fun x ↦ L x t) (law p) :=
    integrable_logDensity hp (show (p.1,t,p.2.2.1,p.2.2.2)∈domain from hp)
  have hcont (x : ℝ) : Continuous (L x) := by
    change Continuous (fun t ↦ -log (width p)-log (Gamma (1+1/p.1)) -
      ((max (t-x) 0/p.2.2.1)^p.1+(max (x-t) 0/p.2.2.2)^p.1))
    exact continuous_const.sub
      ((((continuous_id.sub continuous_const).max continuous_const).div_const _ |>.rpow_const
        (fun _ ↦ Or.inr hp.1.le)).add
      (((continuous_const.sub continuous_id).max continuous_const).div_const _ |>.rpow_const
        (fun _ ↦ Or.inr hp.1.le)))
  have hupper (x t : ℝ) : L x t≤ -log (width p)-log (Gamma (1+1/p.1)) := by
    change -log (width p)-log (Gamma (1+1/p.1)) - loss x (p.1,t,p.2.2.1,p.2.2.2) ≤ _
    linarith [loss_nonneg (show (p.1,t,p.2.2.1,p.2.2.2)∈domain from hp) x]
  refine consistent_of_positive_excludes (C := meanGap sample L p.2.1) (domain := univ)
    (K := K) (slack := fun _ _ ↦ 0) m ⟨δ,hδ,hconf⟩ ?_ ?_ ?_
  · intro ε hε
    let A := K ∩ {t | ε≤dist t p.2.1}
    have hA : IsCompact A := isCompact_Icc.inter_right
      (isClosed_le continuous_const (continuous_id.dist continuous_const))
    apply compact_excludes_of_continuous sample hA inter_subset_left (by simp [A,hε.not_ge])
      (hmeas _) htruth (fun t _ ↦ hmeas t) (fun t _ ↦ hInt t)
      (fun x ↦ (hcont x).continuousOn) _ 
      (fun t _ hne ↦ integral_logDensity_lt hp (show (p.1,t,p.2.2.1,p.2.2.2)∈domain from hp)
        (fun he ↦ hne (congrArg (fun q : Parameter ↦ q.2.1) he)))
    intro z _
    exact ⟨univ,fun _ ↦ -log (width p)-log (Gamma (1+1/p.1)),isOpen_univ,mem_univ _,
      integrable_const _,ae_of_all _ fun x t _ ↦ hupper x t⟩
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [not_le.mpr hε]
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hbad hfit
    apply hbad
    refine ⟨mem_univ _,?_⟩
    have h := hfit.2 (mem_univ p.2.1)
    apply sub_nonpos.mpr
    exact mul_le_mul_of_nonneg_left h (by positivity : 0≤(n:ℝ)⁻¹)

end Asymptotics.SgedSubunit
end
