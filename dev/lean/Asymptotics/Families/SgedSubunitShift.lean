module

public import Asymptotics.Families.SgedSubunitMoments
public import Asymptotics.Chaining.L2PathContinuity
import Mathlib.Analysis.MeanInequalitiesPow

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter width loss logDensity density law density_pos density_measurable)

def shift (p : Parameter) (t : ℝ) : Parameter := (p.1,t,p.2.2)

theorem shift_mem {p : Parameter} (hp : p∈domain) (t : ℝ) : shift p t∈domain := hp

theorem shift_self (p : Parameter) : shift p p.2.1=p := by cases p; cases ‹ℝ × ℝ × ℝ›; rfl

theorem positivePart_power_difference {v w a b : ℝ} (hv : 0<v) (hv1 : v≤1) (hw : 0<w) :
    |(max a 0/w)^v-(max b 0/w)^v|≤(|a-b|/w)^v := by
  have h1 : max a 0≤max b 0+|a-b| := by
    apply max_le
    · have h := le_abs_self (a-b)
      linarith [le_max_left b 0]
    · positivity
  have h2 : max b 0≤max a 0+|a-b| := by
    apply max_le
    · have h := neg_abs_le (a-b)
      linarith [le_max_left a 0]
    · positivity
  have ha : 0≤max a 0/w := div_nonneg (le_max_right _ _) hw.le
  have hb : 0≤max b 0/w := div_nonneg (le_max_right _ _) hw.le
  have hd : 0≤|a-b|/w := by positivity
  have ht1 := div_le_div_of_nonneg_right h1 hw.le
  have ht2 := div_le_div_of_nonneg_right h2 hw.le
  rw [add_div] at ht1 ht2
  have hA := (rpow_le_rpow ha ht1 hv.le).trans (rpow_add_le_add_rpow hb hd hv.le hv1)
  have hB := (rpow_le_rpow hb ht2 hv.le).trans (rpow_add_le_add_rpow ha hd hv.le hv1)
  exact abs_le.mpr ⟨by linarith,by linarith⟩

noncomputable def shiftBound (p : Parameter) (t : ℝ) :=
  (|t-p.2.1|/p.2.2.1)^p.1+(|t-p.2.1|/p.2.2.2)^p.1

theorem contrast_bound {p : Parameter} (hp : p∈domain) (hv : p.1≤1) (t x : ℝ) :
    |logDensity x (shift p t)-logDensity x p|≤shiftBound p t := by
  have hL := positivePart_power_difference hp.1 hv hp.2.1 (a := t-x) (b := p.2.1-x)
  have hR := positivePart_power_difference hp.1 hv hp.2.2 (a := x-t) (b := x-p.2.1)
  rw [show t-x-(p.2.1-x)=t-p.2.1 by ring] at hL
  rw [show x-t-(x-p.2.1)=p.2.1-t by ring,abs_sub_comm p.2.1 t] at hR
  unfold logDensity loss width shift shiftBound
  dsimp
  rw [show -log (p.2.2.1+p.2.2.2)-log (Gamma (1+1/p.1))-
      ((max (t-x) 0/p.2.2.1)^p.1+(max (x-t) 0/p.2.2.2)^p.1)-
      (-log (p.2.2.1+p.2.2.2)-log (Gamma (1+1/p.1))-
      ((max (p.2.1-x) 0/p.2.2.1)^p.1+(max (x-p.2.1) 0/p.2.2.2)^p.1)) =
      -(((max (t-x) 0/p.2.2.1)^p.1-(max (p.2.1-x) 0/p.2.2.1)^p.1)+
      ((max (x-t) 0/p.2.2.2)^p.1-(max (x-p.2.1) 0/p.2.2.2)^p.1)) by ring,abs_neg]
  exact (abs_add_le _ _).trans (add_le_add hL hR)

theorem law_shift_le {p : Parameter} (hp : p∈domain) (hv : p.1≤1) (t : ℝ) :
    law p≤ENNReal.ofReal (exp (shiftBound p t)) • law (shift p t) := by
  unfold law
  rw [← withDensity_smul _ (density_measurable (shift p t)).ennreal_ofReal]
  apply withDensity_mono
  filter_upwards [] with x
  have h := (abs_le.mp (contrast_bound hp hv t x)).1
  have he : logDensity x p ≤ shiftBound p t + logDensity x (shift p t) := by linarith
  have hh := exp_le_exp.mpr he
  rw [exp_add] at hh
  change ENNReal.ofReal (exp (logDensity x p))≤ENNReal.ofReal (exp (shiftBound p t))*
    ENNReal.ofReal (exp (logDensity x (shift p t)))
  rw [← ENNReal.ofReal_mul (exp_pos _).le]
  exact ENNReal.ofReal_le_ofReal hh

theorem shiftBound_continuousAt {p : Parameter} (hp : p∈domain) :
    Tendsto (shiftBound p) (𝓝 p.2.1) (𝓝 0) := by
  have h (w : ℝ) : Tendsto (fun t : ℝ ↦ (|t-p.2.1|/w)^p.1) (𝓝 p.2.1) (𝓝 0) := by
    have hc : ContinuousAt (fun t : ℝ ↦ |t-p.2.1|/w) p.2.1 :=
      ((continuous_id.sub continuous_const).abs.div_const w).continuousAt
    have hh := (continuous_rpow_const hp.1.le).continuousAt.comp hc
    simpa [Function.comp_def,zero_rpow hp.1.ne'] using hh.tendsto
  unfold shiftBound
  simpa only [zero_add] using (h p.2.2.1).add (h p.2.2.2)

noncomputable def joinInformation (p : Parameter) :=
  p.1^2/(p.2.2.1*p.2.2.2)*Gamma ((2*p.1-1)/p.1)/Gamma (1/p.1)

theorem score_shift_bounds {p : Parameter} (hp : p∈domain) (hv : 1/2<p.1)
    (hv1 : p.1≤1) (t : ℝ) :
    MemLp (joinScore (shift p t)) 2 (law p) ∧
    joinInformation p / exp (shiftBound p t) ≤
      ∫ x, joinScore (shift p t) x ^ 2 ∂law p ∧
    (∫ x, joinScore (shift p t) x ^ 2 ∂law p) ≤
      exp (shiftBound p t)*joinInformation p := by
  let q := shift p t
  have hq : q∈domain := hp
  have hqv : 1/2<q.1 := hv
  let C := exp (shiftBound p t)
  have hC : 0<C := exp_pos _
  have h1 : law p ≤ ENNReal.ofReal C • law q := law_shift_le hp hv1 t
  have h2 : law q ≤ ENNReal.ofReal C • law p := by
    have h := law_shift_le hq hv1 p.2.1
    simpa [q,C,shiftBound,shift,abs_sub_comm p.2.1 t] using h
  let F := joinScore q
  have hF := joinScore_memLp hq hqv
  have hF2 : Integrable (fun x ↦ F x^2) (law q) := hF.integrable_sq
  have hF2' : Integrable (fun x ↦ F x^2) (ENNReal.ofReal C • law q) :=
    (integrable_smul_measure (by simp [hC]) ENNReal.ofReal_ne_top).mpr hF2
  have hFp : Integrable (fun x ↦ F x^2) (law p) := hF2'.mono_measure h1
  have hFp' : Integrable (fun x ↦ F x^2) (ENNReal.ofReal C • law p) :=
    (integrable_smul_measure (by simp [hC]) ENNReal.ofReal_ne_top).mpr hFp
  have hM : MemLp F 2 (law p) :=
    (memLp_two_iff_integrable_sq (joinScore_measurable q).aestronglyMeasurable).mpr hFp
  have hI : (∫ x,F x^2 ∂law q)=joinInformation p := joinScore_information hq hqv
  have hu := integral_mono_measure h1 (ae_of_all _ fun x ↦ sq_nonneg (F x)) hF2'
  have hl := integral_mono_measure h2 (ae_of_all _ fun x ↦ sq_nonneg (F x)) hFp'
  rw [integral_smul_measure,ENNReal.toReal_ofReal hC.le,smul_eq_mul,hI] at hu
  rw [integral_smul_measure,ENNReal.toReal_ofReal hC.le,smul_eq_mul,hI] at hl
  exact ⟨hM,(div_le_iff₀ hC).mpr (by simpa only [mul_comm] using hl),hu⟩

theorem shifted_score_continuousAt {p : Parameter} (hp : p∈domain) {x : ℝ} (hx : x≠p.2.1) :
    ContinuousAt (fun t ↦ joinScore (shift p t) x) p.2.1 := by
  rcases lt_or_gt_of_ne hx with hl | hr
  · have hR : 0<(p.2.1-x)/p.2.2.1 := div_pos (sub_pos.mpr hl) hp.2.1
    have hc : ContinuousAt (fun t : ℝ ↦ ((t-x)/p.2.2.1)^(p.1-1)) p.2.1 :=
      ((continuous_id.sub continuous_const).div_const _).continuousAt.rpow_const (Or.inl hR.ne')
    apply (hc.const_mul (-(p.1/p.2.2.1))).congr_of_eventuallyEq
    filter_upwards [Ioi_mem_nhds hl] with t ht
    simp [joinScore,shift,show x<t from ht]
  · have hR : 0<(x-p.2.1)/p.2.2.2 := div_pos (sub_pos.mpr hr) hp.2.2
    have hc : ContinuousAt (fun t : ℝ ↦ ((x-t)/p.2.2.2)^(p.1-1)) p.2.1 :=
      ((continuous_const.sub continuous_id).div_const _).continuousAt.rpow_const (Or.inl hR.ne')
    apply (hc.const_mul (p.1/p.2.2.2)).congr_of_eventuallyEq
    filter_upwards [Iio_mem_nhds hr] with t ht
    simp [joinScore,shift,show t<x from ht,not_lt_of_ge ht.le]

theorem join_score_L2_continuous {p : Parameter} (hp : p∈domain)
    (hv : 1/2<p.1) (hv1 : p.1≤1) :
    Tendsto (fun t : ℝ ↦ ∫ x,(joinScore (shift p t) x-joinScore p x)^2 ∂law p)
      (𝓝 p.2.1) (𝓝 0) := by
  let := probability hp
  have hF (t : ℝ) := score_shift_bounds hp hv hv1 t
  have hC : Tendsto (fun t : ℝ ↦ exp (shiftBound p t)) (𝓝 p.2.1) (𝓝 1) := by
    simpa only [exp_zero,Function.comp_def] using continuous_exp.continuousAt.tendsto.comp (shiftBound_continuousAt hp)
  have hNorm : Tendsto (fun t : ℝ ↦ ∫ x,joinScore (shift p t) x^2 ∂law p)
      (𝓝 p.2.1) (𝓝 (joinInformation p)) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le'
      (by simpa only [div_eq_mul_inv,inv_one,mul_one] using (hC.inv₀ one_ne_zero).const_mul (joinInformation p))
      (by simpa only [one_mul] using hC.mul_const (joinInformation p))
      (Eventually.of_forall fun t ↦ (hF t).2.1) (Eventually.of_forall fun t ↦ (hF t).2.2)
  apply Chaining.l2_continuity_of_square_integrals _ _ (joinScore_memLp hp hv)
    (Eventually.of_forall fun t ↦ (hF t).1)
  · have hnull : law p {p.2.1}=0 := by
      unfold law
      rw [withDensity_apply _ (measurableSet_singleton _)]
      simp
    have hae : ∀ᵐ x ∂law p, x≠p.2.1 := by
      rw [ae_iff]
      simpa using hnull
    filter_upwards [hae] with x hx
    have h := (shifted_score_continuousAt hp hx).tendsto
    simpa only [shift_self] using h
  · rw [joinScore_information hp hv]
    exact hNorm

end Asymptotics.SgedSubunit
end
