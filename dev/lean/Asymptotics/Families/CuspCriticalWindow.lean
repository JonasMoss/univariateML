module

public import Asymptotics.Families.GedSubunitMoments
public import Asymptotics.Families.SgedSubunitMoments
public import Asymptotics.Families.CuspPowerIncrements
public import Asymptotics.Families.SgedPositiveShapeConsistency
public import Asymptotics.Families.CuspHellinger
import all Asymptotics.Families.CuspPowerIncrements
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false
public section
open Real MeasureTheory Set Filter Topology
open scoped ENNReal

namespace Asymptotics.Cusp

/-- On the bulk window h ≤ x, the squared critical power increment is
sandwiched by multiples of h²/x. Unlike the endpoint case the window
does not exclude observations crossing the join. -/
theorem critical_increment_bounds {h x : ℝ} (hh : 0 < h) (hx : h ≤ x) :
    h^2/(9*x) ≤ (sqrt (x+h)-sqrt x)^2 ∧
    (sqrt (x+h)-sqrt x)^2 ≤ h^2/(4*x) := by
  have hx0 := hh.trans_le hx
  have hs := sqrt_pos_of_pos hx0
  have ht := sqrt_pos_of_pos (show 0 < x+h by linarith)
  have hs2 := sq_sqrt hx0.le
  have ht2 := sq_sqrt (show 0 ≤ x+h by linarith)
  have hts := sqrt_le_sqrt (show x ≤ x+h by linarith)
  have hupper : sqrt (x+h) ≤ 2*sqrt x := by nlinarith
  have he : (sqrt (x+h)-sqrt x)*(sqrt (x+h)+sqrt x) = h := by nlinarith
  have hp : 0 < sqrt (x+h)+sqrt x := by positivity
  have hquot : sqrt (x+h)-sqrt x = h/(sqrt (x+h)+sqrt x) := (eq_div_iff hp.ne').mpr he
  have hd1 : 4*x ≤ (sqrt (x+h)+sqrt x)^2 := by nlinarith
  have hd2 : (sqrt (x+h)+sqrt x)^2 ≤ 9*x := by nlinarith
  rw [hquot,div_pow]
  exact ⟨div_le_div_of_nonneg_left (sq_nonneg h) (by positivity) hd2,
    div_le_div_of_nonneg_left (sq_nonneg h) (by positivity) hd1⟩

/-- Logarithmic critical variance on a single bulk window with a bounded
positive density. All constants are explicit; no asymptotic equivalence is
assumed. -/
theorem critical_window_bounds {f : ℝ → ℝ} (hf : Measurable f)
    {h δ c C : ℝ} (hh : 0 < h) (hδ : h ≤ δ) (hc : 0 ≤ c)
    (hb : ∀ x ∈ Ioc h δ, c ≤ f x ∧ f x ≤ C) :
    c*h^2/9 * log (δ/h) ≤
      (∫ x in Ioc h δ, f x*(sqrt (x+h)-sqrt x)^2) ∧
    (∫ x in Ioc h δ, f x*(sqrt (x+h)-sqrt x)^2) ≤
      C*h^2/4 * log (δ/h) := by
  have hi : IntegrableOn (fun x : ℝ ↦ x⁻¹) (Ioc h δ) := by
    have hi := (intervalIntegral.intervalIntegrable_rpow (μ:=volume) (a:=h) (b:=δ)
      (r:=(-1:ℝ)) (Or.inr (by rw [uIcc_of_le hδ]; exact fun hz ↦ hh.not_ge hz.1))).1
    simpa only [rpow_neg_one] using hi
  have hpoint (x : ℝ) (hx : x∈Ioc h δ) :
      c*h^2/9*x⁻¹ ≤ f x*(sqrt (x+h)-sqrt x)^2 ∧
      f x*(sqrt (x+h)-sqrt x)^2 ≤ C*h^2/4*x⁻¹ := by
    have hx0 := hh.trans hx.1
    have hB := critical_increment_bounds hh hx.1.le
    have hf0 := hc.trans (hb x hx).1
    have hC0 := hf0.trans (hb x hx).2
    constructor
    · calc
        _ = c*(h^2/(9*x)) := by field_simp
        _ ≤ c*(sqrt (x+h)-sqrt x)^2 := mul_le_mul_of_nonneg_left hB.1 hc
        _ ≤ _ := mul_le_mul_of_nonneg_right (hb x hx).1 (sq_nonneg _)
    · calc
        _ ≤ C*(sqrt (x+h)-sqrt x)^2 := mul_le_mul_of_nonneg_right (hb x hx).2 (sq_nonneg _)
        _ ≤ C*(h^2/(4*x)) := mul_le_mul_of_nonneg_left hB.2 hC0
        _ = _ := by field_simp
  have hj : IntegrableOn (fun x : ℝ ↦ f x*(sqrt (x+h)-sqrt x)^2) (Ioc h δ) := by
    apply (hi.const_mul (C*h^2/4)).mono (by fun_prop)
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
    rw [Real.norm_of_nonneg (mul_nonneg (hc.trans (hb x hx).1) (sq_nonneg _)),Real.norm_eq_abs]
    exact (hpoint x hx).2.trans (le_abs_self _)
  have hlog (K : ℝ) : (∫ x in Ioc h δ,K*x⁻¹) = K*log (δ/h) := by
    rw [← intervalIntegral.integral_of_le hδ,intervalIntegral.integral_const_mul,
      integral_inv_of_pos hh (hh.trans_le hδ)]
  rw [← hlog (c*h^2/9),← hlog (C*h^2/4)]
  constructor
  · apply integral_mono_ae (hi.const_mul _) hj
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
    exact (hpoint x hx).1
  · apply integral_mono_ae hj (hi.const_mul _)
    filter_upwards [ae_restrict_mem (μ:=volume) measurableSet_Ioc] with x hx
    exact (hpoint x hx).2

/-- A continuous positive weight supplies both sides of the window bound. -/
theorem exists_positive_window {f : ℝ → ℝ} (hf : Measurable f)
    (hc : ContinuousAt f 0) (h0 : 0 < f 0) :
    ∃ δ > 0, ∀ h, 0 < h → h ≤ δ →
      f 0/2*h^2/9 * log (δ/h) ≤
        (∫ x in Ioc h δ, f x*(sqrt (x+h)-sqrt x)^2) ∧
      (∫ x in Ioc h δ, f x*(sqrt (x+h)-sqrt x)^2) ≤
        (2*f 0)*h^2/4 * log (δ/h) := by
  have hn : ∀ᶠ x in 𝓝 0, f 0/2 < f x ∧ f x < 2*f 0 :=
    (hc.eventually (lt_mem_nhds (by linarith : f 0/2 < f 0))).and
      (hc.eventually (gt_mem_nhds (by linarith : f 0 < 2*f 0)))
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp hn
  refine ⟨r/2,by positivity,fun h hh hd ↦ ?_⟩
  apply critical_window_bounds hf hh hd (by positivity)
  intro x hx
  have hx0 := hh.trans hx.1
  have he := hball (show x ∈ Metric.ball 0 r by
    rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos hx0]
    linarith [hx.2])
  exact ⟨he.1.le,he.2.le⟩

/-- The near-cusp contribution is of size h²: a pointwise h bound
on the squared critical increment over a window of length 2h. -/
theorem critical_positive_increment_bound {h x : ℝ} (hh : 0<h) :
    (sqrt (max (x+h) 0)-sqrt (max x 0))^2 ≤ h := by
  have ha : 0≤max x 0 := le_max_right _ _
  have hb : 0≤max (x+h) 0 := le_max_right _ _
  have hab : max x 0≤max (x+h) 0 := max_le_max (by linarith) le_rfl
  have hab' : max (x+h) 0 ≤ max x 0+h := by
    apply max_le
    · linarith [le_max_left x 0]
    · linarith
  have hs := sqrt_le_sqrt hab
  have hsq := sq_sqrt ha
  have hsqt := sq_sqrt hb
  have hnon := mul_nonneg (sqrt_nonneg (max x 0)) (sub_nonneg.mpr hs)
  nlinarith

theorem critical_positive_abs_increment (s t : ℝ) :
    |sqrt (max s 0)-sqrt (max t 0)| ≤ sqrt |s-t| := by
  rcases lt_trichotomy s t with h|rfl|h
  · have hh := critical_positive_increment_bound (h:=t-s) (x:=s) (sub_pos.mpr h)
    rw [show s+(t-s)=t by ring] at hh
    rw [abs_sub_comm s t,abs_of_pos (sub_pos.mpr h),abs_sub_comm]
    have he := sqrt_le_sqrt hh
    rwa [sqrt_sq_eq_abs] at he
  · simp
  · have hh := critical_positive_increment_bound (h:=s-t) (x:=t) (sub_pos.mpr h)
    rw [show t+(s-t)=s by ring] at hh
    rw [abs_of_pos (sub_pos.mpr h)]
    have he := sqrt_le_sqrt hh
    rwa [sqrt_sq_eq_abs] at he

/-- A full upper second-moment bound for the positive-side critical
power increment under any bounded finite density. The logarithm comes
from the intermediate window, not from the crossing observations. -/
theorem critical_positive_weighted_upper {f : ℝ → ℝ} (hf : Integrable f)
    {C h : ℝ} (hf0 : ∀ x, 0≤f x) (hfC : ∀ x, f x≤C)
    (hh : 0<h) (hh1 : h≤1) :
    (∫ x,f x*(sqrt (max (x+h) 0)-sqrt (max x 0))^2) ≤
      2*C*h^2+C*h^2/4*log (1/h)+h^2/4*(∫ x,f x) := by
  let F := fun x : ℝ ↦ (sqrt (max (x+h) 0)-sqrt (max x 0))^2
  have hF : Continuous F :=
    ((continuous_sqrt.comp ((continuous_id.add continuous_const).max continuous_const)).sub
      (continuous_sqrt.comp (continuous_id.max continuous_const))).pow 2
  have hC : 0≤C := (hf0 0).trans (hfC 0)
  have hI : Integrable (fun x ↦ f x*F x) := by
    apply (hf.mul_const h).mono' (hf.aestronglyMeasurable.mul hF.aestronglyMeasurable)
    filter_upwards [] with x
    change ‖f x*F x‖ ≤ f x*h
    rw [Real.norm_of_nonneg (mul_nonneg (hf0 x) (sq_nonneg _))]
    exact mul_le_mul_of_nonneg_left (critical_positive_increment_bound hh) (hf0 x)
  have hmid : (∫ x in Ioc (-h) h, f x*F x) ≤ 2*C*h^2 := by
    have hb := integral_mono_ae (hI.integrableOn (s:=Ioc (-h) h))
      (integrable_const (C*h)) (ae_of_all _ fun x ↦
        calc
          f x*F x ≤ C*F x := mul_le_mul_of_nonneg_right (hfC x) (sq_nonneg _)
          _ ≤ C*h := mul_le_mul_of_nonneg_left (critical_positive_increment_bound hh) hC)
    rw [integral_const,smul_eq_mul,Measure.real,Measure.restrict_apply_univ,Real.volume_Ioc,
      ENNReal.toReal_ofReal (by linarith : 0≤h-(-h))] at hb
    convert hb using 1 <;> ring
  have hleft : (∫ x in Iic (-h), f x*F x)=0 := by
    calc
      _ = ∫ x in Iic (-h), (0:ℝ) := by
        apply setIntegral_congr_fun measurableSet_Iic
        intro x hx
        have hx' : x≤-h := hx
        simp [F,max_eq_right (show x+h≤0 by linarith),max_eq_right (show x≤0 by linarith)]
      _ = _ := by simp
  have hbulk : (∫ x in Ioc h 1, f x*F x) ≤ C*h^2/4*log (1/h) := by
    have hi : IntegrableOn (fun x : ℝ ↦ x⁻¹) (Ioc h 1) := by
      have hi := (intervalIntegral.intervalIntegrable_rpow (μ:=volume) (a:=h) (b:=1)
        (r:=(-1:ℝ)) (Or.inr (by rw [uIcc_of_le hh1]; exact fun hz ↦ hh.not_ge hz.1))).1
      simpa only [rpow_neg_one] using hi
    have hm := integral_mono_ae (hI.integrableOn (s:=Ioc h 1)) (hi.const_mul (C*h^2/4))
      (show ∀ᵐ x ∂volume.restrict (Ioc h (1:ℝ)), f x*F x ≤ C*h^2/4*x⁻¹ from by
        filter_upwards [ae_restrict_mem measurableSet_Ioc] with x hx
        have hx0 := hh.trans hx.1
        have hB := (critical_increment_bounds hh hx.1.le).2
        dsimp [F]
        rw [max_eq_left hx0.le,max_eq_left (by positivity : 0≤x+h)]
        calc
          _ ≤ C*(sqrt (x+h)-sqrt x)^2 := mul_le_mul_of_nonneg_right (hfC x) (sq_nonneg _)
          _ ≤ C*(h^2/(4*x)) := mul_le_mul_of_nonneg_left hB hC
          _ = _ := by field_simp)
    have he : (∫ x in Ioc h 1,C*h^2/4*x⁻¹) = C*h^2/4*log (1/h) := by
      rw [← intervalIntegral.integral_of_le hh1,intervalIntegral.integral_const_mul,
        integral_inv_of_pos hh one_pos]
    exact hm.trans_eq he
  have hfar : (∫ x in Ioi 1, f x*F x) ≤ h^2/4*(∫ x,f x) := by
    have hm := integral_mono_ae (hI.integrableOn (s:=Ioi 1))
      ((hf.const_mul (h^2/4)).integrableOn) (show ∀ᵐ x ∂volume.restrict (Ioi (1:ℝ)),
        f x*F x ≤ (h^2/4)*f x from by
          filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
          have hx0 : 0<x := zero_lt_one.trans hx
          dsimp [F]
          rw [max_eq_left hx0.le,max_eq_left (by positivity : 0≤x+h)]
          have hb := (critical_increment_bounds hh (hh1.trans hx.le)).2
          have hb' : (sqrt (x+h)-sqrt x)^2≤h^2/4 := hb.trans
            (div_le_div_of_nonneg_left (sq_nonneg h) (by norm_num) (by have hx1 : 1≤x := hx.le; linarith))
          nlinarith [mul_le_mul_of_nonneg_left hb' (hf0 x)])
    rw [integral_const_mul] at hm
    exact hm.trans (mul_le_mul_of_nonneg_left (setIntegral_le_integral hf (ae_of_all _ hf0)) (by positivity))
  have h1 : Iic (-h) ∪ Ioc (-h) h = Iic h := Iic_union_Ioc_eq_Iic (by linarith)
  have h2 : Iic h ∪ Ioc h 1 = Iic 1 := Iic_union_Ioc_eq_Iic hh1
  have hun : Iic (1:ℝ) ∪ Ioi 1 = univ := Iic_union_Ioi
  have hsplit : (∫ x,f x*F x) = (∫ x in Iic (-h),f x*F x) +
      (∫ x in Ioc (-h) h,f x*F x) + (∫ x in Ioc h 1,f x*F x) +
      ∫ x in Ioi 1,f x*F x := by
    have hd1 : Disjoint (Iic (-h)) (Ioc (-h) h) :=
      disjoint_left.mpr (fun x hx hy ↦ not_lt_of_ge hx hy.1)
    have hd2 : Disjoint (Iic h) (Ioc h (1:ℝ)) :=
      disjoint_left.mpr (fun x hx hy ↦ not_lt_of_ge hx hy.1)
    have hd3 : Disjoint (Iic (1:ℝ)) (Ioi 1) :=
      disjoint_left.mpr (fun x hx hy ↦ not_lt_of_ge hx hy)
    have he1 := setIntegral_union hd1 measurableSet_Ioc (hI.integrableOn (s:=Iic (-h)))
      (hI.integrableOn (s:=Ioc (-h) h))
    rw [h1] at he1
    have he2 := setIntegral_union hd2 measurableSet_Ioc (hI.integrableOn (s:=Iic h))
      (hI.integrableOn (s:=Ioc h 1))
    rw [h2,he1] at he2
    have he3 := setIntegral_union hd3 measurableSet_Ioi (hI.integrableOn (s:=Iic 1))
      (hI.integrableOn (s:=Ioi 1))
    rw [hun,Measure.restrict_univ,he2] at he3
    exact he3
  rw [hsplit,hleft]
  linarith

noncomputable def criticalKernel (a b x : ℝ) :=
  a*sqrt (max (-x) 0)+b*sqrt (max x 0)

theorem criticalKernel_abs_increment (a b s t : ℝ) :
    |criticalKernel a b s-criticalKernel a b t|≤(|a|+|b|)*sqrt |s-t| := by
  have h1 := critical_positive_abs_increment (-s) (-t)
  have h2 := critical_positive_abs_increment s t
  rw [neg_sub_neg,abs_sub_comm t s] at h1
  unfold criticalKernel
  rw [show a*sqrt (max (-s) 0)+b*sqrt (max s 0)-
      (a*sqrt (max (-t) 0)+b*sqrt (max t 0)) =
      a*(sqrt (max (-s) 0)-sqrt (max (-t) 0))+
      b*(sqrt (max s 0)-sqrt (max t 0)) by ring]
  refine (abs_add_le _ _).trans ?_
  simp only [abs_mul]
  rw [add_mul]
  exact add_le_add (mul_le_mul_of_nonneg_left h1 (abs_nonneg _))
    (mul_le_mul_of_nonneg_left h2 (abs_nonneg _))

/-- Both sides of the critical cusp satisfy a uniform logarithmic
second-moment upper bound. The density need not be symmetric. -/
theorem critical_twoPiece_weighted_upper {f : ℝ → ℝ} (hf : Integrable f)
    {C h : ℝ} (hf0 : ∀ x, 0≤f x) (hfC : ∀ x, f x≤C)
    (hh : 0<h) (hh1 : h≤1) (a b : ℝ) :
    Integrable (fun x ↦ f x*(criticalKernel a b (x+h)-criticalKernel a b x)^2) ∧
    (∫ x,f x*(criticalKernel a b (x+h)-criticalKernel a b x)^2) ≤
      2*(a^2+b^2)*(2*C*h^2+C*h^2/4*log (1/h)+h^2/4*(∫ x,f x)) := by
  let R (x : ℝ) := sqrt (max (x+h) 0)-sqrt (max x 0)
  let L (x : ℝ) := sqrt (max (-(x+h)) 0)-sqrt (max (-x) 0)
  let F (x : ℝ) := f x*(criticalKernel a b (x+h)-criticalKernel a b x)^2
  let B := 2*C*h^2+C*h^2/4*log (1/h)+h^2/4*(∫ x,f x)
  have hR : (∫ x,f x*(R x)^2) ≤ B := critical_positive_weighted_upper hf hf0 hfC hh hh1
  let g (x : ℝ) := f (-x-h)
  have hneg := Measure.measurePreserving_neg (volume : Measure ℝ)
  have hadd := measurePreserving_add_right (volume : Measure ℝ) (-h)
  have hg : Integrable g := by
    have hi := hneg.integrable_comp_of_integrable (hadd.integrable_comp_of_integrable hf)
    simpa [g,Function.comp_def,sub_eq_add_neg] using hi
  have hgInt : (∫ x,g x)=∫ x,f x := by
    have h1 := hneg.integral_comp (Homeomorph.neg ℝ).measurableEmbedding (fun x ↦ f (x-h))
    have h2 := hadd.integral_comp (Homeomorph.addRight (-h)).measurableEmbedding f
    change (∫ x,g x)=∫ x,f x
    exact h1.trans (by simpa [sub_eq_add_neg] using h2)
  have hL' := critical_positive_weighted_upper hg (fun x ↦ hf0 _) (fun x ↦ hfC _) hh hh1
  rw [hgInt] at hL'
  have hL : (∫ x,f x*(L x)^2)≤B := by
    let G := fun x ↦ f x*(L x)^2
    have h1 := hneg.integral_comp (Homeomorph.neg ℝ).measurableEmbedding (fun x ↦ G (x-h))
    have h2 := hadd.integral_comp (Homeomorph.addRight (-h)).measurableEmbedding G
    have htrans : (∫ x,G (-x-h))=∫ x,G x := h1.trans (by simpa [sub_eq_add_neg] using h2)
    have he (x : ℝ) : G (-x-h)=g x*(R x)^2 := by
      dsimp [G,g,L,R]
      rw [show -(-x-h+h)=x by ring,show -(-x-h)=x+h by ring]
      ring
    simp_rw [he] at htrans
    rw [← htrans]
    exact hL'
  have hRI : Integrable (fun x ↦ f x*(R x)^2) := by
    apply (hf.mul_const h).mono' (hf.aestronglyMeasurable.mul (by
      dsimp [R]; fun_prop))
    filter_upwards [] with x
    change ‖f x*(R x)^2‖≤f x*h
    rw [Real.norm_of_nonneg (mul_nonneg (hf0 x) (sq_nonneg _))]
    exact mul_le_mul_of_nonneg_left (critical_positive_increment_bound hh) (hf0 x)
  have hLI : Integrable (fun x ↦ f x*(L x)^2) := by
    apply (hf.mul_const h).mono' (hf.aestronglyMeasurable.mul (by
      dsimp [L]; fun_prop))
    filter_upwards [] with x
    change ‖f x*(L x)^2‖≤f x*h
    rw [Real.norm_of_nonneg (mul_nonneg (hf0 x) (sq_nonneg _))]
    apply mul_le_mul_of_nonneg_left _ (hf0 x)
    have he := critical_positive_increment_bound (x:= -x-h) hh
    rw [show -x-h+h= -x by ring] at he
    dsimp [L]
    rw [show -(x+h)= -x-h by ring]
    linarith [he]
  let H := fun x ↦ 2*(a^2*(f x*(L x)^2)+b^2*(f x*(R x)^2))
  have hHI : Integrable H := ((hLI.const_mul _).add (hRI.const_mul _)).const_mul _
  have hp (x : ℝ) : F x≤H x := by
    dsimp [F,H,criticalKernel,L,R]
    have h := sq_nonneg (a*(sqrt (max (-(x+h)) 0)-sqrt (max (-x) 0)) -
      b*(sqrt (max (x+h) 0)-sqrt (max x 0)))
    have h' := mul_nonneg (hf0 x) h
    nlinarith only [h']
  have hFI : Integrable F := by
    apply hHI.mono' (hf.aestronglyMeasurable.mul (by unfold criticalKernel; fun_prop))
    filter_upwards [] with x
    change ‖F x‖≤H x
    rw [show ‖F x‖=F x from Real.norm_of_nonneg (mul_nonneg (hf0 x) (sq_nonneg _))]
    exact hp x
  have he := integral_mono hFI hHI hp
  have hInt : (∫ x,H x)=2*(a^2*(∫ x,f x*(L x)^2)+b^2*(∫ x,f x*(R x)^2)) := by
    unfold H
    rw [integral_const_mul,integral_add (hLI.const_mul _) (hRI.const_mul _),
      integral_const_mul,integral_const_mul]
  rw [hInt] at he
  refine ⟨hFI,?_⟩
  calc
    _ ≤ _ := he
    _ ≤ 2*(a^2*B+b^2*B) := by gcongr
    _ = _ := by dsimp [B]; ring

theorem criticalKernel_eq_twoPiece (a b x : ℝ) :
    criticalKernel a b x = twoPiecePower (1/2) a b x := by
  unfold criticalKernel twoPiecePower positivePower
  simp only [sqrt_eq_rpow]

/-- Combining the two windows, after an arbitrary translation of the
alternate join, gives the full critical increment bound. -/
theorem critical_translated_upper {f : ℝ → ℝ} (hf : Integrable f)
    {C h : ℝ} (hf0 : ∀ x, 0≤f x) (hfC : ∀ x, f x≤C)
    (hh : 0<h) (hh1 : h≤1) (a b t : ℝ) :
    Integrable (fun x ↦ f x*(criticalKernel a b (x-t+h)-criticalKernel a b (x-t))^2) ∧
    (∫ x,f x*(criticalKernel a b (x-t+h)-criticalKernel a b (x-t))^2) ≤
      2*(a^2+b^2)*(2*C*h^2+C*h^2/4*log (1/h)+h^2/4*(∫ x,f x)) := by
  let F := fun x ↦ f x*(criticalKernel a b (x-t+h)-criticalKernel a b (x-t))^2
  let g := fun x ↦ f (x+t)
  have ht := measurePreserving_add_right (volume : Measure ℝ) t
  have hg : Integrable g := by
    simpa [g,Function.comp_def] using ht.integrable_comp_of_integrable hf
  have hgi : (∫ x,g x)=∫ x,f x :=
    ht.integral_comp (Homeomorph.addRight t).measurableEmbedding f
  have hbound := critical_twoPiece_weighted_upper hg (fun x ↦ hf0 _) (fun x ↦ hfC _) hh hh1 a b
  have he (x : ℝ) : F (x+t)=g x*(criticalKernel a b (x+h)-criticalKernel a b x)^2 := by
    simp [F,g]
  have hI : Integrable (fun x ↦ F (x+t)) := by simpa only [he] using hbound.1
  have hI' : Integrable F := by
    have hi := (measurePreserving_add_right (volume : Measure ℝ) (-t)).integrable_comp_of_integrable hI
    simpa [Function.comp_def] using hi
  refine ⟨hI',?_⟩
  have htrans : (∫ x,F (x+t))=∫ x,F x :=
    ht.integral_comp (Homeomorph.addRight t).measurableEmbedding F
  rw [← htrans]
  simp_rw [he]
  rw [hgi] at hbound
  exact hbound.2

/-- A logarithmic lower moment from a single window adjacent to the
true join. The actual contrast can have any form outside this window. -/
theorem critical_lower_of_right {f : ℝ → ℝ} (hf : Measurable f)
    (hf0 : ∀ x, 0≤f x) {m w : ℝ} (hfm : 0<f m)
    (hfc : ContinuousAt f m) (hw : 0<w) (D : ℝ → ℝ → ℝ)
    (hD : ∀ h>0, h≤1 → Integrable (fun x ↦ f x*(D h x)^2))
    (hlocal : ∀ h>0, ∀ x>0, D h (m+x)=-(sqrt (x+h)-sqrt x)/sqrt w) :
    ∃ δ>0, ∀ h>0, h≤δ →
      f m/(18*w)*h^2*log (δ/h) ≤ ∫ x,f x*(D h x)^2 := by
  let g : ℝ → ℝ := fun x ↦ f (m+x)
  have hgc : ContinuousAt g 0 := by
    have h : ContinuousAt (fun x : ℝ ↦ m+x) 0 := continuous_const.add continuous_id |>.continuousAt
    have h' : ContinuousAt f ((fun x : ℝ ↦ m+x) 0) := by simpa using hfc
    exact h'.comp h
  have hgm : Measurable g := hf.comp (by fun_prop)
  have hg0 : 0<g 0 := by simpa [g] using hfm
  obtain ⟨d,hd,hwin⟩ := exists_positive_window hgm hgc hg0
  let δ := min d 1
  have hδ : 0<δ := lt_min hd one_pos
  refine ⟨δ,hδ,?_⟩
  intro h hh hhδ
  have hi := hD h hh (hhδ.trans (min_le_right _ _))
  let F := fun x ↦ f x*(D h x)^2
  have htrans := measurePreserving_add_right (volume : Measure ℝ) m
  have hshift : Integrable (fun x ↦ F (m+x)) := by
    simpa [Function.comp_def,add_comm] using htrans.integrable_comp_of_integrable hi
  have he (x : ℝ) (hx : x∈Ioc h d) :
      F (m+x) = g x*(sqrt (x+h)-sqrt x)^2/w := by
    dsimp [F,g]
    rw [hlocal h hh x (hh.trans hx.1),div_pow,neg_sq,sq_sqrt hw.le]
    ring
  have hwin' := (hwin h hh (hhδ.trans (min_le_left _ _))).1
  have hlower : f m/(18*w)*h^2*log (δ/h) ≤ f m/(18*w)*h^2*log (d/h) := by
    apply mul_le_mul_of_nonneg_left _
      (mul_nonneg (div_nonneg hfm.le (by positivity)) (sq_nonneg _))
    exact log_le_log (div_pos hδ hh) (div_le_div_of_nonneg_right (min_le_left _ _) hh.le)
  refine hlower.trans ?_
  calc
    _ = (g 0/2*h^2/9*log (d/h))/w := by simp [g]; ring
    _ ≤ (∫ x in Ioc h d,g x*(sqrt (x+h)-sqrt x)^2)/w :=
      div_le_div_of_nonneg_right hwin' hw.le
    _ = ∫ x in Ioc h d,F (m+x) := by
      rw [← integral_div]
      exact setIntegral_congr_fun measurableSet_Ioc (fun x hx ↦ (he x hx).symm)
    _ ≤ ∫ x,F (m+x) := setIntegral_le_integral hshift (ae_of_all _ fun x ↦ mul_nonneg (hf0 _) (sq_nonneg _))
    _ = _ := by simpa [add_comm] using htrans.integral_comp (Homeomorph.addRight m).measurableEmbedding F

end Asymptotics.Cusp

namespace Asymptotics.GedSubunit

/-- Exact critical location contrast at observations to the right of both
joins; this identifies the factor multiplying the universal window. -/
theorem critical_right_contrast {p : Parameter} (hp : p ∈ domain)
    (hv : p.2.2 = 1/2) {h x : ℝ} (hh : 0 < h) (hx : 0 < x) :
    logDensity (p.1+x) (p.1-h,p.2.1,p.2.2) - logDensity (p.1+x) p =
      -(sqrt (x+h)-sqrt x)/sqrt p.2.1 := by
  change -log (2*p.2.1*Gamma (1+1/p.2.2)) -
    (|p.1+x-(p.1-h)|/p.2.1)^p.2.2 -
    (-log (2*p.2.1*Gamma (1+1/p.2.2))-(|p.1+x-p.1|/p.2.1)^p.2.2) = _
  rw [show p.1+x-(p.1-h)=x+h by ring,add_sub_cancel_left,
    abs_of_pos (by positivity : 0<x+h),abs_of_pos hx,hv,← sqrt_eq_rpow,← sqrt_eq_rpow,
    sqrt_div (by positivity : 0≤x+h),sqrt_div hx.le]
  ring

/-- Actual GED critical contrast: full-window upper moment, with no
restriction on the alternate locations other than their distance. -/
theorem critical_location_increment {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2)
    :
    ∃ K>0, ∀ s t : ℝ, s<t → t-s≤1 → MemLp (fun x ↦ logDensity x (s,p.2.1,p.2.2)-logDensity x (t,p.2.1,p.2.2)) 2 (law p) ∧
      (∫ x, (logDensity x (s,p.2.1,p.2.2)-logDensity x (t,p.2.1,p.2.2))^2 ∂law p) ≤
        K*(t-s)^2*(1+log (1/(t-s))) := by
  let a := p.2.1^(-p.2.2)
  let C := (2*p.2.1*Gamma (1+1/p.2.2))⁻¹
  let F := Cusp.criticalKernel a a
  let K := 2*(a^2+a^2)*(2*C+C/4+1/4)
  have hC : 0<C := (exp_pos _).trans_le (density_bound_subunit hp p.1)
  have ha : 0<a := rpow_pos_of_pos hp.1 _
  have hK : 0<K := by dsimp [K]; positivity
  refine ⟨K,hK,?_⟩
  intro s t hst hd
  have hw := Cusp.critical_translated_upper
    (Integrable.of_integral_ne_zero ((integral_density hp).trans_ne one_ne_zero))
    (fun x ↦ (exp_pos _).le) (density_bound_subunit hp)
    (sub_pos.mpr hst) hd a a t
  let D := fun x ↦ logDensity x (s,p.2.1,p.2.2)-logDensity x (t,p.2.1,p.2.2)
  have he (x : ℝ) : D x^2 = (F (x-t+(t-s))-F (x-t))^2 := by
    dsimp [D]
    rw [logDensity_twoPiece hp,logDensity_twoPiece hp,show x-t+(t-s)=x-s by ring]
    dsimp [F,a]
    rw [Cusp.criticalKernel_eq_twoPiece,Cusp.criticalKernel_eq_twoPiece,hv]
    ring
  have hden (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
    ENNReal.toReal_ofReal (exp_pos _).le
  have hi : Integrable (fun x ↦ D x^2) (law p) := by
    unfold law Ged.law
    rw [integrable_withDensity_iff_integrable_smul' (measurable_density p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [hden,smul_eq_mul,he]
    exact hw.1
  refine ⟨(memLp_two_iff_integrable_sq ((measurable_logDensity _).sub
    (measurable_logDensity _)).aestronglyMeasurable).mpr hi,?_⟩
  change (∫ x,D x^2 ∂law p) ≤ _
  unfold law Ged.law
  rw [integral_withDensity_eq_integral_toReal_smul (measurable_density p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [hden,smul_eq_mul,he]
  refine hw.2.trans ?_
  rw [integral_density hp]
  have hl : 0≤log (1/(t-s)) := log_nonneg ((one_le_div (sub_pos.mpr hst)).mpr hd)
  have hinner : 2*C*(t-s)^2+C*(t-s)^2/4*log (1/(t-s))+(t-s)^2/4*1 ≤
      (2*C+C/4+1/4)*(t-s)^2*(1+log (1/(t-s))) := by
    nlinarith only [mul_nonneg (sq_nonneg (t-s)) hl,
      mul_nonneg (mul_nonneg hC.le (sq_nonneg (t-s))) hl,
      mul_nonneg hC.le (sq_nonneg (t-s))]
  calc
    _ ≤ 2*(a^2+a^2)*((2*C+C/4+1/4)*(t-s)^2*(1+log (1/(t-s)))) :=
      mul_le_mul_of_nonneg_left hinner (by positivity)
    _ = _ := by dsimp [K]; ring

/-- Actual lower critical log-contrast moment for a left displacement. -/
theorem critical_location_lower {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2) :
    ∃ δ>0, ∀ h>0, h≤δ →
      density p p.1/(18*p.2.1)*h^2*log (δ/h) ≤
        ∫ x,(logDensity x (p.1-h,p.2.1,p.2.2)-logDensity x p)^2 ∂law p := by
  let D (h x : ℝ) := logDensity x (p.1-h,p.2.1,p.2.2)-logDensity x p
  obtain ⟨K,hK,hinc⟩ := critical_location_increment hp hv
  have hden (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
    ENNReal.toReal_ofReal (exp_pos _).le
  have hD (h : ℝ) (hh : 0<h) (hd : h≤1) : Integrable (fun x ↦ density p x*(D h x)^2) := by
    have hi := (hinc (p.1-h) p.1 (by linarith) (by linarith)).1.integrable_sq
    unfold law Ged.law at hi
    rw [integrable_withDensity_iff_integrable_smul' (measurable_density p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi
    simpa only [hden,smul_eq_mul,D] using hi
  obtain ⟨δ,hδ,hlo⟩ := Cusp.critical_lower_of_right (measurable_density p)
    (fun x ↦ (exp_pos _).le) (exp_pos _) (continuous_exp.comp (continuous_logDensity_obs hp)).continuousAt
    hp.1 D hD (fun h hh x hx ↦ critical_right_contrast hp hv hh hx)
  refine ⟨δ,hδ,fun h hh hd ↦ ?_⟩
  unfold law Ged.law
  rw [integral_withDensity_eq_integral_toReal_smul (measurable_density p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simpa only [hden,smul_eq_mul,D] using hlo h hh hd

theorem logDensity_reflected (p : Parameter) (x : ℝ) :
    logDensity x (-p.1,p.2.1,p.2.2)=logDensity (-x) p := by
  change -log (2*p.2.1*Gamma (1+1/p.2.2))-(|x- -p.1|/p.2.1)^p.2.2 =
    -log (2*p.2.1*Gamma (1+1/p.2.2))-(|-x-p.1|/p.2.1)^p.2.2
  rw [show -x-p.1= -(x- -p.1) by ring,abs_neg]

theorem critical_location_lower_right {p : Parameter} (hp : p∈domain) (hv : p.2.2=1/2) :
    ∃ δ>0, ∀ h>0, h≤δ →
      density p p.1/(18*p.2.1)*h^2*log (δ/h) ≤
        ∫ x,(logDensity x (p.1+h,p.2.1,p.2.2)-logDensity x p)^2 ∂law p := by
  let q : Parameter := (-p.1,p.2.1,p.2.2)
  have hq : q∈domain := hp
  obtain ⟨δ,hδ,hlo⟩ := critical_location_lower hq hv
  refine ⟨δ,hδ,?_⟩
  intro h hh hd
  have hL := hlo h hh hd
  have hD (x : ℝ) : density q x=density p (-x) := congrArg exp (logDensity_reflected p x)
  have he (x : ℝ) : logDensity x (q.1-h,q.2.1,q.2.2) =
      logDensity (-x) (p.1+h,p.2.1,p.2.2) := by
    have h' := logDensity_reflected (p.1+h,p.2.1,p.2.2) x
    change logDensity x (-(p.1+h),p.2.1,p.2.2)=_ at h'
    rw [neg_add] at h'
    exact h'
  have h0 : density q q.1=density p p.1 := by
    rw [hD]; simp [q]
  rw [h0] at hL
  have hden (r : Parameter) (x : ℝ) : (ENNReal.ofReal (density r x)).toReal=density r x :=
    ENNReal.toReal_ofReal (exp_pos _).le
  unfold law Ged.law at hL ⊢
  rw [integral_withDensity_eq_integral_toReal_smul (measurable_density q).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hL
  rw [integral_withDensity_eq_integral_toReal_smul (measurable_density p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [hden,smul_eq_mul] at hL ⊢
  simp_rw [hD,he,show ∀ x, logDensity x q=logDensity (-x) p from logDensity_reflected p] at hL
  let F := fun x ↦ density p x*(logDensity x (p.1+h,p.2.1,p.2.2)-logDensity x p)^2
  have ht := (Measure.measurePreserving_neg (volume : Measure ℝ)).integral_comp
    (Homeomorph.neg ℝ).measurableEmbedding F
  change (∫ x,F (-x))=∫ x,F x at ht
  change _≤∫ x,F (-x) at hL
  exact hL.trans_eq ht

end Asymptotics.GedSubunit

namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter logDensity loss width density law density_measurable density_pos logDensity_measurable)

/-- The same critical window applies to the right side of a skew kernel,
but the factor is its right width, not the reported standard deviation. -/
theorem critical_right_contrast {p : Parameter} (hp : p ∈ domain)
    (hv : p.1 = 1/2) {h x : ℝ} (hh : 0 < h) (hx : 0 < x) :
    logDensity (p.2.1+x) (p.1,p.2.1-h,p.2.2.1,p.2.2.2) -
      logDensity (p.2.1+x) p =
      -(sqrt (x+h)-sqrt x)/sqrt p.2.2.2 := by
  let q : Parameter := (p.1,p.2.1-h,p.2.2.1,p.2.2.2)
  have hq : q ∈ domain := hp
  change logDensity (p.2.1+x) q - logDensity (p.2.1+x) p = _
  unfold logDensity
  rw [loss_right hq (by dsimp [q]; linarith),loss_right hp (by linarith)]
  change -log (width p)-log (Gamma (1+1/p.1)) -
    ((p.2.1+x-(p.2.1-h))/p.2.2.2)^p.1 -
    (-log (width p)-log (Gamma (1+1/p.1))-((p.2.1+x-p.2.1)/p.2.2.2)^p.1) = _
  rw [show p.2.1+x-(p.2.1-h)=x+h by ring,add_sub_cancel_left,hv,← sqrt_eq_rpow,← sqrt_eq_rpow,
    sqrt_div (by positivity : 0≤x+h),sqrt_div hx.le]
  ring

/-- Actual SGED critical contrast: full-window upper moment, with no
restriction on the alternate locations other than their distance. -/
theorem critical_join_increment {p : Parameter} (hp : p∈domain) (hv : p.1=1/2)
    :
    ∃ K>0, ∀ s t : ℝ, s<t → t-s≤1 → MemLp (fun x ↦ logDensity x (p.1,s,p.2.2.1,p.2.2.2)-logDensity x (p.1,t,p.2.2.1,p.2.2.2)) 2 (law p) ∧
      (∫ x, (logDensity x (p.1,s,p.2.2.1,p.2.2.2)-logDensity x (p.1,t,p.2.2.1,p.2.2.2))^2 ∂law p) ≤
        K*(t-s)^2*(1+log (1/(t-s))) := by
  let a := p.2.2.1^(-p.1)
  let b := p.2.2.2^(-p.1)
  let C := (width p*Gamma (1+1/p.1))⁻¹
  let F := Cusp.criticalKernel a b
  let K := 2*(a^2+b^2)*(2*C+C/4+1/4)
  have hC : 0<C := (density_pos p p.2.1).trans_le (density_upper hp p.2.1)
  have ha : 0<a := rpow_pos_of_pos hp.2.1 _
  have hb : 0<b := rpow_pos_of_pos hp.2.2 _
  have hK : 0<K := by dsimp [K]; positivity
  refine ⟨K,hK,?_⟩
  intro s t hst hd
  have hw := Cusp.critical_translated_upper
    (Integrable.of_integral_ne_zero ((integral_density hp).trans_ne one_ne_zero))
    (fun x ↦ (density_pos p x).le) (density_upper hp)
    (sub_pos.mpr hst) hd a b t
  let D := fun x ↦ logDensity x (p.1,s,p.2.2.1,p.2.2.2)-logDensity x (p.1,t,p.2.2.1,p.2.2.2)
  have he (x : ℝ) : D x^2 = (F (x-t+(t-s))-F (x-t))^2 := by
    dsimp [D]
    rw [logDensity_twoPiece hp,logDensity_twoPiece hp,show x-t+(t-s)=x-s by ring]
    dsimp [F,a,b]
    rw [Cusp.criticalKernel_eq_twoPiece,Cusp.criticalKernel_eq_twoPiece,hv]
    ring
  have hden (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
    ENNReal.toReal_ofReal (density_pos p x).le
  have hi : Integrable (fun x ↦ D x^2) (law p) := by
    unfold law
    rw [integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [hden,smul_eq_mul,he]
    exact hw.1
  refine ⟨(memLp_two_iff_integrable_sq ((logDensity_measurable _).sub
    (logDensity_measurable _)).aestronglyMeasurable).mpr hi,?_⟩
  change (∫ x,D x^2 ∂law p) ≤ _
  unfold law
  rw [integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [hden,smul_eq_mul,he]
  refine hw.2.trans ?_
  rw [integral_density hp]
  have hl : 0≤log (1/(t-s)) := log_nonneg ((one_le_div (sub_pos.mpr hst)).mpr hd)
  have hinner : 2*C*(t-s)^2+C*(t-s)^2/4*log (1/(t-s))+(t-s)^2/4*1 ≤
      (2*C+C/4+1/4)*(t-s)^2*(1+log (1/(t-s))) := by
    nlinarith only [mul_nonneg (sq_nonneg (t-s)) hl,
      mul_nonneg (mul_nonneg hC.le (sq_nonneg (t-s))) hl,
      mul_nonneg hC.le (sq_nonneg (t-s))]
  calc
    _ ≤ 2*(a^2+b^2)*((2*C+C/4+1/4)*(t-s)^2*(1+log (1/(t-s)))) :=
      mul_le_mul_of_nonneg_left hinner (by positivity)
    _ = _ := by dsimp [K]; ring

/-- Actual lower critical log-contrast moment for a left displacement. -/
theorem critical_join_lower {p : Parameter} (hp : p∈domain) (hv : p.1=1/2) :
    ∃ δ>0, ∀ h>0, h≤δ →
      density p p.2.1/(18*p.2.2.2)*h^2*log (δ/h) ≤
        ∫ x,(logDensity x (p.1,p.2.1-h,p.2.2.1,p.2.2.2)-logDensity x p)^2 ∂law p := by
  let D (h x : ℝ) := logDensity x (p.1,p.2.1-h,p.2.2.1,p.2.2.2)-logDensity x p
  obtain ⟨K,hK,hinc⟩ := critical_join_increment hp hv
  have hden (x : ℝ) : (ENNReal.ofReal (density p x)).toReal = density p x :=
    ENNReal.toReal_ofReal (density_pos p x).le
  have hD (h : ℝ) (hh : 0<h) (hd : h≤1) : Integrable (fun x ↦ density p x*(D h x)^2) := by
    have hi := (hinc (p.2.1-h) p.2.1 (by linarith) (by linarith)).1.integrable_sq
    unfold law at hi
    rw [integrable_withDensity_iff_integrable_smul' (density_measurable p).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi
    simpa only [hden,smul_eq_mul,D] using hi
  obtain ⟨δ,hδ,hlo⟩ := Cusp.critical_lower_of_right (density_measurable p)
    (fun x ↦ (density_pos p x).le) (density_pos p _) (continuous_exp.comp (continuous_logDensity_obs hp)).continuousAt
    hp.2.2 D hD (fun h hh x hx ↦ critical_right_contrast hp hv hh hx)
  refine ⟨δ,hδ,fun h hh hd ↦ ?_⟩
  unfold law
  rw [integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simpa only [hden,smul_eq_mul,D] using hlo h hh hd

theorem logDensity_reflected (p : Parameter) (x : ℝ) :
    logDensity x (p.1,-p.2.1,p.2.2.2,p.2.2.1)=logDensity (-x) p :=
  exp_injective (density_reflected p x)

theorem critical_join_lower_right {p : Parameter} (hp : p∈domain) (hv : p.1=1/2) :
    ∃ δ>0, ∀ h>0, h≤δ →
      density p p.2.1/(18*p.2.2.1)*h^2*log (δ/h) ≤
        ∫ x,(logDensity x (p.1,p.2.1+h,p.2.2.1,p.2.2.2)-logDensity x p)^2 ∂law p := by
  let q : Parameter := (p.1,-p.2.1,p.2.2.2,p.2.2.1)
  have hq : q∈domain := ⟨hp.1,hp.2.2,hp.2.1⟩
  obtain ⟨δ,hδ,hlo⟩ := critical_join_lower hq hv
  refine ⟨δ,hδ,?_⟩
  intro h hh hd
  have hL := hlo h hh hd
  have hD (x : ℝ) : density q x=density p (-x) := density_reflected p x
  have he (x : ℝ) : logDensity x (q.1,q.2.1-h,q.2.2.1,q.2.2.2) =
      logDensity (-x) (p.1,p.2.1+h,p.2.2.1,p.2.2.2) := by
    have h' := logDensity_reflected (p.1,p.2.1+h,p.2.2.1,p.2.2.2) x
    change logDensity x (p.1,-(p.2.1+h),p.2.2.2,p.2.2.1)=_ at h'
    rw [neg_add] at h'
    exact h'
  have h0 : density q q.2.1=density p p.2.1 := by rw [hD]; simp [q]
  rw [h0] at hL
  have hden (r : Parameter) (x : ℝ) : (ENNReal.ofReal (density r x)).toReal=density r x :=
    ENNReal.toReal_ofReal (density_pos r x).le
  unfold law at hL ⊢
  rw [integral_withDensity_eq_integral_toReal_smul (density_measurable q).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hL
  rw [integral_withDensity_eq_integral_toReal_smul (density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [hden,smul_eq_mul] at hL ⊢
  simp_rw [hD,he,show ∀ x, logDensity x q=logDensity (-x) p from logDensity_reflected p] at hL
  let F := fun x ↦ density p x*(logDensity x (p.1,p.2.1+h,p.2.2.1,p.2.2.2)-logDensity x p)^2
  have ht := (Measure.measurePreserving_neg (volume : Measure ℝ)).integral_comp
    (Homeomorph.neg ℝ).measurableEmbedding F
  change (∫ x,F (-x))=∫ x,F x at ht
  change _≤∫ x,F (-x) at hL
  exact hL.trans_eq ht

end Asymptotics.SgedSubunit
end
