module

public import Asymptotics.Families.FKMLGlobalUSC
public import Asymptotics.Families.FKMLGlobalRadial
public import Asymptotics.Families.FKMLGlobalAffinity
import all Asymptotics.Confine.AffinityWindow
import Asymptotics.Confine.Joint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform separation of compact FKML alternatives

Add the reciprocal true density as a measurable observation coordinate
to obtain measurable local suprema even at endpoint jumps. The bounded
true support makes a constant density envelope integrable there.

## Deviations
The true shapes are both strictly fractional.
-/

public section
noncomputable section
open Real Set MeasureTheory Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem true_positive (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∀ᵐ x ∂gapLaw t r, 0 < density x (trueParam t r) := by
  apply (ae_map_iff (measurable_gap t r).aemeasurable
    ((density_measurable (true_mem ht hr)) measurableSet_Ioi)).mpr
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  rw [← true_gap (by linarith [ht.1] : 0 < t), density_on (true_mem ht hr) hu]
  exact weight_pos (true_mem ht hr) hu

private def scaled (x : ℝ × ℝ) (q : Chart) := √(density x.1 q * |x.2|)

private def ratio (p q : Chart) (x : ℝ) := √(density x q / density x p)

private theorem ratio_eq {p : Chart} (hp : p ∈ domain) (x : ℝ) (q : Chart) :
    ratio p q x = scaled (x,(density x p)⁻¹) q := by
  simp [ratio,scaled,abs_of_nonneg (density_nonneg hp x),div_eq_mul_inv]

private theorem scaled_usc :
    UpperSemicontinuousOn (Function.uncurry scaled) (univ ×ˢ domain) := by
  let f (z : (ℝ × ℝ) × Chart) := density z.1.1 z.2
  have hf : UpperSemicontinuousOn f (univ ×ˢ domain) := by
    apply density_usc.comp (g := fun z : (ℝ × ℝ) × Chart ↦ (z.1.1, z.2))
    · fun_prop
    exact fun _ hz ↦ ⟨trivial,hz.2⟩
  refine Real.continuous_sqrt.comp_upperSemicontinuousOn
    (f := fun z ↦ f z * |z.1.2|) ?_ (fun _ _ h ↦ Real.sqrt_le_sqrt h)
  intro z hz c hc
  have h0 : ContinuousAt (fun b : ℝ ↦ b * |z.1.2|) (f z) := by fun_prop
  obtain ⟨l,u,hu,hs⟩ := mem_nhds_iff_exists_Ioo_subset.mp (h0 (Iio_mem_nhds hc))
  obtain ⟨b,hb,hbu⟩ := exists_between hu.2
  have hbc : b * |z.1.2| < c := hs ⟨hu.1.trans hb,hbu⟩
  have h : ContinuousAt (fun y : (ℝ × ℝ) × Chart ↦ b * |y.1.2|) z := by fun_prop
  filter_upwards [hf z hz b hb, mem_nhdsWithin_of_mem_nhds (h (Iio_mem_nhds hbc))]
    with y hy hy'
  exact lt_of_le_of_lt (mul_le_mul_of_nonneg_right hy.le (abs_nonneg _)) hy'

private theorem ratio_bound {p : Chart} (hp : p ∈ domain) {G : ℝ → ℝ}
    (hm : Measurable G) (hi : Integrable G)
    {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (he : ν = volume.withDensity (fun x ↦ ENNReal.ofReal (density x p))) :
    Integrable (fun x ↦ 1 + G x / density x p) (ν) := by
  apply (integrable_const 1).add
  have hf := density_measurable hp
  rw [he,integrable_withDensity_iff_integrable_smul' hf.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply hi.norm.mono' (hf.ennreal_ofReal.ennreal_toReal.smul (hm.div hf)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖(ENNReal.ofReal (density x p)).toReal • (G x / density x p)‖ ≤ ‖G x‖
  rw [ENNReal.toReal_ofReal (density_nonneg hp x),smul_eq_mul]
  by_cases h : density x p = 0
  · simp [h]
  · rw [mul_div_cancel₀ _ h]

theorem compact_exclusion (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (sample : IIDSample P (gapLaw t r)) {A : Set Chart}
    (hA : IsCompact A) (hs : A ⊆ domain) (hne : trueParam t r ∉ A) :
    ∃ δ > 0, Excludes P (extendedMeanGap sample
      (fun x ↦ log (density x (trueParam t r))) logE) A δ := by
  let p := trueParam t r
  have hp : p ∈ domain := true_mem ht hr
  have hm (q : Chart) (hq : q ∈ domain) : Measurable (ratio p q) :=
    ((density_measurable hq).div (density_measurable hp)).sqrt
  have ht' : ratio p p =ᵐ[gapLaw t r] fun _ ↦ 1 := by
    filter_upwards [true_positive ht hr] with x hx
    simp [ratio,p,hx.ne']
  have hInt : (∫ x, ratio p p x ∂gapLaw t r) = 1 := by
    rw [integral_congr_ae ht',integral_const,probReal_univ,one_smul]
  have hc : ContinuousOn (fun q : Chart ↦ q.1.2⁻¹) A :=
    (continuous_fst.snd.continuousOn).inv₀ (fun q hq ↦ (hs hq).1.ne')
  obtain ⟨C,hC⟩ := hA.exists_bound_of_continuousOn hc
  let G := (Ioo 0 (1 + t / r)).indicator (fun _ ↦ C)
  have hg : Measurable G := measurable_const.indicator measurableSet_Ioo
  have hi : Integrable G := (integrable_indicator_iff measurableSet_Ioo).mpr
    (integrableOn_const (measure_Ioo_lt_top.ne))
  have hu : ∀ᵐ x ∂gapLaw t r, x ∈ Ioo 0 (1 + t / r) := by
    apply (ae_map_iff (measurable_gap t r).aemeasurable measurableSet_Ioo).mpr
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    exact gap_inside (by linarith [ht.1]) (by linarith [hr.1]) hu
  have hU : UpperSemicontinuousOn (Function.uncurry scaled) (univ ×ˢ A) :=
    scaled_usc.mono (fun _ hz ↦ ⟨trivial,hs hz.2⟩)
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_usc sample (L := fun x q ↦ ratio p q x)
    hA Subset.rfl hne (hm p hp) (sqrtRatio_integrable ht hr hp)
    (fun q hq ↦ hm q (hs hq)) (fun q hq ↦ sqrtRatio_integrable ht hr (hs hq))
    (by
      intro x
      simp only [ratio_eq hp]
      exact hU.comp (g := fun q : Chart ↦ ((x,(density x p)⁻¹),q))
        (by fun_prop) (fun _ hq ↦ ⟨trivial,hq⟩))
    (by
      intro U ho
      simp only [ratio_eq hp]
      exact (measurable_sup_of_joint_usc hA hU U ho).comp
        (measurable_id.prodMk (density_measurable hp).inv))
    (by
      intro q _
      refine ⟨univ,_,isOpen_univ,mem_univ _,ratio_bound hp hg hi (gapLaw_eq ht hr),?_⟩
      filter_upwards [hu] with x hx z hz
      have hq := hs hz.1
      have hb : density x z ≤ G x := by
        rw [show G x = C from indicator_of_mem hx _]
        exact (density_scale hq x).trans ((le_abs_self _).trans (hC z hz.1))
      have h := div_le_div_of_nonneg_right hb (density_nonneg hp x)
      unfold ratio p
      have hh := Real.sq_sqrt (div_nonneg (density_nonneg hq x) (density_nonneg hp x))
      nlinarith [sq_nonneg (√(density x z / density x (trueParam t r)) - 1)])
    (fun q hq hn ↦ by rw [hInt]; exact strict_affinity ht hr (hs hq) hn)
  let T := fun x ↦ log (density x p)
  let L x q := T x+2*(ratio p q x-ratio p p x)
  have hLdom : ∀ᵐ x ∂gapLaw t r,∀ q∈A,logE x q≤(L x q:EReal) := by
    filter_upwards [true_positive ht hr,
      ht'] with x hx hr q hq
    have hqfit := hs hq
    by_cases h : density x q=0
    · simp [logE,AffinityWindow.logL,h]
    · have hpos := lt_of_le_of_ne' (density_nonneg hqfit x) h
      have hratio : ratio p q x=Real.exp ((Real.log (density x q)-Real.log (density x p))/2) := by
        unfold ratio
        rw [sqrt_eq_rpow,rpow_def_of_pos (div_pos hpos hx),Real.log_div hpos.ne' hx.ne']
        congr 1; ring
      change ratio p p x=1 at hr
      rw [logE,AffinityWindow.logL,ite_eq_right h,EReal.coe_le_coe_iff]
      dsimp [L]
      rw [hr,hratio]
      unfold T p
      linarith [Real.add_one_le_exp ((Real.log (density x q)-Real.log (density x p))/2)]
  have hF : Excludes P (fun n ω q ↦ empiricalMean sample T n ω-
      empiricalMean sample (fun x ↦ L x q) n ω) A (2*δ) := by
    obtain ⟨G,hG,hG'⟩ := hE
    refine ⟨G,hG,fun n ω hw q hq ↦ ?_⟩
    have h := hG' n ω hw q hq
    have he : empiricalMean sample (fun x ↦ L x q) n ω =
        empiricalMean sample T n ω+
        2*(empiricalMean sample (ratio p q) n ω-empiricalMean sample (ratio p p) n ω) := by
      simp only [empiricalMean,L,smul_eq_mul,Finset.sum_add_distrib,
        ← Finset.mul_sum,Finset.sum_sub_distrib]
      ring
    change 2*δ < empiricalMean sample T n ω-empiricalMean sample (fun x ↦ L x q) n ω
    rw [he]
    unfold meanGap at h
    linarith
  exact ⟨min (2*δ) (1/2),lt_min (by positivity) (by norm_num),
    hF.extended_of_dom sample hLdom⟩

end Asymptotics.FKMLGlobal
