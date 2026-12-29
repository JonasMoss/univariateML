module

public import Asymptotics.Families.FKMLContactTripleExpansion
public import Asymptotics.Families.FKMLContactTripleCost
public import Asymptotics.Families.FKMLContactGapTripleJoint
public import Asymptotics.Families.FKMLContactGapTripleReady
public import Asymptotics.Families.FKMLContactGapTripleSupport
public import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint global fit of location, scale and the regular opposite shape

Issue #142. On the pinned slice the scale and shape fit is asymptotically
the information projection of the two regular scores.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact
open Triple

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2)) {Q : ℕ → Ω → Chart}

include ht in
theorem regular_triple_error (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t locScaleOpposite Q) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ) • fitStep t (Q n w) -
      optimum t (normalizedScore s (pairScore t) n w)) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hl := ((moments ht).clt s).continuous_comp (continuous_optimum t)
  have hg := gap_limit s ⟨ht.1,by linarith [ht.2]⟩
  let X (n : ℕ) (w : Ω) := √(n:ℝ) • fitStep t (Q n w)
  have hX (n : ℕ) : AEMeasurable (X n) P :=
    (aemeasurable_const (b:=√(n:ℝ))).smul ((continuous_fitStep t).measurable.comp_aemeasurable (hm n))
  obtain ⟨k,hk,hgrowth⟩ := optimum_growth (moments ht)
  apply tendsto_of_relative_growth (x:=X) hk (boundedInProbability_of_limit hl)
  intro R hR ε he
  apply highProbability_of_bounded (boundedInProbability_of_limit hg)
  intro B hB
  let D := max R B
  have hD : 0 < D := lt_max_of_lt_left hR
  let η := ε/(2+R^2)
  have hη : 0 < η := by unfold η; positivity
  have hη₁ : η ≤ ε := div_le_self he.le (by nlinarith [sq_nonneg R])
  have hη₂ : η*(2+R^2) = ε := div_mul_cancel₀ _ (by positivity)
  obtain ⟨a,ha,hA⟩ := Triple.expansion s ht hD hη
  obtain ⟨b,hb,hC⟩ := shifted_cost s ht hD hη
  let δ := min a b
  have hδ := lt_min ha hb
  have hlim : Tendsto (fun n : ℕ ↦ R/√(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  refine highProbability_of_ae_imp (Triple.trial_support s ht hR) ?_ ?_
  · intro n
    have hY := hl.forall_aemeasurable n
    have hx := hX n
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le (hg.forall_aemeasurable n).norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le hY.norm aemeasurable_const).compl.union
        (nullMeasurableSet_le (by fun_prop) (by fun_prop)))
  filter_upwards [fit_ready s ht h,fit_step_zero s ht h,h,sample_interior s,hA,hC]
    with w hw hl' hf hp hA' hC'
  have hc := Metric.tendsto_nhds.mp hl' δ hδ
  filter_upwards [eventually_ge_atTop 3,hw,hc,hA',hC',trial_ready ht R,
    hlim.eventually_lt_const hδ] with n hn hready hd hA'' hC'' ht' he' hs hgap hv
  obtain ⟨⟨u,hu⟩,hs⟩ := hs
  obtain ⟨hpin,hlt,hdom⟩ := hready
  have hn' : 0 < n := by omega
  have hn0 : 0 < (n:ℝ) := by positivity
  let Z := normalizedScore s (pairScore t) n w
  let v := optimum t Z
  let d := fitStep t (Q n w)
  let e := (√(n:ℝ))⁻¹ • v
  let m := sampleMin (leftGaps s 1 t) n w
  change ‖v‖ ≤ R at hv
  rw [norm_eq_abs] at hgap
  have hm' : m ∈ Icc 0 (D/(n:ℝ)) :=
    ⟨loc_scale_min_nonneg s ⟨ht.1,by linarith [ht.2]⟩ hn',
      (le_div_iff₀ hn0).mpr (by rw [mul_comm];exact (le_abs_self _).trans (hgap.trans (le_max_right _ _)))⟩
  rw [dist_zero_right] at hd
  obtain ⟨hd₁,hd₂⟩ := lt_min_iff.mp hd
  have he₀ : ‖e‖ ≤ R/√(n:ℝ) := by
    unfold e
    rw [norm_smul,norm_inv,norm_eq_abs,abs_of_nonneg (sqrt_nonneg _),
      inv_mul_eq_div]
    exact div_le_div_of_nonneg_right hv (by positivity)
  obtain ⟨he₁,he₂⟩ := lt_min_iff.mp (he₀.trans_lt he')
  have htrial := ht' v hv (optimum_feasible (moments ht) Z)
  obtain ⟨hz,hpos⟩ := hs u hu e he₀ htrial
  have hfit := hf n hn
  obtain ⟨hf',hmax⟩ := shifted_compare s ht hp hfit.1 hfit.2 hlt hpin hu hz htrial hpos
  have hU := (hA'' m hm' u hu d hd₁.le hdom).1 hf'
  have hL := (hA'' m hm' u hu e he₁.le (shifted_domain hz htrial)).2
    (he₀.trans (div_le_div_of_nonneg_right (le_max_left _ _) (by positivity)))
  have hD' := (abs_le.mp (hC'' m hm' u hu d hd₂.le)).1
  have hE := (abs_le.mp (hC'' m hm' u hu e he₂.le)).2
  have hx : t = -1 → 0 ≤ (X n w) 1 := by
    intro ht0
    exact mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr (ht0 ▸ hfit.1.1.2.2.1))
  have hg' := hgrowth Z _ hx
  have hxe : √(n:ℝ) • e = v := smul_inv_smul₀ (by positivity) _
  have aux (y : V) : (n:ℝ)*‖y‖^2 = ‖√(n:ℝ) • y‖^2 := by
    rw [norm_smul,mul_pow,norm_eq_abs,sq_abs,sq_sqrt hn0.le]
  rw [aux d] at hU hD'
  rw [aux e,hxe] at hL hE
  have hη₃ := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg v) hv 2) hη.le
  change k/2*‖X n w-v‖^2 ≤ ε*(1+‖X n w‖^2)
  change k*‖X n w-v‖^2 ≤ cost t Z (X n w) - cost t Z v at hg'
  change _ ≤ shiftedSum t n u d at hmax
  dsimp only [X,d,v,Z,e] at *
  linarith only [hU,hL,hD',hE,hmax,hg',hη₂,hη₃,mul_le_mul_of_nonneg_right hη₁ (sq_nonneg ‖X n w‖)]

include ht in
theorem regular_loc_scale_opposite_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScaleOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),√(n:ℝ)*((Q n w).2.2-t))) atTop
      (fun z ↦ (z.1,optimum t z.2 0,optimum t z.2 0,optimum t z.2 1)) (fun _ ↦ P)
      (contactLaw.prod (multivariateGaussian 0 (info t))) :=
  regular_loc_scale_opposite_of_error s ht hm h
    (regular_triple_error s ht hm h)

include ht in
theorem regular_loc_scale_opposite_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t locScaleOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(2-(Q n w).1.1-(Q n w).1.2),
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),√(n:ℝ)*((Q n w).2.1-t))) atTop
      (fun z ↦ (z.1,-optimum t z.2 0,optimum t z.2 0,optimum t z.2 1)) (fun _ ↦ P)
      (contactLaw.prod (multivariateGaussian 0 (info t))) :=
  regular_loc_scale_opposite_right_of_error s ht hm h
    (regular_triple_error (orientedRight s) ht (FKMLTransition.reflected_measurable hm)
      ((right_iff s).mp h))

end Asymptotics.FKMLContact
