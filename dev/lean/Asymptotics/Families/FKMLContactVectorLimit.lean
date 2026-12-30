module

public import Asymptotics.Families.FKMLContactVectorCompare
public import Asymptotics.Families.FKMLContactRegularVectorGrowth
public import Asymptotics.Families.FKMLContactGapVectorAdjust
public import Asymptotics.Families.FKMLContactGapVectorJoint
public import Asymptotics.Families.FKMLContactBothNoise
import all Asymptotics.Families.FKMLContactProfileClose
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular FKML fits at one contact, issues #142 and #164

Scale and both shapes have a joint Gaussian score. The information
projection enforces the holds and the shape bounds. At the lower
opposite shape boundary the second shape increment must be nonnegative.

## Deviations
The local comparison includes all masks. The reported endpoint estimator
limits here use a free contact shape and a moving endpoint.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart} {f : Free}

namespace Vector

set_option maxHeartbeats 800000 in
theorem local_error (ht : t ∈ Ico (-1:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) :
    TendstoInMeasure P (fun n w ↦ localFit s t f Q n w -
      optimum t f (normalizedScore s (scores t) n w)) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  have hZ := (moments ht).clt s
  have hl := hZ.continuous_comp (continuous_optimum t f)
  have hg := gap_limit s ⟨ht.1,ht'.2.le⟩
  obtain ⟨C,hC,hfit⟩ := fit s ht hm h
  obtain ⟨k,hk,hgrowth⟩ := optimum_growth (moments ht) f
  apply tendsto_of_relative_growth (x:=localFit s t f Q) hk (boundedInProbability_of_limit hl)
  intro R hR ε he
  apply highProbability_of_bounded (boundedInProbability_of_limit hZ)
  intro B hB
  apply highProbability_of_bounded (boundedInProbability_of_limit hg)
  intro A hA
  obtain ⟨η,hη,hrel⟩ := relative_growth ht f hk hgrowth hR hB he
  let D := A+1+C+R
  have hD : 0 < D := by unfold D; positivity
  have h₀ : A ≤ D := by unfold D; linarith
  have h₁ : C ≤ D := by unfold D; linarith
  have h₂ : 1+R ≤ D := by unfold D; linarith
  have htop := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hlim : Tendsto (fun n : ℕ ↦ D/√(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop htop
  have hsmall : Tendsto (fun n : ℕ ↦ D/(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  refine highProbability_of_ae_imp
    (hfit.and ((sample s ht).and ((trial_support s (f:=f) ht hD).and (fixed_nonneg s ht')))) ?_ ?_
  · intro n
    have hx := localFit_measurable s t f hm n
    have hv := hl.forall_aemeasurable n
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le (hg.forall_aemeasurable n).norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le (hZ.forall_aemeasurable n).norm aemeasurable_const).compl.union
        ((nullMeasurableSet_le hv.norm aemeasurable_const).compl.union
          (nullMeasurableSet_le (by fun_prop) (by fun_prop))))
  filter_upwards [comparison s (f:=f) ht hD hη.1] with w hcmp
  filter_upwards [hcmp,htop.eventually (adjust_trial (f:=f) ht hR),eventually_gt_atTop 0,
    hlim.eventually (ge_mem_nhds (show 0 < η/4 by linarith [hη.1])),hsmall.eventually_lt_const (by norm_num : (0:ℝ)<1/2)]
    with n hc htR hn hs hs' hdata hgap hz hv
  obtain ⟨⟨hx,hxa,hhold,hmax⟩,hu',hpos,hmfix⟩ := hdata
  let x := fitCoord t (witness s t f n w (Q n w))
  let m := anchor s t f n w
  have hma : m ∈ Icc 0 (fixedEdge s t n w) := by
    simp only [m,anchor]
    split <;> exact ⟨by first | exact hmfix | exact le_rfl,by first | exact hmfix | exact le_rfl⟩
  have hm₀ := hma.1
  have hact : active f = false → m = 0 := by intro h; simp [m,anchor,h]
  obtain ⟨u,hu,hmin⟩ := hu' m hma
  let Z := normalizedScore s (scores t) n w
  let v := optimum t f Z
  let r := √(n:ℝ)
  have hr : 0 < r := by unfold r; positivity
  have hn₀ : 0 < (n:ℝ) := by positivity
  have hmn := (margin_mem hn).1
  have hmargin : m+margin n ≤ D/n := by
    have hl := hma.2
    unfold fixedEdge at hl
    apply le_trans (b:=sampleMin (leftGaps s 1 t) n w) (by linarith only [hl])
    rw [le_div_iff₀' hn₀]
    exact (le_abs_self _).trans (le_trans hgap h₀)
  have hm₁ : m ≤ D/n := by linarith only [hmargin,hmn]
  have hlim' : r * (D/n) ≤ η/4 := by
    refine le_trans (le_of_eq ?_) hs
    unfold r
    rw [← mul_div_assoc,div_eq_div_iff hn₀.ne' hr.ne',mul_comm _ D,mul_assoc,
      mul_self_sqrt hn₀.le]
  have hm₂ : 2*(r*(m+2*margin n)) ≤ η := by
    nlinarith only [hlim',mul_le_mul_of_nonneg_left hmargin hr.le,mul_nonneg hr.le hm₀]
  have hm₃ : r*m ≤ η := by
    nlinarith only [hm₂,mul_nonneg hr.le hm₀,mul_nonneg hr.le hmn.le]
  obtain ⟨y,hy,hxy⟩ := adjust_fit hr hm₀ hxa hact (show 0 ≤ 2*margin n by positivity) hhold
  obtain ⟨z,hza,hzf,hzv⟩ := htR m ⟨hm₀,hm₁.trans_lt hs'⟩ hact v (optimum_mem t f Z) hv
  have hzr : ‖z‖ ≤ D/r := by
    rw [le_div_iff₀' hr,← show ‖r‖ = r by exact norm_of_nonneg hr.le,← norm_smul]
    exact (norm_le_norm_sub_add _ v).trans
      ((add_le_add ((hzv.trans hm₃).trans hη.2) hv).trans h₂)
  have hx' : ‖x‖ ≤ D*logWindow n :=
    hx.trans (mul_le_mul_of_nonneg_right h₁ (by unfold logWindow; positivity))
  obtain ⟨hp,hupper,hopt⟩ := hmax u hu
  have htrial := hpos m hma u hu z hzr hza
  exact hrel Z (r • x) y (r • z) hz hv hy (hxy.trans hm₂) (hzv.trans hm₃)
    (hc m ⟨hm₀,hm₁⟩ u hu hmin x z hx' hxa hp hzr hza ((hopt z hza hzf htrial).trans hupper))

theorem fit_error (ht : t ∈ Ico (-1:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (_hfast : f.fast = true) (hfree : f.loc = true ∨ f.scale = true) :
    TendstoInMeasure P (fun n w ↦ fitFluct s t Q n w -
      optimum t f (normalizedScore s (scores t) n w)) atTop (fun _ ↦ 0) := by
  have ha : active f = true := by simpa [active] using hfree
  simpa only [fitFluct,localFit,witness,ha,ite_true] using local_error s ht hm h

end Vector

theorem regular_vector_limit (ht : t ∈ Ico (-1:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hfast : f.fast = true) (hfree : f.loc = true ∨ f.scale = true) :
    TendstoInDistribution (Vector.stat t Q) atTop
      (fun z ↦ Vector.report (z.1,Vector.optimum t f z.2)) (fun _ ↦ P)
      (contactLaw.prod (multivariateGaussian 0 (Vector.info t))) :=
  Vector.left_of_error s ht hm h hfast hfree (Vector.fit_error s ht hm h hfast hfree)

theorem regular_vector_right_limit (ht : t ∈ Ico (-1:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t f Q) (hfast : f.fast = true) (hfree : f.loc = true ∨ f.scale = true) :
    TendstoInDistribution (Vector.rightStat t Q) atTop
      (fun z ↦ let v := Vector.optimum t f z.2; (z.1,-(v 0-v 1),v 0,v 1,v 2)) (fun _ ↦ P)
      (contactLaw.prod (multivariateGaussian 0 (Vector.info t))) :=
  Vector.right_of_error s ht hm h hfast hfree (Vector.fit_error (orientedRight s) ht
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h) hfast hfree)

end Asymptotics.FKMLContact
