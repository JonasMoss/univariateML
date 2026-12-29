module

public import Asymptotics.Families.FKMLContactRegularShiftExpansion
public import Asymptotics.Families.FKMLContactGapShiftCost
public import Asymptotics.Families.FKMLContactLocOppositeRegularJoint
import all Asymptotics.Families.FKMLContactRegularCompare
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint location and regular shape opposite an FKML contact

Issue #142. The profiled fit pins location to the minimum. The shifted
likelihood has the same leading quadratic as the unshifted likelihood
on every bounded window for the scaled minimum.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2)) {Q : ℕ → Ω → Chart}

namespace Regular

include ht in
theorem shifted_comparison (h : GlobalFit s t locOpposite Q)
    {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let Z := normalizedScore s (rightScore 1 t) n w
      let v := project t Z
      let x := √(n:ℝ) * ((Q n w).2.2 - t)
      (n:ℝ)*sampleMin (leftGaps s 1 t) n w ≤ R → |v| ≤ R →
        info t / 2 * (x-v)^2 ≤ ε * (1+x^2) := by
  let η := ε/(4+R^2)
  have hη : 0 < η := by unfold η; positivity
  have hη₁ : η ≤ ε := div_le_self he.le (by nlinarith [sq_nonneg R])
  have hη₂ : η*(4+R^2) = ε := div_mul_cancel₀ _ (by positivity)
  obtain ⟨a,ha,hA⟩ := shifted_expansion s ht hR hη
  obtain ⟨b,hb,hB⟩ := shifted_cost s ht R hR η hη
  let δ := min a (min b (1-t))
  have hδ : 0 < δ := lt_min ha (lt_min hb (by linarith [ht.2]))
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨ht.1,by linarith [ht.2]⟩
  let q := trueParam 1 t
  have hq := (truth_mem ht' locOpposite).1
  have hl : Tendsto (fun n : ℕ ↦ R/√(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [fit_tendsto s ht' h,h,sample_interior s,hA,hB,all_slow_windows s hq.1 ht.2]
    with w hw hf hp hA' hB' hW
  have hc := Metric.tendsto_nhds.mp hw.snd_nhds.snd_nhds δ hδ
  filter_upwards [eventually_ge_atTop 3,hc,hA',hB',hW R,trial_bounds ht (R:=R),
    hl.eventually_lt_const hδ] with n hn hd hA'' hB'' hw' hb' he' Z v x hm hv
  have hn' : 0 < n := by omega
  have hn0 : 0 < (n:ℝ) := by positivity
  let d := (Q n w).2.2 - t
  let e := v / √(n:ℝ)
  let m := sampleMin (leftGaps s 1 t) n w
  have hm' : m ∈ Icc 0 (R/(n:ℝ)) :=
    ⟨loc_scale_min_nonneg s ⟨ht.1,by linarith [ht.2]⟩ hn',
      (le_div_iff₀ hn0).mpr (by rwa [mul_comm])⟩
  rw [Real.dist_eq] at hd
  change |d| < δ at hd
  have hde := lt_min_iff.mp hd
  have hdb := lt_min_iff.mp hde.2
  have he₀ : |e| ≤ R/√(n:ℝ) := by
    rw [show e = v/√(n:ℝ) from rfl,abs_div,abs_of_nonneg (sqrt_nonneg _)]
    exact div_le_div_of_nonneg_right hv (by positivity)
  have he₁ := lt_min_iff.mp (he₀.trans_lt he')
  have he₂ := lt_min_iff.mp he₁.2
  have hmem := (hb' v hv (project_nonneg Z)).1
  have hpos := hw' (e • slowAxis) (by simp [slowAxis]) (by simp [slowAxis])
    (by simp [slowAxis]) (by simpa [norm_smul,norm_slowAxis] using he₀) hmem
  have htrial : t+e ∈ Ico (-1:ℝ) 1 := by
    change move (trueParam 1 t) (e • slowAxis) ∈ domain at hmem
    rw [slow_move] at hmem
    exact ⟨hmem.2.2.1,by linarith [(abs_lt.mp he₂.2).2]⟩
  have hfit := hf n hn
  have hlt : (Q n w).2.2 < 1 := by
    have hl := (abs_lt.mp hdb.2).2
    unfold d at hl
    linarith
  obtain ⟨u,hu,hf',hmax⟩ := shifted_compare s ht hn' hp hfit.1 hfit.2 hlt htrial hpos
  have hdom : move (trueParam 1 t) (d • slowAxis) ∈ domain := by
    rw [slow_move,show t+d = (Q n w).2.2 by unfold d; ring]
    exact (truth_mem hfit.1.1.2.2 locOpposite).1
  have hU := (hA'' m hm' u hu d hde.1.le hdom).1 hf'
  have hL := (hA'' m hm' u hu e he₁.1.le hmem).2 he₀
  have hD := (abs_le.mp (hB'' m hm' u hu d hdb.1.le)).1
  have hE := (abs_le.mp (hB'' m hm' u hu e he₂.1.le)).2
  have hx : t = -1 → 0 ≤ x := by
    intro ht0
    exact mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr (ht0 ▸ hfit.1.1.2.2.1))
  have hg := growth ht Z x hx
  have hxe : √(n:ℝ)*e = v := mul_div_cancel₀ _ (by positivity)
  have aux (y : ℝ) : (n:ℝ)*y^2 = (√(n:ℝ)*y)^2 := by rw [mul_pow,sq_sqrt hn0.le]
  rw [aux d] at hU
  rw [aux e,hxe] at hL
  rw [hxe] at hE
  have hη₃ := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg v) hv 2) hη.le
  rw [sq_abs] at hη₃
  dsimp only [x,Z,v,d,e] at *
  linarith only [hU,hL,hD,hE,hmax,hg,hη₂,hη₃,mul_le_mul_of_nonneg_right hη₁ (sq_nonneg x)]

end Regular

include ht in
theorem regular_shift_error (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t locOpposite Q) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ √(n:ℝ)*((Q n w).2.2-t) -
      Regular.project t (normalizedScore s (rightScore 1 t) n w)) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hS : Measurable (rightScore 1 t) :=
    (measurable_leftScore _ _).comp (measurable_const.sub measurable_id)
  have hl := (centered_clt s hS (rightScore_memLp_closed le_rfl ht.2)
    (rightScore_contact_mean ht.2)).continuous_comp (Regular.continuous_project t)
  have hg := gap_limit s ⟨ht.1,by linarith [ht.2]⟩
  let X (n : ℕ) (w : Ω) := √(n:ℝ) * ((Q n w).2.2 - t)
  have hX (n : ℕ) : AEMeasurable (X n) P :=
    aemeasurable_const.mul ((hm n).snd.snd.sub aemeasurable_const)
  apply tendsto_of_relative_growth (rightScore_contact_pos ht.2) (boundedInProbability_of_limit hl)
  intro R hR ε he
  apply highProbability_of_bounded (boundedInProbability_of_limit hg)
  intro B hB
  refine highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro)) ?_ ?_
  · intro n
    have hY := hl.forall_aemeasurable n
    have hx := hX n
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le (hg.forall_aemeasurable n).norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le hY.norm aemeasurable_const).compl.union
        (nullMeasurableSet_le (by fun_prop) (by fun_prop)))
  filter_upwards [Regular.shifted_comparison s ht h (lt_max_of_lt_left hR : 0 < max R B) he]
    with w hw
  filter_upwards [hw] with n hn _ hgap hv
  rw [norm_eq_abs] at hv hgap
  rw [norm_eq_abs,sq_abs,norm_eq_abs,sq_abs]
  exact hn ((le_abs_self _).trans (hgap.trans (le_max_right _ _))) (hv.trans (le_max_left _ _))

include ht in
theorem regular_loc_opposite_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).2.2-t)))
      atTop (fun z ↦ (z.1,Regular.project t z.2)) (fun _ ↦ P)
      (contactLaw.prod (gaussianReal 0 (Regular.info t).toNNReal)) :=
  regular_loc_opposite_of_error s ht hm h (regular_shift_error s ht hm h)

include ht in
theorem regular_loc_opposite_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t locOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.1),√(n:ℝ)*((Q n w).2.1-t)))
      atTop (fun z ↦ (z.1,Regular.project t z.2)) (fun _ ↦ P)
      (contactLaw.prod (gaussianReal 0 (Regular.info t).toNNReal)) :=
  regular_loc_opposite_right_of_error s ht hm h
    (regular_shift_error (Q:=FKMLTransition.reflected Q) (orientedRight s) ht (FKMLTransition.reflected_measurable hm)
      ((right_iff s).mp h))

end Asymptotics.FKMLContact
