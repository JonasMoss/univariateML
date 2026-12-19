module

public import Asymptotics.Families.HuberTailGlobalFit
public import Asymptotics.Families.HuberBeatFace
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-! # Global three-parameter Huber law at the normal endpoint

The unique positive maximizing width yields the normalized cutoff
shift by a logarithmic change of variables. The gain is measured over
the best fitted normal. The independent Gaussian nuisance limit uses
the inverse normal information.

## Deviations

Standardized truth and the exact likelihood on the closed chart.
The arbitrary zero shift assigned at the normal face is asymptotically
irrelevant. No finite-sample uniqueness or higher-order expansion.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberTail
noncomputable section

open scoped ENNReal
open HuberFaceScore Face
open HuberRegular (shape cut chartDomain)
open GB2Cubic (Window Paths lo width width_bounds width_lo width_surj cap cap_pos
  Field sectionPath outcome)
local notation "N" => gaussianReal 0 1
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "Y" => EuclideanSpace ℝ (Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {b : ℕ → ℝ} {T : ℝ} {n : ℕ} {s : IIDSample P N} {ω : Ω}
variable {q : ℕ → Ω → V} {v : ℕ → Ω → ℝ} {H : ProbabilityMeasure Field}

def fitted (b : ℕ → ℝ) (s : IIDSample P N) (q : ℕ → Ω → V) (v : ℕ → Ω → ℝ) (n : ℕ) (ω : Ω) :=
  ((scaled b n (q n ω),score s n ω (q n ω) - v n ω),
    localParam n (q n ω 0) (exp (q n ω 1)))

theorem interior (base : Base b) (s : IIDSample P N) :
    ∀ᶠ i in highProbability P, ∀ q, Wins s i.1 i.2 q → q 2 ∈ Ioo (0:ℝ) 1 := by
  have he : ∀ᶠ i in highProbability P,
      HuberProfile.Beats 1 (rowLog base one_pos s i.1 i.2) := beat_fitted_face base one_pos s
  obtain ⟨r,hr,h⟩ := near_chart one_pos one_pos
  filter_upwards [he,confine s 0 hr,highProbability_atTop P (ready base one_pos s)]
    with i hi hc hn q hq
  have hh := hc q ⟨hq.1,by rw [add_zero]; exact hq.2 _ truth_mem⟩
  rcases (h q hq.1 hh).2.2 with hz|⟨ht,_⟩
  · exfalso
    obtain ⟨t,p,u,_,hp,_,hu,hm⟩ := hi
    obtain ⟨z,hz',hz'',_⟩ := lift_trial hn i.2 t p hp
    have heq := row_face base one_pos s i.1 i.2 hz (width_lo 1)
    exact hu.not_ge (hz''.trans_le ((hq.2 _ hz').trans (heq.ge.trans (hm _ (exp_pos _)))))
  exact ht

open HuberRegular (chartLog report domain logDensity report_mem chartLog_eq chart_report chart_mem)

/-- On the interior the physical parameter reported from any closure
winner maximizes the original likelihood. -/
theorem physical_winners (base : Base b) (s : IIDSample P N) :
    ∀ᶠ i in highProbability P, ∀ p, Wins s i.1 i.2 p →
      report p ∈ domain ∧ IsMaxOn (sampleLogLikelihood s logDensity i.1 i.2) domain (report p) := by
  filter_upwards [interior base s] with i hi p hp
  have h := hi p hp
  have he (a : V) (ha : a ∈ domain) :
      sampleLogLikelihood s logDensity i.1 i.2 a = score s i.1 i.2 (HuberRegular.chart a) := by
    simp only [score,sampleLogLikelihood,chartLog_eq _ ha]
  refine ⟨report_mem h,isMaxOn_iff.mpr ?_⟩
  intro a ha
  rw [he a ha,he _ (report_mem h),chart_report h]
  exact hp.2 _ (chart_mem ha)

theorem physical_attained (base : Base b) (s : IIDSample P N) :
    ∀ᶠ i in highProbability P, ∃ p ∈ domain,
      IsMaxOn (sampleLogLikelihood s logDensity i.1 i.2) domain p := by
  obtain ⟨a,ha⟩ := exists_choice s
  filter_upwards [ha.2,physical_winners base s] with i hw hi
  exact ⟨_,hi (a i.1 i.2) hw⟩

theorem regular_error (base : Base b) (hq : Choice s q) :
    TendstoInMeasure P (fun n ω ↦ localParam n (q n ω 0) (exp (q n ω 1)) -
      step normalInfo (normalizedScore s normalScore n ω)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  simp only [sub_zero]
  refine tendsto_order.2 ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨j,hj⟩ := (caught base hq hη').exists
  have hg := hq.2.and (unrestricted_refits base (cap_pos j) s ε he)
  filter_upwards [hj,(highProbability_iff.mp hg).eventually (gt_mem_nhds hη'),
    ready base (cap_pos j) s] with n hn hn' hs
  have hb := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hb
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hb
  intro ω hω
  by_contra hbad
  obtain ⟨hi,hg'⟩ := not_or.mp hbad
  obtain ⟨hw,ha⟩ := not_not.mp hg'
  obtain ⟨t,_,_,ht⟩ := match_trial hw (not_not.mp hi) hs
  have he' := (ha t).2.2 (ab (q n ω)) ⟨ht.1,ht.2 t⟩
  exact he'.not_ge hω

variable {base : Base b}

theorem global_law (hh : Limit (H : Measure Field)) (hw : Sections base s H)
    (hq : Choice s q) (hv : Benchmark s v) :
    TendstoInDistribution (fitted b s q v) atTop (Prod.map GB2Cubic.report (step normalInfo))
      (fun _ ↦ P) ((H : Measure Field).prod (multivariateGaussian 0 normalInfo)) := by
  have hm := (global_marked hh hw hq hv).continuous_comp
    (g := Prod.map (id : ℝ × ℝ → ℝ × ℝ) (step normalInfo))
    (continuous_id.prodMap (step_cont normalInfo))
  refine limit_of_sub_tendstoInMeasure hm ?_ ?_
  · intro n
    have hc : Continuous (fun p : V ↦ localParam n (p 0) (exp (p 1))) := by
      unfold localParam
      apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      apply continuous_pi
      intro i
      fin_cases i <;> simp only [Fin.zero_eta,Fin.isValue,Fin.mk_one,Matrix.cons_val_zero,
        Matrix.cons_val_one,Matrix.cons_val_fin_one] <;> fun_prop
    exact (measurable_fst.comp_aemeasurable (hm.forall_aemeasurable n)).prodMk
      (hc.measurable.comp_aemeasurable (hq.1 n))
  apply tendstoInMeasure_iff_dist.mpr
  intro ε he
  simpa only [fitted,marked,Function.comp_apply,Prod.map_apply,id_eq,
    dist_zero_right,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,
    sub_self,norm_zero,max_eq_right (norm_nonneg _)] using
    tendstoInMeasure_iff_dist.mp (regular_error base hq) ε he

theorem shift_scaled (b : ℕ → ℝ) (n : ℕ) {p : V} (h : p 2 ≠ 1) :
    shift (scaled b n p) = b n * (cut (p 2) - b n) := by
  rw [scaled,ite_eq_right h,shift,log_exp]
  ring

/-- Normalized cutoff shift, total gain and the two root-n errors. -/
def physical (b : ℕ → ℝ) (s : IIDSample P N) (q : ℕ → Ω → V) (v : ℕ → Ω → ℝ)
    (n : ℕ) (ω : Ω) :=
  ((shift (scaled b n (q n ω)),score s n ω (q n ω) - v n ω),
    localParam n (q n ω 0) (exp (q n ω 1)))

/-- For any winning choice the chart statistics agree with the reported
physical cutoff and scale with probability tending to one. -/
theorem physical_eq (base : Base b) (hq : Choice s q) (v : ℕ → Ω → ℝ) :
    ∀ᶠ i in highProbability P, let p := q i.1 i.2
      physical b s q v i.1 i.2 =
        ((b i.1 * (report p 2 - b i.1),score s i.1 i.2 p - v i.1 i.2),
          localParam i.1 (report p 0) (report p 1)) := by
  obtain ⟨r,hr,h⟩ := near_chart one_pos one_pos
  filter_upwards [hq.2,interior base s,confine s 0 hr] with i hw hi hc
  have hh := hc _ ⟨hw.1,by rw [add_zero]; exact hw.2 _ truth_mem⟩
  have ht := (hi _ hw).2.ne
  have ha := ((h _ hw.1 hh).2.2.resolve_left ht).2
  dsimp only [physical]
  rw [shift_scaled _ _ ht]
  change (_, localParam i.1 _ _) =
    (_, localParam i.1 (q i.1 i.2 0)
      (exp (q i.1 i.2 1) * min 1 (cut (q i.1 i.2 2))))
  rw [min_eq_left ha,mul_one]
  rfl

def physicalLimit (z : Field × Y) :=
  ((shift (GB2Cubic.report z.1).1,(GB2Cubic.report z.1).2),step normalInfo z.2)

theorem physical_law (hh : Limit (H : Measure Field)) (hw : Sections base s H)
    (hq : Choice s q) (hv : Benchmark s v) :
    TendstoInDistribution (physical b s q v) atTop physicalLimit
      (fun _ ↦ P) ((H : Measure Field).prod (multivariateGaussian 0 normalInfo)) := by
  have hl := global_law hh hw hq hv
  have hm : Measurable shift := by unfold shift; fun_prop
  apply hl.comp_of_ae_continuousAt_eval
    (g := Prod.map (Prod.map shift (id : ℝ → ℝ)) (id : Y → Y))
    ((hm.prodMap measurable_id).prodMap measurable_id)
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae hh.2.2] with z hz
  have hc : ContinuousAt shift (GB2Cubic.report z.1).1 :=
    continuousAt_const.mul (continuousAt_log hz.width_pos.ne')
  exact (hc.prodMap continuousAt_id).prodMap continuousAt_id

theorem result (base : Base b) (s : IIDSample P N) :
    (∃ q, Choice s q) ∧ (∃ v, Benchmark s v) ∧
    (∀ᶠ i in highProbability P, ∀ q, Wins s i.1 i.2 q → q 2 ∈ Ioo (0:ℝ) 1) ∧
    ∃ H : ProbabilityMeasure Field, Limit (H : Measure Field) ∧
      ∀ q v, Choice s q → Benchmark s v →
        TendstoInDistribution (physical b s q v) atTop physicalLimit
          (fun _ ↦ P) ((H : Measure Field).prod (multivariateGaussian 0 normalInfo)) := by
  obtain ⟨H,hh,hw⟩ := half_solution base s
  exact ⟨exists_choice s,exists_benchmark s,interior base s,H,hh,fun _ _ ↦ physical_law hh hw⟩

end
end Asymptotics.HuberTail
end
