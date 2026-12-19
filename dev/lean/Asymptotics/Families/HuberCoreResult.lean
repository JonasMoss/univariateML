module

public import Asymptotics.Families.HuberCoreGlobalFit
public import Asymptotics.Families.HuberBeatFace
import all Asymptotics.Families.HuberCoreMatch

set_option linter.style.header false

/-! # Global three-parameter Huber law at the Laplace endpoint

The maximizing squared cutoff divided by the cube-root step converges
to the unique positive maximizer of the half-line criterion. The gain
is measured over the best fitted Laplace law. The two nuisance errors
on the root-n scale have the independent standard Gaussian limit.

## Deviations

Standardized truth, effective scale and the exact likelihood on the
closed chart. The result holds for any measurable choice winning with
probability tending to one. Finite-sample uniqueness is not required.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.HuberCore
noncomputable section

open scoped ENNReal
open LeftHuberLaplaceMoments HuberLaplaceWindow LeftHuberLaplaceExperiment HuberFaceScore
attribute [local instance] LeftHuberLaplaceMoments.probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

open GB2Cubic (Field Window Paths cap cap_pos sectionPath section_continuous Solved
  width width_bounds width_surj step_cube step_pos step_nonneg step_limit outcome)

open HuberRegular (cut shape chartDomain chartLog)
open Face
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "Y" => EuclideanSpace ℝ (Fin 2)
variable {s : IIDSample P law} {T M : ℝ} {n : ℕ} {ω : Ω}

variable {q : ℕ → Ω → V} {v : ℕ → Ω → ℝ} {H : ProbabilityMeasure Field}

def fitted (s : IIDSample P law) (q : ℕ → Ω → V) (v : ℕ → Ω → ℝ) (n : ℕ) (ω : Ω) :=
  ((scaled n (q n ω),score s n ω (q n ω) - v n ω),
    localParam n (q n ω 0) (exp (q n ω 1)))

theorem interior (s : IIDSample P law) :
    ∀ᶠ i in highProbability P, ∀ q, Wins s i.1 i.2 q → q 2 ∈ Ioo (0:ℝ) 1 := by
  have he : ∀ᶠ i in highProbability P,
      HuberProfile.Beats 1 (rowLog s 1 i.1 i.2) := beat_fitted_face one_pos s
  obtain ⟨r,hr,h⟩ := near_chart one_pos
  filter_upwards [he,confine s 0 hr,highProbability_atTop P
    ((tendsto_nhdsWithin_iff.mp step_limit).1.eventually (ge_mem_nhds one_pos))]
    with i hi hc hn q hq
  have hh := hc q ⟨hq.1,by rw [add_zero]; exact hq.2 _ truth_mem⟩
  obtain ⟨_,_,_,_,ht,ha⟩ := h q hq.1 hh
  refine ⟨lt_of_le_of_ne hq.1.1 ?_,ht⟩
  intro hz
  obtain ⟨t,p,u,_,hp,_,hu,hm⟩ := hi
  obtain ⟨z,hz',hz'',_⟩ := lift_trial s i.1 i.2 one_pos (by simpa using hn) t p hp
  have heq : rowLog s 1 i.1 i.2 GB2Cubic.lo (ab q) = score s i.1 i.2 q :=
    row_eq hq.1 ht ha (by simp [← hz,cut])
  exact hu.not_ge (hz''.trans_le ((hq.2 _ hz').trans (heq.ge.trans (hm _ (exp_pos _)))))

theorem regular_error (hq : Choice s q) :
    TendstoInMeasure P (fun n ω ↦ localParam n (q n ω 0) (exp (q n ω 1)) -
      normalizedScore s laplaceScore n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  simp only [sub_zero]
  refine tendsto_order.2 ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨j,hj⟩ := (caught hq hη').exists
  have hg := hq.2.and (unrestricted_refits (cap_pos j) s ε he)
  filter_upwards [hj,(highProbability_iff.mp hg).eventually (gt_mem_nhds hη'),
    bounded_window j,eventually_gt_atTop 0] with n hn hn' hs hp
  have hb := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hb
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hb
  intro ω hω
  by_contra hbad
  obtain ⟨hi,hg'⟩ := not_or.mp hbad
  obtain ⟨hw,ha⟩ := not_not.mp hg'
  obtain ⟨t,_,_,ht⟩ := match_trial hw (not_not.mp hi) hp (cap_pos j) le_rfl hs
  have he' := (ha t).2.2 (ab (q n ω)) ⟨ht.1,ht.2 t⟩
  have hid (z : Y) : step laplaceInfo z = z := by
    ext i
    fin_cases i <;> simp [step,laplaceInfo]
  rw [hid] at he'
  exact he'.not_ge hω

theorem global_law (hh : Limit (H : Measure Field)) (hw : Sections s H)
    (hq : Choice s q) (hv : Benchmark s v) :
    TendstoInDistribution (fitted s q v) atTop (Prod.map GB2Cubic.report id)
      (fun _ ↦ P) ((H : Measure Field).prod (multivariateGaussian 0 laplaceInfo)) := by
  have hm := global_marked hh hw hq hv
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
  simpa only [fitted,marked,dist_zero_right,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,
    sub_self,norm_zero,max_eq_right (norm_nonneg _)] using
    tendstoInMeasure_iff_dist.mp (regular_error hq) ε he

theorem result (s : IIDSample P law) :
    (∃ q, Choice s q) ∧ (∃ v, Benchmark s v) ∧
    (∀ᶠ i in highProbability P, ∀ q, Wins s i.1 i.2 q → q 2 ∈ Ioo (0:ℝ) 1) ∧
    ∃ H : ProbabilityMeasure Field, Limit (H : Measure Field) ∧
      ∀ q v, Choice s q → Benchmark s v →
        TendstoInDistribution (fitted s q v) atTop (Prod.map GB2Cubic.report id)
          (fun _ ↦ P) ((H : Measure Field).prod (multivariateGaussian 0 laplaceInfo)) := by
  obtain ⟨H,hh,hw⟩ := half_solution s
  exact ⟨exists_choice s,exists_benchmark s,interior s,H,hh,fun _ _ ↦ global_law hh hw⟩

end
end Asymptotics.HuberCore
end
