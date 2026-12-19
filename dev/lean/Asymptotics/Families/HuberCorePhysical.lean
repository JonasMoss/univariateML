module

public import Asymptotics.Families.HuberCoreResult

set_option linter.style.header false

/-! # Physical Huber parameters at Laplace truth

The physical scale is the effective scale times the cutoff once the
cutoff is at most one. Confinement and interior attainment put every
winner in this range with probability tending to one. Thus the two
sixth-root limits coincide, jointly with the fitted gain and the
root-n location and effective scale errors.

## Deviations

The truth is standardized Laplace. The gain is total log likelihood
relative to the fitted Laplace face, without the factor of two.
The finite-sample winner need not be unique.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberCore
open LeftHuberLaplaceMoments HuberFaceScore Face
open HuberRegular (chartDomain chartLog cut cut_pos width report domain logDensity
  report_mem chartLog_eq chart_report chart_mem)
open GB2Cubic (Field)
noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "Y" => EuclideanSpace ℝ (Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {s : IIDSample P law} {q : ℕ → Ω → V} {v : ℕ → Ω → ℝ} {H : ProbabilityMeasure Field}

/-- On the interior the physical parameter reported from any closure
winner maximizes the original likelihood. -/
theorem physical_winners (s : IIDSample P law) :
    ∀ᶠ i in highProbability P, ∀ p, Wins s i.1 i.2 p →
      report p ∈ domain ∧ IsMaxOn (sampleLogLikelihood s logDensity i.1 i.2) domain (report p) := by
  filter_upwards [interior s] with i hi p hp
  have h := hi p hp
  have he (a : V) (ha : a ∈ domain) :
      sampleLogLikelihood s logDensity i.1 i.2 a = score s i.1 i.2 (HuberRegular.chart a) := by
    simp only [score,sampleLogLikelihood,chartLog_eq _ ha]
  refine ⟨report_mem h,isMaxOn_iff.mpr ?_⟩
  intro a ha
  rw [he a ha,he _ (report_mem h),chart_report h]
  exact hp.2 _ (chart_mem ha)

theorem physical_attained (s : IIDSample P law) :
    ∀ᶠ i in highProbability P, ∃ p ∈ domain,
      IsMaxOn (sampleLogLikelihood s logDensity i.1 i.2) domain p := by
  obtain ⟨a,ha⟩ := exists_choice s
  filter_upwards [ha.2,physical_winners s] with i hw hi
  exact ⟨_,hi (a i.1 i.2) hw⟩

private theorem near_winners (s : IIDSample P law) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ p, Wins s i.1 i.2 p →
      |exp (p 1)-1| ≤ δ ∧ cut (p 2) ≤ 1 := by
  obtain ⟨r,hr,h⟩ := near_chart hd
  filter_upwards [confine s 0 hr] with i hi p hp
  have hh := hi p ⟨hp.1,by rw [add_zero]; exact hp.2 _ truth_mem⟩
  obtain ⟨_,hb,_,_,_,hc⟩ := h p hp.1 hh
  exact ⟨hb,hc⟩

theorem effective_consistent (hq : Choice s q) :
    TendstoInMeasure P (fun n ω ↦ exp (q n ω 1)) atTop (fun _ ↦ 1) := by
  apply tendstoInMeasure_iff_dist.mpr
  intro ε hε
  have h : ∀ᶠ i in highProbability P, dist (exp (q i.1 i.2 1)) 1 < ε := by
    filter_upwards [hq.2,near_winners s (half_pos hε)] with i hw hi
    rw [Real.dist_eq]
    exact (hi _ hw).1.trans_lt (half_lt_self hε)
  simpa only [not_lt] using highProbability_iff.mp h

theorem sqrt_scaled (n : ℕ) {p : V} (hp : p 2 ∈ Ioo (0 : ℝ) 1) :
    sqrt (scaled n p) = (n : ℝ)^(1/6:ℝ) * cut (p 2) := by
  rw [scaled,GB2Cubic.step,Real.rpow_neg (Nat.cast_nonneg _),div_inv_eq_mul,
    sqrt_mul (sq_nonneg _),sqrt_sq (cut_pos hp).le,sqrt_eq_rpow,
    ← Real.rpow_mul (Nat.cast_nonneg _),mul_comm]
  norm_num

/-- Scaled cutoff, scaled physical scale, log gain and the pair of
scaled errors in location and effective scale. -/
def physical (s : IIDSample P law) (q : ℕ → Ω → V) (v : ℕ → Ω → ℝ) (n : ℕ) (ω : Ω) :=
  let p := q n ω
  (((n : ℝ)^(1/6:ℝ) * cut (p 2),
    (n : ℝ)^(1/6:ℝ) * (exp (p 1) * width (cut (p 2)))),
    score s n ω p - v n ω,localParam n (p 0) (exp (p 1)))

def physicalLimit (z : Field × Y) :=
  let r := GB2Cubic.report z.1
  ((sqrt r.1,sqrt r.1),r.2,z.2)

private def transform (z : ((ℝ × ℝ) × Y) × ℝ) :=
  ((sqrt z.1.1.1,z.2 * sqrt z.1.1.1),z.1.1.2,z.1.2)

theorem physical_law (hh : Limit (H : Measure Field)) (hw : Sections s H)
    (hq : Choice s q) (hv : Benchmark s v) :
    TendstoInDistribution (physical s q v) atTop physicalLimit
      (fun _ ↦ P) ((H : Measure Field).prod (multivariateGaussian 0 laplaceInfo)) := by
  have hl := global_law hh hw hq hv
  have hb : Measurable (fun p : V ↦ exp (p 1)) := by fun_prop
  have ht := hl.continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous transform by unfold transform; fun_prop)
    (effective_consistent hq) (fun n ↦ hb.comp_aemeasurable (hq.1 n))
  have he : (fun z : Field × Y ↦ transform (Prod.map GB2Cubic.report id z,1)) =
      physicalLimit := by
    funext z
    simp [transform,physicalLimit]
  rw [he] at ht
  refine limit_of_sub_tendstoInMeasure ht ?_ ?_
  · intro n
    have hm : Measurable (fun p : V ↦ ((n : ℝ)^(1/6:ℝ) * cut (p 2),
        (n : ℝ)^(1/6:ℝ) * (exp (p 1) * width (cut (p 2))))) := by
      unfold cut width
      fun_prop
    exact (hm.comp_aemeasurable (hq.1 n)).prodMk
      (((score_meas s hq.1 n).sub (hv.1 n)).prodMk
        (measurable_snd.comp_aemeasurable (hl.forall_aemeasurable n)))
  apply tendstoInMeasure_iff_dist.mpr
  intro ε hε
  have h : ∀ᶠ i in highProbability P, dist (physical s q v i.1 i.2 -
      transform (fitted s q v i.1 i.2,exp (q i.1 i.2 1))) 0 < ε := by
    filter_upwards [hq.2,near_winners s one_pos,interior s] with i hq' hn hi
    have heq : physical s q v i.1 i.2 =
        transform (fitted s q v i.1 i.2,exp (q i.1 i.2 1)) := by
      simp only [physical,transform,fitted,sqrt_scaled _ (hi _ hq'),width,
        min_eq_right (hn _ hq').2]
      rw [mul_left_comm]
    rwa [heq,sub_self,dist_self]
  simpa only [not_lt] using highProbability_iff.mp h

theorem physical_result (s : IIDSample P law) :
    ∃ H : ProbabilityMeasure Field, Limit (H : Measure Field) ∧
      ∀ q v, Choice s q → Benchmark s v →
        TendstoInDistribution (physical s q v) atTop physicalLimit
          (fun _ ↦ P) ((H : Measure Field).prod (multivariateGaussian 0 laplaceInfo)) := by
  obtain ⟨H,hh,hw⟩ := half_solution s
  exact ⟨H,hh,fun _ _ ↦ physical_law hh hw⟩

end
end Asymptotics.HuberCore
end
