module

public import Asymptotics.Families.HuberTailNested
public import Asymptotics.Families.HuberTailEscape
public import Asymptotics.Families.GB2CubicHalfLine

set_option linter.style.header false

/-! # The global limiting criterion at normal truth

On every fixed width interval the rescaled tail energy eventually
dominates a constant times the cubed width above width one. The
constant is common to all these intervals. A single fluctuation
bound thus controls the open crossing event in every limiting law.

## Deviations

The data are standard normal and the nuisance parameters are held
fixed. The limit is represented by coherent compact restrictions.
The result concerns the optimizer of the limiting criterion.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open GB2Cubic (Field Window Paths cap cap_pos sectionPath section_continuous Solved
  width width_bounds)
open scoped ENNReal
noncomputable section

variable {b : ℕ → ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "N" => gaussianReal 0 1

def Sections (hb : Base b) (s : IIDSample P N) (H : Measure Field) [IsProbabilityMeasure H] :=
  ∀ j, TendstoInDistribution (likelihood hb (cap_pos j) s) atTop (sectionPath j) (fun _ ↦ P) H

def Limit (H : Measure Field) :=
  (∀ᵐ f ∂H, RateupGlobalWindows.Coherent f) ∧
  (∀ j, ∃ Q : ProbabilityMeasure Paths, CubicGaussian.Marginals (covariance (cap j)) Q ∧
    H.map (sectionPath j) = (Q : Measure Paths).map
      (fun g ↦ g + CubicGaussian.penalty (cap j) 12)) ∧
  ∀ᵐ f ∂H, Solved f

private theorem weight_compare {d u : ℝ} (hd : 0 < d) (hu : 1 ≤ u)
    (hs : -d ≤ shift u) (hc : 0 < cutoff d (shift u)) :
    weight (cutoff d (shift u)) * u^3 ≤ weight d * exp 1 := by
  have ht : shift u ≤ 0 := by simpa [shift] using shift_anti one_pos hu
  have hu' := one_pos.trans_le hu
  have hcd : cutoff d (shift u) ≤ d :=
    add_le_of_nonpos_right (div_nonpos_of_nonpos_of_nonneg ht hd.le)
  have hv : |shift u / d| ≤ 1 := by
    rw [abs_div,abs_of_pos hd,div_le_iff₀ hd,one_mul,abs_le]
    exact ⟨hs,ht.trans hd.le⟩
  have he : (cutoff d (shift u))^2/2 + -shift u ≤ d^2/2 + 1 := by
    unfold cutoff
    have h₂ := pow_le_pow_left₀ (abs_nonneg _) hv 2
    rw [sq_abs] at h₂
    nlinarith only [h₂,show d*(shift u/d) = shift u by field_simp]
  rw [← exp_shift hu',weight,weight,mul_assoc _ (exp _),mul_assoc _ (exp _),← exp_add,← exp_add]
  exact mul_le_mul (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hc.le hcd _) (by positivity))
    (exp_le_exp.mpr he) (by positivity) (by positivity)

theorem width_energy (hb : Base b) (T : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ u ∈ Icc 1 T,
      1/(4*exp 1) * u^3 ≤ (n:ℝ) / weight (cutoff (b n) (shift u)) / 2 := by
  filter_upwards [hb.1.eventually (eventually_ge_atTop (-shift T)),
    hb.2.eventually (lt_mem_nhds (by norm_num : (1:ℝ)/2 < 1)),
    (good_eventually hb T).choose_spec.2] with n hn hw hg u hu
  have hp := hg.pos
  have hu' := one_pos.trans_le hu.1
  have hc := one_pos.trans_le (hg.cut _ hu' hu.2)
  have h := weight_compare hp hu.1
    ((show -b n ≤ shift T by linarith).trans (shift_anti hu' hu.2)) hc
  have hd : 0 < weight (b n) := by unfold weight; positivity
  have hd' : 0 < weight (cutoff (b n) (shift u)) := by unfold weight; positivity
  have he := (lt_div_iff₀ hd).mp hw
  field_simp
  nlinarith only [h,mul_lt_mul_of_pos_right he (exp_pos 1)]

private theorem bound (hb : Base b) (s : IIDSample P N) {H : Measure Field}
    [IsProbabilityMeasure H] (hw : Sections hb s H) :
    ∃ c > (0 : ℝ), ∀ η : ℝ≥0∞, 0 < η → ∃ B : ℝ, ∀ j,
      H {f | ∃ t : Window, B - c * width (cap j) t ^ 3 < sectionPath j f t} ≤ η := by
  obtain ⟨d,hd,hd'⟩ := shell_drift
  obtain ⟨a₀,_,ha⟩ := fluctuation_bound s (by norm_num : (0:ℝ)<1/2)
  let c := 1/(4*exp 1)
  have hc : 0 < c := by unfold c; positivity
  refine ⟨c,hc,?_⟩
  intro η hη
  obtain ⟨M,hM,hm⟩ := ha η hη
  let B := M/2 + c
  refine ⟨B,?_⟩
  intro j
  let E := {g : Paths | ∃ t, B - c * width (cap j) t ^ 3 < g t}
  have he : IsOpen E := by
    simp only [E,ofPred_exists]
    exact isOpen_iUnion fun t ↦ isOpen_lt continuous_const (continuous_eval_const t)
  have hl := hw j
  let L := likelihood hb (cap_pos j) s
  have hu : (H.map (sectionPath j)) E ≤ liminf (fun n ↦ (P.map (L n)) E) atTop :=
    ProbabilityMeasure.le_liminf_measure_open_of_tendsto hl.tendsto he
  rw [Measure.map_apply (section_continuous j).measurable he.measurableSet] at hu
  refine hu.trans (liminf_le_of_frequently_le (Eventually.frequently ?_))
  have ht := ((cutoff_limit (shift (cap j))).comp hb.1).eventually
    (eventually_ge_atTop (max d a₀))
  filter_upwards [hm,ht,width_energy hb (cap j),likelihood_eq hb (cap_pos j) s,
    hb.1.eventually (eventually_gt_atTop 0)] with n hn ht' he' hl' hn'
  rw [Measure.map_apply_of_aemeasurable (hl.forall_aemeasurable n) he.measurableSet]
  refine (measure_mono ?_).trans hn.le
  rintro ω ⟨t,hw'⟩
  change B - c * width (cap j) t ^ 3 < likelihood hb (cap_pos j) s n ω t at hw'
  obtain ⟨hu₀,hu₁⟩ := width_bounds (cap_pos j) t
  rcases hu₀.eq_or_lt with hz|hu'
  · rw [likelihood_zero hb (cap_pos j) s n ω hz.symm,← hz] at hw'
    exact (not_lt_of_ge (by unfold B; norm_num; positivity) hw').elim
  let u := width (cap j) t
  let a := cutoff (b n) (shift u)
  have hcut : max d a₀ ≤ a := ht'.trans (cut_mono hn' hu' hu₁)
  obtain ⟨hd₁,ha₁⟩ := max_le_iff.mp hcut
  have hp := hd.trans_le hd₁
  let D := (n:ℝ)/weight a
  have hD : 0 ≤ D := by unfold D weight; positivity
  have hwidth : c*u^3 ≤ c + D/2 := by
    rcases le_total u 1 with h|h
    · have hh := pow_le_pow_left₀ hu'.le h 3
      rw [one_pow] at hh
      exact (mul_le_of_le_one_right hc.le hh).trans (le_add_of_nonneg_right (by positivity))
    exact (he' u ⟨h,hu₁⟩).trans (le_add_of_nonneg_left hc.le)
  refine ⟨a,ha₁,?_⟩
  rw [hl' ω t hu',sum_gain s n ω hp] at hw'
  have h := mul_le_mul_of_nonneg_left (hd' a hd₁) (Nat.cast_nonneg (α:=ℝ) n)
  rw [← mul_div_assoc,mul_neg_one,neg_div] at h
  change B - c*u^3 < fluctuation s n ω a + (n:ℝ) *
    ((∫ z,LeftHuberNormalMoments.bump a z ∂N) -
      log (∫ z,exp (LeftHuberNormalMoments.bump a z) ∂N)) at hw'
  have hmax : max M D ≤ M + D :=
    max_le (le_add_of_nonneg_right hD) (le_add_of_nonneg_left hM.le)
  apply le_trans _ (le_abs_self _)
  unfold B at hw'
  unfold D at hmax hwidth
  linarith only [hw',h,hwidth,hmax]

theorem half_solution (hb : Base b) (s : IIDSample P N) :
    ∃ H : ProbabilityMeasure Field, Limit (H : Measure Field) ∧ Sections hb s H := by
  obtain ⟨H,hc,hs,hl⟩ := half_law_sections hb s
  refine ⟨H,⟨hc,hs,HuberHalfLine.solved H (by norm_num : (0:ℝ)<12)
    hc ?_ (bound hb s hl)⟩,hl⟩
  intro j
  obtain ⟨Q,hm,he⟩ := hs j
  exact ⟨_,Q,conditions hb (cap_pos j),hm,he⟩

end
end Asymptotics.HuberTail
end
