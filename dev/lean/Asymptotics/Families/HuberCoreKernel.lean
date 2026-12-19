module

public import Asymptotics.Families.LeftHuberLaplaceFDD
public import Asymptotics.Families.GB2CubicFit
public import Asymptotics.Families.GB2CubicZoom

set_option linter.style.header false

/-! # Huber core as a function of squared cutoff

The compactly supported bump increases with width at speed at most
one half. The bound is uniform down to the Laplace face. The
normalization, log ratio and limiting covariance extend to zero.

## Deviations

Observations are standardized at the Laplace truth. The core width
here is the squared cutoff in effective Laplace scale.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberCore
open HuberLaplaceWindow LeftHuberLaplaceMoments LeftHuberLaplaceExperiment
open LeftHuberLaplaceFDD
noncomputable section

attribute [local instance] LeftHuberLaplaceMoments.probability

@[simp] theorem zero_bump (x : ℝ) : bump 0 x = 0 := by simp [bump]

@[simp] theorem zero_contrast (x : ℝ) : contrast 0 x = 0 := by
  simp [contrast,correction,Z]

theorem bounds {a : ℝ} (ha : 0 ≤ a) (x : ℝ) : 0 ≤ bump a x ∧ bump a x ≤ a / 2 := by
  rcases ha.eq_or_lt with rfl|h
  · simp
  exact ⟨bump_nonneg h x,bump_le_half h x⟩

theorem change_bounds {a b : ℝ} (ha : 0 ≤ a) (hab : a ≤ b) (x : ℝ) :
    0 ≤ bump b x - bump a x ∧ bump b x - bump a x ≤ (b - a) / 2 := by
  rcases ha.eq_or_lt with rfl|ha
  · simpa using bounds hab x
  have hb := ha.trans_le hab
  by_cases hx : |x| ≤ a
  · rw [bump,ite_eq_left (hx.trans hab),bump,ite_eq_left hx]
    have he : (b-|x|)^2/(2*b) - (a-|x|)^2/(2*a) =
        (b-a)/2 * (1 - |x|^2/(a*b)) := by field_simp; ring
    rw [he]
    have hu : |x| ^ 2 / (a*b) ≤ 1 :=
      (div_le_one (by positivity)).mpr (by
        rw [sq]; exact mul_le_mul hx (hx.trans hab) (abs_nonneg _) ha.le)
    have hp := sub_nonneg.mpr hab
    exact ⟨mul_nonneg (by positivity) (sub_nonneg.mpr hu),
      mul_le_of_le_one_right (by positivity) (sub_le_self _ (by positivity))⟩
  rw [show bump a x = 0 from ite_eq_right hx,sub_zero]
  refine ⟨bump_nonneg hb x,?_⟩
  by_cases hy : |x| ≤ b
  · rw [bump,ite_eq_left hy,div_le_div_iff₀ (by positivity) (by positivity)]
    have hh := mul_le_mul (sub_le_sub_left (le_of_not_ge hx) b)
      (sub_le_self b (abs_nonneg x)) (sub_nonneg.mpr hy) (sub_nonneg.mpr hab)
    nlinarith only [hh]
  rw [bump,ite_eq_right hy]
  exact div_nonneg (sub_nonneg.mpr hab) (by norm_num)

theorem increment {a b : ℝ} (ha : 0 ≤ a) (hb : 0 ≤ b) (x : ℝ) :
    |bump a x - bump b x| ≤ |a - b| / 2 := by
  rcases le_total b a with h|h
  · rw [abs_of_nonneg (change_bounds hb h x).1,abs_of_nonneg (sub_nonneg.mpr h)]
    exact (change_bounds hb h x).2
  rw [abs_sub_comm,abs_sub_comm a b,abs_of_nonneg (change_bounds ha h x).1,
    abs_of_nonneg (sub_nonneg.mpr h)]
  exact (change_bounds ha h x).2

theorem bump_path {Y : Type*} [TopologicalSpace Y] {a : Y → ℝ} (hc : Continuous a)
    (ha : ∀ y, 0 ≤ a y) (x : ℝ) : Continuous (fun y ↦ bump (a y) x) := by
  apply continuous_iff_continuousAt.mpr
  intro y
  apply tendsto_iff_dist_tendsto_zero.mpr
  have ht := ((hc.tendsto y).sub_const (a y)).abs.div_const 2
  simp only [sub_self,abs_zero,zero_div] at ht
  exact squeeze_zero (fun _ ↦ dist_nonneg) (fun z ↦ increment (ha z) (ha y) x) ht

theorem bump_obs {a : ℝ} (ha : 0 ≤ a) : Continuous (bump a) := by
  rcases ha.eq_or_lt with rfl|h
  · exact (show bump 0 = fun _ ↦ 0 from funext zero_bump).symm ▸ continuous_const
  exact bump_continuous h

theorem bump_two {a : ℝ} (ha : 0 ≤ a) : MemLp (bump a) 2 law :=
  MemLp.of_bound (bump_obs ha).aestronglyMeasurable (a/2) (ae_of_all _ fun x ↦ by
    rw [norm_of_nonneg (bounds ha x).1]; exact (bounds ha x).2)

theorem correction_path {Y : Type*} [TopologicalSpace Y] [FirstCountableTopology Y]
    {a : Y → ℝ} (hc : Continuous a) (ha : ∀ y, 0 ≤ a y) :
    Continuous (fun y ↦ correction (a y)) := by
  have hz : Continuous (fun y ↦ Z (a y)) := by
    apply continuous_of_dominated (bound := fun _ ↦ (1:ℝ))
    · exact fun y ↦ (continuous_exp.comp (bump_obs (ha y)).neg).aestronglyMeasurable
    · intro y
      filter_upwards with x
      rw [norm_of_nonneg (exp_pos _).le]
      exact exp_le_one_iff.mpr (neg_nonpos.mpr (bounds (ha y) x).1)
    · exact integrable_const _
    · exact ae_of_all _ fun x ↦ continuous_exp.comp (bump_path hc ha x).neg
  refine (hz.log ?_).neg
  intro y
  rcases (ha y).eq_or_lt with h|h
  · simp [← h,Z]
  exact ((exp_pos _).trans_le (Z_bounds h).1).ne'

theorem contrast_bound {a : ℝ} (ha : 0 ≤ a) (x : ℝ) : |contrast a x| ≤ a := by
  rcases ha.eq_or_lt with rfl|h
  · simp
  obtain ⟨hl,hu⟩ := correction_bounds h
  unfold contrast
  rw [abs_le]
  constructor <;> linarith [bump_nonneg h x,bump_le_half h x]

theorem ratio_mean {a : ℝ} (ha : 0 ≤ a) :
    (∫ x, contrast a x ∂law) = correction a - ∫ x, bump a x ∂law := by
  rw [show contrast a = fun x ↦ correction a - bump a x from rfl,
    integral_sub (integrable_const _) ((bump_two ha).integrable (by norm_num))]
  simp

end
end Asymptotics.HuberCore
end
