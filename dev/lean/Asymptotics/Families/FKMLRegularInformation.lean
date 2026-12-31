module

public import Asymptotics.Families.FKMLRegularShape
public import Asymptotics.Basic.ScoreNorm
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Positive information and Gaussian projections for the four regular FKML scores

A zero score forces the quantile velocity to vanish. Differentiating in
probability exposes a logarithmic term at each end. Each term identifies
one shape coefficient, even when its true shape is zero.

## Deviations
Issue #114. The limits are for iid scores at fixed truth. At the lower
shape boundary these are ambient scores before imposing the tangent cone.
No likelihood expansion at a random maximizer is assumed or proved.
-/

@[expose] public section
noncomputable section
open Real MeasureTheory Set Filter Topology ProbabilityTheory
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLRegular

variable {a b x y z w p : ℝ}

private theorem isolate (ha : a < 1)
    (h : ∀ u ∈ Ioo (0 : ℝ) 1, (y + z * log u) * u ^ (a - 1) +
      (y + w * log (1 - u)) * (1 - u) ^ (b - 1) = 0) :
    z = 0 ∧ y = 0 := by
  have hi : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hr := (tendsto_const_nhds (x := (1 : ℝ))).sub hi
  have hn : (1 : ℝ) - 0 ≠ 0 := by norm_num
  have ht := (((((hr.log hn).const_mul w).const_add y).mul
    (hr.rpow_const (p := b - 1) (Or.inl hn))).neg).mul (hi.rpow_const (Or.inr (sub_pos.mpr ha).le))
  rw [Real.zero_rpow (sub_pos.mpr ha).ne', mul_zero] at ht
  have hm : Tendsto (fun u : ℝ ↦ y + z * log u) (𝓝[>] 0) (𝓝 0) := by
    refine ht.congr' ?_
    filter_upwards [Ioo_mem_nhdsGT (zero_lt_one : (0 : ℝ) < 1)] with u hu
    rw [← eq_neg_of_add_eq_zero_left (h u hu), mul_assoc, ← rpow_add hu.1,
      show a - 1 + (1 - a) = 0 by ring, rpow_zero, mul_one]
  have hd := (hm.sub_const y).mul tendsto_log_nhdsGT_zero.inv_tendsto_atBot
  rw [mul_zero] at hd
  have hz : z = 0 := by
    refine tendsto_nhds_unique tendsto_const_nhds (hd.congr' ?_)
    filter_upwards [tendsto_log_nhdsGT_zero.eventually (eventually_lt_atBot 0)] with u hu
    simp [hu.ne]
  refine ⟨hz, ?_⟩
  simpa only [hz, zero_mul, add_zero, tendsto_const_nhds_iff] using hm

theorem velocity_separates (ha : a < 1) (hb : b < 1)
    (h : ∀ u ∈ Ioo (0 : ℝ) 1, x + y * quantile a b u + z * velocity a u -
      w * velocity b (1 - u) = 0) :
    x = 0 ∧ y = 0 ∧ z = 0 ∧ w = 0 := by
  have he (u : ℝ) (hu : u ∈ Ioo (0 : ℝ) 1) :
      (y + z * log u) * u ^ (a - 1) + (y + w * log (1 - u)) * (1 - u) ^ (b - 1) = 0 := by
    have hl := velocity_deriv ⟨hu.1, hu.2.le⟩ a
    have hr := (velocity_deriv ⟨sub_pos.mpr hu.2, (sub_lt_self _ hu.1).le⟩ b).comp u
      ((hasDerivAt_id' u).const_sub 1)
    have hd := ((((quantile_deriv (a := a) (b := b) hu).const_mul y).const_add x).add
      (hl.const_mul z)).sub (hr.const_mul w)
    have heq : (fun t ↦ x + y * quantile a b t + z * velocity a t -
        w * velocity b (1 - t)) =ᶠ[𝓝 u] fun _ ↦ (0 : ℝ) := by
      filter_upwards [isOpen_Ioo.mem_nhds hu] with t ht using h t ht
    have hz := hd.unique ((hasDerivAt_const u (0 : ℝ)).congr_of_eventuallyEq heq)
    linarith only [hz]
  obtain ⟨hz, hy⟩ := isolate ha he
  have hw : w = 0 := by
    apply (isolate (a := b) (b := a) (y := y) (z := w) (w := z) hb ?_).1
    intro u hu
    simpa only [sub_sub_cancel, add_comm] using he (1 - u)
      ⟨sub_pos.mpr hu.2, sub_lt_self _ hu.1⟩
  refine ⟨?_, hy, hz, hw⟩
  simpa [hy, hz, hw] using h (1 / 2) (by constructor <;> norm_num)

/-- Coefficients are in standardized location, log scale, left and right shape order. -/
def fullScore (a b x y z w u : ℝ) :=
  projection a b x y u + z * leftScore a b u + w * rightScore a b u

theorem measurable_fullScore (a b x y z w : ℝ) : Measurable (fullScore a b x y z w) := by
  have hl := measurable_leftScore a b
  have hr : Measurable (rightScore a b) :=
    (measurable_leftScore b a).comp (measurable_const.sub measurable_id)
  unfold fullScore projection scaleScore quantile FKMLGlobal.tail locationScore contribution
  fun_prop

variable (ha : a ∈ Ico (-1 : ℝ) (1 / 2)) (hb : b ∈ Ico (-1 : ℝ) (1 / 2))
include ha hb

theorem fullScore_memLp (x y z w : ℝ) : MemLp (fullScore a b x y z w) 2 unitLaw :=
  ((projection_memLp ha hb x y).add ((leftScore_memLp ha.2 hb.2).const_mul z)).add
    ((rightScore_memLp ha.2 hb.2).const_mul w)

theorem fullScore_integral (x y z w : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∫ u in Ioo 0 p, fullScore a b x y z w u =
      (x + y * quantile a b p + z * velocity a p - w * velocity b (1 - p)) *
        displacement a b p := by
  have hle : volume.restrict (Ioo 0 p) ≤ unitLaw :=
    Measure.restrict_mono (Ioo_subset_Ioo le_rfl hp.2.le) le_rfl
  have hq := ((projection_memLp ha hb x y).integrable (by norm_num)).mono_measure hle
  have hl := ((leftScore_memLp ha.2 hb.2).integrable (by norm_num)).mono_measure hle
  have hr := ((rightScore_memLp ha.2 hb.2).integrable (by norm_num)).mono_measure hle
  unfold fullScore
  rw [integral_add (f := fun u ↦ projection a b x y u + z * leftScore a b u)
      (hq.add (hl.const_mul z)) (hr.const_mul w),
    integral_add hq (hl.const_mul z), integral_const_mul, integral_const_mul,
    projection_integral ha hb x y hp, leftScore_integral ha.2 hb.2 hp,
    rightScore_integral ha.2 hb.2 hp]
  simp only [shapeFlux, displacement, sub_sub_cancel]
  rw [add_comm ((1 - p) ^ (b - 1))]
  ring

theorem fullInformation_pos (hne : ¬ (x = 0 ∧ y = 0 ∧ z = 0 ∧ w = 0)) :
    0 < ∫ u, (fullScore a b x y z w u) ^ 2 ∂unitLaw := by
  apply lt_of_le_of_ne' (integral_nonneg fun _ ↦ sq_nonneg _)
  intro hz
  have he := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun _ ↦ sq_nonneg _)
    (fullScore_memLp ha hb x y z w).integrable_sq).mp hz
  apply hne
  apply velocity_separates (a := a) (b := b) (by linarith [ha.2]) (by linarith [hb.2])
  intro u hu
  have h : (x + y * quantile a b u + z * velocity a u - w * velocity b (1 - u)) *
      displacement a b u = 0 := by
    rw [← fullScore_integral ha hb x y z w hu]
    apply integral_eq_zero_of_ae
    filter_upwards [ae_mono (show volume.restrict (Ioo 0 u) ≤ unitLaw from
      Measure.restrict_mono (Ioo_subset_Ioo le_rfl hu.2.le) le_rfl) he] with t ht
    exact sq_eq_zero_iff.mp ht
  have hx := hu.1
  have hy := sub_pos.mpr hu.2
  exact (mul_eq_zero.mp h).resolve_right
    (show displacement a b u < 0 from neg_neg_of_pos (by positivity)).ne

theorem fullScore_mean (x y z w : ℝ) : ∫ u, fullScore a b x y z w u ∂unitLaw = 0 := by
  have hq := (projection_memLp ha hb x y).integrable (by norm_num)
  have hl := (leftScore_memLp ha.2 hb.2).integrable (by norm_num)
  have hr := (rightScore_memLp ha.2 hb.2).integrable (by norm_num)
  have hm := (locationScore_memLp ha.2 hb.2).integrable (by norm_num)
  have hs := (scaleScore_memLp ha.2 hb.2).integrable (by norm_num)
  unfold fullScore
  rw [integral_add (f := fun u ↦ projection a b x y u + z * leftScore a b u)
      (hq.add (hl.const_mul z)) (hr.const_mul w),
    integral_add hq (hl.const_mul z), integral_const_mul, integral_const_mul,
    leftScore_mean ha.2 hb.2, rightScore_mean ha.2 hb.2]
  unfold projection
  rw [integral_add (hm.const_mul x) (hs.const_mul y), integral_const_mul, integral_const_mul,
    locationScore_mean ha.2 hb.2, scaleScore_mean ha hb]
  ring

theorem fullScore_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P unitLaw) (x y z w : ℝ) :
    TendstoInDistribution (normalizedScore s (fullScore a b x y z w)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (∫ u, (fullScore a b x y z w u) ^ 2 ∂unitLaw).toNNReal) :=
  centered_clt s (measurable_fullScore a b x y z w) (fullScore_memLp ha hb x y z w)
    (fullScore_mean ha hb x y z w)

open RealInnerProductSpace

abbrev ScoreSpace := EuclideanSpace ℝ (Fin 4)

def scoreVector (a b u : ℝ) : ScoreSpace :=
  WithLp.toLp 2 ![locationScore a b u, scaleScore a b u, leftScore a b u, rightScore a b u]

def information (a b : ℝ) := scoreCovariance unitLaw (scoreVector a b)

omit ha hb in
theorem vector_inner (a b u : ℝ) (v : ScoreSpace) :
    ⟪scoreVector a b u, v⟫ = fullScore a b (v 0) (v 1) (v 2) (v 3) u := by
  simp [scoreVector, PiLp.inner_apply, Fin.sum_univ_succ, RCLike.inner_apply,
    fullScore, projection]
  ring

omit ha hb in
theorem measurable_vector (a b : ℝ) : Measurable (scoreVector a b) := by
  have hl := measurable_leftScore a b
  have hr : Measurable (rightScore a b) :=
    (measurable_leftScore b a).comp (measurable_const.sub measurable_id)
  have hm : Measurable (locationScore a b) := by unfold locationScore contribution; fun_prop
  have hs : Measurable (scaleScore a b) := by unfold scaleScore quantile FKMLGlobal.tail; fun_prop
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).measurable.comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact hm
  · exact hs
  · exact hl
  · exact hr

theorem regular_moments : ScoreMoments unitLaw (scoreVector a b) (information a b) := by
  apply ScoreMoments.of_projections (measurable_vector a b)
  · intro v
    simp only [vector_inner]
    exact fullScore_memLp ha hb _ _ _ _
  · intro v
    simp only [vector_inner]
    exact fullScore_mean ha hb _ _ _ _
  intro v hv
  by_contra hn
  have hne : ¬ (v 0 = 0 ∧ v 1 = 0 ∧ v 2 = 0 ∧ v 3 = 0) := by
    rintro ⟨h0,h1,h2,h3⟩
    apply hn
    ext i
    fin_cases i
    · exact h0
    · exact h1
    · exact h2
    · exact h3
  apply (fullInformation_pos ha hb hne).ne'
  refine integral_eq_zero_of_ae ?_
  filter_upwards [hv] with u hu
  rw [← vector_inner, hu]
  norm_num

theorem information_posDef : (information a b).PosDef := (regular_moments ha hb).posDef

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem vector_clt (s : IIDSample P unitLaw) :
    TendstoInDistribution (normalizedScore s (scoreVector a b)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (information a b)) :=
  (regular_moments ha hb).clt s

theorem inverse_clt (s : IIDSample P unitLaw) :
    TendstoInDistribution
      (fun n ω ↦ Matrix.toEuclideanCLM (𝕜 := ℝ) (information a b)⁻¹
        (normalizedScore s (scoreVector a b) n ω)) atTop id (fun _ ↦ P)
      (multivariateGaussian 0 (information a b)⁻¹) :=
  (regular_moments ha hb).inverse_information_clt s

end Asymptotics.FKMLRegular
