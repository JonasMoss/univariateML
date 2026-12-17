module

public import Asymptotics.Families.HalfStudentFiniteTruth
public import Asymptotics.Families.HalfTMinFinite
public import Asymptotics.Families.HalfTMinGlobalPhysical
public import Asymptotics.Families.HalfTMinNormal
import all Asymptotics.Families.HalfTNormalInformation
import all Asymptotics.Threshold.JumpReduction

set_option linter.style.header false

/-! # Scale and shape scores under half-Student sampling

The nuisance coordinates are log scale and reciprocal degrees of freedom.
Identifying the sampling law with the corresponding half-t law transports
its full score information, including at both boundaries.

## Deviations

These moments concern the two surviving nuisance scores at the true
location. They do not assert a regular score law for the support edge.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
namespace Asymptotics.SkewTHalfMoments
open HalfStudentFiniteTruth HalfTMin Threshold Equivariance

local notation "E" => EuclideanSpace ℝ (Fin 2)
variable {b t : ℝ}

noncomputable def score (b t x : ℝ) : E :=
  if t = 0 then standardScore (x/b) else nuisanceScore t⁻¹ b 0 x

noncomputable def info (b t : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  if t = 0 then standardInfo else finiteInfo 0 b t⁻¹

theorem Q_zero (hb : 0 < b) : Q b 0 = HalfStudentNormalConfine.Q b := by
  apply withDensity_congr_ae
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  exact congrArg ENNReal.ofReal ((truth_density (t := 0) hb hx).symm.trans
    (HalfStudentNormalConfine.truth_density hb hx))

theorem Q_finite (_hb : 0 < b) (ht : 0 < t) :
    Q b t = jumpLaw 0 (htDensity 0 b t⁻¹) := by
  have he (x : ℝ) : H b t x = htDensity 0 b t⁻¹ x := by
    have h := finite_density one_pos (inv_pos.mpr ht) 0 (x/b)
    simp only [finitePoint, log_one, inv_inv] at h
    change htDensity 0 1 t⁻¹ (x/b) = 2 * TwoPieceStudentRegular.kernel t (x/b) at h
    rw [H, div_mul_eq_mul_div, ← h]
    simp only [htDensity, sub_zero, mul_one, one_pow, div_pow,
      show x^2 / b^2 / t⁻¹ = x^2 / (t⁻¹ * b^2) by ring]
    ring
  unfold Q jumpLaw
  simp_rw [he]

theorem Q_normal (_hb : 0 < b) :
    Q b 0 = jumpLaw 0 (hnormDensity 0 b) := by
  have he (x : ℝ) : H b 0 x = hnormDensity 0 b x := by
    have h : sqrt (2 / π) = 2 * (sqrt (2 * π))⁻¹ := by
      rw [← div_eq_mul_inv, ← sqrt_sq (by norm_num : (0 : ℝ) ≤ 2), ← sqrt_div (by positivity)]
      congr 1
      field_simp
      ring
    rw [H, HalfStudentNormalConfine.kernel_normal, hnormDensity, sub_zero, h,
      exp_sub, neg_div, exp_neg, ← log_sqrt (by positivity : 0 ≤ 2*π),
      exp_log (by positivity), neg_div, exp_neg, div_pow]
    ring_nf
  unfold Q jumpLaw
  simp_rw [he]

theorem normalized (hb : 0 < b) :
    MeasurePreserving (fun x ↦ x/b) (Q b 0) HalfTNormalInformation.Q := by
  rw [Q_normal hb, ← half_affine 0 hb, affineLaw]
  refine ⟨by fun_prop, ?_⟩
  rw [Measure.map_map (by fun_prop) (by unfold affine; fun_prop)]
  have he : (fun x ↦ x/b) ∘ affine 0 b = id := by
    funext x
    simp [affine, hb.ne']
  rw [he, Measure.map_id]

private theorem transfer {P R : Measure ℝ} {g : ℝ → ℝ} (hp : MeasurePreserving g P R)
    {f : ℝ → E} {J : Matrix (Fin 2) (Fin 2) ℝ} (hs : ScoreMoments R f J) :
    ScoreMoments P (fun x ↦ f (g x)) J := by
  have hl : HasLaw g R P := ⟨hp.measurable.aemeasurable, hp.map_eq⟩
  refine ⟨hs.posDef, hs.measurable_score.comp hp.measurable, ?_, ?_, ?_⟩
  · intro v
    exact hl.memLp_comp (f := fun x ↦ ⟪f x, v⟫) (hs.square_integrable v)
  · intro v
    exact (hl.integral_comp (f := fun x ↦ ⟪f x, v⟫)
      (hs.square_integrable v).aestronglyMeasurable).trans (hs.centered v)
  · intro v
    exact (hp.variance_fun_comp (f := fun x ↦ ⟪f x, v⟫)
      (hs.square_integrable v).aemeasurable).trans (hs.variance v)

theorem scoreMoments (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    ScoreMoments (Q b t) (score b t) (info b t) := by
  rcases ht.1.eq_or_lt with h | h
  · subst t
    rw [show score b 0 = fun x ↦ standardScore (x/b) by funext x; simp [score],
      show info b 0 = standardInfo by simp [info]]
    exact transfer (normalized hb) (standard_moments half_normal_probability)
  · rw [show score b t = nuisanceScore t⁻¹ b 0 by funext x; simp [score, h.ne'],
      show info b t = finiteInfo 0 b t⁻¹ by simp [info, h.ne'], Q_finite hb h]
    exact finite_moments hb (inv_pos.mpr h) 0

end Asymptotics.SkewTHalfMoments
