module

public import Asymptotics.Families.FKMLUniformCone
public import Asymptotics.Families.FKMLUniformFaces
public import Asymptotics.Basic.ScoreCovariance
import all Asymptotics.Families.FKMLUniformFaces
import all Asymptotics.Families.Logistic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint uniform FKML shape scores and physical spacings

The two log scores have a logistic difference. Its second moment fixes
the off - diagonal information entry without evaluating a mixed log integral.

## Deviations
This is the input law at uniform truth. Spacings use physical units.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Matrix
open Asymptotics.Threshold
open scoped InnerProductSpace
namespace Asymptotics.FKMLGlobal.Uniform.Cone

local notation "U₀" => (uniformLaw 0 1)
local instance : IsProbabilityMeasure U₀ := uniformLaw_probability zero_lt_one

private theorem log_sq : (∫ u, log u ^ 2 ∂U₀) = 2 := by
  let g := fun x : ℝ ↦ exp (-x)
  have he : g '' Ioi 0 = Ioo 0 1 := by
    ext u
    constructor
    · rintro ⟨x, hx, rfl⟩
      exact ⟨exp_pos _, exp_lt_one_iff.mpr (neg_lt_zero.mpr hx)⟩
    intro hu
    exact ⟨-log u, neg_pos.mpr (log_neg hu.1 hu.2), by simp [g, exp_log hu.1]⟩
  have hd (x : ℝ) : HasDerivAt g (-exp (-x)) x := by
    simpa [g] using (hasDerivAt_id x).neg.exp
  have hi : InjOn g (Ioi 0) := by
    intro x _ y _ h
    exact neg_injective (Real.exp_injective h)
  have h := integral_image_eq_integral_abs_deriv_smul measurableSet_Ioi
    (fun x _ ↦ (hd x).hasDerivWithinAt) hi (fun u ↦ log u ^ 2)
  rw [he] at h
  have ht := integral_rpow_mul_exp_neg_mul_Ioi (show (0 : ℝ) < 3 by norm_num)
    (show (0 : ℝ) < 1 by norm_num)
  rw [show (3 : ℝ) - 1 = 2 by norm_num] at ht
  simp only [uniformLaw, sub_zero, ENNReal.ofReal_one, inv_one, one_smul, h]
  norm_num [g, abs_of_pos (exp_pos _), mul_comm] at ht ⊢
  exact ht

open Logistic in
private theorem diff_sq : (∫ u, (log u - log (1 - u)) ^ 2 ∂U₀) = π ^ 2 / 3 := by
  have he (x : ℝ) : 1 - Logistic.cdf x = exp (-x) * Logistic.cdf x := by
    unfold Logistic.cdf
    field_simp
    ring
  have hp (x : ℝ) : 0 < Logistic.cdf x := by unfold Logistic.cdf; positivity
  have hl (x : ℝ) : log (Logistic.cdf x) - log (1 - Logistic.cdf x) = x := by
    rw [he, log_mul (exp_pos _).ne' (hp _).ne', log_exp]
    ring
  have hi : InjOn Logistic.cdf univ := by
    intro x _ y _ h
    simpa only [h, hl] using (hl x).symm
  have him : Logistic.cdf '' univ = Ioo 0 1 := by
    ext u
    constructor
    · rintro ⟨x, _, rfl⟩
      exact ⟨hp _, sub_pos.mp ((he x).symm ▸ mul_pos (exp_pos _) (hp x))⟩
    intro hu
    refine ⟨log u - log (1 - u), trivial, ?_⟩
    have h1 := hu.1
    have h2 := sub_pos.mpr hu.2
    rw [Logistic.cdf, neg_sub, exp_sub, exp_log h2, exp_log h1]
    field_simp
    ring
  have h := integral_image_eq_integral_abs_deriv_smul MeasurableSet.univ
    (fun x _ ↦ (cdf_derivative x).hasDerivWithinAt) hi (fun u ↦ (log u - log (1 - u)) ^ 2)
  rw [him] at h
  simpa [uniformLaw, h, hl, abs_of_pos (density_pos _)] using
    integral_standard_second_moment

private theorem reflect (g : ℝ → ℝ) : (∫ u, g (1 - u) ∂U₀) = ∫ u, g u ∂U₀ := by
  have hu : U₀ = volume.restrict (Ioc (0 : ℝ) 1) := by
    simp [uniformLaw, restrict_Ioo_eq_restrict_Ioc]
  rw [hu, ← intervalIntegral.integral_of_le zero_le_one,
    ← intervalIntegral.integral_of_le zero_le_one, intervalIntegral.integral_comp_sub_left]
  simp

def left (u : ℝ) := (1 + log u) * (1 / 2)
def right (u : ℝ) := left (1 - u)

private theorem left_moments : MemLp left 2 U₀ ∧ (∫ u, left u ∂U₀) = 0 ∧
    Var[left; U₀] = 1 / 4 := by
  have hi : MemLp log 2 U₀ := by
    apply (memLp_two_iff_integrable_sq measurable_log.aestronglyMeasurable).mpr
    exact Integrable.of_integral_ne_zero (log_sq.trans_ne (by norm_num))
  have he : (∫ u, log u ∂U₀) = -1 := by
    have hu : U₀ = volume.restrict (Ioc (0 : ℝ) 1) := by
      simp [uniformLaw, restrict_Ioo_eq_restrict_Ioc]
    rw [hu, ← intervalIntegral.integral_of_le zero_le_one, integral_log]
    norm_num
  refine ⟨((memLp_const (1 : ℝ)).add hi).mul_const _, ?_, ?_⟩
  · unfold left
    rw [integral_mul_const, integral_add (integrable_const _) (hi.integrable (by norm_num)), he]
    simp
  unfold left
  rw [variance_mul_const, variance_const_add hi.aestronglyMeasurable, variance_eq_sub hi,
    he]; simp only [Pi.pow_apply, log_sq]
  norm_num

private theorem right_moments : MemLp right 2 U₀ ∧ (∫ u, right u ∂U₀) = 0 ∧
    Var[right; U₀] = 1 / 4 := by
  obtain ⟨hi, he, hv⟩ := left_moments
  have hm : (∫ u, right u ∂U₀) = 0 := (reflect left).trans he
  rw [variance_eq_sub hi, he] at hv
  have hs := reflect (fun u ↦ left u ^ 2)
  have ht : (∫ u, right u ^ 2 ∂U₀) = 1 / 4 := hs.trans (by simpa using hv)
  have hr : MemLp right 2 U₀ := by
    have hm : Measurable right := by unfold right left; fun_prop
    apply (memLp_two_iff_integrable_sq hm.aestronglyMeasurable).mpr
    exact Integrable.of_integral_ne_zero (ht.trans_ne (by norm_num))
  exact ⟨hr, hm, by rw [variance_eq_sub hr, hm]; simp [Pi.pow_apply, ht]⟩

theorem cross : cov[left, right; U₀] = -r / 4 := by
  obtain ⟨hl, el, vl⟩ := left_moments
  obtain ⟨hr, er, vr⟩ := right_moments
  have h := variance_sub hl hr
  rw [variance_eq_sub (hl.sub hr)] at h
  simp only [Pi.pow_apply, Pi.sub_apply] at h
  rw [integral_sub (hl.integrable (by norm_num))
    (hr.integrable (by norm_num)), el, er, vl, vr] at h
  have he : (fun u ↦ (left u - right u) ^ 2) = fun u ↦ (log u - log (1 - u)) ^ 2 * (1 / 4) := by
    ext u
    simp only [right, left]
    ring
  rw [he, integral_mul_const, diff_sq] at h
  unfold r
  linarith

abbrev Plane := EuclideanSpace ℝ (Fin 2)
def score (u : ℝ) : Plane := !₂[left u, right u]
def info : Matrix (Fin 2) (Fin 2) ℝ := !![1 / 4, -r / 4; -r / 4, 1 / 4]

theorem covariance : scoreCovariance U₀ score = info := by
  have hl : cov[left, left; U₀] = 1 / 4 :=
    (covariance_self left_moments.1.aemeasurable).trans left_moments.2.2
  have hr : cov[right, right; U₀] = 1 / 4 :=
    (covariance_self right_moments.1.aemeasurable).trans right_moments.2.2
  ext i j
  fin_cases i <;> fin_cases j
  · exact hl
  · exact cross
  · exact (covariance_comm right left).trans cross
  · exact hr

theorem positive : info.PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_, ?_⟩
  · ext i j
    fin_cases i <;> fin_cases j <;> simp [info, Matrix.conjTranspose_apply]
  intro x hx
  have h : 0 < x 0 ^ 2 + x 1 ^ 2 := by
    by_contra! hn
    apply hx
    ext i
    fin_cases i <;> simp <;> nlinarith [sq_nonneg (x 0), sq_nonneg (x 1)]
  simp [dotProduct, Matrix.mulVec, Fin.sum_univ_two, info]
  have ha := mul_pos (sub_pos.mpr bounds.2) h
  have hb := mul_nonneg bounds.1.le (sq_nonneg (x 0 - x 1))
  linarith

theorem score_mem : MemLp score 2 U₀ := by
  apply memLp_piLp_iff.mpr
  intro i
  fin_cases i
  · exact left_moments.1
  · exact right_moments.1

theorem moments : ScoreMoments U₀ score info := by
  have hi (v : Plane) : MemLp (fun x ↦ ⟪score x, v⟫_ℝ) 2 U₀ := by
    simp only [PiLp.inner_apply, Fin.sum_univ_two, Real.inner_apply]
    exact (left_moments.1.mul_const _).add (right_moments.1.mul_const _)
  refine ⟨positive, ?_, hi, ?_, covariance ▸ scoreCovariance_variance hi⟩
  · change Measurable (WithLp.toLp 2 ∘ fun x ↦ ![left x, right x])
    apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
    apply measurable_pi_iff.mpr
    intro i
    fin_cases i
    · change Measurable left
      unfold left
      fun_prop
    · change Measurable right
      unfold right left
      fun_prop
  intro v
  simp only [PiLp.inner_apply, Fin.sum_univ_two, Real.inner_apply]
  change (∫ x, left x * v 0 + right x * v 1 ∂U₀) = 0
  rw [integral_add ((left_moments.1.integrable (by norm_num)).mul_const _)
    ((right_moments.1.integrable (by norm_num)).mul_const _), integral_mul_const,
    integral_mul_const, left_moments.2.1, right_moments.2.1]
  ring

def physical (m S : ℝ) := score ∘ coord false m S

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {m S : ℝ} (y : IIDSample P (Strong.law (param m S)))

def inputs (n : ℕ) (w : Ω) := (spacing y n w, normalizedScore y (physical m S) n w)

def source (S : ℝ) :=
  let e := expMeasure (1 / (2 * S))
  (e.prod e).prod (multivariateGaussian (0 : Plane) info)

theorem source_prob (hs : 0 < S) : IsProbabilityMeasure (source S) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2 * S by positivity))
  unfold source
  infer_instance

theorem inputs_limit (hs : 0 < S) :
    let := source_prob hs
    TendstoInDistribution (inputs y) atTop id (fun _ ↦ P) (source S) := by
  suffices ∀ {ν : Measure ℝ} (s : IIDSample P ν), ν = uniformLaw (m - S) (m + S) →
      let := source_prob hs
      TendstoInDistribution (fun (n : ℕ) w ↦
        (((n : ℝ) * (sampleMin s n w - (m - S)), (n : ℝ) * (m + S - sampleMax s n w)),
          normalizedScore s (physical m S) n w)) atTop id (fun _ ↦ P) (source S) from
    this y (law_eq m hs)
  intro ν s he
  subst ν
  have hm : Measurable (coord false m S) := by
    unfold coord orient; simp only [Bool.false_eq_true, ite_false]; fun_prop
  let g := coord false m S
  let u : IIDSample P (uniformLaw 0 1) :=
    { obs := fun i ↦ g ∘ s.obs i
      independent := s.independent.comp (fun _ ↦ g) (fun _ ↦ hm)
      law := fun i ↦ (show HasLaw g (uniformLaw 0 1) (uniformLaw (m - S) (m + S)) from
        ⟨hm.aemeasurable, unit_map m hs⟩).comp (s.law i) }
  have hi : MemLp (physical m S) 2 (uniformLaw (m - S) (m + S)) :=
    (show HasLaw g (uniformLaw 0 1) (uniformLaw (m - S) (m + S)) from
      ⟨hm.aemeasurable, unit_map m hs⟩).memLp_comp score_mem
  have hc : TendstoInDistribution (normalizedScore s (physical m S)) atTop id
      (fun _ ↦ P) (multivariateGaussian (0 : Plane) info) := moments.clt u
  have h := uniform_joint_score (show m - S < m + S by linarith) s
    (moments.measurable_score.comp hm) hi hc
  simpa only [source, physical, show m + S - (m - S) = 2 * S by ring] using h

def pair (x : Plane) : Pair := fun b ↦ if b then x 1 else x 0

local notation "G" => (multivariateGaussian (0 : Plane) info)

private theorem nonzero (v : Plane) (hv : v ≠ 0) :
    ∀ᵐ x ∂G, ⟪v, x⟫_ℝ ≠ 0 := by
  have hp : 0 < ⟪v, Matrix.toEuclideanCLM (𝕜 := ℝ) info v⟫_ℝ := by
    rw [Matrix.inner_toEuclideanCLM]
    exact (Matrix.posDef_iff_dotProduct_mulVec.mp positive).2
      (fun h ↦ hv (WithLp.ofLp_injective _ h))
  have hl := Face.gaussian_information_coordinate positive.posSemidef v
  let := nullSingletonClass_gaussianReal (μ := 0) (Real.toNNReal_pos.mpr hp).ne'
  have he := congrArg (fun ν : Measure ℝ ↦ ν {0}) hl.map_eq
  simp only [Measure.map_apply_of_aemeasurable hl.aemeasurable (measurableSet_singleton _),
    measure_singleton] at he
  simpa [ae_iff] using! he

private theorem line (b : Bool) (a : ℝ) :
    ∀ᵐ x ∂G, pair x b + a * pair x (!b) ≠ 0 := by
  let v : Plane := if b then !₂[a, 1] else !₂[1, a]
  have hv : v ≠ 0 := by
    intro h
    cases b
    · simpa [v] using congrArg (fun t : Plane ↦ t 0) h
    · simpa [v] using congrArg (fun t : Plane ↦ t 1) h
  filter_upwards [nonzero v hv] with x hx
  cases b <;> simpa [pair, v, PiLp.inner_apply, Fin.sum_univ_two, Real.inner_apply,
    mul_comm, add_comm] using hx

/-- Neither switching line has mass under the limiting score law. -/
theorem no_ties (hs : 0 < S) (f : Bool → Bool) :
    ∀ᵐ p ∂source S, ∀ b, signal f (pair p.2) b ≠ 0 := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2 * S by positivity))
  unfold source
  suffices h : ∀ᵐ x ∂G, ∀ b, signal f (pair x) b ≠ 0 from
    Measure.quasiMeasurePreserving_snd.ae h
  apply ae_all_iff.mpr
  intro b
  filter_upwards [line b 0, line b r] with x h0 hr
  simp only [zero_mul, add_zero] at h0
  unfold signal
  split
  · rcases le_total 0 (pair x (!b)) with h|h
    · rwa [max_eq_right h]
    · simpa [max_eq_left h] using h0
  simpa using h0

/-- Quadratic optimizer and twice its gain, jointly with the two spacings. -/
def project (f : Bool → Bool) (p : (ℝ × ℝ) × Plane) :=
  let v := solution f (pair p.2)
  (p.1, v, energy v)

theorem projected_limit (hs : 0 < S) (f : Bool → Bool) :
    let := source_prob hs
    TendstoInDistribution (fun n ↦ project f ∘ inputs y n) atTop (project f)
      (fun _ ↦ P) (source S) := by
  let := source_prob hs
  have hc : Continuous pair := by
    apply continuous_pi
    intro b
    cases b <;> simp only [pair, Bool.false_eq_true, ite_false, ite_true] <;> fun_prop
  have hv := continuous_solution f
  have ht : Continuous (project f) := by unfold project energy; fun_prop
  exact (inputs_limit y hs).continuous_comp ht

open TukeyLambdaRegular in
/-- The held-center common score is the sum of the two free scores. -/
theorem common_information : Alias.information = 1 - π ^ 2 / 12 := by
  have he : Alias.score = left + right := by
    funext u
    simp only [Alias.score, TukeyUniformShapeScore.shapeScore, Pi.add_apply, right, left]
    ring
  rw [← Alias.moments.2.2, he, variance_add left_moments.1 right_moments.1,
    left_moments.2.2, right_moments.2.2, cross, r]
  ring

end Asymptotics.FKMLGlobal.Uniform.Cone
