module

public import Asymptotics.Families.PowbendModel
public import Asymptotics.Families.PowbendSelection
public import Asymptotics.ExpFamily.Held.Basic
public import Asymptotics.ExpFamily.Families.Zeta
import all Asymptotics.ExpFamily.Held.Basic
import all Asymptotics.ExpFamily.Families.Zeta

set_option linter.style.header false

/-!
# Power-bend regular maximum likelihood

At every positive cutoff the centered root-n limit in the reported
free coefficients has covariance equal to inverse information. The
maximization includes the zeta face. At a held zero cutoff the
one-dimensional result instead uses the zeta family.

## Deviations

These are fixed-truth statements for measurable sequences maximizing
with probability tending to one. They do not give a Gaussian limit
when a fitted cutoff has true value zero.
-/

@[expose] public section

open Set Filter MeasureTheory ProbabilityTheory
open scoped Matrix

namespace Asymptotics.Powbend

open UnivariateML.Powbend ExpFamily

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "W" => EuclideanSpace ℝ (Fin d)

noncomputable def chart (b : V) (A : W →L[ℝ] V) (q : W) : Param := coord (b + A q)

theorem chart_injective (b : V) {A : W →L[ℝ] V} (hi : Function.Injective A) :
    Function.Injective (chart b A) :=
  fun _ _ h ↦ hi (add_left_cancel (coord_injective h))

theorem chart_affine (b : V) (A : W →L[ℝ] V) (p q : W) :
    chart b A ((1/2 : ℝ) • p + (1/2 : ℝ) • q) =
      (1/2 : ℝ) • chart b A p + (1/2 : ℝ) • chart b A q := by
  simp only [chart, coord, map_add, map_smul, PiLp.add_apply, PiLp.smul_apply,
    Prod.smul_mk, Prod.mk_add_mk, smul_eq_mul]
  congr 1 <;> ring

theorem slice_density (b : V) (A : W →L[ℝ] V) (k : ℕ) (q : W) :
    density (chart b A) k q = model.logDensity k (b + A q) :=
  (logDensity_eq k _).symm

/-- Eventual existence in the open slice. -/
theorem slice_positive (b : V) (A : W →L[ℝ] V) (hi : Function.Injective A)
    {p : W} (hp : p ∈ positive (chart b A))
    (sample : IIDSample P ((model.affineSlice b A).law p)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      ∃ q ∈ positive (chart b A), IsMaxOn
        (sampleLogLikelihood sample (density (chart b A)) n ω) (positive (chart b A)) q := by
  have hmin := model.affineSlice_minimal b A (q := p) hp (minimal hp) hi
  filter_upwards [(model.affineSlice b A).ae_eventually_exists_mle hp hmin sample] with ω hω
  filter_upwards [hω] with n hn
  obtain ⟨q, hq, hm⟩ := hn
  refine ⟨q, hq, fun r hr ↦ ?_⟩
  unfold sampleLogLikelihood
  simp_rw [slice_density, model.affineSlice_logDensity, Finset.sum_add_distrib]
  exact add_le_add_left (hm hr) _

/-- A strict global maximizer, including competition from the zeta face,
almost surely for every sufficiently large sample. -/
theorem slice_eventually (b : V) (A : W →L[ℝ] V) (hi : Function.Injective A)
    {p : W} (hp : p ∈ positive (chart b A))
    (sample : IIDSample P (law (chart b A p))) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      ∃ q ∈ positive (chart b A), ∀ r ∈ fitted (chart b A), r ≠ q →
        sampleLogLikelihood sample (density (chart b A)) n ω r <
        sampleLogLikelihood sample (density (chart b A)) n ω q := by
  revert sample
  rw [show law (chart b A p) = (model.affineSlice b A).law p by
    rw [model.affineSlice_law, model_law]; rfl]
  intro sample
  filter_upwards [slice_positive b A hi hp sample] with ω hω
  filter_upwards [hω, eventually_gt_atTop (0:ℕ)] with n hn hpos
  obtain ⟨q, hq, hm⟩ := hn
  refine ⟨q, hq, fun r hr hne ↦ ?_⟩
  have he := funext (sampleLogLikelihood_eq_fin sample (density (chart b A)) n ω)
  rw [he] at hm ⊢
  exact strict_global (chart_injective b hi) (chart_affine b A) hpos _ hq hm r hr hne

theorem slice_limit (b : V) (A : W →L[ℝ] V) (hi : Function.Injective A)
    {p : W} (hp : p ∈ positive (chart b A))
    (sample : IIDSample P (law (chart b A p))) (m : EstimatorSequence Ω W)
    (hm : MaximizesInProbability sample (density (chart b A)) (fitted (chart b A)) m) :
    Consistent P m.estimate p ∧
      Efficient P m.estimate p ((model.affineSlice b A).information p) := by
  revert sample
  rw [show law (chart b A p) = (model.affineSlice b A).law p by
    rw [model.affineSlice_law, model_law]; rfl]
  intro sample hm
  have h := positive_maximization sample (chart_injective b hi) (chart_affine b A)
    (slice_positive b A hi hp sample) m hm
  apply model.affineSlice_mle_limit_original b A hp (minimal hp) hi sample m
  rw [show (fun k q ↦ model.logDensity k (b + A q)) = density (chart b A) from
    funext fun k ↦ funext fun q ↦ (slice_density b A k q).symm]
  exact h

noncomputable def joint : V → Param := chart 0 (ContinuousLinearMap.id ℝ V)
noncomputable def freeS (w : ℝ) : U → Param := chart !₂[0, w] (Held.direction !₂[1, 0])
noncomputable def freeW (s : ℝ) : U → Param := chart !₂[s, 0] (Held.direction !₂[0, 1])

theorem joint_coord (q : V) : joint q = (q 0, q 1) := by simp [joint, chart, coord]
theorem freeS_coord (w : ℝ) (q : U) : freeS w q = (q 0, w) := by
  rw [freeS, chart, Held.firstSlice_chart]
  rfl
theorem freeW_coord (s : ℝ) (q : U) : freeW s q = (s, q 0) := by
  rw [freeW, chart, Held.secondSlice_chart]
  rfl

theorem joint_limit {p : V} (hp : 0 < p 1) (sample : IIDSample P (law (joint p)))
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (density joint) (fitted joint) m) :
    Consistent P m.estimate p ∧
      Efficient P m.estimate p
      ((model.affineSlice 0 (ContinuousLinearMap.id ℝ V)).information p) := by
  have hp' : p ∈ positive joint := by
    change 0 < (joint p).2
    rw [joint_coord]
    exact hp
  exact slice_limit 0 (ContinuousLinearMap.id ℝ V) (fun _ _ h ↦ h) hp' sample m hm

theorem held_cutoff_limit {w : ℝ} (hw : 0 < w) {p : U}
    (sample : IIDSample P (law (freeS w p))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (density (freeS w)) (fitted (freeS w)) m) :
    Consistent P m.estimate p ∧
      Efficient P m.estimate p ((Held.firstSlice model w).information p) := by
  have hp : p ∈ positive (freeS w) := by
    change 0 < (freeS w p).2
    rw [freeS_coord]
    exact hw
  exact slice_limit !₂[0, w] (Held.direction !₂[1, 0])
    (Held.direction_injective (fun h ↦ one_ne_zero (congrArg (fun x : V ↦ x 0) h)))
    hp sample m hm

theorem held_shape_limit (s : ℝ) {p : U} (hp : 0 < p 0)
    (sample : IIDSample P (law (freeW s p))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (density (freeW s)) (fitted (freeW s)) m) :
    Consistent P m.estimate p ∧
      Efficient P m.estimate p ((Held.secondSlice model s).information p) := by
  have hp' : p ∈ positive (freeW s) := by
    change 0 < (freeW s p).2
    rw [freeW_coord]
    exact hp
  exact slice_limit !₂[s, 0] (Held.direction !₂[0, 1])
    (Held.direction_injective (fun h ↦ one_ne_zero (congrArg (fun x : V ↦ x 1) h)))
    hp' sample m hm

theorem zero_density : density (freeS 0) = Zeta.logDensity := by
  ext k q
  have he : weight (q 0, 0) = fun n ↦ rank n ^ (-(q 0)) := by
    funext n
    simp [weight_formula]
  rw [density, freeS_coord, logMass, Z, he, potential, Zeta.logDensity]
  simp [rank, Zeta.normalizer]

theorem zero_domain : fitted (freeS 0) = Zeta.domain := by
  ext q
  change freeS 0 q ∈ domain ↔ 1 < q 0
  simp [freeS_coord, domain]

theorem zero_law {p : U} (hp : 1 < p 0) : law (freeS 0 p) = Zeta.model.law p := by
  apply Measure.ext_of_singleton
  intro k
  rw [singleton_mass, Zeta.singleton_mass p hp]
  change ENNReal.ofReal (Real.exp (density (freeS 0) k p)) = _
  rw [zero_density, Zeta.logDensity, Real.exp_sub]
  have hadm : freeS 0 p ∈ domain := by
    rw [freeS_coord]
    exact Or.inr ⟨rfl, hp⟩
  have hz := Z_pos hadm
  rw [freeS_coord, Z] at hz
  simp only [weight_formula, neg_zero, zero_mul, Real.exp_zero, mul_one] at hz
  rw [Real.exp_log (show 0 < Zeta.normalizer (p 0) from hz),
    Real.rpow_def_of_pos (by positivity)]
  congr 3
  ring

theorem held_zero_limit {p : U} (hp : 1 < p 0)
    (sample : IIDSample P (law (freeS 0 p))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (density (freeS 0)) (fitted (freeS 0)) m) :
    Consistent P m.estimate p ∧
      Efficient P m.estimate p (Zeta.information p) := by
  revert sample
  rw [zero_law hp]
  intro sample hm
  rw [zero_density, zero_domain] at hm
  exact Zeta.mle_limit hp sample m hm

end Asymptotics.Powbend

end
