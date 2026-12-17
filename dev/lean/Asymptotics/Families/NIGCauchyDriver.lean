module

public import Asymptotics.Families.NIGCauchyCoupling
public import Asymptotics.Families.NIGCauchyRegular
public import Asymptotics.Families.NIGCauchySum
public import Asymptotics.Families.NIGCauchyIndependent
import Mathlib.Tactic

/-!
# Tail data and Gaussian score at the Cauchy apex

The signed sum, optimizing pair and optimized tail objective are all
functions of one marked exponential race. Their joint limit with the
normalized score uses a Gaussian independent of the entire race.

## Deviations

The tail quantities here are the limiting ones. The connection to
finite-sample maximizers is a separate pathwise comparison.
-/

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGCauchy

abbrev TailData := ℝ × (ℝ × ℝ) × ℝ

noncomputable def driver (held : Bool) (p : BhattRace.Path) : TailData :=
  let S := signedSum p
  let a := winner held (p.2, S)
  (S, a, objective (points p.2) S a)

private theorem penalty_measurable {a : BhattRace.Path → ℝ × ℝ} (ha : Measurable a)
    (hpos : ∀ p, 0 ≤ (a p).1) :
    Measurable (fun p ↦ penalty (points p.2) (a p).1) := by
  unfold penalty
  refine Measurable.tsum (f := fun i p ↦ cost ((a p).1 * points p.2 i)) ?_
  intro i
  have hpoints : Measurable (fun p : BhattRace.Path ↦ points p.2 i) := by
    unfold points BhattDepth.arrival
    fun_prop
  have hc : Continuous (fun x : ℝ ↦ cost (max x 0)) :=
    cost_continuous.comp_continuous (by fun_prop) (fun _ ↦ le_max_right _ _)
  have he : (fun p ↦ cost ((a p).1 * points p.2 i)) =
      (fun x : ℝ ↦ cost (max x 0)) ∘ (fun p ↦ (a p).1 * points p.2 i) := by
    funext p
    exact congrArg cost (max_eq_left (mul_nonneg (hpos p) (abs_nonneg _))).symm
  rw [he]
  exact hc.measurable.comp (ha.fst.mul hpoints)

private theorem measurable_tail {a : BhattRace.Path → ℝ × ℝ} (ha : Measurable a)
    (hpos : ∀ p, 0 ≤ (a p).1) :
    Measurable (fun p ↦ (signedSum p, a p, objective (points p.2) (signedSum p) (a p))) := by
  have h : Measurable (fun p ↦ objective (points p.2) (signedSum p) (a p)) := by
    exact ((((ha.fst.pow_const (2:ℕ)).sub (ha.snd.pow_const (2:ℕ))).sqrt.add
      (signedSum_measurable.mul ha.snd))).sub (penalty_measurable ha hpos)
  exact signedSum_measurable.prodMk (ha.prodMk h)

theorem driver_measurable (held : Bool) : Measurable (driver held) := by
  let a (p : BhattRace.Path) := winner held (p.2, signedSum p)
  have ha : Measurable a :=
    (winner_measurable held).comp (measurable_snd.prodMk signedSum_measurable)
  have hpos (p : BhattRace.Path) : 0 ≤ (a p).1 := by
    change 0 ≤ shape held (p.2, signedSum p)
    by_cases hp : p.2 ∈ LeftEMGEdgeUnique.good
    · exact (shape_spec held (a := (p.2, signedSum p)) hp).1.le
    · simp [shape,hp]
  change Measurable (fun p ↦ (signedSum p, a p, objective (points p.2) (signedSum p) (a p)))
  exact measurable_tail ha hpos

noncomputable def input (held : Bool) (n : ℕ) (w : Z) :=
  (driver held w.1, bulk n w.1)

theorem input_measurable (held : Bool) (n : ℕ) : Measurable (input held n) :=
  ((driver_measurable held).prodMk (bulk_measurable scoreMoments n)).comp measurable_fst

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem input_limit (s : IIDSample P (cauchyMeasure 0 1)) (held : Bool) :
    TendstoInDistribution (input held) atTop
      (fun p : BhattRace.Path × V ↦ (driver held p.1, p.2))
      (fun _ ↦ R)
      (BhattRace.law.prod (multivariateGaussian 0 (CauchyLocScale.information center))) := by
  have hm : Measurable (fun w : Z ↦ driver held w.1) :=
    (driver_measurable held).comp measurable_fst
  exact joint_bulk_coupled s scoreMoments (A := fun _ (w : Z) ↦ driver held w.1)
    (show MeasurePreserving Prod.fst R BhattRace.law from measurePreserving_fst)
    (driver_measurable held) (fun _ ↦ hm.aemeasurable)
    (tendstoInMeasure_of_tendsto_ae (fun _ ↦ hm.aestronglyMeasurable)
      (ae_of_all _ fun _ ↦ tendsto_const_nhds))

end Asymptotics.NIGCauchy
