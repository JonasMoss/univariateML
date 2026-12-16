module

public import Asymptotics.Local.ScoreLimit
public import Asymptotics.Families.TukeyFittedExpansion
public import Asymptotics.Families.TukeyFittedSigns

set_option linter.style.header false

/-! # Global Tukey estimator laws below shape one half

The principal information block determines the Gaussian step on every
coordinate slice. Only a free location together with a free shape can
activate the lower bound. Then the same step yields a projection and a
joint limit for the estimate and the indicator of exact contact.

## Deviations

The truth is fixed. The estimator is measurable and maximizes the extended
likelihood with probability tending to one. Such estimators exist by
`slice_global`. Exact contact refers to the optimizer, not to a numerical
tolerance on a nearly maximizing sequence.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin k)

variable (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e) (hl : p 2 < 1 / 2)
  (s : IIDSample P (law p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
  (hm : Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m)

noncomputable def scoreStep (n : ℕ) (ω : Ω) : E :=
  op ((information p).submatrix e e)⁻¹ (normalizedScore s (freeScore e p) n ω)

noncomputable def boundStep (j : Fin k) : E → E :=
  let v : E := EuclideanSpace.single j 1
  Face.project v (op ((information p).submatrix e e)⁻¹ v)

include hp hl hm

theorem exact_consistent : Consistent P m.estimate (Held.freeTruth e p) :=
  (slice_global e hp (by linarith) s).2 m (fun _ _ ↦ 0)
    (by rw [tendstoInMeasure_iff_norm]; intro ε hε; simp [hε.not_ge]) hm.near_zero

theorem interior_exact_limit (hint : 0 ∈ range e → 2 ∈ range e → -1 < p 2) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
    Efficient P m.estimate (Held.freeTruth e p) ((information p).submatrix e e) ∧
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate (Held.freeTruth e p) n ω -
      scoreStep e s n ω) atTop (fun _ ↦ 0) := by
  have h := exact_consistent e hp hl s m hm
  have mom : ScoreMoments (law p) (freeScore e p) ((information p).submatrix e e) :=
    held_scoreMoments (trialDomain_wide e hp).1 hl e
  have hg := fitted_interior e hp hl s m hm hint
  have hr := fitted_expansion e hp hl s m hm
  exact ⟨h, score_interior_limit s mom m h (g := fittedScore e s m) hr hg,
    score_interior_approx s mom m (t := Held.freeTruth e p) (g := fittedScore e s m) hr hg⟩

theorem boundary_exact_limit (hmu : 0 ∈ range e) (hb : p 2 = -1) (j : Fin k) (hj : e j = 2) :
    OneBoundLimit P m.estimate (Held.freeTruth e p) (EuclideanSpace.single j 1)
      ((information p).submatrix e e) ∧
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate (Held.freeTruth e p) n ω -
      boundStep (p := p) e j (scoreStep e s n ω)) atTop (fun _ ↦ 0) := by
  have mom : ScoreMoments (law p) (freeScore e p) ((information p).submatrix e e) :=
    held_scoreMoments (trialDomain_wide e hp).1 hl e
  let v : E := EuclideanSpace.single j 1
  have hv : v ≠ 0 := by
    intro h
    have hj' := congrArg (fun a : E ↦ a j) h
    simp [v] at hj'
  have hr := fitted_expansion e hp hl s m hm
  have hvi := fitted_bound e hp hl s m hm hmu hb j hj
  exact ⟨score_bound_limit s mom m (exact_consistent e hp hl s m hm)
    (g := fittedScore e s m) hr v hv hvi,
    (score_bound_approx s mom m (t := Held.freeTruth e p) (g := fittedScore e s m)
      hr v hv hvi).1⟩

open scoped ENNReal in
theorem boundary_selection (hmu : 0 ∈ range e) (hb : p 2 = -1) (j : Fin k) (hj : e j = 2) :
    Tendsto (fun n ↦ P {ω | (slice e p (m.estimate n ω)) 2 = -1}) atTop (𝓝 (1 / 2)) := by
  have h := (boundary_exact_limit e hp hl s m hm hmu hb j hj).1.2.2.2
  have he (z : E) :
      ⟪EuclideanSpace.single j (1 : ℝ), z - Held.freeTruth e p⟫_ℝ = 0 ↔
        slice e p z 2 = -1 := by
    rw [← hj,slice,Held.chart_free]
    simp [EuclideanSpace.inner_single_left,Held.freeTruth,hj,hb,add_eq_zero_iff_eq_neg]
  simp_rw [he] at h
  exact h

end Asymptotics.TukeyLambdaRegular.Seam
