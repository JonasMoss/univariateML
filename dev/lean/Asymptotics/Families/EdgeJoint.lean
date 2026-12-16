module

public import Asymptotics.Basic.ScoreNorm
public import Asymptotics.Families.EdgeSample
public import Asymptotics.Families.EdgeMark
public import Asymptotics.Families.HalfVectorCoupling
public import Asymptotics.Families.HalfPoissonFiniteLaw

set_option linter.style.header false

/-! # Joint compact crossing process and Gaussian bulk score

A compact trial space can vary the join, positive width and fitted shape
simultaneously. The limit is a product with the explicit compound Poisson
law of the marks. The Gaussian covariance is the supplied score covariance.

## Deviations

This theorem assumes the score moments. It concerns the process of
crossing penalties, with width bounded away from zero on the compact
space. The hard decision and the other likelihood terms need separate
arguments.
-/

public section
open Set MeasureTheory ProbabilityTheory Filter
namespace Asymptotics.ThinEdge
open HalfFacePathLaw HalfPoissonFiniteLaw

variable {T : Type*} [MetricSpace T] [CompactSpace T]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L : ℝ → ℝ → ℝ} {c v R : ℝ} {m : ℕ}
  {S : ℝ → EuclideanSpace ℝ (Fin m)} {J : Matrix (Fin m) (Fin m) ℝ}

theorem Family.marked_joint (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hs : ScoreMoments (halfLaw (L v) c) S J) (hR : 0 < R)
    {g : ℝ → C(T, ℝ)} (hg : Continuous g) (hz : ∀ x, R < x → g x = 0) :
    let _ := compound_probability (c := c) hR hg.measurable
    TendstoInDistribution (fun n ω ↦ (markPath s g n ω, normalizedScore s S n ω))
      atTop id (fun _ ↦ P) ((compound c R g).prod (multivariateGaussian 0 J)) := by
  classical
  let _ := h.probability
  let _ := compound_probability (c := c) hR hg.measurable
  obtain ⟨Q,hQ,hchar⟩ := marked_path_limit (ν := halfLaw (L v) c)
    h.density_cont h.density_pos h.peak h.density_zero
    h.density_le hR rfl s g hg.measurable hg.continuousOn hz
  have heq : (Q : Measure C(T, ℝ)) = compound c R g :=
    ext_projection _ _ fun I a ↦ (hchar I a).trans (compound_char h.peak hR hg.measurable I a).symm
  let f (n : ℕ) (x : ℝ) := if n = 0 then 0 else g ((n : ℝ) * x)
  have hf (n : ℕ) (t : T) : Measurable (fun x ↦ f n x t) := by
    by_cases hn : n = 0
    · simp [f,hn]
    simp only [f, ite_eq_right hn]
    exact (ContinuousMap.measurable_eval t).comp (hg.measurable.comp (by fun_prop))
  have hfz (n : ℕ) (x : ℝ) (hx : R / n < x) : f n x = 0 := by
    by_cases hn : n = 0
    · simp [f,hn]
    rw [show f n x = g (n * x) from ite_eq_right hn]
    exact hz _ ((div_lt_iff₀' (Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn))).mp hx)
  have he (n : ℕ) (ω : Ω) : HalfVectorCoupling.samplePath s f n ω = markPath s g n ω := by
    by_cases hn : n = 0
    · subst n
      simp [HalfVectorCoupling.samplePath, markPath]
    simp [HalfVectorCoupling.samplePath, markPath, f, hn]
  have hp := hQ.congr (fun n ↦ ae_of_all _ fun ω ↦ (he n ω).symm) (ae_of_all _ fun _ ↦ rfl)
  have H := HalfVectorCoupling.functional_coupling h.edge hR s f hf hfz hs.measurable_score
    hs.memLp Q ⟨multivariateGaussian 0 J, inferInstance⟩ hp (hs.clt s)
  let _ : IsProbabilityMeasure (Q : Measure C(T, ℝ)) := Q.property
  change TendstoInDistribution _ _ _ _ ((Q : Measure C(T, ℝ)).prod (multivariateGaussian 0 J)) at H
  have hresult := H.congr (fun n ↦ ae_of_all _ fun ω ↦
    congrArg (fun p ↦ (p, normalizedScore s S n ω)) (he n ω)) (ae_of_all _ fun _ ↦ rfl)
  simpa only [heq] using hresult

theorem Family.crossing_joint (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hs : ScoreMoments (halfLaw (L v) c) S J) (hR : 0 < R)
    {D A u : T → ℝ} (hD : Continuous D) (hA : Continuous A) (hu : Continuous u)
    (ha : ∀ t, 0 < A t) (hv : ∀ t, 0 < u t) (hcap : ∀ t, D t ≤ c * R) :
    let g := crossingMark c h.joint hD hA hu ha hv
    let _ := compound_probability (c := c) hR
      (crossingMark_cont c h.joint hD hA hu ha hv).measurable
    TendstoInDistribution (fun n ω ↦ (markPath s g n ω, normalizedScore s S n ω))
      atTop id (fun _ ↦ P) ((compound c R g).prod (multivariateGaussian 0 J)) :=
  h.marked_joint s hs hR (crossingMark_cont c h.joint hD hA hu ha hv)
    (fun _ hx ↦ crossingMark_zero h.joint hD hA hu ha hv h.peak h.zero hcap hx)

end Asymptotics.ThinEdge
