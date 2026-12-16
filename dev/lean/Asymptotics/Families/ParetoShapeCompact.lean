module

public import Asymptotics.Families.ParetoShapeBasic
public import Asymptotics.Families.ParetoJointCompact

set_option linter.style.header false

/-!
# Compact consistency with free Pareto threshold and upper shape

Among upper shapes on a compact slice, the smallest gives the heaviest
right tail. Factoring out the beta normalizer therefore reduces domination
to the fixed-shape envelope. The support identifies the threshold, then
the GB2 model on log excesses identifies the shape.

## Deviations

Power, scale and lower beta shape are held at truth. The lower exponent
exceeds one and the fitting set is compact. The total log likelihood
loss may vanish in probability.
-/

public section

open Set Filter Topology MeasureTheory Real

namespace Asymptotics.ParetoShapeGlobal

open ParetoClanMoving

variable {p : GB2.Parameter}

private theorem params_continuous (p : GB2.Parameter) : Continuous (params p) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i <;> first | exact continuous_const | exact continuous_id

private theorem beta_continuous (hp : p ∈ GB2.domain) :
    ContinuousOn (fun b : ℝ ↦ UnivariateML.Beta.logBeta (p 1, b)) (Ioi 0) :=
  GB2.continuousOn_logBeta.comp (params_continuous p).continuousOn (fun _ hb ↦ params_mem hp hb)

theorem joint_continuous (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) :
    ContinuousOn (fun z : ℝ × (ℝ × ℝ) ↦ D z.1 (z.2.1, params p z.2.2))
      (univ ×ˢ region) :=
  ParetoJointCompact.joint_continuous.comp
    (f := fun z : ℝ × (ℝ × ℝ) ↦ (z.1, z.2.1, params p z.2.2))
    (continuous_fst.prodMk ((continuous_fst.comp continuous_snd).prodMk
      ((params_continuous p).comp (continuous_snd.comp continuous_snd)))).continuousOn
    (fun _ hz ↦ ⟨mem_univ _, params_mem hp hz.2, ha⟩)

/-- Joint identification on the superunit slice. -/
theorem identifiable (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {t : ℝ} {z : ℝ × ℝ} (hz : z ∈ region)
    (he : (fun x ↦ D x (t, p)) =ᵐ[volume] fun x ↦ D x (z.1, params p z.2)) :
    (t, p 2) = z := by
  have h := ParetoJointCompact.identifiable (w := (t, p)) (v := (z.1, params p z.2))
    ⟨hp, ha⟩ ⟨params_mem hp hz, ha⟩ he
  exact congrArg (fun q : Param ↦ (q.1, q.2 2)) h

/-- Removing the beta normalizer leaves a decreasing function of upper shape. -/
theorem density_le_smaller_shape (p : GB2.Parameter)
    {a b c : ℝ} (hab : a ≤ b) (hc : c ≤ UnivariateML.Beta.logBeta (p 1, b)) (x t : ℝ) :
    D x (t, params p b) ≤ exp (UnivariateML.Beta.logBeta (p 1, a) - c) *
      D x (t, params p a) := by
  change density t (p 3) (p 0) (p 1) b x ≤ _ * density t (p 3) (p 0) (p 1) a x
  by_cases hx : t < x
  · rw [density, density, ite_eq_left hx, ite_eq_left hx, ← exp_add,
      GB2LogLaw.logDensity_eq, GB2LogLaw.logDensity_eq]
    have hl : 0 ≤ log (1 + exp (p 0 * (log (x - t) - log (p 3)))) :=
      Real.log_nonneg (le_add_of_nonneg_right (exp_pos _).le)
    apply Real.exp_le_exp.mpr
    linarith only [hc, mul_le_mul_of_nonneg_right hab hl]
  · simp [density, hx]

theorem compact_envelope (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (hne : K.Nonempty) :
    ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
      ∀ x z, z ∈ K → D x (z.1, params p z.2) ≤ G x := by
  obtain ⟨a, haK, hmin⟩ := hK.exists_isMinOn hne continuous_snd.continuousOn
  have hβ : ContinuousOn (fun z : ℝ × ℝ ↦ UnivariateML.Beta.logBeta (p 1, z.2)) K :=
    (beta_continuous hp).comp continuous_snd.continuousOn (fun _ hz ↦ hKD hz)
  obtain ⟨c, hc⟩ := hK.bddBelow_image hβ
  have hp' : params p a.2 ∈ GB2.domain := params_mem hp (hKD haK)
  obtain ⟨G, hm, hn, hi, hG⟩ :=
    ParetoThresholdGlobal.compact_envelope hp' ha (hK.image continuous_fst)
  let C := exp (UnivariateML.Beta.logBeta (p 1, a.2) - c)
  have hC : 0 ≤ C := (exp_pos _).le
  refine ⟨fun x ↦ C * G x, hm.const_mul _, fun x ↦ mul_nonneg hC (hn x), hi.const_mul _, ?_⟩
  intro x z hz
  exact (density_le_smaller_shape p (hmin hz) (hc ⟨z, hz, rfl⟩) x z.1).trans
    (mul_le_mul_of_nonneg_left (hG x z.1 ⟨z, hz, rfl⟩) hC)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem compact_exclusion (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (ht : (t, p 2) ∈ K)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun x ↦ log (D x (t, p)))
      (criterion p)) (K ∩ {z | ε ≤ dist z (t, p 2)}) δ := by
  apply ParetoJointCompact.compact_exclusion (fun z : ℝ × ℝ ↦ (z.1, params p z.2))
    (continuous_fst.prodMk ((params_continuous p).comp continuous_snd))
    _ hK (fun _ hz ↦ ⟨params_mem hp (hKD hz), ha⟩) ht
    (compact_envelope hp ha hK hKD ⟨_, ht⟩) s ε hε
  exact fun _ _ _ _ h ↦ congrArg (fun q : Param ↦ (q.1, q.2 2)) h

/-- Joint consistency for all superunit exponents on a compact fitting set. -/
theorem compact_consistent (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t : ℝ) {K : Set (ℝ × ℝ)} (hK : IsCompact K) (hKD : K ⊆ region) (ht : (t, p 2) ∈ K)
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω (ℝ × ℝ))
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0 ≤ slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : NearMaximum P (extendedTotal s (criterion p)) K m slack) :
    Consistent P m.estimate (t, p 2) := by
  exact ParetoJointCompact.consistent_of_exclusion (fun z : ℝ × ℝ ↦ (z.1, params p z.2))
    ht s (compact_exclusion hp ha t hK hKD ht s) m slack hs0 hs hm

end Asymptotics.ParetoShapeGlobal
end
