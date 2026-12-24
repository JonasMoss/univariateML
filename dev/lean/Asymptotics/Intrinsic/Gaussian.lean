module

public import Asymptotics.Intrinsic.Selection
public import Asymptotics.Basic.Gaussian

set_option linter.style.header false

/-!
# A Gaussian law for the maximum likelihood distribution

## Deviations

The ball tail bound and centered linear approximation are inputs. The
frame has finitely many orthonormal score directions. Reachability is
pointwise at every statistical scale. The result concerns linear tangent
spaces, with no optimizer existence assertion.
-/

@[expose] public section
open MeasureTheory RealInnerProductSpace InnerProductSpace ProbabilityTheory Filter Topology Set

namespace Asymptotics.Intrinsic

variable {X Ω : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
    {P : Measure Ω} {ν μ : Measure X} [IsProbabilityMeasure P]
    {p : X → ℝ} {Q : Set (X → ℝ)}
    {T : Submodule ℝ (Lp ℝ 2 μ)} [T.HasOrthogonalProjection] {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin d)
variable {s : X → EuclideanSpace ℝ (Fin d)} {a : (X → ℝ) → EuclideanSpace ℝ (Fin d)}

/-- The identity Gram operator and centering imply the standard score CLT. -/
theorem FlatModel.score_limit (H : FlatModel μ ν p Q s a T) (S : IIDSample P ν)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0) :
    TendstoInDistribution (normalizedScore S s) atTop id (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  have hi (u : V) : MemLp (fun x ↦ ⟪s x, u⟫) 2 ν := by
    have hcont : Continuous (fun x : V ↦ ⟪x, u⟫) := continuous_id.inner continuous_const
    refine (H.moment.norm.mul_const ‖u‖).mono'
      (hcont.measurable.comp H.score).aestronglyMeasurable ?_
    exact ae_of_all _ fun x ↦ abs_real_inner_le_norm _ _
  have hint : Integrable (gram s) ν := by
    borelize (V →L[ℝ] V)
    have hh : Continuous (fun u : V ↦ rankOne ℝ u u) :=
      ((rankOne ℝ (E := V) (F := V)).continuous.comp continuous_id).clm_apply continuous_id
    apply (integrable_norm_iff (hh.measurable.comp H.score).aestronglyMeasurable).mp
    simpa only [Function.comp_apply, norm_rankOne, sq] using
      (memLp_two_iff_integrable_sq_norm H.moment.aestronglyMeasurable).mp H.moment
  have hM : ScoreMoments ν s 1 := by
    refine ⟨Matrix.PosDef.one, H.score, hi, hc, fun u ↦ ?_⟩
    have hu : Integrable (fun x ↦ gram s x u) ν :=
      (ContinuousLinearMap.apply ℝ V u).integrable_comp hint
    have he := integral_inner (𝕜 := ℝ) hu u
    rw [← ContinuousLinearMap.integral_apply hint, H.isotropic] at he
    rw [variance_eq_integral (hi u).aemeasurable, hc, map_one]
    simp only [gram, rankOne_apply, real_inner_smul_right, real_inner_comm u, ← sq,
      ContinuousLinearMap.id_apply] at he
    simp only [sub_zero, real_inner_comm u]
    exact he
  simpa only [inv_one, map_one, one_apply_eq_self] using
    hM.inverse_information_clt S

/-- Pointwise recovery at every scale upgrades to simultaneous recovery
on bounded sets. This avoids a measurable selection of oracle competitors. -/
theorem compact_reach (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (h : ∀ u : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ) (B : ℝ) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ n : ℕ in atTop, ∀ u : V, ‖u‖ ≤ B → ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ := by
  obtain ⟨F, hF⟩ := (isCompact_closedBall (0 : V) B).elim_finite_subcover
    (fun u : V ↦ Metric.ball u (δ / 2)) (fun _ ↦ Metric.isOpen_ball)
    (fun u _ ↦ mem_iUnion.mpr ⟨u, Metric.mem_ball_self (half_pos hd)⟩)
  have he : ∀ᶠ n : ℕ in atTop, ∀ u ∈ F, ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ / 2 :=
    (eventually_all_finset F).mpr fun u _ ↦ h u _ (half_pos hd)
  filter_upwards [he] with n hn
  intro u hu
  obtain ⟨v, hv⟩ := mem_iUnion.mp (hF (show u ∈ Metric.closedBall (0 : V) B by
    simpa [Metric.mem_closedBall] using hu))
  obtain ⟨hvF, hvu⟩ := mem_iUnion.mp hv
  obtain ⟨q, hm, hq⟩ := hn v hvF
  refine ⟨q, hm, (norm_sub_le_norm_sub_add_norm_sub _ (J v) _).trans_lt ?_⟩
  rw [← map_sub, J.norm_map, norm_sub_rev v u]
  rw [Metric.mem_ball, dist_eq_norm] at hvu
  linarith

theorem FlatModel.score_reach (H : FlatModel μ ν p Q s a T)
    (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ) {Y : ℕ → Ω → V} (ht : BoundedInProbability P Y)
    (h : ∀ u : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ)
    (ε η : ℝ) (he : 0 < ε) (hη : 0 < η) :
    ∃ R : ℝ, 0 < R ∧ ∀ᶠ n : ℕ in atTop, P.real {ω | ¬ ∃ q ∈ Q,
      n * hellingerSq μ p q ≤ R ^ 2 ∧ ‖scaled μ p n q - J (Y n ω)‖ ^ 2 ≤ ε} < η := by
  obtain ⟨B, hb, ht'⟩ := ht _ (ENNReal.ofReal_pos.mpr hη)
  have hs := Real.sqrt_pos.mpr he
  refine ⟨Real.sqrt ε + B, by positivity, ?_⟩
  filter_upwards [ht', compact_reach J h B hs] with n hn hr
  have hh := (ENNReal.toReal_lt_toReal (measure_ne_top _ _) ENNReal.ofReal_ne_top).mpr hn
  rw [ENNReal.toReal_ofReal hη.le] at hh
  refine lt_of_le_of_lt (measureReal_mono ?_) hh
  intro ω hbad
  by_contra ho
  obtain ⟨q, hm, hq⟩ := hr (Y n ω) (le_of_not_gt ho)
  apply hbad
  refine ⟨q, hm, ?_, ?_⟩
  · have hnorm := norm_le_norm_sub_add (scaled μ p n q) (J (Y n ω))
    rw [J.norm_map] at hnorm
    have hu := pow_le_pow_left₀ (norm_nonneg _) (hnorm.trans
      (add_le_add hq.le (le_of_not_gt ho))) 2
    rw [H.scaled_sq n hm] at hu
    linarith only [hu, sq_nonneg (Real.sqrt ε + B)]
  · exact (pow_le_pow_left₀ (norm_nonneg _) hq.le 2).trans_eq (Real.sq_sqrt he.le)

/-- The fitted doubled root chord converges to a standard Gaussian on
the image of the tangent isometry. Only the tangent space has coordinates.
The trials themselves are indexed by their actual densities. -/
theorem FlatModel.gaussian_limit [MeasurableSpace (Lp ℝ 2 μ)] [BorelSpace (Lp ℝ 2 μ)]
    [SecondCountableTopology (Lp ℝ 2 μ)] (H : FlatModel μ ν p Q s a T)
    (S : IIDSample P ν) (hp : p ∈ Q) (J : V →ₗᵢ[ℝ] Lp ℝ 2 μ)
    (hc : ∀ u : V, (∫ x, ⟪s x, u⟫ ∂ν) = 0)
    (hreach : ∀ u : V, ∀ δ : ℝ, 0 < δ → ∀ᶠ n : ℕ in atTop,
      ∃ q ∈ Q, ‖scaled μ p n q - J u‖ < δ)
    (htail : ∃ C : ℝ, 0 ≤ C ∧ ∀ᶠ n : ℕ in atTop, ∀ R : ℝ, 2 ≤ R →
      P {ω | ∃ q : Q, n * hellingerSq μ p q.val ≤ 4 * R ^ 2 ∧
        R ^ 2 / 2 ≤ fluctuation (Finset.range n) (fun i ↦ S.obs i ω) μ p q.val} ≤
        ENNReal.ofReal (C / R))
    (hlin : ∀ R ε η : ℝ, 0 < R → 0 < ε → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ∃ q ∈ Q, hellingerSq μ p q ≤ (R / Real.sqrt n) ^ 2 ∧
        ε ≤ |fluctuation (Finset.range n) (fun i ↦ S.obs i ω) μ p q -
          ⟪J (normalizedScore S s n ω), scaled μ p n q⟫|} < η)
    {fit : ℕ → Ω → X → ℝ}
    (hf : ∀ δ η : ℝ, 0 < δ → 0 < η → ∀ᶠ n : ℕ in atTop,
      P.real {ω | ¬ Compares S p Q n ω (fit n ω) δ} < η)
    (hm : ∀ n, AEMeasurable (fun ω ↦ scaled μ p n (fit n ω)) P) :
    TendstoInDistribution (fun n ω ↦ scaled μ p n (fit n ω)) atTop J (fun _ ↦ P)
      (multivariateGaussian (0 : V) 1) := by
  have hz := H.score_limit S hc
  have h : RootControl S μ p Q (fun n ω ↦ J (normalizedScore S s n ω)) :=
    ⟨htail, hlin, H.score_reach J (boundedInProbability_of_limit hz) hreach⟩
  exact h.law_limit H hp hf hm (hz.continuous_comp J.continuous)

end Asymptotics.Intrinsic
end
