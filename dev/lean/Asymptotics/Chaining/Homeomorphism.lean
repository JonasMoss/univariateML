module

public import Asymptotics.Reparam.Delta
public import Mathlib.Topology.Order.MonotoneContinuity
public import Mathlib.Analysis.SpecialFunctions.Pow.Real

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Chaining

/-- Exact optimizer correspondence on parameter subtypes, without any
differentiability or nonsingular-Jacobian requirement. -/
theorem homeomorph_isMaxOn_iff {E F : Type*} [TopologicalSpace E] [TopologicalSpace F]
    {s : Set E} {t : Set F} (g : s ≃ₜ t) (L : E → ℝ) (K : F → ℝ)
    (h : ∀ x : s, L x = K (g x)) (x : s) :
    IsMaxOn L s x ↔ IsMaxOn K t (g x) := by
  constructor
  · intro hm y hy
    obtain ⟨z, hz⟩ := g.surjective ⟨y, hy⟩
    have hz' : (g z : F) = y := congrArg Subtype.val hz
    change K y ≤ K (g x)
    rw [← hz', ← h z, ← h x]
    exact hm z.property
  · intro hm y hy
    change L (⟨y, hy⟩ : s) ≤ L x
    rw [h ⟨y, hy⟩, h x]
    exact hm (g ⟨y, hy⟩).property

/-- Exact correspondence of failure probabilities for sequences taking
values in the parameter domains. -/
theorem homeomorph_maximizes_in_probability_iff {Ω X E F : Type*}
    [MeasurableSpace Ω] [MeasurableSpace X] [TopologicalSpace E] [TopologicalSpace F]
    {P : Measure Ω} {ν : Measure X} (sample : IIDSample P ν)
    {s : Set E} {t : Set F} (g : s ≃ₜ t)
    (L : X → E → ℝ) (K : X → F → ℝ) (h : ∀ θ : s, ∀ x, L x θ = K x (g θ))
    (m : ℕ → Ω → s) :
    Tendsto (fun n ↦ P {w | ¬ IsMaxOn (sampleLogLikelihood sample L n w) s (m n w)}) atTop (𝓝 0) ↔
    Tendsto (fun n ↦ P {w | ¬ IsMaxOn (sampleLogLikelihood sample K n w) t (g (m n w))}) atTop (𝓝 0) := by
  have he (n : ℕ) (w : Ω) (θ : s) :
      sampleLogLikelihood sample L n w θ = sampleLogLikelihood sample K n w (g θ) := by
    simp only [sampleLogLikelihood, h]
  have hset (n : ℕ) : {w | ¬ IsMaxOn (sampleLogLikelihood sample L n w) s (m n w)} =
      {w | ¬ IsMaxOn (sampleLogLikelihood sample K n w) t (g (m n w))} := by
    ext w
    exact not_congr (homeomorph_isMaxOn_iff g _ _ (he n w) (m n w))
  simp_rw [hset]

variable {Ω Ω' E F : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    [NormedAddCommGroup E] [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
    [NormedAddCommGroup F] [NormedSpace ℝ F] [MeasurableSpace F] [BorelSpace F]
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ω'} [IsProbabilityMeasure Q]

omit [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
  [NormedSpace ℝ F] [MeasurableSpace F] [BorelSpace F] [IsProbabilityMeasure P] in
/-- Consistency transfers through a parameter-set homeomorphism. The
estimators take values in the source domain (not arbitrary ambient values). -/
theorem homeomorph_consistent {s : Set E} {t : Set F} (g : s ≃ₜ t)
    {m : ℕ → Ω → s} {x : s}
    (h : Consistent P (fun n w ↦ (m n w : E)) x) :
    Consistent P (fun n w ↦ (g (m n w) : F)) (g x) := by
  rw [Consistent, tendstoInMeasure_iff_dist] at h ⊢
  intro ε hε
  obtain ⟨δ, hδ, hu⟩ := Metric.continuousAt_iff.mp g.continuous.continuousAt ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (h δ hδ)
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw
  exact le_of_not_gt fun hnear ↦ (not_lt_of_ge hw) (hu hnear)

omit [NormedSpace ℝ E] [NormedSpace ℝ F] in
/-- A triangular continuous mapping theorem: locally uniform convergence of
rescaled coordinate maps on bounded balls suffices for any tight source
limit. Different coordinatewise rates are allowed in the maps `gₙ`.
No derivative of the original parameter transformation is required. -/
theorem scaled_map_limit [SecondCountableTopology F]
    {a : ℕ → Ω → E} {Z : Ω' → E} {gₙ : ℕ → E → F} {g : E → F}
    (h : TendstoInDistribution a atTop Z (fun _ ↦ P) Q)
    (hg : Continuous g) (hm : ∀ n, AEMeasurable (gₙ n ∘ a n) P)
    (hu : ∀ R ε : ℝ, 0 < ε → ∀ᶠ n in atTop,
      ∀ x, ‖x‖ ≤ R → ‖gₙ n x - g x‖ < ε) :
    TendstoInDistribution (fun n ↦ gₙ n ∘ a n) atTop (g ∘ Z) (fun _ ↦ P) Q := by
  have hc := h.continuous_comp hg
  apply limit_of_sub_tendstoInMeasure hc hm
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨R, _, ht⟩ := boundedInProbability_of_limit h η hη
  filter_upwards [ht, hu R ε hε] with n hn hu
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  exact lt_of_not_ge fun hr ↦ (not_lt_of_ge (by simpa [Function.comp_def] using hw)) (hu _ hr)

omit [NormedSpace ℝ F] in
/-- Domain-aware form of scaled transfer: `scale n` may scale different
components at different rates. The rescaled inverse coordinate map need
only agree with `gₙ` on the rescaled parameter domain. In particular, the
homeomorphism need not have an invertible derivative. -/
theorem scaled_homeomorph_limit [SecondCountableTopology F]
    {s : Set E} {t : Set F} (g : s ≃ₜ t) {x : s}
    {m : ℕ → Ω → s} {Z : Ω' → E}
    (scale : ℕ → F → F) (gₙ : ℕ → E → F) (G : E → F)
    (h : TendstoInDistribution (rootNError (fun n w ↦ (m n w : E)) x)
      atTop Z (fun _ ↦ P) Q)
    (hG : Continuous G)
    (hagree : ∀ (n : ℕ) (u : s),
      gₙ n (Real.sqrt (n : ℝ) • ((u : E) - x)) = scale n ((g u : F) - g x))
    (hm : ∀ n, AEMeasurable (fun w ↦ scale n ((g (m n w) : F) - g x)) P)
    (hu : ∀ R ε : ℝ, 0 < ε → ∀ᶠ n in atTop,
      ∀ y, ‖y‖ ≤ R → ‖gₙ n y - G y‖ < ε) :
    TendstoInDistribution (fun n w ↦ scale n ((g (m n w) : F) - g x))
      atTop (G ∘ Z) (fun _ ↦ P) Q := by
  have he (n : ℕ) :
      gₙ n ∘ rootNError (fun k w ↦ (m k w : E)) x n =
        (fun w ↦ scale n ((g (m n w) : F) - g x)) :=
    funext fun w ↦ hagree n (m n w)
  exact (scaled_map_limit h hG (fun n ↦ by rw [he n]; exact hm n) hu).congr
    (fun n ↦ ae_of_all _ fun w ↦ congrFun (he n) w) (ae_of_all _ fun _ ↦ rfl)

section Cube

/-- The cube map on the real line is an order isomorphism; its inverse
is the signed cube root. -/
noncomputable def cubeOrderIso : ℝ ≃o ℝ :=
  (show Odd (3 : ℕ) by decide).strictMono_pow.orderIsoOfSurjective (fun x : ℝ ↦ x^3) (by
    intro y
    by_cases hy : 0 ≤ y
    · refine ⟨y ^ (1/3 : ℝ), ?_⟩
      change (y ^ (1/3 : ℝ))^3 = y
      rw [← Real.rpow_natCast, ← Real.rpow_mul hy]
      norm_num
    · have hy' : 0 ≤ -y := by linarith
      refine ⟨-((-y) ^ (1/3 : ℝ)), ?_⟩
      change (-((-y) ^ (1/3 : ℝ)))^3 = y
      rw [show (-((-y) ^ (1/3 : ℝ)))^3 = -(((-y) ^ (1/3 : ℝ))^3) by ring,
        ← Real.rpow_natCast, ← Real.rpow_mul hy']
      norm_num)

/-- Signed cube root, continuous as an order isomorphism of the real line. -/
noncomputable def cubeRootHomeomorph : ℝ ≃ₜ ℝ := cubeOrderIso.symm.toHomeomorph

theorem cubeRootHomeomorph_cube (x : ℝ) : (cubeRootHomeomorph x)^3 = x :=
  cubeOrderIso.apply_symm_apply x

/-- Exact cube singularity: root-n convergence in the regular coordinate
yields the n^(1/6) signed-cube-root limit in the original coordinate. -/
theorem cube_root_limit {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} [IsProbabilityMeasure P] {Q : Measure Ω'} [IsProbabilityMeasure Q]
    {m : ℕ → Ω → ℝ} {Z : Ω' → ℝ}
    (h : TendstoInDistribution (rootNError m 0) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution
      (fun (n : ℕ) w ↦ (n : ℝ) ^ (1/6 : ℝ) * cubeRootHomeomorph (m n w))
      atTop (cubeRootHomeomorph ∘ Z) (fun _ ↦ P) Q := by
  have hc := h.continuous_comp cubeRootHomeomorph.continuous
  refine hc.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  apply (show Odd (3 : ℕ) by decide).strictMono_pow.injective
  change (cubeRootHomeomorph (rootNError m 0 n w))^3 =
    ((n : ℝ) ^ (1/6 : ℝ) * cubeRootHomeomorph (m n w))^3
  rw [cubeRootHomeomorph_cube, mul_pow, cubeRootHomeomorph_cube,
    ← Real.rpow_natCast, ← Real.rpow_mul (Nat.cast_nonneg n)]
  have he : (1/6 : ℝ) * ((3 : ℕ) : ℝ) = 1/2 := by norm_num
  rw [he, ← Real.sqrt_eq_rpow]
  simp [rootNError, smul_eq_mul]

end Cube

end Asymptotics.Chaining
end
