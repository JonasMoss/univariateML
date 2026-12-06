module

public import PaperLib.Probability.FunctionalLimit.PathSlutsky
public import PaperLib.Probability.FunctionalLimit.WeightedRayMetric
public import PaperLib.Probability.MarkovProcess.PathLawFamily
public import PaperLib.Probability.SkorokhodSpace.HalfLine

import PaperLib.Probability.SkorokhodSpace.Convergence
import PaperLib.Probability.SkorokhodSpace.Cylindrical

/-!
# Half-Line Brownian Scaling, Càdlàg Time Changes, and Skorokhod Stability

This module develops half-line Brownian path clamping and scaling on $C(\mathbb{R}_{\ge 0},
\mathbb{R})$ together with càdlàg time-change, measurability, and weak-convergence transfer tools
on $D([0, \infty), \mathbb{R})$ (`SkorokhodSpace ℝ`):

1. **Glued Brownian path clamping and scaling**: `clampRayPath`, `scaleUnitIntervalToRay`,
   convergence in distribution of clamped `gluedWienerPath` trajectories as $K \to \infty$, and
   Brownian scaling on $[0, K]$.
2. **Càdlàg time changes and extended continuous mapping on `SkorokhodSpace ℝ`**: preservation of
   `IsCadlag` under monotone right-continuous time changes, `SkorokhodSpace.compTimeChange`,
   coordinatewise measurability and a.e.-measurability characterizations, Borel measurability of
   `{x : SkorokhodSpace ℝ | Continuous (x : ℝ≥0 → ℝ)}`, deterministic time-change plus continuous
   drift transfer, compact-horizon uniform-in-probability perturbation, and random time-change
   modulus transfer.

## Main declarations

* `ProbabilityTheory.clampRayPath`, `ProbabilityTheory.continuous_clampRayPath`,
  `ProbabilityTheory.tendsto_clampRayPath`,
  `ProbabilityTheory.tendstoInDistribution_clampRayPath_gluedWienerPath`
* `ProbabilityTheory.scaleUnitIntervalToRay`, `ProbabilityTheory.continuous_scaleUnitIntervalToRay`,
  `ProbabilityTheory.isPreBrownianReal_scale_gluedWienerProcess`,
  `ProbabilityTheory.isWienerMeasure_map_scale_gluedWienerProcess`,
  `ProbabilityTheory.map_clampRayPath_gluedWienerPath_of_ne_zero`,
  `ProbabilityTheory.map_clampRayPath_gluedWienerPath`
* `ProbabilityTheory.isCadlag_comp_monotone_isRightContinuous`
* `ProbabilityTheory.SkorokhodSpace.compTimeChange`,
  `ProbabilityTheory.SkorokhodSpace.measurable_iff_eval`,
  `ProbabilityTheory.SkorokhodSpace.aemeasurable_iff_eval`,
  `ProbabilityTheory.SkorokhodSpace.measurable_compTimeChange`,
  `ProbabilityTheory.SkorokhodSpace.measurableSet_continuous`,
  `ProbabilityTheory.SkorokhodSpace.tendstoInDistribution_comp_timeChange_add`,
  `ProbabilityTheory.SkorokhodSpace.tendstoInDistribution_of_uniform_approx_on_Iic`,
  `ProbabilityTheory.SkorokhodSpace.tendstoInMeasure_sup_abs_compTimeChange_sub`
-/

public section

noncomputable section

open Filter MeasureTheory Set TopologicalSpace
open scoped ENNReal NNReal Topology

namespace ProbabilityTheory

/-! ### 1. Glued Brownian Path on $\mathbb{R}_{\ge 0}$, Clamping, and Brownian Scaling -/

section GluedWienerPathAndScaling

/-- Clamp `f : C(ℝ≥0, ℝ)` at horizon `K : ℝ≥0` via `t ↦ f (min t K)`. -/
def clampRayPath (K : ℝ≥0) (f : C(ℝ≥0, ℝ)) : C(ℝ≥0, ℝ) :=
  ⟨fun t ↦ f (min t K), f.continuous.comp (continuous_id.min continuous_const)⟩

theorem clampRayPath_def (K : ℝ≥0) (f : C(ℝ≥0, ℝ)) :
    clampRayPath K f =
      ⟨fun t ↦ f (min t K), f.continuous.comp (continuous_id.min continuous_const)⟩ := by rfl

@[simp, grind =]
theorem clampRayPath_apply (K : ℝ≥0) (f : C(ℝ≥0, ℝ)) (t : ℝ≥0) :
    clampRayPath K f t = f (min t K) := by rfl

@[simp]
theorem clampRayPath_zero (f : C(ℝ≥0, ℝ)) :
    clampRayPath 0 f = ContinuousMap.const ℝ≥0 (f 0) := by ext t; simp

/-- Clamping at any fixed horizon `K : ℝ≥0` is continuous for the compact-open topology on
`C(ℝ≥0, ℝ)`. -/
@[fun_prop]
theorem continuous_clampRayPath (K : ℝ≥0) : Continuous (clampRayPath K) := by
  rw [continuous_iff_continuousAt]; intro f
  rw [ContinuousAt, ← ContinuousMap.tendsto_weightedRay_iff_tendsto_compactOpen,
    tendsto_iff_dist_tendsto_zero]
  simp only [ContinuousMap.WeightedRay.dist_ofContinuousMap]
  rw [ContinuousMap.weightedRayDist_tendsto_zero_iff_compact_uniform]; intro _ δ hδ
  have hid := ContinuousMap.weightedRayDist_tendsto_zero_iff_compact_uniform.mp <|
    tendsto_iff_dist_tendsto_zero.mp <|
      ContinuousMap.tendsto_weightedRay_iff_tendsto_compactOpen.mpr
        (tendsto_id : Tendsto id (𝓝 f) (𝓝 f))
  filter_upwards [hid K δ hδ] with g hg s _ using hg (min s K) (min_le_right s K)

/-- For every `f : C(ℝ≥0, ℝ)`, the clamped trajectories `clampRayPath K f` converge to `f` in
`C(ℝ≥0, ℝ)` as `K → ∞`. -/
theorem tendsto_clampRayPath (f : C(ℝ≥0, ℝ)) :
    Tendsto (fun K : ℕ ↦ clampRayPath (K : ℝ≥0) f) atTop (𝓝 f) := by
  rw [← ContinuousMap.tendsto_weightedRay_iff_tendsto_compactOpen, tendsto_iff_dist_tendsto_zero]
  simp only [ContinuousMap.WeightedRay.dist_ofContinuousMap]
  rw [ContinuousMap.weightedRayDist_tendsto_zero_iff_compact_uniform]
  intro T δ hδ; obtain ⟨N, hN⟩ := exists_nat_ge T
  filter_upwards [eventually_ge_atTop N] with K hK s hs
  simpa [min_eq_left (hs.trans (hN.trans (Nat.cast_le.mpr hK)))] using hδ

/-- The clamped half-line Brownian paths `clampRayPath K ∘ gluedWienerPath` converge in
distribution to `gluedWienerPath` as `K → ∞`. -/
theorem tendstoInDistribution_clampRayPath_gluedWienerPath :
    TendstoInDistribution
      (fun (K : ℕ) (ω : ℕ → C(unitInterval, ℝ)) ↦ clampRayPath (K : ℝ≥0) (gluedWienerPath ω))
      atTop gluedWienerPath (fun _ ↦ stdWienerInfinitePi) stdWienerInfinitePi :=
  tendstoInDistribution_of_ae_tendsto
    (fun K ↦ (continuous_clampRayPath (K : ℝ≥0)).measurable.comp_aemeasurable
      measurable_gluedWienerPath.aemeasurable)
    measurable_gluedWienerPath.aemeasurable
    (Eventually.of_forall fun ω ↦ tendsto_clampRayPath (gluedWienerPath ω))

/-- Embed `γ : C(unitInterval, ℝ)` into `C(ℝ≥0, ℝ)` via `t ↦ √K * γ (projIcc 0 1 (t / K))` when
`K ≠ 0`, and `0` when `K = 0`. -/
def scaleUnitIntervalToRay (K : ℝ≥0) (γ : C(unitInterval, ℝ)) : C(ℝ≥0, ℝ) :=
  if K = 0 then 0 else
    ⟨fun t ↦ √(K : ℝ) * γ (Set.projIcc 0 1 zero_le_one ((t : ℝ) / (K : ℝ))), by fun_prop⟩

theorem scaleUnitIntervalToRay_def (K : ℝ≥0) (γ : C(unitInterval, ℝ)) :
    scaleUnitIntervalToRay K γ = if K = 0 then 0 else
      ⟨fun t ↦ √(K : ℝ) * γ (Set.projIcc 0 1 zero_le_one ((t : ℝ) / (K : ℝ))), by fun_prop⟩ := by
  rfl

@[simp, grind =]
theorem scaleUnitIntervalToRay_zero (γ : C(unitInterval, ℝ)) :
    scaleUnitIntervalToRay 0 γ = 0 := by simp [scaleUnitIntervalToRay_def]

@[simp, grind =]
theorem scaleUnitIntervalToRay_apply (K : ℝ≥0) (γ : C(unitInterval, ℝ)) (t : ℝ≥0) :
    scaleUnitIntervalToRay K γ t =
      √(K : ℝ) * γ (Set.projIcc 0 1 zero_le_one ((t : ℝ) / (K : ℝ))) := by
  by_cases hK : K = 0 <;> simp [scaleUnitIntervalToRay_def, hK]

theorem scaleUnitIntervalToRay_apply_of_le {K : ℝ≥0} (hK : K ≠ 0) (γ : C(unitInterval, ℝ))
    {t : ℝ≥0} (ht : t ≤ K) :
    scaleUnitIntervalToRay K γ t =
      √(K : ℝ) * γ ⟨(t : ℝ) / (K : ℝ), div_nonneg t.coe_nonneg K.coe_nonneg,
        (div_le_one (NNReal.coe_pos.mpr (pos_iff_ne_zero.mpr hK))).mpr
          (NNReal.coe_le_coe.mpr ht)⟩ := by
  rw [scaleUnitIntervalToRay_apply]; congr 2
  exact Set.projIcc_of_mem zero_le_one ⟨div_nonneg t.coe_nonneg K.coe_nonneg,
    (div_le_one (NNReal.coe_pos.mpr (pos_iff_ne_zero.mpr hK))).mpr (NNReal.coe_le_coe.mpr ht)⟩

/-- Diffusive embedding `scaleUnitIntervalToRay K : C(unitInterval, ℝ) → C(ℝ≥0, ℝ)` is continuous
for every `K : ℝ≥0`. -/
@[fun_prop]
theorem continuous_scaleUnitIntervalToRay (K : ℝ≥0) : Continuous (scaleUnitIntervalToRay K) := by
  by_cases hK : K = 0
  · subst hK
    rw [show scaleUnitIntervalToRay 0 = fun _ ↦ (0 : C(ℝ≥0, ℝ)) from
      funext scaleUnitIntervalToRay_zero]
    exact continuous_const
  · have hK_pos : 0 < √(K : ℝ) := Real.sqrt_pos.mpr (NNReal.coe_pos.mpr (pos_iff_ne_zero.mpr hK))
    rw [continuous_iff_continuousAt]; intro γ₀
    rw [ContinuousAt, ← ContinuousMap.tendsto_weightedRay_iff_tendsto_compactOpen,
      tendsto_iff_dist_tendsto_zero]
    simp only [ContinuousMap.WeightedRay.dist_ofContinuousMap]
    rw [ContinuousMap.weightedRayDist_tendsto_zero_iff_compact_uniform]; intro _ δ hδ
    filter_upwards [Metric.ball_mem_nhds γ₀ (div_pos hδ hK_pos)] with γ hγ s _
    rw [scaleUnitIntervalToRay_apply, scaleUnitIntervalToRay_apply, Real.dist_eq, ← mul_sub,
      abs_mul, abs_of_pos hK_pos, ← Real.dist_eq]
    have hpt := (ContinuousMap.dist_apply_le_dist (f := γ) (g := γ₀)
      (Set.projIcc 0 1 zero_le_one ((s : ℝ) / (K : ℝ)))).trans_lt (Metric.mem_ball.mp hγ)
    exact (mul_lt_mul_of_pos_left hpt hK_pos).trans_eq (mul_div_cancel₀ δ hK_pos.ne')

/-- Brownian scaling preserves `IsPreBrownianReal` for the glued Wiener process at any `K ≠ 0`. -/
theorem isPreBrownianReal_scale_gluedWienerProcess {K : ℝ≥0} (hK : K ≠ 0) :
    IsPreBrownianReal (fun u ω ↦ (√(K : ℝ))⁻¹ * gluedWienerProcess (K * u) ω)
      stdWienerInfinitePi :=
  isPreBrownianReal_gluedWienerProcess.smul hK

/-- The diffusively rescaled glued Wiener process restricted to `[0, 1]` induces the standard
Wiener measure on `C(unitInterval, ℝ)`. -/
theorem isWienerMeasure_map_scale_gluedWienerProcess {K : ℕ} (hK : 1 ≤ K) :
    IsWienerMeasure 1 (stdWienerInfinitePi.map (unitIntervalRestrict
      (fun u ω ↦ (√(K : ℝ))⁻¹ * gluedWienerProcess ((K : ℝ≥0) * u) ω)
      (fun ω ↦ continuous_const.mul ((continuous_gluedWienerProcess ω).comp
        (continuous_const.mul continuous_id))))) :=
  (isPreBrownianReal_scale_gluedWienerProcess
    (Nat.cast_ne_zero.mpr (by omega))).isWienerMeasure_map_unitIntervalRestrict _

private lemma scaleUnitIntervalToRay_comp_unitIntervalRestrict {K : ℝ≥0} (hK : K ≠ 0) :
    (scaleUnitIntervalToRay K ∘ unitIntervalRestrict
      (fun u ω ↦ (√(K : ℝ))⁻¹ * gluedWienerProcess (K * u) ω)
      (fun ω ↦ continuous_const.mul ((continuous_gluedWienerProcess ω).comp
        (continuous_const.mul continuous_id)))) =
      fun ω ↦ clampRayPath K (gluedWienerPath ω) := by
  ext ω t
  have hKpos : (0 : ℝ) < K := NNReal.coe_pos.mpr (pos_iff_ne_zero.mpr hK)
  simp only [Function.comp_apply, scaleUnitIntervalToRay_apply, unitIntervalRestrict_apply,
    clampRayPath_apply, gluedWienerPath_apply]
  rw [← mul_assoc, mul_inv_cancel₀ (Real.sqrt_pos.mpr hKpos).ne', one_mul]; congr 1
  apply NNReal.coe_injective
  have hnonneg : 0 ≤ (t : ℝ) / (K : ℝ) := div_nonneg t.coe_nonneg hKpos.le
  change (K : ℝ) * (Set.projIcc (0 : ℝ) 1 zero_le_one ((t : ℝ) / (K : ℝ)) : ℝ) =
    ((min t K : ℝ≥0) : ℝ)
  rw [NNReal.coe_min, Set.coe_projIcc, max_eq_right (le_min zero_le_one hnonneg),
    mul_min_of_nonneg _ _ hKpos.le, mul_one, mul_div_cancel₀ _ hKpos.ne', min_comm]

/-- **Brownian scaling on `[0, K]` (`K : ℝ≥0`, `K ≠ 0`)**: clamping the glued Wiener path at `K`
has the pushforward law of `stdWienerMeasure` under `scaleUnitIntervalToRay K`. -/
theorem map_clampRayPath_gluedWienerPath_of_ne_zero {K : ℝ≥0} (hK : K ≠ 0) :
    stdWienerInfinitePi.map (fun ω ↦ clampRayPath K (gluedWienerPath ω)) =
      (stdWienerMeasure : Measure C(unitInterval, ℝ)).map (scaleUnitIntervalToRay K) := by
  let hcont : ∀ ω, Continuous (fun u : ℝ≥0 ↦ (√(K : ℝ))⁻¹ * gluedWienerProcess (K * u) ω) :=
    fun ω ↦ continuous_const.mul ((continuous_gluedWienerProcess ω).comp
      (continuous_const.mul continuous_id))
  have hlaw := hasLaw_unitIntervalRestrict_stdWienerMeasure
    (isPreBrownianReal_scale_gluedWienerProcess hK) hcont
  rw [← scaleUnitIntervalToRay_comp_unitIntervalRestrict hK,
    ← AEMeasurable.map_map_of_aemeasurable (continuous_scaleUnitIntervalToRay K).aemeasurable
      hlaw.aemeasurable, hlaw.map_eq]

/-- **Brownian scaling on `[0, K]` (`1 ≤ K : ℕ`)**: integer-horizon specialization of
`map_clampRayPath_gluedWienerPath_of_ne_zero`. -/
theorem map_clampRayPath_gluedWienerPath {K : ℕ} (hK : 1 ≤ K) :
    stdWienerInfinitePi.map (fun ω ↦ clampRayPath (K : ℝ≥0) (gluedWienerPath ω)) =
      (stdWienerMeasure : Measure C(unitInterval, ℝ)).map (scaleUnitIntervalToRay (K : ℝ≥0)) :=
  map_clampRayPath_gluedWienerPath_of_ne_zero (Nat.cast_ne_zero.mpr (by omega))

end GluedWienerPathAndScaling

/-! ### 2. Càdlàg Time Changes and Extended Continuous Mapping on `SkorokhodSpace ℝ` -/

section CadlagTimeChange

private lemma tendsto_nhdsGE_of_isRightContinuous {E : Type*} [TopologicalSpace E] {f : ℝ≥0 → E}
    {a : ℝ≥0} (hf : ContinuousWithinAt f (Set.Ioi a) a) : Tendsto f (𝓝[≥] a) (𝓝 (f a)) := by
  have hIci : Set.Ici a = insert a (Set.Ioi a) := by ext x; simp [le_iff_eq_or_lt]
  rw [hIci, nhdsWithin_insert]; exact tendsto_sup.mpr ⟨tendsto_pure_nhds f a, hf⟩

/-- Pre-composing a càdlàg path with a monotone right-continuous time change preserves `IsCadlag`.
-/
theorem isCadlag_comp_monotone_isRightContinuous {E : Type*} [TopologicalSpace E]
    {f : ℝ≥0 → E} {τ : ℝ≥0 → ℝ≥0} (hf : IsCadlag f) (hτ_mono : Monotone τ)
    (hτ_rc : IsRightContinuous τ) : IsCadlag (f ∘ τ) where
  isRightContinuous t :=
    (tendsto_nhdsGE_of_isRightContinuous (hf.isRightContinuous (τ t))).comp <|
      tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _ (hτ_rc t).tendsto
        (eventually_nhdsWithin_of_forall fun _ hs ↦ hτ_mono hs.le)
  tendsto_nhdsLT t := by
    rcases eq_or_lt_of_le (zero_le : (0 : ℝ≥0) ≤ t) with rfl | ht
    · refine ⟨f (τ 0), ?_⟩
      rw [show (𝓝[<] (0 : ℝ≥0)) = ⊥ by
        rw [show Set.Iio (0 : ℝ≥0) = ∅ by ext x; simp, nhdsWithin_empty]]
      exact tendsto_bot
    · let L : ℝ≥0 := sSup (τ '' Set.Iio t)
      have hne : (τ '' Set.Iio t).Nonempty := ⟨τ 0, 0, ht, rfl⟩
      have hbdd : BddAbove (τ '' Set.Iio t) :=
        ⟨τ t, by rintro _ ⟨s, hs, rfl⟩; exact hτ_mono hs.le⟩
      have hle_L : ∀ s < t, τ s ≤ L := fun s hs ↦ le_csSup hbdd ⟨s, hs, rfl⟩
      by_cases hhit : ∃ s₀ < t, τ s₀ = L
      · obtain ⟨s₀, hs₀_lt, hs₀_eq⟩ := hhit; refine ⟨f L, tendsto_const_nhds.congr' ?_⟩
        filter_upwards [Ioo_mem_nhdsLT hs₀_lt] with s hs
        simp [le_antisymm (hle_L s hs.2) (hs₀_eq ▸ hτ_mono hs.1.le)]
      · push Not at hhit; obtain ⟨l, hl⟩ := hf.tendsto_nhdsLT L
        refine ⟨l, hl.comp (tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _ ?_
          (eventually_nhdsWithin_of_forall fun s hs ↦
            lt_of_le_of_ne (α := ℝ≥0) (hle_L s hs) (hhit s hs)))⟩
        rw [Metric.tendsto_nhds]; intro ε hε
        have hL_pos : 0 < (L : ℝ) := NNReal.coe_nonneg _ |>.trans_lt
          (NNReal.coe_lt_coe.mpr (lt_of_le_of_ne (α := ℝ≥0) (hle_L 0 ht) (hhit 0 ht)))
        have hlt_L : Real.toNNReal ((L : ℝ) - ε / 2) < L := by
          rw [← NNReal.coe_lt_coe]
          rcases le_or_gt ((L : ℝ) - ε / 2) 0 with hle0 | hgt0
          · rw [Real.toNNReal_of_nonpos hle0, NNReal.coe_zero]; exact hL_pos
          · rw [Real.coe_toNNReal _ hgt0.le]; linarith
        obtain ⟨_, ⟨s₀, hs₀, rfl⟩, hL_lt⟩ := exists_lt_of_lt_csSup hne hlt_L
        filter_upwards [Ioo_mem_nhdsLT hs₀] with s hs
        have h1 : (L : ℝ) - ε / 2 < (τ s : ℝ) := (Real.le_coe_toNNReal _).trans_lt
          (NNReal.coe_lt_coe.mpr (hL_lt.trans_le (hτ_mono hs.1.le)))
        have h2 : (τ s : ℝ) ≤ (L : ℝ) := NNReal.coe_le_coe.mpr (hle_L s hs.2)
        rw [NNReal.dist_eq, abs_of_nonpos (sub_nonpos.mpr h2)]; linarith

end CadlagTimeChange

namespace SkorokhodSpace

section TimeChangeAndMeasurability

/-- Pre-compose `x : SkorokhodSpace E` with a monotone right-continuous time change `τ`. -/
def compTimeChange {E : Type*} [TopologicalSpace E] (x : SkorokhodSpace E) (τ : ℝ≥0 → ℝ≥0)
    (hτ_mono : Monotone τ) (hτ_rc : IsRightContinuous τ) : SkorokhodSpace E :=
  ⟨x ∘ τ, isCadlag_comp_monotone_isRightContinuous x.isCadlag hτ_mono hτ_rc⟩

theorem compTimeChange_def {E : Type*} [TopologicalSpace E] (x : SkorokhodSpace E) (τ : ℝ≥0 → ℝ≥0)
    (hτ_mono : Monotone τ) (hτ_rc : IsRightContinuous τ) :
    x.compTimeChange τ hτ_mono hτ_rc =
      ⟨x ∘ τ, isCadlag_comp_monotone_isRightContinuous x.isCadlag hτ_mono hτ_rc⟩ := by rfl

@[simp, grind =]
theorem compTimeChange_apply {E : Type*} [TopologicalSpace E] (x : SkorokhodSpace E)
    (τ : ℝ≥0 → ℝ≥0) (hτ_mono : Monotone τ) (hτ_rc : IsRightContinuous τ) (t : ℝ≥0) :
    x.compTimeChange τ hτ_mono hτ_rc t = x (τ t) := by rfl

/-- Measurability into `SkorokhodSpace ℝ` is equivalent to measurability of all evaluations. -/
theorem measurable_iff_eval {Z : Type*} [MeasurableSpace Z] {g : Z → SkorokhodSpace ℝ} :
    Measurable g ↔ ∀ t : ℝ≥0, Measurable (fun z ↦ g z t) := by
  refine ⟨fun hg t ↦ (measurable_eval t).comp hg, fun hg ↦ ?_⟩
  rw [measurable_iff_comap_le]
  change MeasurableSpace.comap g (inferInstance : MeasurableSpace (SkorokhodSpace ℝ)) ≤ _
  rw [instMeasurableSpace_eq_cylindricalMeasurableSpace, cylindricalMeasurableSpace_def,
    MeasurableSpace.comap_iSup, iSup_le_iff]
  intro t; rw [MeasurableSpace.comap_comp, ← measurable_iff_comap_le]; exact hg t

private noncomputable def approxRightRat (m : ℕ) (t : ℝ≥0) : ℚ :=
  ((⌊(t : ℝ) * (2 : ℝ) ^ m⌋₊ : ℚ) + 1) / (2 : ℚ) ^ m

private lemma approxRightRat_nonneg (m : ℕ) (t : ℝ≥0) : 0 ≤ approxRightRat m t := by
  dsimp only [approxRightRat]; positivity

private lemma tendsto_toNNReal_approxRightRat (t : ℝ≥0) :
    Tendsto (fun m : ℕ ↦ Real.toNNReal ((approxRightRat m t : ℚ) : ℝ)) atTop (𝓝[>] t) := by
  have hlt : ∀ m, t < Real.toNNReal ((approxRightRat m t : ℚ) : ℝ) := fun m ↦ by
    rw [← NNReal.coe_lt_coe, Real.coe_toNNReal _ (by exact_mod_cast approxRightRat_nonneg m t)]
    dsimp only [approxRightRat]; push_cast; rw [lt_div_iff₀ (by positivity)]
    exact Nat.lt_floor_add_one ((t : ℝ) * (2 : ℝ) ^ m)
  refine tendsto_nhdsWithin_of_tendsto_nhds_of_eventually_within _ ?_ (Eventually.of_forall hlt)
  rw [← NNReal.tendsto_coe]
  refine tendsto_iff_dist_tendsto_zero.mpr <|
    squeeze_zero (g := fun m : ℕ ↦ (1 / 2 : ℝ) ^ m) (fun _ ↦ dist_nonneg) (fun m ↦ ?_)
      (tendsto_pow_atTop_nhds_zero_of_lt_one (by positivity) (by norm_num))
  have h1 : (t : ℝ) ≤ (Real.toNNReal ((approxRightRat m t : ℚ) : ℝ) : ℝ) :=
    NNReal.coe_le_coe.mpr (hlt m).le
  have h2 : (Real.toNNReal ((approxRightRat m t : ℚ) : ℝ) : ℝ) ≤ (t : ℝ) + (1 / 2 : ℝ) ^ m := by
    rw [Real.coe_toNNReal _ (by exact_mod_cast approxRightRat_nonneg m t)]
    dsimp only [approxRightRat]; push_cast
    rw [add_div, show (1 : ℝ) / (2 : ℝ) ^ m = (1 / 2 : ℝ) ^ m by simp [one_div]]
    gcongr; rw [div_le_iff₀ (by positivity)]; exact Nat.floor_le (by positivity)
  rw [Real.dist_eq, abs_of_nonneg (sub_nonneg.mpr h1)]; linarith

/-- `P`-a.e. measurability into `SkorokhodSpace ℝ` is equivalent to coordinatewise `P`-a.e.
measurability. -/
theorem aemeasurable_iff_eval {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {f : Ω → SkorokhodSpace ℝ} :
    AEMeasurable f P ↔ ∀ t : ℝ≥0, AEMeasurable (fun ω ↦ f ω t) P := by
  refine ⟨fun hf t ↦ (measurable_eval t).comp_aemeasurable hf, fun hf ↦ ?_⟩
  rcases isEmpty_or_nonempty Ω with hΩ | ⟨⟨_⟩⟩
  · exact (Measurable.of_discrete (f := f)).aemeasurable
  let Q := {q : ℚ // 0 ≤ q}
  let g (q : Q) : Ω → ℝ := (hf (Real.toNNReal (q.1 : ℝ))).mk (fun ω ↦ f ω (Real.toNNReal (q.1 : ℝ)))
  have hg_meas (q : Q) : Measurable (g q) := (hf (Real.toNNReal (q.1 : ℝ))).measurable_mk
  let M (q : Q) : Set Ω := toMeasurable P {ω | f ω (Real.toNNReal (q.1 : ℝ)) ≠ g q ω}
  let N : Set Ω := ⋃ q : Q, M q
  have hN_null : P N = 0 := measure_iUnion_null fun q ↦
    (measure_toMeasurable _).trans (ae_iff.mp (hf (Real.toNNReal (q.1 : ℝ))).ae_eq_mk)
  have hN_meas : MeasurableSet N := MeasurableSet.iUnion fun _ ↦ measurableSet_toMeasurable _ _
  classical
  let f' : Ω → SkorokhodSpace ℝ := fun ω ↦ if ω ∈ N then 0 else f ω
  have hf'_meas : Measurable f' := by
    rw [measurable_iff_eval]; intro t
    let hm (m : ℕ) (ω : Ω) : ℝ :=
      if ω ∈ N then 0 else g ⟨approxRightRat m t, approxRightRat_nonneg m t⟩ ω
    refine measurable_of_tendsto_metrizable (f := hm)
      (fun m ↦ Measurable.ite hN_meas measurable_const (hg_meas _)) (tendsto_pi_nhds.mpr fun ω ↦ ?_)
    by_cases hω : ω ∈ N
    · simp [f', hm, hω]
    · have heq (m : ℕ) : hm m ω = f ω (Real.toNNReal ((approxRightRat m t : ℚ) : ℝ)) := by
        let q : Q := ⟨approxRightRat m t, approxRightRat_nonneg m t⟩
        have hfg : f ω (Real.toNNReal (q.1 : ℝ)) = g q ω := by
          by_contra hne; exact hω (mem_iUnion.mpr ⟨q, subset_toMeasurable _ _ hne⟩)
        simp [hm, hω, q, hfg]
      simp_rw [heq]
      have hlim := ((f ω).isRightContinuous t).tendsto.comp (tendsto_toNNReal_approxRightRat t)
      simpa only [f', hω, ↓reduceIte, Function.comp_def] using hlim
  refine ⟨f', hf'_meas, ?_⟩
  filter_upwards [compl_mem_ae_iff.mpr hN_null] with ω (hω : ω ∉ N); simp [f', hω]

/-- Pre-composition with any deterministic monotone right-continuous time change `τ` is Borel
measurable on `SkorokhodSpace ℝ`. -/
@[fun_prop]
theorem measurable_compTimeChange (τ : ℝ≥0 → ℝ≥0) (hτ_mono : Monotone τ)
    (hτ_rc : IsRightContinuous τ) :
    Measurable (fun x : SkorokhodSpace ℝ ↦ x.compTimeChange τ hτ_mono hτ_rc) :=
  measurable_iff_eval.mpr fun t ↦ measurable_eval (τ t)

private lemma isCompact_Iic_nnreal' (T : ℝ≥0) : IsCompact (Set.Iic T) := by
  rw [show Set.Iic T = Set.Icc 0 T by ext x; simp]; exact isCompact_Icc

private lemma continuous_iff_rat_uniform_on_skorokhod (x : SkorokhodSpace ℝ) :
    Continuous (x : ℝ≥0 → ℝ) ↔
      ∀ N k : ℕ, ∃ m : ℕ,
        ∀ q : {q : ℚ // 0 ≤ q ∧ (q : ℝ) ≤ (N : ℝ) + 1},
          ∀ r : {r : ℚ // 0 ≤ r ∧ (r : ℝ) ≤ (N : ℝ) + 1},
            |(q.1 : ℝ) - (r.1 : ℝ)| < 1 / ((m : ℝ) + 1) →
              |x (Real.toNNReal (q.1 : ℝ)) - x (Real.toNNReal (r.1 : ℝ))| ≤
                1 / ((k : ℝ) + 1) := by
  constructor
  · intro hx N k
    have huc := (isCompact_Iic_nnreal' ((N : ℝ≥0) + 1)).uniformContinuousOn_of_continuous
      hx.continuousOn
    obtain ⟨δ, hδ, hxδ⟩ := Metric.uniformContinuousOn_iff.mp huc (1 / ((k : ℝ) + 1)) (by positivity)
    obtain ⟨m, hm⟩ := exists_nat_one_div_lt hδ; refine ⟨m, fun q r hqr ↦ ?_⟩
    have hdist : dist (Real.toNNReal (q.1 : ℝ)) (Real.toNNReal (r.1 : ℝ)) < δ := by
      rw [NNReal.dist_eq, Real.coe_toNNReal _ (by exact_mod_cast q.2.1),
        Real.coe_toNNReal _ (by exact_mod_cast r.2.1)]
      exact hqr.trans hm
    simpa [Real.dist_eq] using (hxδ _ (Real.toNNReal_le_iff_le_coe.mpr (by simpa using q.2.2))
      _ (Real.toNNReal_le_iff_le_coe.mpr (by simpa using r.2.2)) hdist).le
  · intro h; rw [Metric.continuous_iff]; intro t ε hε
    let N : ℕ := ⌊(t : ℝ)⌋₊; have ht_lt : (t : ℝ) < (N : ℝ) + 1 := Nat.lt_floor_add_one (t : ℝ)
    obtain ⟨k, hk⟩ := exists_nat_one_div_lt (half_pos hε); obtain ⟨m, hm⟩ := h N k
    let δ₀ : ℝ := 1 / ((m : ℝ) + 1); have hδ₀ : 0 < δ₀ := by positivity
    refine ⟨min (δ₀ / 2) (((N : ℝ) + 1) - (t : ℝ)), lt_min (half_pos hδ₀) (sub_pos.mpr ht_lt),
      fun s hs ↦ ?_⟩
    have hs_dist : |(s : ℝ) - (t : ℝ)| < min (δ₀ / 2) (((N : ℝ) + 1) - (t : ℝ)) := by
      rwa [NNReal.dist_eq] at hs
    have hs_lt : (s : ℝ) < (N : ℝ) + 1 := by
      linarith [(abs_lt.mp hs_dist).2, min_le_right (δ₀ / 2) (((N : ℝ) + 1) - (t : ℝ))]
    have hs_diff : |(s : ℝ) - (t : ℝ)| < δ₀ / 2 := hs_dist.trans_le (min_le_left _ _)
    obtain ⟨δs, hδs, hxs⟩ := Metric.tendsto_nhdsWithin_nhds.mp (x.isRightContinuous s)
      (ε / 4) (by positivity)
    obtain ⟨δt, hδt, hxt⟩ := Metric.tendsto_nhdsWithin_nhds.mp (x.isRightContinuous t)
      (ε / 4) (by positivity)
    obtain ⟨q₀, hq₀_gt, hq₀_lt⟩ := exists_rat_btwn (lt_min (lt_min hs_lt (lt_add_of_pos_right
      (s : ℝ) hδs)) (lt_add_of_pos_right (s : ℝ) (by positivity : 0 < δ₀ / 4)))
    obtain ⟨r₀, hr₀_gt, hr₀_lt⟩ := exists_rat_btwn (lt_min (lt_min ht_lt (lt_add_of_pos_right
      (t : ℝ) hδt)) (lt_add_of_pos_right (t : ℝ) (by positivity : 0 < δ₀ / 4)))
    have hq₀_nn : (0 : ℝ) ≤ (q₀ : ℝ) := (s.coe_nonneg.trans_lt hq₀_gt).le
    have hr₀_nn : (0 : ℝ) ≤ (r₀ : ℝ) := (t.coe_nonneg.trans_lt hr₀_gt).le
    let q : {q : ℚ // 0 ≤ q ∧ (q : ℝ) ≤ (N : ℝ) + 1} := ⟨q₀, by exact_mod_cast hq₀_nn,
      (hq₀_lt.trans_le ((min_le_left _ _).trans (min_le_left _ _))).le⟩
    let r : {r : ℚ // 0 ≤ r ∧ (r : ℝ) ≤ (N : ℝ) + 1} := ⟨r₀, by exact_mod_cast hr₀_nn,
      (hr₀_lt.trans_le ((min_le_left _ _).trans (min_le_left _ _))).le⟩
    let tq : ℝ≥0 := Real.toNNReal (q₀ : ℝ); let tr : ℝ≥0 := Real.toNNReal (r₀ : ℝ)
    have htq_coe : (tq : ℝ) = (q₀ : ℝ) := Real.coe_toNNReal _ hq₀_nn
    have htr_coe : (tr : ℝ) = (r₀ : ℝ) := Real.coe_toNNReal _ hr₀_nn
    have hs_tq : dist (x s) (x tq) < ε / 4 := by
      rw [dist_comm]
      exact hxs (by rw [Set.mem_Ioi, ← NNReal.coe_lt_coe, htq_coe]; exact hq₀_gt) (by
        rw [NNReal.dist_eq, htq_coe, abs_of_pos (sub_pos.mpr hq₀_gt)]
        linarith [hq₀_lt.trans_le ((min_le_left _ _).trans (min_le_right _ _))])
    have ht_tr : dist (x tr) (x t) < ε / 4 :=
      hxt (by rw [Set.mem_Ioi, ← NNReal.coe_lt_coe, htr_coe]; exact hr₀_gt) (by
        rw [NNReal.dist_eq, htr_coe, abs_of_pos (sub_pos.mpr hr₀_gt)]
        linarith [hr₀_lt.trans_le ((min_le_left _ _).trans (min_le_right _ _))])
    have hqr_dist : |(q.1 : ℝ) - (r.1 : ℝ)| < δ₀ := by
      have hqs : dist (q₀ : ℝ) (s : ℝ) < δ₀ / 4 := by
        rw [Real.dist_eq, abs_of_pos (sub_pos.mpr hq₀_gt)]
        linarith [hq₀_lt.trans_le (min_le_right _ _)]
      have htr' : dist (t : ℝ) (r₀ : ℝ) < δ₀ / 4 := by
        rw [Real.dist_eq, abs_sub_comm, abs_of_pos (sub_pos.mpr hr₀_gt)]
        linarith [hr₀_lt.trans_le (min_le_right _ _)]
      calc |(q.1 : ℝ) - (r.1 : ℝ)| = dist (q₀ : ℝ) (r₀ : ℝ) := (Real.dist_eq _ _).symm
        _ ≤ dist (q₀ : ℝ) (s : ℝ) + dist (s : ℝ) (t : ℝ) + dist (t : ℝ) (r₀ : ℝ) :=
          dist_triangle4 _ _ _ _
        _ < δ₀ / 4 + δ₀ / 2 + δ₀ / 4 := add_lt_add (add_lt_add hqs hs_diff) htr'
        _ = δ₀ := by ring
    have hqr_bd : dist (x tq) (x tr) < ε / 2 := (hm q r hqr_dist).trans_lt hk
    calc dist (x s) (x t) ≤ dist (x s) (x tq) + dist (x tq) (x tr) + dist (x tr) (x t) :=
        dist_triangle4 _ _ _ _
      _ < ε / 4 + ε / 2 + ε / 4 := add_lt_add (add_lt_add hs_tq hqr_bd) ht_tr
      _ = ε := by ring

/-- The subspace `{x : SkorokhodSpace ℝ | Continuous (x : ℝ≥0 → ℝ)}` is Borel measurable. -/
theorem measurableSet_continuous :
    MeasurableSet {x : SkorokhodSpace ℝ | Continuous (x : ℝ≥0 → ℝ)} := by
  have heq : {x : SkorokhodSpace ℝ | Continuous (x : ℝ≥0 → ℝ)} =
      ⋂ (N : ℕ) (k : ℕ), ⋃ (m : ℕ),
        ⋂ (q : {q : ℚ // 0 ≤ q ∧ (q : ℝ) ≤ (N : ℝ) + 1}),
          ⋂ (r : {r : ℚ // 0 ≤ r ∧ (r : ℝ) ≤ (N : ℝ) + 1}),
            ⋂ (_ : |(q.1 : ℝ) - (r.1 : ℝ)| < 1 / ((m : ℝ) + 1)),
              {x : SkorokhodSpace ℝ |
                |x (Real.toNNReal (q.1 : ℝ)) - x (Real.toNNReal (r.1 : ℝ))| ≤
                  1 / ((k : ℝ) + 1)} := by
    ext x; simp only [Set.mem_ofPred_eq, Set.mem_iInter, Set.mem_iUnion]
    exact continuous_iff_rat_uniform_on_skorokhod x
  rw [heq]
  exact MeasurableSet.iInter fun _ ↦ MeasurableSet.iInter fun _ ↦ MeasurableSet.iUnion fun _ ↦
    MeasurableSet.iInter fun _ ↦ MeasurableSet.iInter fun _ ↦ MeasurableSet.iInter fun _ ↦
      (continuous_abs.measurable.comp ((measurable_eval _).sub (measurable_eval _)))
        measurableSet_Iic

/-- **Time-change and continuous-drift transfer on `SkorokhodSpace ℝ`**: if `Un ⇒ ofContinuous ∘ Z`
for a continuous-path limit `Z`, deterministic monotone right-continuous time changes `τn` converge
locally uniformly to `id`, and drifts `dn` converge locally uniformly to `ofContinuous d`, then
`Un ∘ τn + dn ⇒ ofContinuous (Z + d)`. -/
theorem tendstoInDistribution_comp_timeChange_add
    {Ω' : Type*} {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)]
    [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {Un : (n : ℕ) → Ω n → SkorokhodSpace ℝ} {Z : Ω' → C(ℝ≥0, ℝ)}
    {τn : ℕ → ℝ≥0 → ℝ≥0} {dn : ℕ → SkorokhodSpace ℝ} {d : C(ℝ≥0, ℝ)}
    (hU : TendstoInDistribution Un atTop (ofContinuous ∘ Z) P P')
    (hτ_mono : ∀ n, Monotone (τn n)) (hτ_rc : ∀ n, IsRightContinuous (τn n))
    (hτ_lim : TendstoLocallyUniformly τn id atTop)
    (hd_lim : TendstoLocallyUniformly (fun n t ↦ dn n t) (ofContinuous d) atTop) :
    TendstoInDistribution
      (fun n ω ↦ (Un n ω).compTimeChange (τn n) (hτ_mono n) (hτ_rc n) + dn n)
      atTop (fun ω' ↦ ofContinuous (Z ω' + d)) P P' := by
  let Φn (n : ℕ) (x : SkorokhodSpace ℝ) : SkorokhodSpace ℝ :=
    x.compTimeChange (τn n) (hτ_mono n) (hτ_rc n) + dn n
  let Φ (x : SkorokhodSpace ℝ) : SkorokhodSpace ℝ := x + ofContinuous d
  let C : Set (SkorokhodSpace ℝ) := {x : SkorokhodSpace ℝ | Continuous (x : ℝ≥0 → ℝ)}
  have hΦn : ∀ n, Measurable (Φn n) := fun n ↦
    measurable_iff_eval.mpr fun t ↦ (measurable_eval (τn n t)).add measurable_const
  have hΦ : Measurable Φ := measurable_iff_eval.mpr fun t ↦ (measurable_eval t).add measurable_const
  have hC_lu : ∀ f ∈ C, ∀ fn : ℕ → SkorokhodSpace ℝ,
      TendstoLocallyUniformly (fun n t ↦ fn n t) f atTop →
        TendstoLocallyUniformly (fun n t ↦ Φn n (fn n) t) (Φ f) atTop := by
    intro f hf fn hfn
    rw [tendstoLocallyUniformly_iff_forall_Iic] at hfn hτ_lim hd_lim ⊢; intro T ε hε
    have huc := (isCompact_Iic_nnreal' (T + 1)).uniformContinuousOn_of_continuous hf.continuousOn
    obtain ⟨δ, hδ, hfδ⟩ := Metric.uniformContinuousOn_iff.mp huc (ε / 3) (by positivity)
    filter_upwards [hτ_lim T (min δ 1) (lt_min hδ zero_lt_one),
      hfn (T + 1) (ε / 3) (by positivity), hd_lim T (ε / 3) (by positivity)]
      with n hτn hfn_n hdn t ht
    have hτ_le : τn n t ≤ T + 1 := by
      rw [← NNReal.coe_le_coe, NNReal.coe_add, NNReal.coe_one]
      have h1 : |(τn n t : ℝ) - (t : ℝ)| < 1 := by
        simpa [NNReal.dist_eq] using (hτn t ht).trans_le (min_le_right δ 1)
      linarith [(abs_lt.mp h1).2, show (t : ℝ) ≤ (T : ℝ) from NNReal.coe_le_coe.mpr ht]
    calc dist (Φn n (fn n) t) (Φ f t)
      _ ≤ dist (fn n (τn n t)) (f t) + dist (dn n t) (ofContinuous d t) := dist_add_add_le _ _ _ _
      _ ≤ (dist (fn n (τn n t)) (f (τn n t)) + dist (f (τn n t)) (f t)) +
          dist (dn n t) (ofContinuous d t) := add_le_add (dist_triangle _ (f (τn n t)) _) le_rfl
      _ < ε / 3 + ε / 3 + ε / 3 := add_lt_add (add_lt_add (hfn_n (τn n t) hτ_le)
          (hfδ _ hτ_le t (ht.trans le_self_add) ((hτn t ht).trans_le (min_le_left δ 1))))
          (hdn t ht)
      _ = ε := by ring
  have hres := tendstoInDistribution_comp_seq hU hΦn hΦ measurableSet_continuous
    (Eventually.of_forall fun ω' ↦ (Z ω').continuous) (fun _ hf ↦ hf) hC_lu
  rwa [show Φ ∘ (ofContinuous ∘ Z) = fun ω' ↦ ofContinuous (Z ω' + d) by ext ω' t; rfl] at hres

private def skThickening (F : Set (SkorokhodSpace ℝ)) (k : ℕ) : Set (SkorokhodSpace ℝ) :=
  closure {z : SkorokhodSpace ℝ | ∃ y ∈ F, ∀ t ≤ (k : ℝ≥0), dist (y t) (z t) < 1 / ((k : ℝ) + 1)}

private lemma antitone_skThickening (F : Set (SkorokhodSpace ℝ)) :
    Antitone (skThickening F) := fun _ _ hk ↦
  closure_mono fun _ ⟨y, hyF, hyz⟩ ↦ ⟨y, hyF, fun t ht ↦
    (hyz t (ht.trans (by exact_mod_cast hk))).trans_le
      (one_div_le_one_div_of_le (by positivity) (by gcongr))⟩

private lemma iInter_skThickening_eq {F : Set (SkorokhodSpace ℝ)} (hF : IsClosed F) :
    (⋂ k : ℕ, skThickening F k) = F := by
  refine Subset.antisymm (fun z hz ↦ ?_) (subset_iInter fun k y hyF ↦ subset_closure
    ⟨y, hyF, fun _ _ ↦ by rw [dist_self]; exact one_div_pos.mpr (by positivity)⟩)
  rw [← hF.closure_eq, mem_closure_iff_nhds_basis (nhds_hasBasis z)]
  rintro ⟨T, ε⟩ hε; obtain ⟨k₁, hk₁⟩ := exists_nat_ge T
  obtain ⟨k₂, hk₂⟩ := exists_nat_one_div_lt (half_pos hε); let k : ℕ := max k₁ k₂
  have hTk : T ≤ (k : ℝ≥0) := hk₁.trans (Nat.cast_le.mpr (le_max_left k₁ k₂))
  have hkε : 1 / ((k : ℝ) + 1) < ε / 2 :=
    (one_div_le_one_div_of_le (by positivity) (by gcongr; exact le_max_right k₁ k₂)).trans_lt hk₂
  have hzk : z ∈ skThickening F k := mem_iInter.mp hz k
  rw [skThickening, mem_closure_iff_nhds_basis (nhds_hasBasis z)] at hzk
  obtain ⟨w, ⟨y, hyF, hyw⟩, ⟨γ, hγ⟩⟩ := hzk ((k : ℝ≥0), 1 / ((k : ℝ) + 1)) (by positivity)
  refine ⟨y, hyF, ⟨γ, max_lt ?_ ?_⟩⟩
  · exact ((ciSup_le fun t ↦ abs_coe_sub_le_timeDistortion γ (t.2.trans hTk)).trans
      (le_max_left _ _)).trans_lt (hγ.trans (hkε.trans (half_lt_self hε)))
  · have hds : distSupAt z y γ T ≤ distSupAt z w γ (k : ℝ≥0) + 1 / ((k : ℝ) + 1) :=
      ciSup_le fun t ↦ (dist_triangle _ (w t.1) _).trans
        (add_le_add (dist_le_distSupAt z w γ (t.2.trans hTk))
          (by rw [dist_comm]; exact (hyw t.1 (t.2.trans hTk)).le))
    have hγ2 : distSupAt z w γ (k : ℝ≥0) < 1 / ((k : ℝ) + 1) := (le_max_right _ _).trans_lt hγ
    linarith

private lemma limsup_add_coe' (f : ℕ → ℝ≥0∞) (c : ℝ≥0) :
    limsup (fun n ↦ f n + (c : ℝ≥0∞)) atTop = limsup f atTop + (c : ℝ≥0∞) :=
  (Monotone.map_limsup_of_continuousAt (F := atTop) (fun _ _ h ↦ add_le_add h le_rfl) f
    (continuous_id.add continuous_const).continuousAt).symm

/-- **Compact-horizon uniform-in-probability perturbation on `SkorokhodSpace ℝ`**: if `Un ⇒ Z` and
`sup_{t ≤ T} |Xn t - Un t| → 0` in probability for every `T : ℝ≥0`, then `Xn ⇒ Z`. -/
theorem tendstoInDistribution_of_uniform_approx_on_Iic
    {Ω Ω' : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {Xn Un : ℕ → Ω → SkorokhodSpace ℝ} {Z : Ω' → SkorokhodSpace ℝ}
    (hX : ∀ n, AEMeasurable (Xn n) P)
    (hU : TendstoInDistribution Un atTop Z (fun _ ↦ P) P')
    (happrox : ∀ (T : ℝ≥0) (ε : ℝ), 0 < ε →
      Tendsto (fun n ↦ P {ω | ∃ t ≤ T, ε ≤ dist (Xn n ω t) (Un n ω t)}) atTop (𝓝 0)) :
    TendstoInDistribution Xn atTop Z (fun _ ↦ P) P' := by
  refine ⟨hX, hU.aemeasurable_limit, tendsto_of_forall_isClosed_limsup_le' fun F hF ↦ ?_⟩
  have hAk_closed : ∀ k, IsClosed (skThickening F k) := fun _ ↦ isClosed_closure
  have hAk_tendsto : Tendsto (fun k ↦ (P'.map Z) (skThickening F k))
      atTop (𝓝 ((P'.map Z) F)) := by
    simpa only [Function.comp_def, iInter_skThickening_eq hF] using
      tendsto_measure_iInter_atTop (fun k ↦ (hAk_closed k).measurableSet.nullMeasurableSet)
        (antitone_skThickening F) ⟨0, measure_ne_top (P'.map Z) _⟩
  refine ge_of_tendsto hAk_tendsto (Eventually.of_forall fun k ↦
    ENNReal.le_of_forall_pos_le_add fun δ hδ _ ↦ ?_)
  have h_ev : ∀ᶠ n in atTop,
      (P.map (Xn n)) F ≤ (P.map (Un n)) (skThickening F k) + (δ : ℝ≥0∞) := by
    filter_upwards [(happrox (k : ℝ≥0) (1 / ((k : ℝ) + 1)) (by positivity)).eventually
      (Iio_mem_nhds (ENNReal.coe_pos.mpr hδ))] with n hn
    rw [Measure.map_apply_of_aemeasurable (hX n) hF.measurableSet,
      Measure.map_apply_of_aemeasurable (hU.forall_aemeasurable n) (hAk_closed k).measurableSet]
    have hsub : Xn n ⁻¹' F ⊆ Un n ⁻¹' skThickening F k ∪
        {ω | ∃ t ≤ (k : ℝ≥0), 1 / ((k : ℝ) + 1) ≤ dist (Xn n ω t) (Un n ω t)} := fun ω hω ↦ by
      by_cases hbad : ∃ t ≤ (k : ℝ≥0), 1 / ((k : ℝ) + 1) ≤ dist (Xn n ω t) (Un n ω t)
      · exact Or.inr hbad
      · push Not at hbad; exact Or.inl (subset_closure ⟨Xn n ω, hω, fun t ht ↦ hbad t ht⟩)
    exact (measure_mono hsub).trans ((measure_union_le _ _).trans (by gcongr))
  exact (limsup_le_limsup h_ev).trans ((limsup_add_coe' _ δ).trans_le (by
    gcongr; exact ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hU.tendsto
      (hAk_closed k)))

private def modOscSet (T : ℝ≥0) (r ε : ℝ) : Set (SkorokhodSpace ℝ) :=
  {x : SkorokhodSpace ℝ | ∃ s ≤ T + 1, ∃ t ≤ T + 1, |(s : ℝ) - (t : ℝ)| ≤ r ∧ ε ≤ |x s - x t|}

/-- **Random time-change modulus transfer on `SkorokhodSpace ℝ`**: if `Un ⇒ ofContinuous ∘ Z` and
random time changes `τn` satisfy `sup_{t ≤ T} |τn t - t| → 0` in probability, then
`sup_{t ≤ T} |Un (τn t) - Un t| → 0` in probability for every `T : ℝ≥0`. -/
theorem tendstoInMeasure_sup_abs_compTimeChange_sub
    {Ω Ω' : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    [MeasurableSpace Ω'] {P' : Measure Ω'} [IsProbabilityMeasure P']
    {Un : ℕ → Ω → SkorokhodSpace ℝ} {Z : Ω' → C(ℝ≥0, ℝ)} {τn : ℕ → Ω → ℝ≥0 → ℝ≥0}
    (hU : TendstoInDistribution Un atTop (ofContinuous ∘ Z) (fun _ ↦ P) P')
    (hτ : ∀ (T : ℝ≥0) (r : ℝ), 0 < r →
      Tendsto (fun n ↦ P {ω | ∃ t ≤ T, r ≤ |(τn n ω t : ℝ) - (t : ℝ)|}) atTop (𝓝 0))
    (T : ℝ≥0) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ∃ t ≤ T, ε ≤ |(Un n ω) (τn n ω t) - (Un n ω) t|}) atTop (𝓝 0) := by
  let K (k : ℕ) : Set (SkorokhodSpace ℝ) := closure (modOscSet T (1 / ((k : ℝ) + 1)) ε)
  let μ : Measure (SkorokhodSpace ℝ) := P'.map (ofContinuous ∘ Z)
  have hK_closed (k : ℕ) : IsClosed (K k) := isClosed_closure
  have hK_anti : Antitone K := fun _ _ hk ↦ closure_mono fun _ ⟨s, hs, t, ht, hst, hv⟩ ↦
    ⟨s, hs, t, ht, hst.trans (one_div_le_one_div_of_le (by positivity) (by gcongr)), hv⟩
  have hinter_sub : (⋂ k : ℕ, K k) ⊆ {x : SkorokhodSpace ℝ | Continuous (x : ℝ≥0 → ℝ)}ᶜ := by
    intro x hx hx_cont
    have huc :=
      (isCompact_Iic_nnreal' (T + 2)).uniformContinuousOn_of_continuous hx_cont.continuousOn
    obtain ⟨δ, hδ, hxδ⟩ := Metric.uniformContinuousOn_iff.mp huc (ε / 2) (half_pos hε)
    obtain ⟨k, hk⟩ := exists_nat_one_div_lt (show 0 < δ / 3 by positivity)
    let r : ℝ := 1 / ((k : ℝ) + 1)
    have hr_le : r ≤ 1 :=
      div_le_one_of_le₀ (by linarith [Nat.cast_nonneg (α := ℝ) k]) (by positivity)
    have hxk : x ∈ closure (modOscSet T r ε) := mem_iInter.mp hx k
    rw [mem_closure_iff_nhds_basis (nhds_hasBasis x)] at hxk
    obtain ⟨z, ⟨s, hs, t, ht, hst, hz⟩, ⟨γ, hγ⟩⟩ :=
      hxk (T + 1, min r (ε / 4)) (lt_min (by positivity) (by positivity))
    have hγ_td (u : ℝ≥0) (hu : u ≤ T + 1) : |(γ u : ℝ) - (u : ℝ)| < r :=
      ((abs_coe_sub_le_timeDistortion γ hu).trans
        (timeDistortion_le_skorokhodCostAt x z (T + 1) γ)).trans_lt (hγ.trans_le (min_le_left _ _))
    have hγ_le (u : ℝ≥0) (hu : u ≤ T + 1) : γ u ≤ T + 2 := by
      rw [← NNReal.coe_le_coe, NNReal.coe_add, NNReal.coe_ofNat]
      linarith [(abs_lt.mp (hγ_td u hu)).2.trans_le hr_le,
        show (u : ℝ) ≤ (T : ℝ) + 1 by simpa using NNReal.coe_le_coe.mpr hu]
    have hγ_dist : dist (γ s) (γ t) < δ := by
      rw [NNReal.dist_eq]
      calc |(γ s : ℝ) - (γ t : ℝ)| = dist (γ s : ℝ) (γ t : ℝ) := (Real.dist_eq _ _).symm
        _ ≤ dist (γ s : ℝ) (s : ℝ) + dist (s : ℝ) (t : ℝ) + dist (t : ℝ) (γ t : ℝ) :=
          dist_triangle4 _ _ _ _
        _ < r + r + r := by
          rw [Real.dist_eq, Real.dist_eq, Real.dist_eq, abs_sub_comm (t : ℝ) (γ t : ℝ)]
          linarith [hγ_td s hs, hγ_td t ht]
        _ < δ := by dsimp only [r]; linarith
    have hxz (u : ℝ≥0) (hu : u ≤ T + 1) : dist (x (γ u)) (z u) < ε / 4 :=
      ((dist_le_distSupAt x z γ hu).trans
        (distSupAt_le_skorokhodCostAt x z (T + 1) γ)).trans_lt (hγ.trans_le (min_le_right _ _))
    have htri := dist_triangle4 (z s) (x (γ s)) (x (γ t)) (z t)
    rw [dist_comm (z s) (x (γ s)), Real.dist_eq] at htri
    linarith [hxz s hs, hxz t ht, hxδ (γ s) (hγ_le s hs) (γ t) (hγ_le t ht) hγ_dist]
  have hμ_null : μ {x : SkorokhodSpace ℝ | Continuous (x : ℝ≥0 → ℝ)}ᶜ = 0 := by
    rw [Measure.map_apply_of_aemeasurable hU.aemeasurable_limit measurableSet_continuous.compl,
      show (ofContinuous ∘ Z) ⁻¹' {x : SkorokhodSpace ℝ | Continuous (x : ℝ≥0 → ℝ)}ᶜ = ∅ from
        Set.eq_empty_of_subset_empty fun ω' hω' ↦ hω' (Z ω').continuous, measure_empty]
  have hμ_top : μ (K 0) ≠ ⊤ := ne_top_of_le_ne_top (by
    rw [Measure.map_apply_of_aemeasurable hU.aemeasurable_limit MeasurableSet.univ,
      Set.preimage_univ, measure_univ]; exact ENNReal.one_ne_top) (measure_mono (Set.subset_univ _))
  have hμ_tendsto : Tendsto (fun k ↦ μ (K k)) atTop (𝓝 0) := by
    have h0 : μ (⋂ k : ℕ, K k) = 0 :=
      le_antisymm ((measure_mono hinter_sub).trans hμ_null.le) bot_le
    simpa only [Function.comp_def, h0] using tendsto_measure_iInter_atTop
      (fun k ↦ (hK_closed k).measurableSet.nullMeasurableSet) hK_anti ⟨0, hμ_top⟩
  rw [ENNReal.tendsto_atTop_zero]; intro η hη
  let η' : ℝ≥0∞ := min η 1; have hη' : 0 < η' := lt_min hη zero_lt_one
  obtain ⟨k, hk⟩ := (hμ_tendsto.eventually (Iio_mem_nhds (ENNReal.half_pos hη'.ne'))).exists
  let r : ℝ := 1 / ((k : ℝ) + 1); have hr_pos : 0 < r := by positivity
  have hr_le : r ≤ 1 := div_le_one_of_le₀ (by linarith [Nat.cast_nonneg (α := ℝ) k]) (by positivity)
  have hlimsup : limsup (fun n ↦ (P.map (Un n)) (K k)) atTop < η' / 2 :=
    (ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hU.tendsto (hK_closed k)).trans_lt hk
  have hev_U : ∀ᶠ n in atTop, P (Un n ⁻¹' K k) < η' / 2 := by
    filter_upwards [eventually_lt_of_limsup_lt hlimsup] with n hn
    rwa [← Measure.map_apply_of_aemeasurable (hU.forall_aemeasurable n) (hK_closed k).measurableSet]
  have hev_τ : ∀ᶠ n in atTop, P {ω | ∃ t ≤ T, r ≤ |(τn n ω t : ℝ) - (t : ℝ)|} < η' / 2 :=
    (hτ T r hr_pos).eventually (Iio_mem_nhds (ENNReal.half_pos hη'.ne'))
  rw [← eventually_atTop]
  filter_upwards [hev_U, hev_τ] with n hUn hτn
  have hsub : {ω | ∃ t ≤ T, ε ≤ |(Un n ω) (τn n ω t) - (Un n ω) t|} ⊆
      {ω | ∃ t ≤ T, r ≤ |(τn n ω t : ℝ) - (t : ℝ)|} ∪ (Un n ⁻¹' K k) := by
    rintro ω ⟨t, ht, hdiff⟩
    by_cases hbad : ∃ s ≤ T, r ≤ |(τn n ω s : ℝ) - (s : ℝ)|
    · exact Or.inl hbad
    · push Not at hbad
      have hτ_le : τn n ω t ≤ T + 1 := by
        rw [← NNReal.coe_le_coe, NNReal.coe_add, NNReal.coe_one]
        linarith [(abs_lt.mp (hbad t ht)).2.trans_le hr_le,
          show (t : ℝ) ≤ (T : ℝ) from NNReal.coe_le_coe.mpr ht]
      exact Or.inr (subset_closure ⟨τn n ω t, hτ_le, t, ht.trans le_self_add, (hbad t ht).le,
        hdiff⟩)
  exact ((measure_mono hsub).trans (measure_union_le _ _)).trans
    ((ENNReal.add_lt_add hτn hUn).le.trans (by rw [ENNReal.add_halves]; exact min_le_left _ _))

end TimeChangeAndMeasurability

end SkorokhodSpace

end ProbabilityTheory
