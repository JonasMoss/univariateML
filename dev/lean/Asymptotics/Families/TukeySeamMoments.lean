module

public import Asymptotics.Families.TukeySeamFlux
public import Asymptotics.Families.TukeySeamBounds
public import Asymptotics.Families.TukeySeamEnvelope
public import Asymptotics.Families.TukeyWideLaw

set_option linter.style.header false

/-! # Centering, second moments and score rank for Tukey lambda

Combine the endpoint bounds with the flux identity. The score in data
coordinates is extended by zero outside the open support.

## Deviations

These moments hold at a fixed truth with shape below one half. They do
not give a likelihood expansion on a moving neighbourhood.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular.Seam
variable {p : V}

theorem flux_limits (hs : 0 < p 1) (hl : p 2 < 1) (v : V) :
    Tendsto (flux p v) (𝓝[>] 0) (𝓝 0) ∧ Tendsto (flux p v) (𝓝[<] 1) (𝓝 0) := by
  obtain ⟨C,_,h⟩ := flux_bound hs v
  have hb := sub_pos.mpr (max_lt hl zero_lt_one)
  constructor
  · apply (tendsto_zero_iff_abs_tendsto_zero _).mpr
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (tail_envelope_zero hb C) (Eventually.of_forall fun _ ↦ abs_nonneg _)
      (Eventually.mono (Ioo_mem_nhdsGT zero_lt_one : Ioo (0 : ℝ) 1 ∈ 𝓝[>] 0) (fun u hu ↦ h u hu))
  · apply (tendsto_zero_iff_abs_tendsto_zero _).mpr
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (tail_envelope_one hb C) (Eventually.of_forall fun _ ↦ abs_nonneg _)
      (Eventually.mono (Ioo_mem_nhdsLT zero_lt_one : Ioo (0 : ℝ) 1 ∈ 𝓝[<] 1) (fun u hu ↦ h u hu))

theorem score_memLp (hs : 0 < p 1) (hl : p 2 < 1 / 2) (v : V) :
    MemLp (score p v) 2 (volume.restrict (Ioo (0 : ℝ) 1)) := by
  obtain ⟨C,_,h⟩ := score_bound hs v
  have hm := (score_continuous hs v).aestronglyMeasurable (μ := volume) measurableSet_Ioo
  apply (memLp_two_iff_integrable_sq hm).mpr
  apply (tail_envelope_sq (max_lt hl (by norm_num : (0 : ℝ) < 1 / 2)) C).mono'
    (((score_continuous hs v).pow 2).aestronglyMeasurable measurableSet_Ioo)
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  rw [Real.norm_eq_abs,Pi.pow_apply,abs_pow]
  exact pow_le_pow_left₀ (abs_nonneg _) (h u hu) 2

theorem score_centered (hs : 0 < p 1) (hl : p 2 < 1 / 2) (v : V) :
    ∫ u in Ioo (0 : ℝ) 1, score p v u = 0 := by
  obtain ⟨h0,h1⟩ := flux_limits hs (by linarith) v
  exact integral_score_zero hs v ((score_memLp hs hl v).integrable (by norm_num)) h0 h1

noncomputable def gradient (p : V) (x : ℝ) : V := by
  classical
  exact WithLp.toLp 2 fun i ↦ (Ioo (0 : ℝ) 1).piecewise
    (score p (EuclideanSpace.single i 1)) (fun _ ↦ 0) (rankCoord p x)

theorem gradient_measurable (hs : 0 < p 1) : Measurable (gradient p) := by
  classical
  unfold gradient
  apply (WithLp.measurable_toLp 2 (Fin 3 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  exact ((score_continuous hs (EuclideanSpace.single i 1)).measurable_piecewise
    continuousOn_const measurableSet_Ioo).comp (measurable_rankCoord p)

theorem gradient_physical (hs : 0 < p 1) (hl : p 2 < 1) (v : V)
    {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    ⟪gradient p (physical p u),v⟫_ℝ = score p v u := by
  have hp : p ∈ wideDomain := ⟨hs,hl.le⟩
  simp [PiLp.inner_apply,Fin.sum_univ_three,gradient,
    rankCoord_physical hp hl hu,hu,score,tangent]
  ring

local notation "U" => volume.restrict (Ioo (0 : ℝ) 1)

theorem gradient_pullback (hs : 0 < p 1) (hl : p 2 < 1) (v : V) :
    (fun x ↦ ⟪gradient p x, v⟫_ℝ) ∘ physical p =ᵐ[U] score p v := by
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  exact gradient_physical hs hl v hu

theorem projection_measurable (hs : 0 < p 1) (v : V) :
    Measurable (fun x ↦ ⟪gradient p x, v⟫_ℝ) :=
  (continuous_id.inner continuous_const).measurable.comp (gradient_measurable hs)

theorem gradient_memLp (hs : 0 < p 1) (hl : p 2 < 1 / 2) (v : V) :
    MemLp (fun x ↦ ⟪gradient p x, v⟫_ℝ) 2 (law p) := by
  have h : p 2 < 1 := by linarith
  rw [← quantile_law ⟨hs,h.le⟩ h]
  exact (memLp_map_measure_iff (projection_measurable hs v).aestronglyMeasurable
    (measurable_physical p).aemeasurable).mpr
      ((score_memLp hs hl v).ae_eq (gradient_pullback hs h v).symm)

theorem gradient_centered (hs : 0 < p 1) (hl : p 2 < 1 / 2) (v : V) :
    (∫ x, ⟪gradient p x, v⟫_ℝ ∂law p) = 0 := by
  have h : p 2 < 1 := by linarith
  rw [← quantile_law ⟨hs,h.le⟩ h,integral_map (measurable_physical p).aemeasurable
    (projection_measurable hs v).aestronglyMeasurable]
  exact (integral_congr_ae (gradient_pullback hs h v)).trans (score_centered hs hl v)

theorem gradient_rank (hs : 0 < p 1) (hl : p 2 < 1) (v : V)
    (hv : ∀ᵐ x ∂law p, ⟪gradient p x, v⟫_ℝ = 0) : v = 0 := by
  rw [← quantile_law ⟨hs,hl.le⟩ hl,ae_map_iff (measurable_physical p).aemeasurable
    (measurableSet_eq_fun (projection_measurable hs v) measurable_const)] at hv
  have he : score p v =ᵐ[U] fun _ ↦ 0 := (gradient_pullback hs hl v).symm.trans hv
  apply score_rank hs hl.le (flux_limits hs hl v).1
  exact fun _ hu ↦ Measure.eqOn_of_ae_eq he (score_continuous hs v) continuousOn_const
    (by rw [isOpen_Ioo.interior_eq]; exact subset_closure) hu

end Asymptotics.TukeyLambdaRegular.Seam
