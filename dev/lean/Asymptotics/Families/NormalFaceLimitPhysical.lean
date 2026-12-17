module

public import Asymptotics.Families.NormalFaceLimitScale
import all Asymptotics.Families.Supp3BhattVarianceChart

set_option linter.style.header false

/-! # Physical limits for the two normal convolution fits

The rationalized scale maps are continuous even when the limiting
shape is zero. Applying them jointly retains the exact normal indicator
and the gain. The corrected root-n SD coordinate has an extra fourth
power term for Bhattacharjee.

## Deviations

We assume a joint limit for the chart report, its algebraic match with
the parameter sequence and validity of the shape range with probability
tending to one. The data are in standard normal units.
-/

@[expose] public section

open Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.NormalFaceFit
open EMGNormalMoments (V law)
open Face (highProbability highProbability_atTop highProbability_iff)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem transfer {k : ℕ} (hk : 0 < k)
    {Y : ℕ → Ω → Report} {Z : V → Report}
    (hy : TendstoInDistribution Y atTop Z (fun _ ↦ P) law)
    {T : Report × ℝ → Physical} (hc : Continuous T)
    {R : Report → Physical} (hz : ∀ y, T (y, 0) = R y)
    {X : ℕ → Ω → Physical} (hm : ∀ n, AEMeasurable (X n) P)
    (he : ∀ᶠ w in highProbability P, T (Y w.1 w.2, (rate k w.1)⁻¹) = X w.1 w.2) :
    TendstoInDistribution X atTop (R ∘ Z) (fun _ ↦ P) law := by
  have ht : Tendsto (rate k) atTop atTop :=
    (tendsto_rpow_atTop (show 0 < (k:ℝ)⁻¹ by positivity)).comp
      (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hr : TendstoInMeasure P (fun n _ ↦ (rate k n)⁻¹) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦ ht.inv_tendsto_atTop)
  have H := hy.continuous_comp_prodMk_of_tendstoInMeasure_const hc hr
    (fun _ ↦ aemeasurable_const)
  refine limit_of_sub_tendstoInMeasure
    (H.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun z ↦ hz (Z z))) hm ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (highProbability_iff.mp he) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hω heq
  change T (Y n ω, (rate k n)⁻¹) = X n ω at heq
  change ε ≤ ‖X n ω - T (Y n ω, (rate k n)⁻¹) - 0‖ at hω
  simp only [heq, sub_self, norm_zero, not_le.mpr hε] at hω

/-- Exponential scale and Gaussian location have opposite sixth-root
limits. The Gaussian SD error has a third-root limit. -/
theorem emg_physical (Y : ℕ → Ω → Report) (p : ℕ → Ω → Point)
    (hy : TendstoInDistribution Y atTop (result false 2 (1 / 3)) (fun _ ↦ P) law)
    (he : ∀ n ω, Matches 3 n (Y n ω) (p n ω))
    (hm : ∀ n, AEMeasurable (p n) P)
    (ht : ∀ᶠ w in highProbability P, (p w.1 w.2).2.2 ∈ Set.Icc (0 : ℝ) 1) :
    TendstoInDistribution (fun n ω ↦ emgOutput (Y n ω) (p n ω) n)
      atTop (emgResult ∘ result false 2 (1 / 3)) (fun _ ↦ P) law := by
  refine transfer (by decide : 0 < 3) hy continuous_emgMap emg_zero ?_ ?_
  · intro n
    have hY := hy.forall_aemeasurable n
    have hp := hm n
    apply (show Measurable (fun q : Report × Point ↦
      emgOutput q.1 q.2 n) from ?_).comp_aemeasurable
      (hY.prodMk hp)
    unfold emgOutput
    fun_prop
  · filter_upwards [ht, highProbability_atTop P (eventually_gt_atTop 0)] with w hw hn
    exact emg_identity hn (he _ _) hw

/-- The eighth-root physical half-width limit drives the fourth-root
scale error and the root-n scale correction in either centring regime. -/
theorem bhatt_physical (held : Bool) (Y : ℕ → Ω → Report) (p : ℕ → Ω → Point)
    (hy : TendstoInDistribution Y atTop (result held 3 (1 / 2700)) (fun _ ↦ P) law)
    (he : ∀ n ω, Matches 4 n (Y n ω) (p n ω))
    (hm : ∀ n, AEMeasurable (p n) P)
    (ht : ∀ᶠ w in highProbability P, 0 ≤ (p w.1 w.2).2.2) :
    TendstoInDistribution (fun n ω ↦ bhattOutput (Y n ω) (p n ω) n)
      atTop (bhattResult ∘ result held 3 (1 / 2700)) (fun _ ↦ P) law := by
  refine transfer (by decide : 0 < 4) hy continuous_bhattMap bhatt_zero ?_ ?_
  · intro n
    have hY := hy.forall_aemeasurable n
    have hp := hm n
    apply (show Measurable (fun q : Report × Point ↦
      bhattOutput q.1 q.2 n) from ?_).comp_aemeasurable
      (hY.prodMk hp)
    unfold bhattOutput Supp3BhattVarianceChart.width Supp3BhattVarianceChart.scale
    fun_prop
  · filter_upwards [ht, highProbability_atTop P (eventually_gt_atTop 0)] with w hw hn
    exact bhatt_identity hn (he _ _) hw

end Asymptotics.NormalFaceFit
