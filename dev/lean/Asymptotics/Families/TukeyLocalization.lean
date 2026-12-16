module

public import Asymptotics.Confine.AffinityWindow
public import Asymptotics.Families.TukeyWideGlobal
public import Asymptotics.Families.TukeySeamSeparation
public import Asymptotics.Families.TukeyDensityBound
public import Asymptotics.Families.TukeyDensityLip
public import Asymptotics.Families.TukeySampleFloor
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false

/-! # Global logarithmic localization for Tukey lambda

At each compatible truth below shape one half, every trial whose
total log likelihood is at least the true value minus one lies in a
common ball of radius K √(log n / n), with probability tending to one.
The ambient comparison is simultaneous across all such trials. The
estimator corollaries use the reported coordinates of each slice.

## Deviations

The multiplier may depend on the true parameter. This preliminary rate
does not identify the root-n law, the gain or exact bound selection.
-/

public section

open Set Filter Topology Real MeasureTheory
namespace Asymptotics.TukeyLambdaRegular

open AffinityWindow Frechet

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}

theorem Seam.density_lipschitz (hs : 0 < p 1) (hl : p 2 < 1 / 2) :
    ∃ C > 0, ∃ r > 0, ∀ x : ℝ, ∀ q ∈ Metric.ball p r, ∀ z ∈ Metric.ball p r,
      |density x q - density x z| ≤ C * ‖q - z‖ := by
  obtain ⟨R,hR,C,hC,hb⟩ := density_score_bound hs hl
  exact ⟨C,hC,density_lipschitz_of_bound hs hl hR hC hb⟩

/-- A single local comparison on the wide domain serves all fitting restrictions. -/
theorem local_window (hs : 0 < p 1) (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    ∃ r > 0, ∃ K > 0, Tendsto (fun n ↦ P (Outside s density p
      (Metric.ball p r ∩ wideDomain) (K * logWindow n) n)) atTop (𝓝 0) := by
  have h1 : p 2 < 1 := by linarith
  have hp : p ∈ wideDomain := ⟨hs, h1.le⟩
  let _ := boundedCap_probability h1 (show p ∈ boundedCap (p 2) from ⟨hp, le_rfl⟩)
  obtain ⟨c,hc,ha⟩ := Seam.affinity_upper hs h1
  obtain ⟨r,hr,ha'⟩ := Metric.mem_nhdsWithin_iff.mp ha
  obtain ⟨C,hC,R,hR,hL⟩ := Seam.density_lipschitz hs hl
  obtain ⟨k,ht⟩ := sample_density_floor hs h1 s
  have hsub : Metric.ball p (min r R) ⊆ Metric.ball p R :=
    Metric.ball_subset_ball (min_le_right _ _)
  refine ⟨min r R,lt_min hr hR, localize s (lt_min hr hR) inter_subset_left hC hc
    (fun _ h ↦ density_nonneg_wide h.2)
    (fun _ h ↦ boundedTruth_ratio_measurable hp h.2)
    (fun _ h ↦ boundedTruth_ratio_integrable hp h.2) ?_ ?_ ht⟩
  · exact fun _ h ↦ ha' ⟨Metric.ball_subset_ball (min_le_left _ _) h.1,h.2⟩
  · exact fun x q hq z hz ↦ hL x q (hsub hq.1) z (hsub hz.1)

/-- The exterior comparison is essential, since a local affinity gap says
nothing about a distant parameter representing a nearby distribution. -/
theorem global_window (hs : 0 < p 1) (hl : p 2 < 1 / 2) (s : IIDSample P (law p))
    {D : Set V} (hD : D ⊆ wideDomain)
    (he : ∀ r > 0, ∃ δ > 0, Excludes P (extendedMeanGap s (fun x ↦ log (density x p)) logE)
      (D \ Metric.ball p r) δ) :
    ∃ K > 0, Tendsto (fun n ↦ P (Outside s density p D (K * logWindow n) n)) atTop (𝓝 0) := by
  obtain ⟨r,hr,K,hK,hw⟩ := local_window hs hl s
  obtain ⟨δ,hδ,hE⟩ := he r hr
  have h1 : p 2 < 1 := by linarith
  have ht : ∀ᵐ x ∂law p, logL density x p = (log (density x p) : EReal) := by
    filter_upwards [boundedCap_density_positive_ae h1
      (show p ∈ boundedCap (p 2) from ⟨⟨hs,h1.le⟩,le_rfl⟩)] with x hx
    exact ite_eq_right hx.ne'
  refine ⟨K,hK,promote s ht hδ (hE.mono ?_ le_rfl) hw⟩
  exact fun _ h ↦ ⟨h.1, fun hb ↦ h.2 ⟨hb,hD h.1⟩⟩

theorem full_window (hp : p ∈ fitDomain) (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    ∃ K > 0, Tendsto (fun n ↦ P (Outside s density p fitDomain
      (K * logWindow n) n)) atTop (𝓝 0) := by
  apply global_window hp.1 hl s (fun _ h ↦ fit_wide h)
  apply wide_excludes (fit_wide hp) (by linarith) s (fun _ h ↦ fit_wide h)
  left
  refine ⟨-1,?_⟩
  rintro _ ⟨q,hq,rfl⟩
  exact hq.2.1

theorem slice_window (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e)
    (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    ∃ K > 0, Tendsto (fun n ↦ P (Outside s density p (trialDomain e ∩ range (slice e p))
      (K * logWindow n) n)) atTop (𝓝 0) :=
  global_window (trialDomain_wide e hp).1 hl s (fun _ h ↦ trialDomain_wide e h.1)
    (trialDomain_excludes e hp (by linarith) s)

theorem full_near_window (hp : p ∈ fitDomain) (hl : p 2 < 1 / 2)
    (s : IIDSample P (law p)) :
    ∃ K > 0, ∀ (m : EstimatorSequence Ω V) (slack : ℕ → Ω → ℝ),
      TendstoInMeasure P slack atTop (fun _ ↦ 0) →
      ExtendedNearMaximizes s logE fitDomain m slack →
      Tendsto (fun n ↦ P {w | K * logWindow n ≤ ‖m.estimate n w - p‖}) atTop (𝓝 0) := by
  obtain ⟨K,hK,hw⟩ := full_window hp hl s
  exact ⟨K,hK,fun m _ hs hm ↦ near_chart s (g := id) isometry_id rfl hp
    inter_subset_left hw m hs hm⟩

theorem slice_near_window (e : Fin k ↪ Fin 3) (hp : p ∈ trialDomain e)
    (hl : p 2 < 1 / 2) (s : IIDSample P (law p)) :
    ∃ K > 0, ∀ (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k))) (slack : ℕ → Ω → ℝ),
      TendstoInMeasure P slack atTop (fun _ ↦ 0) →
      ExtendedNearMaximizes s (fun x z ↦ logE x (slice e p z))
        (slice e p ⁻¹' trialDomain e) m slack →
      Tendsto (fun n ↦ P {w | K * logWindow n ≤ ‖m.estimate n w - Held.freeTruth e p‖})
        atTop (𝓝 0) := by
  obtain ⟨K,hK,hw⟩ := slice_window e hp hl s
  have hg : Isometry (slice e p) :=
    Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _
  have ht : slice e p (Held.freeTruth e p) = p := by simp [slice,Held.chart]
  exact ⟨K,hK,fun m _ hs hm ↦ near_chart s hg ht hp Subset.rfl hw m hs hm⟩

end Asymptotics.TukeyLambdaRegular
