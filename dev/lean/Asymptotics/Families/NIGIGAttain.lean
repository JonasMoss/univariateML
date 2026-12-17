module

public import Asymptotics.Families.NIGIGComparison
public import Asymptotics.Families.NIGIGApproxExist
import all Asymptotics.Families.NIGIGComparison
import Mathlib.Tactic

set_option linter.style.header false

/-! # Existence of a global maximizer in the closed IG chart

For a positive-rate IG sample, every bounded root-n window eventually
has a continuous log likelihood up to zero noise. If all sufficiently
accurate finite maximizers lie in that window, a point in the window
attains the supremum over the full finite family.

## Deviations

The sample consists of positive distances from the true threshold.
Confinement of near-maximizers is a hypothesis. The maximizer need
not be unique and may have zero noise.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGApprox
open NIGDistinctEscape NIGContinuationIGLaw NIGContinuationIGScoreMoments
open NIGIGCompetitor NIGIGExpansion NIGSecondIGTrace NIGBoundaryIGSeam

/-- Joint continuity in all four coordinates on the supported part
of the oriented chart, including the zero-noise face. -/
theorem logModel_continuousOn {X : Type*} [TopologicalSpace X] {D : Set X}
    {H T m r : X → ℝ} (hcH : Continuous H) (hcT : Continuous T)
    (hcm : Continuous m) (hcr : Continuous r) (y : ℝ)
    (hD : ∀ w ∈ D, 0 < H w ∧ 0 < T w ∧ 0 ≤ r w ∧ r w * T w < 1 ∧ m w < y) :
    ContinuousOn (fun w ↦ logModel (H w) (T w) (m w) (r w) y) D := by
  intro v hv
  obtain ⟨hh, ht, hr, hrt, hm⟩ := hD v hv
  rcases hr.eq_or_lt with hz | hp
  · have hy : 0 < y - m v := sub_pos.mpr hm
    have hq : 0 < Q (H v) (r v) (y - m v) := by
      rw [← hz, Q]
      simp [sqrt_sq hy.le, hy]
    let F := fun w ↦ smoothLog (H w) (T w) (r w) (y - m w)
    let E := fun w ↦ 33 * r w ^ 2 / (128 * (Q (H w) (r w) (y - m w)) ^ 2)
    have hcq : Continuous (fun w ↦ Q (H w) (r w) (y - m w)) := by unfold Q; fun_prop
    have hcF : ContinuousAt F v := by
      unfold F smoothLog
      fun_prop (disch := positivity)
    have hcE : ContinuousAt E v := by
      unfold E
      fun_prop (disch := positivity)
    have hf : logModel (H v) (T v) (m v) (r v) y = F v := by
      simp [F, logModel, ← hz, smooth_zero hh ht hy]
    have he : E v = 0 := by simp [E, ← hz]
    have hb : ∀ᶠ w in 𝓝[D] v, F w - E w ≤ logModel (H w) (T w) (m w) (r w) y ∧
        logModel (H w) (T w) (m w) (r w) y ≤ F w := by
      filter_upwards [self_mem_nhdsWithin] with w hw
      obtain ⟨hH, hT, hR, ha, hM⟩ := hD w hw
      rcases hR.eq_or_lt with h0 | hpos
      · simp [F, E, logModel, ← h0, smooth_zero hH hT (sub_pos.mpr hM)]
      rw [logModel, ite_eq_right hpos.ne']
      exact log_density_error hH hT hpos (sub_pos.mpr hM) (by linarith only [ha])
    have hl := (hcF.sub hcE).continuousWithinAt (s := D) |>.tendsto
    simp only [Pi.sub_apply, he, sub_zero] at hl
    unfold ContinuousWithinAt
    simp only [hf]
    exact tendsto_of_tendsto_of_tendsto_of_le_of_le' hl hcF.continuousWithinAt.tendsto
      (hb.mono fun _ h ↦ h.1) (hb.mono fun _ h ↦ h.2)
  · let p := fun w ↦ (1 / r w, 1 / r w - T w, sqrt (H w * r w), m w)
    have hc : ContinuousAt p v := by unfold p; fun_prop (disch := exact hp.ne')
    have hf : p v ∈ feasible := by
      have hb : 0 < 1 / r v - T v := sub_pos.mpr ((lt_div_iff₀ hp).mpr (by rwa [mul_comm]))
      refine ⟨sqrt_pos.mpr (mul_pos hh hp), ?_⟩
      change |1 / r v - T v| < 1 / r v
      rw [abs_of_pos hb]
      exact sub_lt_self _ ht
    have ho : IsOpen feasible :=
      (isOpen_lt continuous_const (by fun_prop : Continuous fun q : Param ↦ q.2.2.1)).inter
        (isOpen_lt (by fun_prop : Continuous fun q : Param ↦ |q.2.1|) continuous_fst)
    have hl := ((log_continuousOn_param y).continuousAt (ho.mem_nhds hf)).comp hc
    apply ContinuousAt.continuousWithinAt
    apply hl.congr_of_eventuallyEq
    filter_upwards [hcr.continuousAt.eventually (lt_mem_nhds hp)] with w hw
    change 0 < r w at hw
    simp only [logModel, ite_eq_right hw.ne', Function.comp_apply, p, observationDensity]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h t R : ℝ}

/-- An upper bound on all finite trials within a positive tolerance of
the supremum is an upper bound on the entire objective. -/
private theorem near_upper {X : Type*} {D : Set X} {F : X → ℝ} {e b : ℝ}
    (hb : BddAbove (F '' D)) (he : 0 < e)
    (hu : ∀ p ∈ D, (∀ q ∈ D, F q ≤ F p + e) → F p ≤ b) : ∀ p ∈ D, F p ≤ b := by
  intro p hp
  by_contra! h
  let S := F '' D
  have hS : S.Nonempty := ⟨_, mem_image_of_mem _ hp⟩
  have hp' : F p ≤ sSup S := le_csSup hb (mem_image_of_mem _ hp)
  have hlt : max b (sSup S - e) < sSup S := max_lt (h.trans_le hp') (sub_lt_self _ he)
  obtain ⟨_, ⟨q, hq, rfl⟩, hq'⟩ := exists_lt_of_lt_csSup hS hlt
  obtain ⟨hb', he'⟩ := max_lt_iff.mp hq'
  exact hb'.not_ge (hu q hq fun a ha ↦ (le_csSup hb (mem_image_of_mem _ ha)).trans
    (sub_lt_iff_lt_add.mp he').le)

theorem attain (hh : 0 < h) (ht : 0 < t) (hR : 0 < R) (s : IIDSample P (law h t)) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      (∀ p ∈ feasible, (∀ q ∈ feasible, sampleLogLikelihood s nigLog n ω q ≤
        sampleLogLikelihood s nigLog n ω p + (n : ℝ)⁻¹ / 2) →
        0 ≤ p.2.1 ∧ ‖√(n : ℝ) • shift h t (chart p)‖ ≤ R) →
      ∃ v : V, ‖v‖ ≤ R ∧ 0 ≤ v 3 ∧ ∀ p ∈ feasible,
        sampleLogLikelihood s nigLog n ω p ≤ ll s n ω ((√(n : ℝ))⁻¹ • v) := by
  let _ : NullSingletonClass (law h t) :=
    ⟨fun x ↦ withDensity_absolutelyContinuous _ _ (measure_singleton x)⟩
  let K := Metric.closedBall (0 : V) R ∩ {v : V | 0 ≤ v 3}
  have hk : IsCompact K := (isCompact_closedBall (0 : V) R).inter_right
    (isClosed_le continuous_const (by fun_prop : Continuous fun v : V ↦ v 3))
  have hk0 : K.Nonempty := ⟨0, Metric.mem_closedBall_self hR.le, by simp⟩
  filter_upwards [support_window hh ht s, Threshold.ae_injective_obs s] with ω hs hi
  filter_upwards [hs R hR, trial_window hh ht hR, eventually_ge_atTop 4] with n hy hw hn hc
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  let L := fun v : V ↦ ll s n ω ((√(n : ℝ))⁻¹ • v)
  have hL : ContinuousOn L K := by
    unfold L ll
    apply continuousOn_finsetSum
    intro i hi'
    apply logModel_continuousOn (by fun_prop) (by fun_prop) (by fun_prop) (by fun_prop)
    intro v hv
    obtain ⟨hH, hT, hr, hrT, hm⟩ := hw v
      (by simpa only [Metric.mem_closedBall, dist_zero_right] using hv.1) hv.2
    exact ⟨hH, hT, hr, hrT, hm.trans_lt (hy i (Finset.mem_range.mp hi'))⟩
  obtain ⟨v, hv, hmax⟩ := hk.exists_isMaxOn hk0 hL
  refine ⟨v, by simpa only [Metric.mem_closedBall, dist_zero_right] using hv.1, hv.2, ?_⟩
  have hb : BddAbove (sampleLogLikelihood s nigLog n ω '' feasible) := by
    have he : sampleLogLikelihood s nigLog n ω =
        finLogLikelihood nigLog (fun i : Fin n ↦ s.obs i.val ω) :=
      funext (sampleLogLikelihood_eq_fin s nigLog n ω)
    rw [he]
    exact log_bounded hn (fun _ _ he ↦ Fin.ext (hi he))
  apply near_upper hb (show 0 < (n : ℝ)⁻¹ / 2 by positivity)
  intro p hp hnear
  obtain ⟨hβ, hfit⟩ := hc p hp hnear
  have hz : 0 ≤ shift h t (chart p) 3 := inv_nonneg.mpr ((abs_nonneg _).trans hp.2.le)
  have hw : √(n : ℝ) • shift h t (chart p) ∈ K :=
    ⟨by simpa only [Metric.mem_closedBall, dist_zero_right] using hfit,
      mul_nonneg (sqrt_nonneg _) hz⟩
  have he : L (√(n : ℝ) • shift h t (chart p)) ≤ L v := hmax hw
  unfold L at he
  rwa [inv_smul_smul₀ (by positivity : √(n : ℝ) ≠ 0), reexpress s hp hβ n ω] at he

end Asymptotics.NIGIGApprox
