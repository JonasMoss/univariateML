module

public import Asymptotics.Families.NIGCauchyFit
public import Asymptotics.Families.NIGCauchySample
public import Asymptotics.Local.RelativeContrast
public import Asymptotics.Face.Exponential
import all Asymptotics.Families.CauchyLocScale
import Mathlib.Tactic

set_option linter.style.header false

/-! # Regular expansion on the Cauchy face

The Cauchy location-scale score and information control the log
likelihood uniformly near the standardized truth. The event expressing
the relative error bound is closed in the sample and symmetric, so the
same bound holds on the signed race.

## Deviations

Only the two Cauchy coordinates vary in this comparison. No likelihood
approximation for the shape or tilt is assumed.
-/

@[expose] public section
open Set Real MeasureTheory ProbabilityTheory Filter Topology
namespace Asymptotics.NIGCauchy
open Face (criterion highProbability highProbability_iff)

noncomputable def J := Matrix.toEuclideanCLM (𝕜 := ℝ) (CauchyLocScale.information center)

private theorem center_law_eq : CauchyLocScale.law center = cauchyMeasure 0 1 := by
  change cauchyMeasure 0 (Real.toNNReal 1) = _
  rw [Real.toNNReal_one]

theorem scoreMoments :
    ScoreMoments (cauchyMeasure 0 1) (fun y ↦ CauchyLocScale.score y center)
      (CauchyLocScale.information center) := by
  rw [← center_law_eq]
  refine ⟨?_, CauchyLocScale.score_measurable center, CauchyLocScale.projection_memLp center_mem,
    CauchyLocScale.projection_mean center_mem, CauchyLocScale.score_variance center_mem⟩
  exact Matrix.posDef_diagonal_iff.mpr fun _ ↦
    show (0 : ℝ) < (2 * (1 : ℝ) ^ 2)⁻¹ from by positivity

noncomputable def curvature : Face.Information J := Face.matrixInformation scoreMoments.posDef

noncomputable def regGain {n : ℕ} (y : Fin n → ℝ) (v : V) :=
  (∑ i, CauchyLocScale.logDensity (y i) v) -
    (∑ i, CauchyLocScale.logDensity (y i) center)

private theorem log_cont {v : V} (hv : v ∈ CauchyLocScale.domain) :
    Continuous (fun x ↦ CauchyLocScale.logDensity x v) := by
  have hd : 0 < v 1 := hv
  unfold CauchyLocScale.logDensity
  exact continuous_const.sub ((by fun_prop : Continuous
    (fun x : ℝ ↦ (x - v 0) ^ 2 + (v 1) ^ 2)).log (fun _ ↦ by positivity))

private theorem center_score_cont : Continuous (fun x ↦ CauchyLocScale.score x center) := by
  have hd : 0 < center 1 := center_mem
  have hi : Continuous (fun x : ℝ ↦ ((x - center 0) ^ 2 + (center 1) ^ 2)⁻¹) :=
    Continuous.inv₀ (by fun_prop) (fun _ ↦ by positivity)
  apply (PiLp.continuous_toLp (p := 2) (β := fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact (continuous_const.mul (continuous_id.sub continuous_const)).mul hi
  · exact continuous_const.sub (continuous_const.mul hi)

variable {n : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private def Good (ε r : ℝ) (y : Fin n → ℝ) : Prop :=
  ∀ v : V, ‖v - center‖ ≤ r →
    |regGain y v + criterion J (finNormalizedScore (fun x ↦ CauchyLocScale.score x center) y)
      (√(n : ℝ) • (v - center))| ≤ ε * ‖√(n : ℝ) • (v - center)‖ ^ 2

private theorem good_closed (ε : ℝ) {r : ℝ}
    (hr : Metric.closedBall center r ⊆ CauchyLocScale.domain) (n : ℕ) :
    IsClosed {y : Fin n → ℝ | Good ε r y} := by
  unfold Good
  simp only [ofPred_forall]
  apply isClosed_iInter
  intro v
  apply isClosed_iInter
  intro hv
  have h := hr (show v ∈ Metric.closedBall center r by
    rwa [Metric.mem_closedBall, dist_eq_norm])
  have hL : Continuous (fun y : Fin n → ℝ ↦ regGain y v) :=
    (continuous_finsetSum _ fun i _ ↦ (log_cont h).comp (continuous_apply i)).sub
      (continuous_finsetSum _ fun i _ ↦ (log_cont center_mem).comp (continuous_apply i))
  have hS : Continuous (fun y : Fin n → ℝ ↦
      finNormalizedScore (fun x ↦ CauchyLocScale.score x center) y) :=
    (continuous_const (y := (√(n : ℝ))⁻¹)).smul
      (continuous_finsetSum Finset.univ fun i : Fin n ↦ fun _ ↦
        center_score_cont.comp (continuous_apply i))
  exact isClosed_le (hL.add ((Face.continuous_criterion J).comp
    (hS.prodMk continuous_const))).abs continuous_const

private theorem good_perm (ε r : ℝ) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    Good ε r (y ∘ σ) ↔ Good ε r y := by
  have hL (v : V) : regGain (y ∘ σ) v = regGain y v :=
    congrArg₂ (· - ·) (Equiv.sum_comp σ (fun i ↦ CauchyLocScale.logDensity (y i) v))
      (Equiv.sum_comp σ (fun i ↦ CauchyLocScale.logDensity (y i) center))
  have hS : finNormalizedScore (fun x ↦ CauchyLocScale.score x center) (y ∘ σ) =
      finNormalizedScore (fun x ↦ CauchyLocScale.score x center) y :=
    congrArg ((√(n : ℝ))⁻¹ • ·) (Equiv.sum_comp σ (fun i ↦ CauchyLocScale.score (y i) center))
  simp only [Good, hL, hS]

theorem race_transfer (s : IIDSample P (cauchyMeasure 0 1))
    {A : ∀ n : ℕ, (Fin n → ℝ) → Prop}
    (hm : ∀ n, MeasurableSet {y | A n y})
    (hs : ∀ n (σ : Equiv.Perm (Fin n)) y, A n (y ∘ σ) ↔ A n y)
    (hf : ∀ᶠ i in highProbability P, A i.1 (fun j ↦ s.obs j.val i.2)) :
    ∀ᶠ i in highProbability BhattRace.law, A i.1 (obs i.1 i.2) := by
  rw [highProbability_iff] at hf ⊢
  apply hf.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  let f := {y | A n y}.indicator (fun _ ↦ (1 : ℝ))
  have hfm : Measurable f := measurable_const.indicator (hm n)
  have hfs (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) : f (y ∘ σ) = f y := by
    have hset : y ∘ σ ∈ {z | A n z} ↔ y ∈ {z | A n z} := hs n σ y
    unfold f Set.indicator
    split_ifs <;> tauto
  have he := congrArg (fun μ : Measure ℝ ↦ μ {0}) (iid_law s hn hfm hfs)
  have hd : AEMeasurable (fun w ↦ fun j : Fin n ↦ s.obs j.val w) P :=
    AEMeasurable.of_eval fun j ↦ (s.law j.val).aemeasurable
  have hd' : AEMeasurable (fun w ↦ f (fun j ↦ s.obs j.val w)) P := hfm.comp_aemeasurable hd
  rw [Measure.map_apply_of_aemeasurable hd' (measurableSet_singleton _),
    Measure.map_apply (hfm.comp (obs_measurable n)) (measurableSet_singleton _)] at he
  simpa [Function.comp_def, preimage, f, Set.indicator] using he

theorem relative (s : IIDSample P (cauchyMeasure 0 1)) {ε : ℝ} (he : 0 < ε) :
    ∃ r > 0, ∀ᶠ i in highProbability BhattRace.law, ∀ v : V, ‖v - center‖ ≤ r →
      |regGain (obs i.1 i.2) v +
        criterion J (finNormalizedScore (fun x ↦ CauchyLocScale.score x center) (obs i.1 i.2))
          (√(i.1 : ℝ) • (v - center))| ≤ ε * ‖√(i.1 : ℝ) • (v - center)‖ ^ 2 := by
  obtain ⟨d, hd, hsub⟩ := Metric.isOpen_iff.mp
    (CauchyLocScale.interior center center_mem).isOpen_domain center center_mem
  have hL := CauchyLocScale.localLikelihood center_mem
  have hH := CauchyLocScale.mean_hessian center_mem
  rw [center_law_eq] at hL hH
  obtain ⟨r, hr, hev⟩ := hL.relative_contrast s hH he
  let R := min r (d / 2)
  have hR : Metric.closedBall center R ⊆ CauchyLocScale.domain :=
    (Metric.closedBall_subset_ball ((min_le_right _ _).trans_lt (half_lt_self hd))).trans hsub
  refine ⟨R, lt_min hr (half_pos hd), race_transfer s (A := fun _ ↦ Good ε R)
    (fun n ↦ (good_closed ε hR n).measurableSet) (fun _ ↦ good_perm ε R) ?_⟩
  filter_upwards [hev] with i hi v hv
  have h := hi v (hv.trans (min_le_left _ _))
  rw [sampleLogLikelihood_eq_fin, sampleLogLikelihood_eq_fin, normalizedScore_eq_fin] at h
  exact h

end Asymptotics.NIGCauchy
