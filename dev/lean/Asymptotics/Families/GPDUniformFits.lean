module

public import Asymptotics.Threshold.Uniform
public import UnivariateML.Family.LocScaleGPD
import all UnivariateML.Family.Endpoint
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-!
# Four GPD maximizer sets at uniform truth

One pair of order statistics determines all four fits. Keeping both
ends of the interval with held scale avoids choosing a tie breaker.

## Deviations

The uniform support is closed in the likelihood. Samples have size at
least two. Free shape is restricted to the fitted branch ξ ≥ −1.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.GPD UnivariateML.LocScaleGPD

namespace Asymptotics.GPDUniform

open Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a b : ℝ} {n : ℕ}

/-- The true threshold is a and the true scale is b − a.
The fitted minimum and maximum are l and u. -/
structure Fits (x : Fin n → ℝ) (a b l u : ℝ) : Prop where
  shape : ∀ ξ, (ξ ∈ shapeDomain (fun i ↦ x i - a) (b - a) ∧
    IsMaxOn (logLik (fun i ↦ x i - a) (b - a))
      (shapeDomain (fun i ↦ x i - a) (b - a)) ξ) ↔ ξ = -1
  scale : ∀ σ, (σ ∈ scaleDomain (fun i ↦ x i - a) (-1) ∧
    IsMaxOn (fun t ↦ logLik (fun i ↦ x i - a) t (-1))
      (scaleDomain (fun i ↦ x i - a) (-1)) σ) ↔ σ = u - a
  threshold_shape : ∀ m ξ, (ξ ∈ shapeDomain (fun i ↦ x i - m) (b - a) ∧
    ∀ t η, η ∈ shapeDomain (fun i ↦ x i - t) (b - a) →
      logLik (fun i ↦ x i - t) (b - a) η ≤ logLik (fun i ↦ x i - m) (b - a) ξ) ↔
    ξ = -1 ∧ m ∈ Icc (u - (b - a)) l
  threshold_scale : ∀ m σ, (σ ∈ scaleDomain (fun i ↦ x i - m) (-1) ∧
    ∀ t v, v ∈ scaleDomain (fun i ↦ x i - t) (-1) →
      logLik (fun i ↦ x i - t) v (-1) ≤ logLik (fun i ↦ x i - m) σ (-1)) ↔
    m = l ∧ σ = u - l
  interior : u - (b - a) < a ∧ a < l

private theorem classify (hab : a < b) (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, x i ∈ Ioo a b) (hne : ∃ i j, x i ≠ x j) :
    Fits x a b (UnivariateML.Endpoint.sampleMin hn x)
      (UnivariateML.Endpoint.sampleMax hn x) := by
  obtain ⟨hl, i, hi⟩ := UnivariateML.Endpoint.min_spec hn x
  obtain ⟨hu, j, hj⟩ := UnivariateML.Endpoint.max_spec hn x
  simp only [← hi, ← hj] at hl hu ⊢
  have hij : x i < x j := by
    rw [hi, hj]
    exact (UnivariateML.Endpoint.extrema_lt_iff hn x).mpr hne
  have hpos (k) : 0 < x k - a := sub_pos.mpr (hx k).1
  have hw (k) : x k - a ∈ Icc 0 (b - a) :=
    ⟨(hpos k).le, sub_le_sub_right (hx k).2.le _⟩
  refine ⟨?_, ?_, ?_, held_uniform_shape_unique hn x hl hu hij,
    by linarith [(hx j).2], (hx i).1⟩
  · obtain ⟨hd, hm, hs⟩ := held_scale_uniform_unique _ (sub_pos.mpr hab) hw ⟨i, hpos i⟩
    intro ξ
    refine ⟨fun h ↦ ?_, fun e ↦ e.symm ▸ ⟨hd, hm⟩⟩
    by_contra hne'
    exact (hs ξ h.1 hne').not_ge (h.2 hd)
  · obtain ⟨k, hk, h⟩ := uniform_scale_unique hn hpos
    have he : x k - a = x j - a := le_antisymm (sub_le_sub_right (hu k) _) (hk j)
    simpa only [he] using h
  · intro m ξ
    rw [held_scale_uniform_maximizers x (sub_pos.mpr hab) ⟨a, hw⟩]
    constructor
    · rintro (⟨rfl, h⟩ | ⟨_, h⟩)
      · exact ⟨rfl, by linarith [(h j).2], by linarith [(h i).1]⟩
      · exact (hij.ne ((h i).trans (h j).symm)).elim
    · rintro ⟨rfl, h₁, h₂⟩
      exact Or.inl ⟨rfl, fun k ↦ ⟨sub_nonneg.mpr (h₂.trans (hl k)),
        by linarith [hu k]⟩⟩

/-- Simultaneous identification on a single event of probability one. -/
theorem fits (hab : a < b) (s : IIDSample P (uniformLaw a b)) :
    ∀ᵐ w ∂P, ∀ n : ℕ, 2 ≤ n →
      Fits (fun i : Fin n ↦ s.obs i w) a b (sampleMin s n w) (sampleMax s n w) := by
  let : NullSingletonClass (uniformLaw a b) := by
    constructor
    intro x
    rw [uniformLaw, smul_apply, Measure.restrict_apply (measurableSet_singleton x)]
    rw [measure_mono_null inter_subset_left (measure_singleton x), smul_zero]
  have hx : ∀ᵐ w ∂P, ∀ i, s.obs i w ∈ Ioo a b := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (show Measurable (fun x ↦ x ∈ Ioo a b)
      from measurableSet_Ioo.mem)).mpr
    rw [ae_iff, uniformLaw, smul_apply]
    exact smul_eq_zero_of_right _ (ae_iff.mp (ae_restrict_mem measurableSet_Ioo))
  apply ae_all_iff.mpr
  intro n
  by_cases hn : 2 ≤ n
  · have hn' : 0 < n := by omega
    filter_upwards [hx, ae_nonconstant s hn] with w hw hne
    intro _
    rw [sampleMin_eq_fin s hn', sampleMax_eq_fin s hn']
    exact classify hab hn' _ (fun i ↦ hw i) hne
  · exact ae_of_all _ fun _ h ↦ (hn h).elim

/-- First pair: threshold and scale errors with shape held.
Second pair: both threshold errors with scale held. The left endpoint
error is also the scale error with threshold and shape held.
With scale alone or both threshold and scale held, shape is exactly −1
by `fits`. -/
theorem joint_limit (hab : a < b) (s : IIDSample P (uniformLaw a b)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hab))
    TendstoInDistribution (fun (n : ℕ) w ↦
      (((n : ℝ) * (sampleMin s n w - a),
        (n : ℝ) * ((sampleMax s n w - sampleMin s n w) - (b - a))),
       ((n : ℝ) * ((sampleMax s n w - (b - a)) - a),
        (n : ℝ) * (sampleMin s n w - a)))) atTop
      (fun z : ℝ × ℝ ↦ ((z.1, -(z.1 + z.2)), (-z.2, z.1))) (fun _ ↦ P)
      ((expMeasure (1 / (b - a))).prod (expMeasure (1 / (b - a)))) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hab))
  refine ((uniform_joint_limit hab s).continuous_comp
    (g := fun z : ℝ × ℝ ↦ ((z.1, -(z.1 + z.2)), (-z.2, z.1))) (by fun_prop)).congr
      (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [Function.comp_apply, Prod.mk.injEq]
  exact ⟨⟨trivial, by ring⟩, by ring, trivial⟩

/-- The scale MLE at held uniform shape and held threshold. -/
theorem scale_limit (hab : a < b) (s : IIDSample P (uniformLaw a b)) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hab))
    TendstoInDistribution (fun (n : ℕ) w ↦ (n : ℝ) *
      ((sampleMax s n w - a) - (b - a))) atTop (fun z : ℝ ↦ -z)
      (fun _ ↦ P) (expMeasure (1 / (b - a))) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (sub_pos.mpr hab))
  have h := (uniform_joint_limit hab s).continuous_comp continuous_snd
  have hu : TendstoInDistribution (fun (n : ℕ) w ↦ (n : ℝ) * (b - sampleMax s n w))
      atTop id (fun _ ↦ P) (expMeasure (1 / (b - a))) := by
    refine ⟨h.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
    simpa only [Function.comp_def, id_eq, Measure.map_id, Measure.map_snd_prod,
      measure_univ, one_smul] using h.tendsto
  refine (hu.continuous_comp continuous_neg).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [Function.comp_apply]
  ring

end Asymptotics.GPDUniform

end
