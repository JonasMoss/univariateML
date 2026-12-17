module

public import Asymptotics.Families.LeftGammaJointFit
public import Asymptotics.Families.TrGammaEdgeChart
public import Asymptotics.Families.TrGammaPreference
import Mathlib.Analysis.Calculus.DSlope

set_option linter.style.header false

/-! # Transformed gamma fits at a power or Pareto truth

Subtract the true log scale and orient the data so the excess is
exponential. The closed profile estimates its rate and a scaled reciprocal
power. A gap between the hard branch and positive widths lets us append
the exact branch indicator to the joint limit in physical coordinates.

## Deviations

The likelihood uses log observations, omitting the data-only Jacobian.
The profile is required to attain the global optimum with probability
tending to one. The ordinary shape and power coordinates are recorded as
zero on the sharp branch.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.TrGammaEdgeLaw
open LeftGammaRace LeftGammaClosure
open LeftGammaJointRace (jointLaw)
open Twopiece4GedPathLaw (Z)
open Twopiece4GedGlobalPoisson (globalTuple)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {a s₀ : ℝ}

noncomputable def encode (inverse : Bool) (s₀ d : ℝ) : ℝ :=
  exp (if inverse then log s₀ + d else log s₀ - d)

noncomputable def excess (inverse : Bool) (s₀ x : ℝ) : ℝ :=
  if inverse then log x - log s₀ else log s₀ - log x

/-- The power law below the scale or, for the inverse family, the Pareto law above it. -/
noncomputable def truth (inverse : Bool) (s₀ a : ℝ) : Measure ℝ :=
  (expMeasure a).map (encode inverse s₀)

theorem excess_measurable (inverse : Bool) (s₀ : ℝ) :
    Measurable (excess inverse s₀) := by
  unfold excess
  cases inverse <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop

theorem excess_law (inverse : Bool) (s₀ a : ℝ) :
    HasLaw (excess inverse s₀) (expMeasure a) (truth inverse s₀ a) := by
  have hm : Measurable (encode inverse s₀) := by
    unfold encode
    cases inverse <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have h : excess inverse s₀ ∘ encode inverse s₀ = id := by
    funext d
    cases inverse <;> simp [excess, encode]
  exact ⟨(excess_measurable inverse s₀).aemeasurable, by
    rw [truth, Measure.map_map (excess_measurable inverse s₀) hm, h, Measure.map_id]⟩

noncomputable def unit {inverse : Bool} (s : IIDSample P (truth inverse s₀ a)) :
    IIDSample P (expMeasure a) where
  obs i := excess inverse s₀ ∘ s.obs i
  independent := s.independent.comp _ fun _ ↦ excess_measurable _ _
  law i := (excess_law _ _ _).comp (s.law i)

noncomputable def sign (inverse : Bool) : ℝ := if inverse then -1 else 1

abbrev Report := (ℝ × ℝ × ℝ) × (ℝ × ℝ) × (ℝ × ℝ)

/-- Scaled reciprocal power, log and relative scale errors, relative rate
error at root-n scale, exact sharp indicator, scaled shape and power. -/
noncomputable def report (inverse : Bool) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) (w : Ω) : Report :=
  let t := (m.estimate n w).2
  let x := sign inverse * endpointEstimate s m n w
  let k := (m.estimate n w).1 / a
  ((t, x, n * a * (exp (x / (n * a)) - 1)),
    (sqrt n * (k - 1), hardBranch t), k * t, a / t)

noncomputable def result (inverse : Bool) (a : ℝ) (z : Z × ℝ) : Report :=
  let t := (globalTuple z.1).1
  let x := sign inverse * (globalTuple z.1).2
  ((t, x, x), (-z.2, hardBranch t), t, a / t)

private abbrev Input := ((((ℝ × ℝ) × ℝ) × ℝ) × ℝ)

private noncomputable def transfer (inverse : Bool) (a : ℝ) (v : Input) : Report :=
  let t := v.1.1.1.1
  let x := sign inverse * v.1.1.1.2
  let h := max 0 (1 - 2 * t)
  ((t, x, x * dslope exp 0 (x * v.2)), (v.1.1.2 / a, h),
    v.1.2 * t, (1 - h) * a / max (1 / 2) t)

private theorem transfer_cont (inverse : Bool) (a : ℝ) : Continuous (transfer inverse a) := by
  have h : Continuous (dslope exp 0) := by
    rw [continuous_iff_continuousAt]
    intro x
    rcases eq_or_ne x 0 with rfl | hx
    · exact continuousAt_dslope_same.mpr differentiableAt_exp
    · exact (continuousAt_dslope_of_ne hx).mpr continuous_exp.continuousAt
  unfold transfer
  dsimp only
  fun_prop (disch := intros; positivity)

private theorem gap_eq {t : ℝ} (a : ℝ) (ht : t = 0 ∨ 1 / 2 ≤ t) :
    max 0 (1 - 2 * t) = hardBranch t ∧
      (1 - max 0 (1 - 2 * t)) * a / max (1 / 2) t = a / t := by
  rcases ht with rfl | ht
  · simp [hardBranch]
  · have ht' : t ≠ 0 := by linarith
    rw [max_eq_right ht]
    simp [hardBranch, ht', max_eq_left (by linarith : 1 - 2 * t ≤ 0)]

private theorem transfer_sample (inverse : Bool) (ha : 0 < a)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω (ℝ × ℝ))
    {n : ℕ} (hn : 0 < n) (w : Ω)
    (ht : (m.estimate n w).2 = 0 ∨ 1 / 2 ≤ (m.estimate n w).2) :
    transfer inverse a (((((m.estimate n w).2, endpointEstimate s m n w),
      rootNError (fun n w ↦ (m.estimate n w).1) a n w), (m.estimate n w).1 / a), (n * a)⁻¹) =
      report inverse s m n w := by
  let x := sign inverse * endpointEstimate s m n w
  have hx : x * dslope exp 0 (x * (n * a)⁻¹) = n * a * (exp (x / (n * a)) - 1) := by
    have hs := sub_smul_dslope exp 0 (x / (n * a))
    rw [sub_zero, smul_eq_mul, exp_zero] at hs
    rw [← div_eq_mul_inv, ← hs, ← mul_assoc, mul_div_cancel₀ _ (by positivity)]
  have hg : sqrt (n : ℝ) * ((m.estimate n w).1 - a) / a =
      sqrt (n : ℝ) * ((m.estimate n w).1 / a - 1) := by field_simp
  unfold x at hx
  simp only [transfer, report, rootNError, smul_eq_mul, hg, hx]
  rw [(gap_eq a ht).2, (gap_eq a ht).1]

private theorem transfer_result (inverse : Bool) (ha : 0 < a) (z : Z × ℝ)
    (ht : (globalTuple z.1).1 = 0 ∨ 1 / 2 ≤ (globalTuple z.1).1) :
    transfer inverse a (((globalTuple z.1, -a * z.2), 1), 0) = result inverse a z := by
  simp only [transfer, result, mul_zero, dslope_same, Real.deriv_exp, exp_zero, mul_one, one_mul,
    show -a * z.2 / a = -z.2 by field_simp]
  rw [(gap_eq a ht).2, (gap_eq a ht).1]

variable [IsProbabilityMeasure P]

theorem joint (inverse : Bool) (ha : 0 < a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (report inverse s m) atTop (result inverse a) (fun _ ↦ P) jointLaw := by
  have h := LeftGammaJointFit.full_joint_limit ha s m hm
  have hk := h.prodMk_of_tendstoInMeasure_const _ _ _ (ratio_consistent ha s m hm)
    (fun n ↦ ((m.measurable_estimate n).fst.div_const _).aemeasurable)
  have hsmall : TendstoInMeasure P (fun (n : ℕ) _ ↦ ((n : ℝ) * a)⁻¹) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦
        (tendsto_natCast_atTop_atTop.atTop_mul_const ha).inv_tendsto_atTop)
  have h' := hk.continuous_comp_prodMk_of_tendstoInMeasure_const
    (transfer_cont inverse a) hsmall (fun _ ↦ aemeasurable_const)
  have he : ∀ᵐ z ∂jointLaw, transfer inverse a (((globalTuple z.1, -a * z.2), 1), 0) =
      result inverse a z := by
    filter_upwards [measurePreserving_fst.quasiMeasurePreserving.ae limit_width_gap] with z hz
    exact transfer_result inverse ha z hz
  apply limit_of_sub_tendstoInMeasure (h'.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl) he)
  · intro n
    have hh : Measurable hardBranch := by
      unfold hardBranch
      exact Measurable.ite (measurableSet_singleton 0) measurable_const measurable_const
    have hep := endpointEstimate_measurable s m n
    have hrate := (m.measurable_estimate n).fst.aemeasurable (μ := P)
    have ht := (m.measurable_estimate n).snd.aemeasurable (μ := P)
    unfold report
    dsimp only
    fun_prop
  rw [tendstoInMeasure_iff_norm]
  intro e he'
  obtain ⟨G, hG, hb⟩ := width_gap_event ha s
  have hF := GenGammaFreePowerConfine.failure_inter (G := G) (H := fun n ↦
    {w | fitEvent s m n w}) hG hm
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hF
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply measure_mono
  intro w hw hw'
  have ht := hb n w hn hw'.1 _ (hw'.2 hn).1 (hw'.2 hn).2
  have heq := transfer_sample inverse ha s m hn w ht
  simp only [Set.mem_ofPred_eq, heq, sub_self, sub_zero, norm_zero] at hw
  exact he'.not_ge hw

/-- The physical log-data likelihood, as a function of the original positive sample. -/
noncomputable def score (inverse : Bool) {n : ℕ} (x : Fin n → ℝ) (p : TrGamma.Parameter) :=
  ∑ i, if inverse then InvTrGamma.logDensity (log (x i)) p
    else TrGamma.logDensity (log (x i)) p

theorem score_eq (inverse : Bool) (s₀ : ℝ) {n : ℕ} (x : Fin n → ℝ) :
    score inverse x = fun p ↦ ∑ i,
      GenGammaFreePowerBulk.physicalLog inverse s₀ (excess inverse s₀ (x i)) p := by
  funext p
  cases inverse <;> simp [score, GenGammaFreePowerBulk.physicalLog, excess]

noncomputable def finiteReport (a : ℝ) (s₀ : ℝ) (n : ℕ) (p : TrGamma.Parameter) : Report :=
  ((n * a * (p 1)⁻¹, n * a * log (p 2 / s₀), n * a * (p 2 / s₀ - 1)),
    (sqrt n * (p 0 * p 1 / a - 1), 0), n * p 0, p 1 / n)

variable {inverse : Bool}

omit [IsProbabilityMeasure P] in
private theorem finite_report (ha : 0 < a) (hs : 0 < s₀)
    (s : IIDSample P (truth inverse s₀ a)) (m : EstimatorSequence Ω (ℝ × ℝ))
    {n : ℕ} (hn : 0 < n) (w : Ω) (hf : fitEvent (unit s) m n w)
    (ht : 0 < (m.estimate n w).2) :
    ∃ p ∈ TrGamma.domain, IsMaxOn (score inverse (fun i : Fin n ↦ s.obs i w)) TrGamma.domain p ∧
      report inverse (unit s) m n w = finiteReport a s₀ n p := by
  obtain ⟨p, hp, hmax, hk, ht', hx⟩ := TrGammaEdgeChart.realize inverse s₀ hn ha
    (fun i : Fin n ↦ (unit s).obs i w) (hf hn).1 (hf hn).2 ht
  refine ⟨p, hp, ?_, ?_⟩
  · rw [score_eq inverse s₀]
    exact hmax
  have hp₁ := hp.2.1
  have hp₂ := hp.2.2
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have he : sign inverse * endpointEstimate (unit s) m n w = n * a * log (p 2 / s₀) := by
    rw [endpointEstimate, dite_eq_left hn, ← hx, log_div hp₂.ne' hs.ne']
    cases inverse <;> simp [sign]
    ring
  have hr : exp (n * a * log (p 2 / s₀) / (n * a)) = p 2 / s₀ := by
    rw [mul_div_cancel_left₀ _ (mul_pos hn' ha).ne', exp_log (div_pos hp₂ hs)]
  have hk' : p 0 * p 1 / a * (n * a * (p 1)⁻¹) = n * p 0 := by field_simp
  have ht'' : a / (n * a * (p 1)⁻¹) = p 1 / n := by field_simp
  have hh : hardBranch (m.estimate n w).2 = 0 := by simp [hardBranch, ht.ne']
  rw [← ht'] at hh
  simp only [report, finiteReport, he, hr, hh, ← hk, ← ht', hk', ht'']

/-- Both alternatives refer to the full ordinary likelihood. On the sharp branch
the profile rate is the inverse mean excess over the observed contact. -/
def Certified (s : IIDSample P (truth inverse s₀ a)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (n : ℕ) (w : Ω) : Prop :=
  ∀ hn : 0 < n,
    let d := fun i : Fin n ↦ (unit s).obs i w
    let L := score inverse (fun i : Fin n ↦ s.obs i w)
    let q := m.estimate n w
    fitEvent (unit s) m n w ∧
    IsLUB (L '' TrGamma.domain) (profiled hn a d q) ∧
    ((∃ p ∈ TrGamma.domain, IsMaxOn L TrGamma.domain p) ↔ 0 < q.2) ∧
    (0 < q.2 → ∃ p ∈ TrGamma.domain, IsMaxOn L TrGamma.domain p ∧
      report inverse (unit s) m n w = finiteReport a s₀ n p) ∧
    (q.2 = 0 → q.1 = Threshold.exponentialShape (unit s) n w ∧
      endpointEstimate (unit s) m n w = n * a * (-Threshold.sampleMin (unit s) n w))

private theorem certify (ha : 0 < a) (hs : 0 < s₀)
    (s : IIDSample P (truth inverse s₀ a)) (m : EstimatorSequence Ω (ℝ × ℝ))
    {n : ℕ} (w : Ω) (hf : fitEvent (unit s) m n w)
    (hprefer : (∃ hn : 0 < n, ∃ q ∈ profileDomain, 0 < q.2 ∧
      IsMaxOn (profiled hn a (fun i : Fin n ↦ (unit s).obs i w)) profileDomain q) ↔
      0 < (m.estimate n w).2) :
    Certified s m n w := by
  intro hn d L q
  obtain ⟨hq, hmax⟩ := hf hn
  refine ⟨hf, ?_, ?_, finite_report ha hs s m hn w hf, ?_⟩
  · unfold L
    rw [score_eq inverse s₀]
    exact TrGammaEdgeChart.profile_is_lub inverse s₀ hn ha d hq hmax
  · unfold L
    rw [score_eq inverse s₀]
    change TrGammaEdgeChart.finiteMLE inverse s₀ d ↔ 0 < (m.estimate n w).2
    rw [TrGammaEdgeChart.finite_iff inverse s₀ hn ha, ← hprefer]
    exact ⟨fun ⟨v, hv, hm, ht⟩ ↦ ⟨hn, v, hv, ht, hm⟩,
      fun ⟨_, v, hv, ht, hm⟩ ↦ ⟨v, hv, hm, ht⟩⟩
  · intro ht
    have he := (TrGammaEdgeChart.sharp hn ha d hq hmax ht).1
    have heq : m.estimate n w = (q.1, 0) := Prod.ext rfl ht
    rw [heq] at hmax
    refine ⟨sharp_rate_sample hn ha (unit s) w hq.1 hmax, ?_⟩
    rw [endpointEstimate, dite_eq_left hn, he, contact_sample hn ha]

/-- The power and Pareto experiments admit measurable closed fits with
the joint physical limit. We prefer finite attainment in the event of a tie. -/
theorem closed (inverse : Bool) (ha : 0 < a) (hs : 0 < s₀)
    (s : IIDSample P (truth inverse s₀ a)) :
    ∃ m : EstimatorSequence Ω (ℝ × ℝ),
      Tendsto (fun n ↦ P {w | ¬Certified s m n w}) atTop (𝓝 0) ∧
      TendstoInDistribution (report inverse (unit s) m) atTop (result inverse a)
        (fun _ ↦ P) jointLaw := by
  obtain ⟨m, hm, hp⟩ := TrGammaPreference.exists_prefer ha (unit s)
  refine ⟨m, ?_, joint inverse ha (unit s) m hm⟩
  have h := GenGammaFreePowerConfine.failure_inter
    (G := fun n ↦ {w | fitEvent (unit s) m n w})
    (H := fun n ↦ {w | TrGammaPreference.finite (unit s) n w ↔ 0 < (m.estimate n w).2})
    hm hp
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun _ ↦ measure_mono fun w hw hw' ↦
    hw (certify ha hs s m w hw'.1 hw'.2)

end Asymptotics.TrGammaEdgeLaw

end
