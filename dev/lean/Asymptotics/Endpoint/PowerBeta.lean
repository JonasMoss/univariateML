module

public import Asymptotics.Edge.General
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import all Asymptotics.Edge.PoissonWindow
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.Data.Fintype.Perm
import Mathlib.Analysis.PSeries
import Mathlib.Analysis.Normed.Group.FunctionSeries
import Mathlib.MeasureTheory.Integral.Bochner.ContinuousLinearMap
import Mathlib.MeasureTheory.Integral.Indicator
import Mathlib.MeasureTheory.Function.Floor
import Mathlib.Probability.CDF

set_option linter.style.header false

/-! # Scalar power-beta endpoint: exact calculus and score crossing

The canonical Poisson limit objects live in `Edge.Poisson` and
`Edge.PoissonWindow`; the fractional crossing limit is the power-beta
instance of the generic edge theorem in `Edge.General`.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Endpoint

/-- The positive-multiplied score in the endpoint coordinate, valid for
`b > max x`. The derivative of the log likelihood has the same sign. -/
@[expose] noncomputable def endpointScore {n : ℕ} (α : ℝ) (x : Fin n → ℝ) (b : ℝ) :=
  (α - 1) * (∑ i, x i / (b - x i)) - n

/-- The score is strictly decreasing on the feasible side, for nonempty
positive data. This is why a scalar crossing suffices instead of a process
argmax theorem. -/
theorem endpointScore_strictAnti {n : ℕ} (hn : 0 < n) {α : ℝ} (hα : 1 < α)
    (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) :
    StrictAntiOn (endpointScore α x) {b | ∀ i, x i < b} := by
  intro a ha b hb hab
  unfold endpointScore
  apply sub_lt_sub_right
  apply mul_lt_mul_of_pos_left _ (by linarith)
  apply Finset.sum_lt_sum
  · intro i hi
    exact le_of_lt (div_lt_div_of_pos_left (hx i) (sub_pos.mpr (ha i)) (by linarith))
  · exact ⟨⟨0, hn⟩, Finset.mem_univ _,
      div_lt_div_of_pos_left (hx _) (sub_pos.mpr (ha _)) (by linarith)⟩

/-- Infeasible candidates must be included in the upper-tail event; a real
log evaluated at contact would not encode this. -/
theorem endpoint_root_tail {n : ℕ} (hn : 0 < n) {α : ℝ} (hα : 1 < α)
    (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) {b : ℝ}
    (hb : ∀ i, x i < b) (hr : endpointScore α x b = 0) (a : ℝ) :
    a < b ↔ (¬ ∀ i, x i < a) ∨ 0 < endpointScore α x a := by
  by_cases ha : ∀ i, x i < a
  · have hh : ¬ (¬ ∀ i, x i < a) := not_not_intro ha
    rw [iff_false_intro hh, false_or]
    have hs := endpointScore_strictAnti hn hα x hx
    constructor
    · intro h
      simpa [hr] using hs ha hb h
    · intro h
      by_contra! hle
      rcases hle.eq_or_lt with he | he
      · subst a
        linarith
      · have ht := hs hb ha he
        linarith
  · have h : a < b := by
      by_contra! hh
      exact ha (fun i ↦ (hb i).trans_le hh)
    simp [ha, h]

/-- Log likelihood up to the constant n log α, only on the feasible side. -/
@[expose] noncomputable def logLik {n : ℕ} (α : ℝ) (x : Fin n → ℝ) (b : ℝ) :=
  (α - 1) * (∑ i, Real.log (b - x i)) - α * n * Real.log b

theorem logLik_deriv {n : ℕ} (α : ℝ) (x : Fin n → ℝ) {b : ℝ}
    (hb : 0 < b) (hf : ∀ i, x i < b) :
    HasDerivAt (logLik α x) (endpointScore α x b / b) b := by
  have hsum := HasDerivAt.fun_sum (u := Finset.univ)
    (fun i (_ : i ∈ (Finset.univ : Finset (Fin n))) ↦
      ((hasDerivAt_id b).sub_const (x i)).log (sub_pos.mpr (hf i)).ne')
  have h := (hsum.const_mul (α - 1)).sub ((Real.hasDerivAt_log hb.ne').const_mul (α * n))
  convert h using 1
  · rfl
  unfold endpointScore
  have he : ∑ i, x i / (b - x i) = b * (∑ i, (b - x i)⁻¹) - n := by
    have hi (i : Fin n) : x i / (b - x i) = b * (b - x i)⁻¹ - 1 := by
      field_simp [(sub_pos.mpr (hf i)).ne']
      ring
    simp_rw [hi, Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const,
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one]
  rw [he]
  simp
  field_simp
  ring

/-- The finite-data root exists for every positive, nonempty sample. -/
theorem exists_endpoint_root {n : ℕ} (hn : 0 < n) {α : ℝ} (hα : 1 < α)
    (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) :
    ∃! b, (∀ i, x i < b) ∧ endpointScore α x b = 0 := by
  let i0 : Fin n := ⟨0, hn⟩
  obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ x
    (show (Finset.univ : Finset (Fin n)).Nonempty from ⟨i0, Finset.mem_univ _⟩)
  let M := x j
  have hM : 0 < M := hx j
  have hmax (i : Fin n) : x i ≤ M := hj i (Finset.mem_univ i)
  have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  let a := M + (α - 1) * M / (2 * n)
  let b := M + 2 * (α - 1) * M
  have ha : M < a := by
    dsimp [a]
    exact lt_add_of_pos_right _ (div_pos (mul_pos (sub_pos.mpr hα) hM) (by positivity))
  have hb : M < b := by dsimp [b]; exact lt_add_of_pos_right _ (by positivity : 0 < 2 * (α - 1) * M)
  have haf (i : Fin n) := (hmax i).trans_lt ha
  have hbf (i : Fin n) := (hmax i).trans_lt hb
  have hsa : 0 < endpointScore α x a := by
    have hterm : x j / (a - x j) ≤ ∑ i, x i / (a - x i) :=
      Finset.single_le_sum (f := fun i ↦ x i / (a - x i))
        (fun i _ ↦ div_nonneg (hx i).le (sub_pos.mpr (haf i)).le) (Finset.mem_univ j)
    have he : (α - 1) * (x j / (a - x j)) = 2 * n := by
      change (α - 1) * (M / (a - M)) = _
      have hd : a - M = (α - 1) * M / (2 * n) := by dsimp [a]; ring
      rw [hd]
      field_simp [(sub_pos.mpr hα).ne', hM.ne', hn'.ne']
    unfold endpointScore
    linarith [mul_le_mul_of_nonneg_left hterm (sub_nonneg.mpr hα.le)]
  have hsb : endpointScore α x b < 0 := by
    have hterm (i : Fin n) : x i / (b - x i) ≤ M / (b - M) :=
      div_le_div₀ hM.le (hmax i) (sub_pos.mpr hb) (by linarith [hmax i])
    have hsum := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ hterm i)
    simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hsum
    have he : (α - 1) * ((n : ℝ) * (M / (b - M))) = n / 2 := by
      have hd : b - M = 2 * (α - 1) * M := by dsimp [b]; ring
      rw [hd]
      field_simp [(sub_pos.mpr hα).ne', hM.ne']
    unfold endpointScore
    linarith [mul_le_mul_of_nonneg_left hsum (sub_nonneg.mpr hα.le)]
  have hs := endpointScore_strictAnti hn hα x hx
  have hab : a ≤ b := le_of_not_gt fun h ↦ (hs hbf haf h).not_gt (hsb.trans hsa)
  have hc : ContinuousOn (endpointScore α x) (Icc a b) := by
    unfold endpointScore
    apply ContinuousOn.sub _ continuousOn_const
    apply ContinuousOn.const_mul
    apply continuousOn_finsetSum
    intro i _
    exact continuousOn_const.div (continuousOn_id.sub continuousOn_const)
      (fun t ht ↦ (sub_pos.mpr ((haf i).trans_le ht.1)).ne')
  obtain ⟨r, hr, hz⟩ := intermediate_value_Icc' hab hc ⟨hsb.le, hsa.le⟩
  have hrf (i : Fin n) := (haf i).trans_le hr.1
  exact ⟨r, ⟨hrf, hz⟩, fun t ht ↦ hs.injOn ht.1 hrf (ht.2.trans hz.symm)⟩

/-- A feasible root is the unique global maximizer of the feasible log
likelihood, because its derivative has the sign of the decreasing score. -/
theorem root_strict_max {n : ℕ} (hn : 0 < n) {α : ℝ} (hα : 1 < α)
    (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) {b : ℝ}
    (hb : ∀ i, x i < b) (hr : endpointScore α x b = 0)
    {a : ℝ} (ha : ∀ i, x i < a) (hne : a ≠ b) :
    logLik α x a < logLik α x b := by
  let i0 : Fin n := ⟨0, hn⟩
  have hs := endpointScore_strictAnti hn hα x hx
  rcases lt_or_gt_of_ne hne with hab | hba
  · have hm : StrictMonoOn (logLik α x) (Icc a b) := by
      apply strictMonoOn_of_deriv_pos (convex_Icc _ _)
      · intro t ht
        exact (logLik_deriv α x ((hx i0).trans ((ha i0).trans_le ht.1))
          (fun i ↦ (ha i).trans_le ht.1)).continuousAt.continuousWithinAt
      · intro t ht
        rw [interior_Icc] at ht
        have hf (i : Fin n) := (ha i).trans ht.1
        have hp := (hx i0).trans (hf i0)
        rw [(logLik_deriv α x hp hf).deriv]
        apply div_pos _ hp
        simpa [hr] using hs hf hb ht.2
    exact hm ⟨le_rfl, hab.le⟩ ⟨hab.le, le_rfl⟩ hab
  · have hm : StrictAntiOn (logLik α x) (Icc b a) := by
      apply strictAntiOn_of_deriv_neg (convex_Icc _ _)
      · intro t ht
        exact (logLik_deriv α x ((hx i0).trans ((hb i0).trans_le ht.1))
          (fun i ↦ (hb i).trans_le ht.1)).continuousAt.continuousWithinAt
      · intro t ht
        rw [interior_Icc] at ht
        have hf (i : Fin n) := (hb i).trans ht.1
        have hp := (hx i0).trans (hf i0)
        rw [(logLik_deriv α x hp hf).deriv]
        apply div_neg_of_neg_of_pos _ hp
        simpa [hr] using hs hb hf ht.1
    exact hm ⟨le_rfl, hba.le⟩ ⟨hba.le, le_rfl⟩ hba

/-- Actual nonnegative likelihood, omitting the positive constant α^n.
Infeasible endpoints (including contact) receive zero, not a real log. -/
@[expose] noncomputable def likelihood {n : ℕ} (α : ℝ) (x : Fin n → ℝ) (b : ℝ) : ℝ :=
  if ∀ i, x i < b then Real.exp (logLik α x b) else 0

/-- The unique maximizing root is global over all real endpoints, because
every infeasible endpoint has zero likelihood. -/
theorem likelihood_max_iff {n : ℕ} (hn : 0 < n) {α : ℝ} (hα : 1 < α)
    (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) (b : ℝ) :
    IsMaxOn (likelihood α x) univ b ↔
      (∀ i, x i < b) ∧ endpointScore α x b = 0 := by
  obtain ⟨r, ⟨hr, hz⟩, huniq⟩ := exists_endpoint_root hn hα x hx
  have hstrict (t : ℝ) (hne : t ≠ r) : likelihood α x t < likelihood α x r := by
    unfold likelihood
    rw [ite_eq_left hr]
    split_ifs with ht
    · exact Real.exp_lt_exp.mpr (root_strict_max hn hα x hx hr hz ht hne)
    · exact Real.exp_pos _
  constructor
  · intro h
    have he : b = r := by
      by_contra hne
      exact (hstrict b hne).not_ge (h (mem_univ r))
    exact he.symm ▸ ⟨hr, hz⟩
  · intro h
    have he := huniq b h
    subst b
    intro t _
    by_cases ht : t = r
    · simp [ht]
    · exact (hstrict t ht).le

/-- Canonical finite-data root, with a harmless convention for invalid samples. -/
@[expose] noncomputable def fit {n : ℕ} (α : ℝ) (x : Fin n → ℝ) : ℝ :=
  if h : 0 < n ∧ 1 < α ∧ ∀ i, 0 < x i then
    (exists_endpoint_root h.1 h.2.1 x h.2.2).exists.choose
  else 1

theorem fit_root {n : ℕ} (hn : 0 < n) {α : ℝ} (hα : 1 < α)
    (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) :
    (∀ i, x i < fit α x) ∧ endpointScore α x (fit α x) = 0 := by
  unfold fit
  rw [dite_eq_left ⟨hn, hα, hx⟩]
  exact (exists_endpoint_root hn hα x hx).exists.choose_spec

/-- The root is measurable, directly from its upper-tail event. -/
theorem measurable_fit {n : ℕ} (α : ℝ) : Measurable (fit (n := n) α) := by
  classical
  by_cases h : 0 < n ∧ 1 < α
  · apply measurable_of_Ioi
    intro a
    let G : Set (Fin n → ℝ) := {x | ∀ i, 0 < x i}
    let E : Set (Fin n → ℝ) := {x | (¬ ∀ i, x i < a) ∨ 0 < endpointScore α x a}
    have hG : MeasurableSet G := by
      have he : G = ⋂ i : Fin n, (fun x : Fin n → ℝ ↦ x i) ⁻¹' Ioi 0 := by ext x; simp [G]
      rw [he]
      exact MeasurableSet.iInter fun i ↦ (measurable_pi_apply i) measurableSet_Ioi
    have hE : MeasurableSet E := by
      have he : E = (⋂ i : Fin n, (fun x : Fin n → ℝ ↦ x i) ⁻¹' Iio a)ᶜ ∪
          (fun x : Fin n → ℝ ↦ endpointScore α x a) ⁻¹' Ioi 0 := by ext x; simp [E]
      rw [he]
      apply MeasurableSet.union
      · exact (MeasurableSet.iInter fun i ↦ (measurable_pi_apply i) measurableSet_Iio).compl
      · refine (show Measurable (fun x : Fin n → ℝ ↦ endpointScore α x a) from ?_) measurableSet_Ioi
        unfold endpointScore
        fun_prop
    have he : fit (n := n) α ⁻¹' Ioi a = (G ∩ E) ∪ (Gᶜ ∩ {x | a < (1 : ℝ)}) := by
      ext x
      by_cases hx : ∀ i, 0 < x i
      · have hr := fit_root h.1 h.2 x hx
        simpa [G, E, hx] using endpoint_root_tail h.1 h.2 x hx hr.1 hr.2 a
      · simp [fit, G, hx]
    rw [he]
    exact (hG.inter hE).union (hG.compl.inter (by
      by_cases ha : a < (1 : ℝ)
      · simp [ha]
      · simp [ha]))
  · have he : fit (n := n) α = fun _ ↦ 1 := by
      funext x
      unfold fit
      rw [dite_eq_right (fun hh ↦ h ⟨hh.1, hh.2.1⟩)]
    rw [he]
    exact measurable_const

/-- The observation law at b=1, by reflection of the distance. -/
@[expose] noncomputable def powerBetaLaw (α : ℝ) : Measure ℝ :=
  (distanceLaw α).map (fun d ↦ 1 - d)

theorem powerBetaLaw_probability {α : ℝ} (hα : 0 < α) :
    IsProbabilityMeasure (powerBetaLaw α) := by
  let := distanceLaw_probability hα
  unfold powerBetaLaw
  infer_instance

/-- True observations are almost surely positive (indeed smaller than one). -/
theorem powerBetaLaw_support {α : ℝ} (hα : 0 < α) :
    ∀ᵐ x ∂powerBetaLaw α, 0 < x ∧ x < 1 := by
  let := distanceLaw_probability hα
  have h1 : (distanceLaw α).real (Iio 1) = 1 := by
    rw [distanceLaw_tail hα (by norm_num) le_rfl, Real.one_rpow]
  have h2 : ∀ᵐ d ∂distanceLaw α, d < 1 := by
    rw [ae_iff]
    change distanceLaw α (Iio 1)ᶜ = 0
    rw [measure_compl measurableSet_Iio (measure_ne_top _ _), measure_univ]
    rw [measureReal_def, ENNReal.toReal_eq_one_iff] at h1
    rw [h1, tsub_self]
  have h3 : ∀ᵐ d ∂distanceLaw α, 0 < d := by
    unfold distanceLaw
    rw [ae_map_iff (by fun_prop) measurableSet_Ioi]
    exact ae_of_all _ fun t ↦ Real.exp_pos _
  unfold powerBetaLaw
  rw [ae_map_iff (by fun_prop) (show MeasurableSet (Ioo (0 : ℝ) 1) from measurableSet_Ioo)]
  filter_upwards [h2, h3] with d hd hd'
  constructor <;> linarith

/-- The finite-data MLE exists almost surely for each positive sample size
and is the unique maximizer, without any localization hypothesis. -/
theorem sample_fit_max_ae {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {α : ℝ} (hα : 1 < α) (s : IIDSample P (powerBetaLaw α)) {n : ℕ} (hn : 0 < n) :
    ∀ᵐ ω ∂P, ∀ b, IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ b ↔
      b = fit α (fun i : Fin n ↦ s.obs i ω) := by
  have hp : ∀ᵐ ω ∂P, ∀ i : Fin n, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply (s.law i).ae_iff (by fun_prop) |>.mpr
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    exact hx.1
  filter_upwards [hp] with ω hw
  intro b
  rw [likelihood_max_iff hn hα _ hw]
  obtain ⟨r, hr, hu⟩ := exists_endpoint_root hn hα (fun i : Fin n ↦ s.obs i ω) hw
  have hf := hu _ (fit_root hn hα _ hw)
  exact ⟨fun h ↦ (hu b h).trans hf.symm, fun h ↦ h.symm ▸ fit_root hn hα _ hw⟩

/-- Exact identity for the scaled score: the local shift uses the original
endpoint, not its reciprocal. -/
theorem scaled_score_identity {n : ℕ} (α r v : ℝ) (x : Fin n → ℝ)
    (hr : r ≠ 0) (hf : ∀ i, r * (1 - x i) + v ≠ 0) :
    endpointScore α x (1 + v / r) / r =
      (α - 1) * (1 + v / r) *
        (∑ i, (r * (1 - x i) + v)⁻¹) - α * n / r := by
  unfold endpointScore
  have hi (i : Fin n) :
      x i / (1 + v / r - x i) =
        (r + v) * (r * (1 - x i) + v)⁻¹ - 1 := by
    have hh : 1 + v / r - x i ≠ 0 := by
      intro h
      apply hf i
      field_simp at h
      linarith
    have he : 1 + v / r - x i = (r * (1 - x i) + v) / r := by
      field_simp
      ring
    rw [he, div_div_eq_mul_div, ← div_eq_mul_inv]
    field_simp [hf i]
    ring
  simp_rw [hi, Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one]
  field_simp
  ring

/-- The local scale in the fractional regime. -/
@[expose] noncomputable def endpointScale (α : ℝ) (n : ℕ) : ℝ :=
  (n : ℝ) ^ α⁻¹

/-- Finite-sample crossing event, including infeasible candidate endpoints. -/
@[expose] def crossingEvent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (n : ℕ) (v : ℝ) : Set Ω :=
  {ω | (¬ ∀ i : Fin n, s.obs i ω < 1 + v / endpointScale α n) ∨
    0 < endpointScore α (fun i : Fin n ↦ s.obs i ω) (1 + v / endpointScale α n)}

/-- Exact conditional MLE limit, with the two nontrivial probabilistic
obligations separated: the Poisson crossing law and convergence of finite
sample crossing probabilities. This needs no process argmax theorem. -/
theorem powerBeta_limit_of_crossings {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      (∀ i : Fin n, 0 < s.obs i ω) ∧ (∀ i : Fin n, s.obs i ω < B.estimate n ω) ∧
      endpointScore α (fun i : Fin n ↦ s.obs i ω) (B.estimate n ω) = 0)
    (U : PoissonSpace → ℝ) (S : PoissonSpace → ℝ → ℝ)
    (hU : Measurable U)
    (hroot : ∀ᵐ ω ∂poissonLaw α, poissonFeasible α ω (U ω) ∧ S ω (U ω) = 0 ∧
      StrictAntiOn (S ω) {v | poissonFeasible α ω v})
    (hcross : ∀ v, Tendsto (fun n ↦ P.real (crossingEvent s n v)) atTop
      (𝓝 ((poissonLaw α).real (poissonCrossing α S v)))) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (B.estimate n ω - 1))
      atTop U (fun _ ↦ P) (poissonLaw α) := by
  let := poissonLaw_probability α
  let Q := (poissonLaw α).map U
  have : IsProbabilityMeasure Q :=
    (Measure.isProbabilityMeasure_map_iff hU.aemeasurable).mpr inferInstance
  have h := Threshold.distribution_of_tails (Q := Q)
    (Y := fun n ω ↦ endpointScale α n * (B.estimate n ω - 1))
    (fun n ↦ ((B.measurable_estimate n).sub_const 1).aemeasurable.const_mul _) (by
      intro v
      have hlim := hcross v
      have he : Q.real (Ioi v) = (poissonLaw α).real (poissonCrossing α S v) := by
        rw [measureReal_def, Measure.map_apply hU measurableSet_Ioi, measureReal_def]
        apply congrArg ENNReal.toReal; apply measure_congr
        filter_upwards [hroot] with ω hw
        exact poisson_root_tail hw.2.2 hw.1 hw.2.1
      rw [he]
      refine hlim.congr' ?_
      filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
      rw [measureReal_def, measureReal_def]
      apply congrArg ENNReal.toReal; apply measure_congr
      filter_upwards [hB n hn] with ω hw
      have hr : 0 < endpointScale α n := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
      change ((¬ ∀ i : Fin n, s.obs i ω < 1 + v / endpointScale α n) ∨
        0 < endpointScore α (fun i : Fin n ↦ s.obs i ω) (1 + v / endpointScale α n)) ↔
        v < endpointScale α n * (B.estimate n ω - 1)
      rw [← endpoint_root_tail hn hα _ hw.1 hw.2.1 hw.2.2]
      rw [← div_lt_iff₀' hr]
      constructor <;> intro hh <;> linarith)
  exact ⟨h.forall_aemeasurable, hU.aemeasurable, by
    simpa [Q, Measure.map_id] using h.tendsto⟩

/-- Conditional theorem for any measurable global maximizer, rather than
an estimator supplied with an independent root hypothesis. -/
theorem powerBeta_mle_limit_of_crossings {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω))
    (U : PoissonSpace → ℝ) (S : PoissonSpace → ℝ → ℝ)
    (hU : Measurable U)
    (hroot : ∀ᵐ ω ∂poissonLaw α, poissonFeasible α ω (U ω) ∧ S ω (U ω) = 0 ∧
      StrictAntiOn (S ω) {v | poissonFeasible α ω v})
    (hcross : ∀ v, Tendsto (fun n ↦ P.real (crossingEvent s n v)) atTop
      (𝓝 ((poissonLaw α).real (poissonCrossing α S v)))) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (B.estimate n ω - 1))
      atTop U (fun _ ↦ P) (poissonLaw α) := by
  apply powerBeta_limit_of_crossings hα s B _ U S hU hroot hcross
  intro n hn
  have hp : ∀ᵐ ω ∂P, ∀ i : Fin n, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply (s.law i).ae_iff (by fun_prop) |>.mpr
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    exact hx.1
  filter_upwards [hp, hB n hn] with ω hw hmax
  exact ⟨hw, (likelihood_max_iff hn hα _ hw _).mp hmax⟩

/-- Scaled endpoint distances in the original iid model. -/
@[expose] noncomputable def sampleDistance {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (n i : ℕ) (ω : Ω) : ℝ :=
  endpointScale α n * (1-s.obs i ω)

theorem sampleDistance_law {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (n i : ℕ) :
    HasLaw (sampleDistance s n i) (scaledDistanceLaw α (endpointScale α n)) P := by
  have he : (powerBetaLaw α).map (fun x ↦ endpointScale α n * (1-x)) =
      scaledDistanceLaw α (endpointScale α n) := by
    unfold powerBetaLaw scaledDistanceLaw
    rw [Measure.map_map (by fun_prop) (by fun_prop)]
    congr 1
    funext x
    simp only [Function.comp_apply]
    ring
  have hl : HasLaw (fun x : ℝ ↦ endpointScale α n * (1-x))
      (scaledDistanceLaw α (endpointScale α n)) (powerBetaLaw α) :=
    ⟨(by fun_prop), he⟩
  exact hl.comp (s.law i)

/-- Sum of the inverse distances beyond a fixed cutoff in the original sample. -/
@[expose] noncomputable def sampleTailInverse {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (s : IIDSample P (powerBetaLaw α))
    (n : ℕ) (M : ℝ) (ω : Ω) : ℝ :=
  ∑ i ∈ Finset.range n, tailInverse M (sampleDistance s n i ω)

/-- Exact outside-window mean and the variance bound for the sample
inverse-distance tail. This includes the actual iid random variables,
rather than just the deterministic integral controlling the variance. -/
theorem sampleTailInverse_moments {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) {n : ℕ} (hn : 0 < n)
    {M : ℝ} (hM : 0 < M) (hMR : M ≤ endpointScale α n) :
    MemLp (sampleTailInverse s n M) 2 P ∧
    (∫ ω, sampleTailInverse s n M ω ∂P) =
      α/(α-1) * ((endpointScale α n)^(α-1)-M^(α-1)) ∧
    variance (sampleTailInverse s n M) P ≤ α * (M^(α-2)/(2-α)) := by
  let R := endpointScale α n
  have hR : 0 < R := hM.trans_le hMR
  have hp : R^α = (n:ℝ) := by
    unfold R endpointScale
    rw [Real.rpow_inv_rpow (Nat.cast_nonneg _) (by linarith : α ≠ 0)]
  have := distanceLaw_probability (show 0 < α by linarith)
  have hμ : IsProbabilityMeasure (scaledDistanceLaw α R) := by
    unfold scaledDistanceLaw
    infer_instance
  let X (i : ℕ) (ω : Ω) := tailInverse M (sampleDistance s n i ω)
  have hX (i : ℕ) : MemLp (X i) 2 P :=
    (sampleDistance_law s n i).memLp_fun_comp (tailInverse_memLp hM _)
  have hm (i : ℕ) : (∫ ω, X i ω ∂P) =
      α/R^α * ((R^(α-1)-M^(α-1))/(α-1)) := by
    rw [← tailInverse_integral hα hM hMR]
    exact (sampleDistance_law s n i).integral_comp (measurable_tailInverse M).aestronglyMeasurable
  have hs (i : ℕ) : (∫ ω, X i ω ^ 2 ∂P) ≤ α/R^α * (M^(α-2)/(2-α)) := by
    refine le_trans ?_ (tailInverse_second hα hα2 hM hMR)
    exact le_of_eq ((sampleDistance_law s n i).integral_comp
      ((measurable_tailInverse M).pow_const 2).aestronglyMeasurable)
  have hind : iIndepFun X P :=
    s.independent.comp (fun _ x ↦ tailInverse M (R*(1-x)))
      (fun _ ↦ (measurable_tailInverse M).comp (by fun_prop))
  have he : sampleTailInverse s n M = ∑ i ∈ Finset.range n, X i := by
    funext ω
    simp [sampleTailInverse, X, Finset.sum_apply]
  rw [he]
  refine ⟨memLp_finsetSum' _ (fun i _ ↦ hX i), ?_, ?_⟩
  · simp only [Finset.sum_apply]
    rw [integral_finsetSum _ (fun i _ ↦ (hX i).integrable one_le_two)]
    simp_rw [hm, Finset.sum_const, Finset.card_range, nsmul_eq_mul, hp]
    field_simp [Nat.cast_ne_zero.mpr hn.ne', sub_ne_zero.mpr hα.ne']
    rfl
  · rw [IndepFun.variance_sum (fun i _ ↦ hX i) (fun i _ j _ hij ↦ hind.indepFun hij)]
    calc
      _ ≤ ∑ i ∈ Finset.range n, α/R^α * (M^(α-2)/(2-α)) := by
        apply Finset.sum_le_sum
        intro i _
        rw [variance_eq_sub (hX i)]
        exact (sub_le_self _ (sq_nonneg _)).trans (hs i)
      _ = _ := by
        simp only [Finset.sum_const, Finset.card_range, nsmul_eq_mul, hp]
        field_simp [Nat.cast_ne_zero.mpr hn.ne']

/-- Chebyshev controls the centered sample tail uniformly in sample size. -/
theorem sampleTailInverse_chebyshev {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) {n : ℕ} (hn : 0 < n)
    {M c : ℝ} (hM : 0 < M) (hMR : M ≤ endpointScale α n) (hc : 0 < c) :
    P {ω | c ≤ |sampleTailInverse s n M ω -
      α/(α-1)*((endpointScale α n)^(α-1)-M^(α-1))|} ≤
      ENNReal.ofReal (α * (M^(α-2)/(2-α))/c^2) := by
  obtain ⟨hm,he,hv⟩ := sampleTailInverse_moments hα hα2 s hn hM hMR
  rw [← he]
  exact (meas_ge_le_variance_div_sq hm hc).trans
    (ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right hv (sq_nonneg c)))

/-- Absolute shift corrections in the sample tail; these need only a
first-moment estimate. -/
@[expose] noncomputable def sampleTailShiftError {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (s : IIDSample P (powerBetaLaw α))
    (n : ℕ) (M v : ℝ) (ω : Ω) : ℝ :=
  ∑ i ∈ Finset.range n, (Ioi M).indicator
    (fun y : ℝ ↦ |(y+v)⁻¹-y⁻¹|) (sampleDistance s n i ω)

/-- Uniform expectation bound for the shift correction at a fixed v. -/
theorem sampleTailShiftError_moment {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) {n : ℕ} (hn : 0 < n)
    {M v : ℝ} (hM : 0 < M) (hMv : 2*|v| ≤ M) (hMR : M ≤ endpointScale α n) :
    Integrable (sampleTailShiftError s n M v) P ∧
    (∫ ω, sampleTailShiftError s n M v ω ∂P) ≤
      2*|v| * α * (M^(α-2)/(2-α)) := by
  have := distanceLaw_probability (show 0 < α by linarith)
  let R := endpointScale α n
  have hμ : IsProbabilityMeasure (scaledDistanceLaw α R) := by
    unfold scaledDistanceLaw
    infer_instance
  let D (i : ℕ) (ω : Ω) := (Ioi M).indicator
    (fun y : ℝ ↦ |(y+v)⁻¹-y⁻¹|) (sampleDistance s n i ω)
  let X (i : ℕ) (ω : Ω) := tailInverse M (sampleDistance s n i ω)
  have hX (i : ℕ) : MemLp (X i) 2 P :=
    (sampleDistance_law s n i).memLp_fun_comp (tailInverse_memLp hM _)
  have hDmeas (i : ℕ) : AEMeasurable (D i) P := by
    have h : Measurable ((Ioi M).indicator (fun y : ℝ ↦ |(y+v)⁻¹-y⁻¹|)) :=
      (show Measurable (fun y : ℝ ↦ |(y+v)⁻¹-y⁻¹|) by fun_prop).indicator measurableSet_Ioi
    exact h.comp_aemeasurable (sampleDistance_law s n i).aemeasurable
  have hnon (i : ℕ) (ω : Ω) : 0 ≤ D i ω := by
    unfold D
    exact indicator_nonneg (fun _ _ ↦ abs_nonneg _) _
  have hle (i : ℕ) (ω : Ω) : D i ω ≤ 2*|v| * (X i ω)^2 := by
    let y := sampleDistance s n i ω
    change (Ioi M).indicator _ y ≤ 2*|v| * (tailInverse M y)^2
    by_cases hy : y ∈ Ioi M
    · rw [indicator_of_mem hy, tailInverse, indicator_of_mem hy]
      exact shifted_inverse_error hM hMv hy
    · rw [indicator_of_notMem hy, tailInverse, indicator_of_notMem hy]
      simp
  have hi (i : ℕ) : Integrable (D i) P := by
    apply Integrable.mono' ((hX i).integrable_sq.const_mul (2*|v|))
      (hDmeas i).aestronglyMeasurable
    exact ae_of_all _ fun ω ↦ by rw [Real.norm_eq_abs, abs_of_nonneg (hnon i ω)]; exact hle i ω
  have hs (i : ℕ) : (∫ ω, (X i ω)^2 ∂P) ≤ α/R^α * (M^(α-2)/(2-α)) :=
    ((sampleDistance_law s n i).integral_comp
      ((measurable_tailInverse M).pow_const 2).aestronglyMeasurable).le.trans
      (tailInverse_second hα hα2 hM hMR)
  have hE (i : ℕ) : ∫ ω, D i ω ∂P ≤ 2*|v| * (α/R^α * (M^(α-2)/(2-α))) := by
    have h := integral_mono (hi i) ((hX i).integrable_sq.const_mul (2*|v|)) (hle i)
    rw [integral_const_mul] at h
    exact h.trans (mul_le_mul_of_nonneg_left (hs i) (by positivity))
  have hp : R^α = (n:ℝ) := by
    unfold R endpointScale
    rw [Real.rpow_inv_rpow (Nat.cast_nonneg _) (by linarith : α ≠ 0)]
  unfold sampleTailShiftError
  refine ⟨integrable_finsetSum _ (fun i _ ↦ hi i), ?_⟩
  rw [integral_finsetSum _ (fun i _ ↦ hi i)]
  calc
    _ ≤ ∑ i ∈ Finset.range n, 2*|v| * (α/R^α * (M^(α-2)/(2-α))) :=
      Finset.sum_le_sum fun i _ ↦ hE i
    _ = _ := by
      simp only [Finset.sum_const, Finset.card_range, nsmul_eq_mul, hp]
      field_simp [Nat.cast_ne_zero.mpr hn.ne']

/-- Markov bound for the non-centered shift correction. -/
theorem sampleTailShiftError_markov {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) {n : ℕ} (hn : 0 < n)
    {M v c : ℝ} (hM : 0 < M) (hMv : 2*|v| ≤ M) (hMR : M ≤ endpointScale α n)
    (hc : 0 < c) :
    P.real {ω | c ≤ sampleTailShiftError s n M v ω} ≤
      (2*|v| * α * (M^(α-2)/(2-α)))/c := by
  obtain ⟨hi,he⟩ := sampleTailShiftError_moment hα hα2 s hn hM hMv hMR
  have hnon : 0 ≤ᵐ[P] sampleTailShiftError s n M v := ae_of_all _ fun ω ↦
    Finset.sum_nonneg fun _ _ ↦ indicator_nonneg (fun _ _ ↦ abs_nonneg _) _
  have h := (mul_meas_ge_le_integral_of_nonneg hnon hi c).trans he
  exact (le_div_iff₀' hc).mpr h

/-- Sum of a real mark function over the sample window (0,M]. -/
@[expose] noncomputable def sampleWindowSum {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (n M : ℕ)
    (f : ℝ → ℝ) (ω : Ω) : ℝ :=
  ∑ i ∈ Finset.range n, (Ioc (0:ℝ) (M:ℝ)).indicator f (sampleDistance s n i ω)

/-- Compensated sample score restricted to a fixed window. -/
@[expose] noncomputable def sampleCutScore {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (n M : ℕ)
    (v : ℝ) (ω : Ω) : ℝ :=
  (α-1)*sampleWindowSum s n M (fun y ↦ (y+v)⁻¹) ω - α*(M:ℝ)^(α-1)

/-- Crossing test in a fixed window, with threshold t (zero is the MLE test). -/
@[expose] def sampleCutCrossing {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (n M : ℕ)
    (v t : ℝ) : Set Ω :=
  {ω | (∃ i < n, sampleDistance s n i ω ∈ Ioc (0:ℝ) (M:ℝ) ∧
      sampleDistance s n i ω+v ≤ 0) ∨ t < sampleCutScore s n M v ω}

/-- Score with the exact finite-sample normalizing drift in the local
upper-endpoint chart. Its sign agrees with the endpoint score. -/
@[expose] noncomputable def sampleLocalScore {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (n : ℕ)
    (v : ℝ) (ω : Ω) : ℝ :=
  (α-1)*(∑ i ∈ Finset.range n, (sampleDistance s n i ω+v)⁻¹) -
    α*(n:ℝ)/(endpointScale α n+v)

/-- Uncorrected drift, useful for cutoff compensation. -/
@[expose] noncomputable def sampleRawScore {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (n : ℕ)
    (v : ℝ) (ω : Ω) : ℝ :=
  (α-1)*(∑ i ∈ Finset.range n, (sampleDistance s n i ω+v)⁻¹) -
    α*(n:ℝ)/endpointScale α n

theorem endpointScale_tendsto_atTop {α : ℝ} (hα : 0 < α) :
    Tendsto (endpointScale α) atTop atTop :=
  (tendsto_rpow_atTop (inv_pos.mpr hα)).comp tendsto_natCast_atTop_atTop

theorem sampleDistance_ae_pos {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (hα : 0 < α) (s : IIDSample P (powerBetaLaw α))
    {n : ℕ} (hn : 0 < n) : ∀ᵐ ω ∂P, ∀ i, 0 < sampleDistance s n i ω := by
  have hr : 0 < endpointScale α n := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  apply ae_all_iff.mpr
  intro i
  have hp : ∀ᵐ ω ∂P, s.obs i ω < 1 := by
    apply ((s.law i).ae_iff (p := fun x : ℝ ↦ x < 1) (by fun_prop)).mpr
    filter_upwards [powerBetaLaw_support hα] with x hx
    exact hx.2
  filter_upwards [hp] with ω hw
  exact mul_pos hr (sub_pos.mpr hw)

/-- The finite-sample crossing event is equivalent to a local-score sign
test away from the infeasible branch. -/
theorem sampleLocal_crossing_eq {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (s : IIDSample P (powerBetaLaw α))
    {n : ℕ} (v : ℝ) (hr : 0 < endpointScale α n)
    (hb : 0 < endpointScale α n+v) :
    crossingEvent s n v =
      {ω | (∃ i < n, sampleDistance s n i ω+v ≤ 0) ∨ 0 < sampleLocalScore s n v ω} := by
  ext ω
  let r := endpointScale α n
  have hf (i : Fin n) : s.obs i ω < 1+v/r ↔ 0 < sampleDistance s n i ω+v := by
    unfold sampleDistance
    change _ ↔ 0 < r*(1-s.obs i ω)+v
    rw [← sub_pos]
    have he : r*(1+v/r-s.obs i ω) = r*(1-s.obs i ω)+v := by
      have hr' : r ≠ 0 := hr.ne'
      field_simp [hr']
      ring
    rw [← he, mul_pos_iff_of_pos_left hr]
  have hbad : (¬ ∀ i : Fin n, s.obs i ω < 1+v/r) ↔
      ∃ i < n, sampleDistance s n i ω+v ≤ 0 := by
    simp_rw [hf]
    push Not
    exact ⟨fun ⟨i,hi⟩ ↦ ⟨i.val,i.isLt,hi⟩,fun ⟨i,hi,h⟩ ↦ ⟨⟨i,hi⟩,h⟩⟩
  change ((¬ ∀ i : Fin n, s.obs i ω < 1+v/r) ∨
    0 < endpointScore α (fun i : Fin n ↦ s.obs i ω) (1+v/r)) ↔
    (∃ i < n, sampleDistance s n i ω+v ≤ 0) ∨ 0 < sampleLocalScore s n v ω
  rw [hbad]
  by_cases h : ∃ i < n, sampleDistance s n i ω+v ≤ 0
  · simp [h]
  · simp only [h,false_or]
    have hfeas (i : Fin n) : r*(1-s.obs i ω)+v ≠ 0 := by
      have hpos : 0 < sampleDistance s n i ω+v := by
        by_contra! hn
        exact h ⟨i.val,i.isLt,hn⟩
      exact hpos.ne'
    have he := scaled_score_identity α r v (fun i : Fin n ↦ s.obs i ω) hr.ne' hfeas
    have ht : 0 < 1+v/r := by
      rw [← div_self hr.ne', ← add_div]
      exact div_pos hb hr
    have he' : endpointScore α (fun i : Fin n ↦ s.obs i ω) (1+v/r)/r =
        (1+v/r)*sampleLocalScore s n v ω := by
      rw [he, sampleLocalScore]
      have hs : ∑ i : Fin n, (r*(1-s.obs i ω)+v)⁻¹ =
          ∑ i ∈ Finset.range n, (sampleDistance s n i ω+v)⁻¹ :=
        Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (sampleDistance s n i ω+v)⁻¹) n
      rw [hs]
      change _ = (1+v/r)*((α-1)*_ - α*(n:ℝ)/(r+v))
      have hr' : r ≠ 0 := hr.ne'
      have hb' : r+v ≠ 0 := hb.ne'
      field_simp [hr',hb']
    rw [← div_pos_iff_of_pos_right hr, he', mul_pos_iff_of_pos_left ht]

/-- Outside a window larger than |v| no observation can be infeasible.
The equality here is on the full-measure set of positive distances. -/
private theorem sampleCut_bad_eq {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (s : IIDSample P (powerBetaLaw α))
    (n M : ℕ) (v : ℝ) (hM : |v| ≤ (M:ℝ)) (ω : Ω)
    (hpos : ∀ i, 0 < sampleDistance s n i ω) :
    (∃ i < n, sampleDistance s n i ω ∈ Ioc (0:ℝ) (M:ℝ) ∧ sampleDistance s n i ω+v ≤ 0) ↔
      (∃ i < n, sampleDistance s n i ω+v ≤ 0) := by
  constructor
  · rintro ⟨i,hi,_,h⟩
    exact ⟨i,hi,h⟩
  · rintro ⟨i,hi,h⟩
    exact ⟨i,hi,⟨hpos i,by linarith [neg_abs_le v]⟩,h⟩

/-- Exact algebraic bound for cutoff error, separated into the centered
inverse tail and the absolute shift correction. -/
theorem sampleRaw_cut_error {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    {n M : ℕ} (hn : 0 < n) (v : ℝ) (ω : Ω)
    (hpos : ∀ i, 0 < sampleDistance s n i ω) :
    |sampleRawScore s n v ω-sampleCutScore s n M v ω| ≤
      (α-1)*(|sampleTailInverse s n M ω -
        α/(α-1)*((endpointScale α n)^(α-1)-(M:ℝ)^(α-1))| +
        sampleTailShiftError s n M v ω) := by
  let r := endpointScale α n
  have hr : 0 < r := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  have hp : r^α = (n:ℝ) := by
    unfold r endpointScale
    rw [Real.rpow_inv_rpow (Nat.cast_nonneg _) (by linarith : α ≠ 0)]
  have hnr : (n:ℝ)/r = r^(α-1) := by
    rw [← hp]
    calc
      _ = r^α / r^(1:ℝ) := by rw [Real.rpow_one]
      _ = _ := (Real.rpow_sub hr _ _).symm
  let Z := ∑ i ∈ Finset.range n, (Ioi (M:ℝ)).indicator
    (fun y : ℝ ↦ (y+v)⁻¹-y⁻¹) (sampleDistance s n i ω)
  have hsum : ∑ i ∈ Finset.range n, (sampleDistance s n i ω+v)⁻¹ =
      sampleWindowSum s n M (fun y ↦ (y+v)⁻¹) ω + sampleTailInverse s n M ω + Z := by
    unfold sampleWindowSum sampleTailInverse Z
    rw [← Finset.sum_add_distrib, ← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    let y := sampleDistance s n i ω
    have hy : 0 < y := hpos i
    change (y+v)⁻¹ = (Ioc (0:ℝ) (M:ℝ)).indicator _ y +
      tailInverse (M:ℝ) y + (Ioi (M:ℝ)).indicator _ y
    by_cases hM : (M:ℝ) < y
    · have h : y ∉ Ioc (0:ℝ) (M:ℝ) := fun h ↦ hM.not_ge h.2
      rw [indicator_of_notMem h, tailInverse, indicator_of_mem hM, indicator_of_mem hM]
      ring
    · have h : y ∈ Ioc (0:ℝ) (M:ℝ) := ⟨hy,le_of_not_gt hM⟩
      rw [indicator_of_mem h, tailInverse, indicator_of_notMem hM, indicator_of_notMem hM]
      ring
  have hz : |Z| ≤ sampleTailShiftError s n M v ω := by
    unfold Z sampleTailShiftError
    refine (Finset.abs_sum_le_sum_abs _ _).trans (le_of_eq ?_)
    apply Finset.sum_congr rfl
    intro i _
    by_cases hy : sampleDistance s n i ω ∈ Ioi (M:ℝ) <;> simp [hy]
  unfold sampleRawScore sampleCutScore
  rw [hsum]
  have he : (α-1)*(sampleWindowSum s n M (fun y ↦ (y+v)⁻¹) ω +
      sampleTailInverse s n M ω + Z) - α*(n:ℝ)/r -
      ((α-1)*sampleWindowSum s n M (fun y ↦ (y+v)⁻¹) ω - α*(M:ℝ)^(α-1)) =
      (α-1)*(sampleTailInverse s n M ω -
        α/(α-1)*(r^(α-1)-(M:ℝ)^(α-1)) + Z) := by
    rw [mul_div_assoc, hnr]
    field_simp [sub_ne_zero.mpr hα.ne']
    ring
  change |(α-1)*_ - α*(n:ℝ)/r - (_ - α*(M:ℝ)^(α-1))| ≤ _
  rw [he,abs_mul,abs_of_pos (sub_pos.mpr hα)]
  exact mul_le_mul_of_nonneg_left ((abs_add_le _ _).trans (add_le_add le_rfl hz))
    (sub_nonneg.mpr hα.le)

/-- The difference between the exact finite-n drift and the leading
compensator tends to zero when α<2. -/
theorem sampleLocalRaw_drift_limit {α : ℝ} (hα : 1 < α) (hα2 : α < 2) (v : ℝ) :
    Tendsto (fun n : ℕ ↦ α*(n:ℝ)/endpointScale α n -
      α*(n:ℝ)/(endpointScale α n+v)) atTop (𝓝 0) := by
  have hr := endpointScale_tendsto_atTop (show 0 < α by linarith)
  have hpow : Tendsto (fun n : ℕ ↦ (endpointScale α n)^(α-2)) atTop (𝓝 0) := by
    have h := (tendsto_rpow_neg_atTop (show 0<2-α by linarith)).comp hr
    change Tendsto (fun n : ℕ ↦ (endpointScale α n)^(-(2-α))) atTop (𝓝 0) at h
    simpa only [neg_sub] using h
  have hbound := hpow.const_mul (2*α*|v|)
  rw [mul_zero] at hbound
  have hevent : ∀ᶠ n : ℕ in atTop,
      |α*(n:ℝ)/endpointScale α n - α*(n:ℝ)/(endpointScale α n+v)| ≤
        2*α*|v| * (endpointScale α n)^(α-2) := by
    filter_upwards [hr.eventually (eventually_gt_atTop (2*|v|+1)),
      eventually_gt_atTop (0:ℕ)] with n hn hn0
    have hR : 0 < endpointScale α n := by linarith [abs_nonneg v]
    have he : α*(n:ℝ)/endpointScale α n - α*(n:ℝ)/(endpointScale α n+v) =
        α*(n:ℝ)*( (endpointScale α n)⁻¹ - (endpointScale α n+v)⁻¹) := by ring
    rw [he]
    have hb := shifted_inverse_error (M := 2*|v|+1) (y := endpointScale α n) (v := v)
      (by linarith [abs_nonneg v]) (by linarith) hn
    have hpow' : (n:ℝ) * ((endpointScale α n)⁻¹)^2 =
        (endpointScale α n)^(α-2) := by
      have hp : (endpointScale α n)^α = (n:ℝ) := by
        unfold endpointScale
        rw [Real.rpow_inv_rpow (Nat.cast_nonneg _) (by linarith : α ≠ 0)]
      rw [← hp, inv_pow, ← Real.rpow_natCast (endpointScale α n) 2, ← div_eq_mul_inv,
        ← Real.rpow_sub hR]
      norm_num
    have h : 0 ≤ α*(n:ℝ) := mul_nonneg (by linarith) (Nat.cast_nonneg _)
    rw [abs_mul, abs_of_nonneg h, abs_sub_comm]
    calc
      _ ≤ α*(n:ℝ)*(2*|v| * ((endpointScale α n)⁻¹)^2) := mul_le_mul_of_nonneg_left hb h
      _ = _ := by rw [← hpow']; ring
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le'
    (by simpa only [neg_zero] using hbound.neg) hbound
    (hevent.mono fun n h ↦ (abs_le.mp h).1) (hevent.mono fun n h ↦ (abs_le.mp h).2)

@[expose] def sampleCutError {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (n M : ℕ)
    (v ε : ℝ) : Set Ω :=
  {ω | ε ≤ |sampleLocalScore s n v ω-sampleCutScore s n M v ω|}

@[expose] noncomputable def cutErrorBound (α M v ε : ℝ) : ℝ :=
  let c := ε/(4*(α-1))
  α*(M^(α-2)/(2-α))/c^2 + 2*|v| * α*(M^(α-2)/(2-α))/c

/-- The sample cutoff error has a uniform eventual probability bound
that vanishes when the cutoff tends to infinity. -/
theorem sampleCutError_prob_bound {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) {M : ℕ} (hM : 0 < M) {v ε : ℝ}
    (hMv : 2*|v| ≤ (M:ℝ)) (hε : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, P.real (sampleCutError s n M v ε) ≤ cutErrorBound α M v ε := by
  let c := ε/(4*(α-1))
  have hc : 0 < c := div_pos hε (by linarith)
  have hMR := (endpointScale_tendsto_atTop (show 0 < α by linarith)).eventually
    (eventually_ge_atTop (M:ℝ))
  have hδ := (sampleLocalRaw_drift_limit hα hα2 v).eventually
    (Ioo_mem_nhds (by linarith : -(ε/2)<0) (by linarith : 0<ε/2))
  filter_upwards [hMR,hδ,eventually_gt_atTop (0:ℕ)] with n hn hd hn0
  let A : Set Ω := {ω | c ≤ |sampleTailInverse s n M ω -
      α/(α-1)*((endpointScale α n)^(α-1)-(M:ℝ)^(α-1))|}
  let B : Set Ω := {ω | c ≤ sampleTailShiftError s n M v ω}
  have hsub : sampleCutError s n M v ε ≤ᵐ[P] A∪B := by
    filter_upwards [sampleDistance_ae_pos (show 0 < α by linarith) s hn0] with ω hw
    intro he
    by_contra hne
    have hA : |sampleTailInverse s n M ω -
      α/(α-1)*((endpointScale α n)^(α-1)-(M:ℝ)^(α-1))| < c := by
      exact lt_of_not_ge (fun h ↦ hne (Or.inl h))
    have hB : sampleTailShiftError s n M v ω < c := by
      exact lt_of_not_ge (fun h ↦ hne (Or.inr h))
    have hraw := sampleRaw_cut_error hα s (M:=M) hn0 v ω hw
    have hhalf : |sampleRawScore s n v ω-sampleCutScore s n M v ω| < ε/2 := by
      apply hraw.trans_lt
      have hh := mul_lt_mul_of_pos_left (add_lt_add hA hB) (sub_pos.mpr hα)
      have hc' : (α-1)*(c+c) = ε/2 := by dsimp [c]; field_simp [sub_ne_zero.mpr hα.ne']; ring
      rwa [hc'] at hh
    have hcor : |sampleLocalScore s n v ω-sampleRawScore s n v ω| < ε/2 := by
      have heq : sampleLocalScore s n v ω-sampleRawScore s n v ω =
          α*(n:ℝ)/endpointScale α n - α*(n:ℝ)/(endpointScale α n+v) := by
        unfold sampleLocalScore sampleRawScore
        ring
      rw [heq, abs_lt]
      exact hd
    have heq : sampleLocalScore s n v ω-sampleCutScore s n M v ω =
      (sampleLocalScore s n v ω-sampleRawScore s n v ω) +
      (sampleRawScore s n v ω-sampleCutScore s n M v ω) := by ring
    have hlt := (abs_add_le _ _).trans_lt (add_lt_add hcor hhalf)
    change ε ≤ |sampleLocalScore s n v ω-sampleCutScore s n M v ω| at he
    rw [heq] at he
    linarith
  have hA := sampleTailInverse_chebyshev hα hα2 s hn0 (Nat.cast_pos.mpr hM) hn hc
  have hAr : P.real A ≤ α*((M:ℝ)^(α-2)/(2-α))/c^2 := by
    have hh := ENNReal.toReal_mono ENNReal.ofReal_ne_top hA
    rw [ENNReal.toReal_ofReal (by positivity)] at hh
    exact hh
  have hBr := sampleTailShiftError_markov hα hα2 s hn0 (Nat.cast_pos.mpr hM) hMv hn hc
  exact (measureReal_mono_ae' hsub).trans ((measureReal_union_le A B).trans (add_le_add hAr hBr))

theorem cutErrorBound_dyadic_limit {α : ℝ} (_hα : 1 < α) (hα2 : α < 2) (v ε : ℝ) :
    Tendsto (fun q : ℕ ↦ cutErrorBound α ((2^q:ℕ):ℝ) v ε) atTop (𝓝 0) := by
  have hp : Tendsto (fun q : ℕ ↦ ((2^q:ℕ):ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_pow_atTop_atTop_of_one_lt (by norm_num))
  have ht := (tendsto_rpow_neg_atTop (show 0<2-α by linarith)).comp hp
  have ht' : Tendsto (fun q : ℕ ↦ ((2^q:ℕ):ℝ)^(α-2)/(2-α)) atTop (𝓝 0) := by
    change Tendsto (fun q : ℕ ↦ ((2^q:ℕ):ℝ)^(-(2-α))) atTop (𝓝 0) at ht
    rw [neg_sub] at ht
    simpa only [zero_div] using ht.div_const (2-α)
  unfold cutErrorBound
  simpa only [mul_zero,zero_div,add_zero] using
    (((ht'.const_mul α).div_const ((ε/(4*(α-1)))^2)).add
      ((ht'.const_mul (2*|v| * α)).div_const (ε/(4*(α-1)))))

namespace GPDJoint

/-- Unscaled distance has the power density on (0,1]. -/
theorem distanceLaw_density {α : ℝ} (hα : 1 < α) :
    distanceLaw α = (volume.restrict (Ioc (0:ℝ) 1)).withDensity
      (fun d ↦ ENNReal.ofReal (α*d^(α-1))) := by
  have h := scaledDistanceLaw_density hα (by norm_num : 0 < (1:ℝ))
  have he : scaledDistanceLaw α 1 = distanceLaw α := by
    unfold scaledDistanceLaw
    simp only [one_mul, Measure.map_id']
  rw [he] at h
  simpa using h

/-- Reflected truth distance law, without imposing a scaled sample size. -/
theorem reflected_distance_law (α : ℝ) :
    (powerBetaLaw α).map (fun x ↦ 1-x) = distanceLaw α := by
  unfold powerBetaLaw
  rw [Measure.map_map (by fun_prop) (by fun_prop)]
  have he : (fun x : ℝ ↦ 1-x) ∘ (fun d : ℝ ↦ 1-d) = id := by
    funext d
    simp
  rw [he, Measure.map_id]

/-- Distance sample in normalized coordinates. -/
@[expose] noncomputable def distanceSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {α : ℝ} (s : IIDSample P (powerBetaLaw α)) : IIDSample P (distanceLaw α) where
  obs i := (fun x ↦ 1-x) ∘ s.obs i
  independent := s.independent.comp (fun _ x ↦ 1-x) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun x ↦ 1-x) (distanceLaw α) (powerBetaLaw α)
    from ⟨by fun_prop, reflected_distance_law α⟩).comp (s.law i)

theorem distance_cdf {α t : ℝ} (hα : 1 < α) (ht : 0 < t) (ht1 : t ≤ 1) :
    cdf (distanceLaw α) t = t^α := by
  let := distanceLaw_probability (show 0 < α by linarith)
  have hatom : (distanceLaw α) {t} = 0 := by
    rw [distanceLaw_density hα, withDensity_apply _ (measurableSet_singleton t)]
    simp
  rw [cdf_eq_real, ← distanceLaw_tail (show 0 < α by linarith) ht ht1,
    measureReal_def, measureReal_def]
  congr 1
  apply measure_congr
  have h : ∀ᵐ d ∂distanceLaw α, d ≠ t := by
    rw [ae_iff]
    simpa using hatom
  filter_upwards [h] with d hd
  simp only [mem_Iic, mem_Iio]
  exact le_iff_lt_or_eq.trans (by simp [hd])

end GPDJoint

end Asymptotics.Endpoint

namespace Asymptotics.Edge

open Asymptotics.Endpoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ}

/-- Exact-law CDF instance. -/
theorem powerBeta_edge (hα : 1 < α) : EdgeLaw (distanceLaw α) 1 α := by
  let := distanceLaw_probability (show 0 < α by linarith)
  refine ⟨by linarith, by norm_num, ?_, ?_⟩
  · rw [distanceLaw, ae_map_iff (by fun_prop) measurableSet_Ioi]
    exact ae_of_all _ fun x ↦ Real.exp_pos _
  · apply tendsto_const_nhds.congr'
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0:ℝ)),
      (Iio_mem_nhds (show (0:ℝ) < 1 by norm_num) :
        Iio (1:ℝ) ∈ 𝓝 (0:ℝ)) |> mem_nhdsWithin_of_mem_nhds] with d hd hd1
    rw [← cdf_eq_real, GPDJoint.distance_cdf hα hd hd1.le,
      div_self (Real.rpow_pos_of_pos hd α).ne']


/-- Exact power-beta local density instance. -/
theorem powerBeta_density (hα : 1 < α) :
    EdgeDensity (distanceLaw α) 1 α (fun d ↦ α*(max d 0)^(α-1)) := by
  refine ⟨by fun_prop, fun d ↦ mul_nonneg (by linarith)
    (Real.rpow_nonneg (le_max_right _ _) _), ?_, ?_⟩
  · refine ⟨1, by norm_num, ?_⟩
    rw [GPDJoint.distanceLaw_density hα, restrict_withDensity measurableSet_Ioc,
      Measure.restrict_restrict measurableSet_Ioc, inter_self]
    apply withDensity_congr_ae
    filter_upwards [ae_restrict_mem (μ:=volume) (measurableSet_Ioc : MeasurableSet (Ioc (0:ℝ) 1))]
      with d hd
    rw [max_eq_left hd.1.le]
  · apply tendsto_const_nhds.congr'
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
    rw [max_eq_left hd.le, one_mul,
      div_self (mul_ne_zero (by linarith : α ≠ 0) (Real.rpow_pos_of_pos hd _).ne')]

/-- The generic fractional crossing specializes to exactly the raw
PowerBeta compensated score. -/
theorem powerBeta_raw_crossing (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (v t : ℝ) :
    Tendsto (fun n ↦ P.real {ω | (∃ i < n, sampleDistance s n i ω+v ≤ 0) ∨
      t < sampleRawScore s n v ω}) atTop
      (𝓝 ((poissonLaw α).real (poissonThresholdCrossing α v t))) := by
  let := distanceLaw_probability (show 0 < α by linarith)
  have hl := fractional_crossing (powerBeta_edge hα) (powerBeta_density hα) hα hα2
    (GPDJoint.distanceSample s) v t
  have hm := gaussian_inverse_moment hα 1 (by simpa using hα)
  have hmap : scaledDistanceLaw α 1 = distanceLaw α := by
    unfold scaledDistanceLaw
    simp only [one_mul, Measure.map_id']
  rw [hmap] at hm
  simp only [pow_one, Nat.cast_one] at hm
  refine hl.congr fun n ↦ ?_
  congr 1
  ext ω
  unfold feasible score sampleRawScore sampleDistance scale endpointScale GPDJoint.distanceSample
  simp only [one_mul, Function.comp_apply, hm, not_forall, not_lt]
  have he : (α-1)*(n:ℝ)/(n:ℝ)^α⁻¹*(α/(α-1)) =
      α*(n:ℝ)/(n:ℝ)^α⁻¹ := by
    field_simp [show α-1 ≠ 0 by linarith]
  rw [he]
  simp only [mem_ofPred_eq]
  constructor <;> rintro (⟨i,hi,h⟩ | h)
  · exact Or.inl ⟨i,hi,h⟩
  · exact Or.inr h
  · exact Or.inl ⟨i,hi,h⟩
  · exact Or.inr h

end Asymptotics.Edge

namespace Asymptotics.Endpoint


/-- Fixed-window crossing probabilities converge: the power-beta instance of
`Edge.Window.fixed_window_crossing_limit`. -/
theorem fixed_window_crossing_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (M : ℕ) (v t : ℝ)
    (ht : 0 < α*(M:ℝ)^(α-1)+t) :
    Tendsto (fun n ↦ P.real (sampleCutCrossing s n M v t)) atTop
      (𝓝 ((poissonLaw α).real (poissonCutCrossing α M v t))) := by
  let := distanceLaw_probability (show 0 < α by linarith)
  have hd (n i : ℕ) (ω : Ω) :
      Edge.Window.sampleDistance 1 α (GPDJoint.distanceSample s) n i ω =
        sampleDistance s n i ω := by
    unfold Edge.Window.sampleDistance Edge.scale sampleDistance endpointScale
      GPDJoint.distanceSample
    simp only [one_mul, Function.comp_apply]
  have hs (n : ℕ) : sampleCutCrossing s n M v t =
      Edge.Window.sampleCutCrossing (c:=1) (α:=α) (GPDJoint.distanceSample s) n M v t := by
    ext ω
    simp only [sampleCutCrossing, Edge.Window.sampleCutCrossing, sampleCutScore,
      Edge.Window.sampleCutScore, sampleWindowSum, Edge.Window.sampleWindowSum,
      Set.mem_setOf_eq, hd]
  simp_rw [hs]
  exact Edge.Window.fixed_window_crossing_limit (Edge.powerBeta_edge hα)
    (Edge.powerBeta_density hα) hα _ M v t ht


/-- The full sample crossing probabilities converge to the canonical
Poisson crossing probabilities: the generic fractional crossing at the
levels ±ε, the exact drift correction and Poisson threshold continuity.
No point-process weak convergence theorem is assumed. -/
theorem powerBeta_crossing_prob_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (v : ℝ) :
    Tendsto (fun n ↦ P.real (crossingEvent s n v)) atTop
      (𝓝 ((poissonLaw α).real (poissonCrossing α (poissonScoreLimit α) v))) := by
  let Q := poissonLaw α
  let L := Q.real (poissonThresholdCrossing α v 0)
  change Tendsto (fun n ↦ P.real (crossingEvent s n v)) atTop (𝓝 L)
  rw [Metric.tendsto_nhds]
  intro η hη
  let δ := η/4
  have hδ : 0 < δ := by dsimp [δ]; positivity
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have he : Tendsto e atTop (𝓝 0) := by
    have h : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    have h' := h.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at h'
    simpa [e,one_div] using h'
  have hplus := poissonThresholdCrossing_zero_continuous hα hα2 v he
  have hminus := poissonThresholdCrossing_zero_continuous hα hα2 v
    (show Tendsto (fun k ↦ - e k) atTop (𝓝 0) from by simpa only [neg_zero] using he.neg)
  obtain ⟨k,hk₁,hk₂⟩ := ((hplus.eventually (Ioi_mem_nhds (show L-δ<L by linarith))).and
    (hminus.eventually (Iio_mem_nhds (show L<L+δ by linarith)))).exists
  let ε := e k
  have hε : 0 < ε := by dsimp [ε,e]; positivity
  have hL : L-δ < Q.real (poissonThresholdCrossing α v ε) := hk₁
  have hU : Q.real (poissonThresholdCrossing α v (-ε)) < L+δ := hk₂

  let E (n : ℕ) (t : ℝ) := {ω | (∃ i < n, sampleDistance s n i ω+v ≤ 0) ∨
      t < sampleRawScore s n v ω}
  have hs₁ := Edge.powerBeta_raw_crossing hα hα2 s v ε
  have hs₂ := Edge.powerBeta_raw_crossing hα hα2 s v (-ε)
  have hr := endpointScale_tendsto_atTop (show 0 < α by linarith)
  have hdiff := sampleLocalRaw_drift_limit hα hα2 v
  filter_upwards [
    hs₁.eventually (Ioi_mem_nhds (show L-2*δ<Q.real (poissonThresholdCrossing α v ε) by linarith)),
    hs₂.eventually (Iio_mem_nhds (show Q.real (poissonThresholdCrossing α v (-ε))<L+2*δ by linarith)),
    hr.eventually (eventually_gt_atTop (|v|+1)),
    hdiff.eventually (Ioo_mem_nhds (show -ε<0 by linarith) hε)] with n hlo hhi hrn hdn
  have hR : 0 < endpointScale α n := by linarith [abs_nonneg v]
  have hRv : 0 < endpointScale α n+v := by linarith [neg_abs_le v]
  have hEq := sampleLocal_crossing_eq s v hR hRv
  have hsub₁ : E n ε ⊆ crossingEvent s n v := by
    rw [hEq]
    intro ω hω
    change (_ ∨ ε < sampleRawScore s n v ω) at hω
    change (_ ∨ 0 < sampleLocalScore s n v ω)
    rcases hω with h | h
    · exact Or.inl h
    · right
      unfold sampleLocalScore sampleRawScore at *
      linarith [hdn.1]
  have hsub₂ : crossingEvent s n v ⊆ E n (-ε) := by
    rw [hEq]
    intro ω hω
    change (_ ∨ 0 < sampleLocalScore s n v ω) at hω
    change (_ ∨ -ε < sampleRawScore s n v ω)
    rcases hω with h | h
    · exact Or.inl h
    · right
      unfold sampleLocalScore sampleRawScore at *
      linarith [hdn.2]
  have hlo' : L-2*δ < P.real (E n ε) := hlo
  have hhi' : P.real (E n (-ε)) < L+2*δ := hhi
  rw [Real.dist_eq, abs_lt]
  constructor <;> dsimp [δ] at * <;>
    linarith [measureReal_mono (μ:=P) hsub₁, measureReal_mono (μ:=P) hsub₂]


/-- Global power-beta MLE limit in the non-Gaussian fractional regime.
The limiting random variable is the unique feasible zero of the canonical
reflected compensated Poisson score. -/
theorem powerBeta_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω)) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n * (B.estimate n ω - 1))
      atTop (poissonRoot α) (fun _ ↦ P) (poissonLaw α) := by
  apply powerBeta_mle_limit_of_crossings hα s B hB (poissonRoot α) (poissonScoreLimit α)
    (measurable_poissonRoot α) _ (powerBeta_crossing_prob_limit hα hα2 s)
  filter_upwards [poisson_path_limit hα hα2] with ω hw
  exact ⟨hw.1,hw.2.1,hw.2.2.1⟩

end Asymptotics.Endpoint

end
