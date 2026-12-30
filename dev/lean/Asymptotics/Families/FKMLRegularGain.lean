module

public import Asymptotics.Families.FKMLRegularMLE
import all Asymptotics.Families.FKMLRegularMLE
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Optimized FKML log gains on a common regular score

The global comparison controls the value as well as the displacement.
Localize the fitted point and the cone optimum, then sandwich the value
between the two quadratic criteria. Both comparisons use the same sample.

## Deviations
Each shape is in [-1, 1/2). The held coordinates agree with fixed truth.
Selections must be almost everywhere measurable and eventually maximize
almost surely. The real log statistic has a harmless extension before
positive likelihood is attained. The ratio law does not assume nested
models or identify their cone contrast as a chi-square variable.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {b b' : Holds}

/-- The real log density on positive observations, extended by zero. -/
def logValue (x : ℝ × Chart) : ℝ := by
  classical
  exact if x ∈ (univ : Set ℝ) ×ˢ domain then log (density x.1 x.2) else 0

theorem logValue_measurable : Measurable logValue := by
  classical
  let D := (univ : Set ℝ) ×ˢ domain
  have hD : MeasurableSet D := by
    apply MeasurableSet.prod MeasurableSet.univ
    exact (measurableSet_lt measurable_const measurable_fst.snd).inter
      ((measurable_snd.fst measurableSet_Icc).inter (measurable_snd.snd measurableSet_Icc))
  have hρ : Measurable (fun x : D ↦ density x.val.1 x.val.2) :=
    (upperSemicontinuousOn_univ_iff.mp (density_usc.comp (g := fun x : D ↦ x.val)
      (by fun_prop) (fun x _ ↦ x.property))).measurable
  unfold logValue
  simpa only [D, dite_eq_ite] using
    hρ.log.dite (g := fun _ : ↥(Dᶜ) ↦ (0 : ℝ)) measurable_const hD

def sampleGain (s : IIDSample P unitLaw) (q : Chart) (z : ℕ → Ω → Chart)
    (n : ℕ) (w : Ω) :=
  ∑ i ∈ Finset.range n, (logValue (physical q (s.obs i w),z n w) -
    logValue (physical q (s.obs i w),q))

omit [IsProbabilityMeasure P] in
theorem sampleGain_measurable (s : IIDSample P unitLaw) (q : Chart) {z : ℕ → Ω → Chart}
    (hm : ∀ n, AEMeasurable (z n) P) (n : ℕ) : AEMeasurable (sampleGain s q z n) P := by
  unfold sampleGain
  apply Finset.aemeasurable_fun_sum
  intro i _
  have hx := (physical_measurable q).comp_aemeasurable (s.law i).aemeasurable
  exact (logValue_measurable.comp_aemeasurable (hx.prodMk (hm n))).sub
    (logValue_measurable.comp_aemeasurable (hx.prodMk aemeasurable_const))

def GlobalChoice (s : IIDSample P unitLaw) (hq : q ∈ domain) (b : Holds)
    (z : ℕ → Ω → Chart) :=
  ∀ᵐ w ∂P, ∀ᶠ n in atTop, z n w ∈ domain ∩ b.set ∧
    IsMaxOn (extendedTotal (observed s hq) logE n w) (domain ∩ b.set) (z n w)

omit [IsProbabilityMeasure P] in
theorem gain_eq_total (s : IIDSample P unitLaw) (hq : q ∈ domain) (hK : q ∈ b.set)
    {z : ℕ → Ω → Chart} (hf : GlobalChoice s hq b z) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      extendedTotal (observed s hq) logE n w (z n w) =
        extendedTotal (observed s hq) logE n w q + ↑(sampleGain s q z n w) := by
  filter_upwards [hf, sample_interior s] with w hw hu
  filter_upwards [hw] with n hn
  have htrue (i : ℕ) (_ : i < n) : 0 < density ((observed s hq).obs i w) q := by
    change 0 < density (physical q (s.obs i w)) q
    rw [density_on hq (hu i)]
    exact weight_pos hq (hu i)
  have hfit := isMaxOn_iff.mp hn.2 q ⟨hq, hK⟩
  rw [total_real _ _ _ _ htrue] at hfit
  have hpos := total_positive (observed s hq) n w hn.1.1
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) hfit))
  rw [total_real _ _ _ _ htrue, total_real _ _ _ _ hpos, ← EReal.coe_add]
  simp only [sampleGain, logValue, mem_prod, mem_univ, hn.1.1, hq, and_self,
    ↓reduceIte, Finset.sum_sub_distrib, observed]
  rw [add_comm, sub_add_cancel]

def value (b : Holds) (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2))
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (u : ScoreSpace) :=
  -Face.criterion (fisherOperator q) u (optimizer b ha hb u)

theorem value_continuous (b : Holds) (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2))
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) : Continuous (value b ha hb) := by
  have hc := optimizer_continuous ha hb b
  unfold value Face.criterion
  fun_prop

theorem gain_expansion (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hK : q ∈ b.set) {z : ℕ → Ω → Chart} (hf : GlobalChoice s hq b z)
    (hm : ∀ n, AEMeasurable (z n) P) :
    TendstoInMeasure P (fun n w ↦ sampleGain s q z n w -
      value b ha hb (normalizedScore s (scoreVector q.2.1 q.2.2) n w)) atTop (fun _ ↦ 0) := by
  let X := fun (n : ℕ) (w : Ω) ↦ √(n : ℝ) • offset q (z n w)
  let Z := normalizedScore s (scoreVector q.2.1 q.2.2)
  let Y := fun n w ↦ optimizer b ha hb (Z n w)
  have hclt := (vector_clt ha hb s).continuous_comp (optimizer_continuous ha hb b)
  have hx (n : ℕ) : AEMeasurable (X n) P :=
    (aemeasurable_const (b := √(n : ℝ))).smul ((offset_measurable q).comp_aemeasurable (hm n))
  have hy (n : ℕ) : AEMeasurable (Y n) P := hclt.forall_aemeasurable n
  have hv (n : ℕ) : AEMeasurable (fun w ↦ value b ha hb (Z n w)) P :=
    (value_continuous b ha hb).measurable.comp_aemeasurable
      ((vector_clt ha hb s).forall_aemeasurable n)
  have hxt : BoundedInProbability P X := restricted_mle_localization s hq ha hb hK z hm hf
  have hyt : BoundedInProbability P Y := boundedInProbability_of_limit hclt
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  suffices hh : ∀ᶠ i in Face.highProbability P,
      ‖sampleGain s q z i.1 i.2 - value b ha hb (Z i.1 i.2)‖ < ε by
    simpa only [not_lt, sub_zero] using Face.highProbability_iff.mp hh
  apply Face.highProbability_of_bounded hxt
  intro R hR
  apply Face.highProbability_of_bounded hyt
  intro T hT
  apply Face.highProbability_of_ae_imp (D := fun _ ↦ True) (Eventually.of_forall fun _ ↦ trivial)
  · intro n
    simp only [imp_iff_not_or, ofPred_or]
    exact (nullMeasurableSet_le (hy n).norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le (hx n).norm aemeasurable_const).compl.union
        (nullMeasurableSet_lt ((sampleGain_measurable s q hm n).sub (hv n)).norm
          aemeasurable_const))
  have hcmp := pathwise_comparison s hq ha hb hK z hf (max R T) (ε/3)
    (by positivity) (by positivity)
  filter_upwards [hf, hcmp, fisher_expansion hq.1 ha hb s] with w hw hc hl
  filter_upwards [hw, hc, hl R hR (ε/3) (by positivity), eventually_gt_atTop (0 : ℕ)]
    with n hn hn' hlan hn0 _ hyT hxR
  obtain ⟨hyC, hymin⟩ := Face.argmax_spec (cone_closed q b) (cone_zero q b)
    (fisherInfo ha hb) (Z n w)
  have hxC := scaled_mem hq hK hn.1 (Real.sqrt_nonneg (n : ℝ))
  have hupper := hn' _ hyC (hyT.trans (le_max_right _ _)) (hxR.trans (le_max_left _ _))
  have hlower := isMinOn_iff.mp hymin _ hxC
  have hl' := hlan (X n w) hxR
  have hnpos : 0 < (n : ℝ) := by exact_mod_cast hn0
  have hxeq : move q ((√(n : ℝ))⁻¹ • X n w) = z n w := by
    unfold X
    rw [inv_smul_smul₀ (by positivity), move_offset hq.1 hn.1.1]
  have hg : |sampleGain s q z n w + Face.criterion (fisherOperator q) (Z n w) (X n w)| ≤ ε/3 := by
    simp only [logAt, move_zero, hxeq] at hl'
    simp only [sampleGain, logValue, mem_prod, mem_univ, hn.1.1, hq, and_self, ↓reduceIte]
    unfold Face.criterion Z
    rw [← add_sub_assoc, add_sub_right_comm]
    exact hl'
  change Face.criterion (fisherOperator q) (Z n w) (X n w) ≤
    Face.criterion (fisherOperator q) (Z n w) (Y n w) + ε/3 at hupper
  change Face.criterion (fisherOperator q) (Z n w) (Y n w) ≤
    Face.criterion (fisherOperator q) (Z n w) (X n w) at hlower
  rw [Real.norm_eq_abs, abs_lt]
  change -ε < sampleGain s q z n w - -Face.criterion (fisherOperator q) (Z n w) (Y n w) ∧
    sampleGain s q z n w - -Face.criterion (fisherOperator q) (Z n w) (Y n w) < ε
  constructor <;> linarith only [he, hupper, hlower, (abs_le.mp hg).1, (abs_le.mp hg).2]

/-- Both optimized log gains are evaluated on one Gaussian score. -/
theorem joint_gains (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hK : q ∈ b.set) (hK' : q ∈ b'.set) {z y : ℕ → Ω → Chart}
    (hf : GlobalChoice s hq b z) (hg : GlobalChoice s hq b' y)
    (hm : ∀ n, AEMeasurable (z n) P) (hn : ∀ n, AEMeasurable (y n) P) :
    TendstoInDistribution (fun n w ↦ (sampleGain s q z n w, sampleGain s q y n w)) atTop
      (fun u ↦ (value b ha hb u, value b' ha hb u)) (fun _ ↦ P)
      (multivariateGaussian 0 (information q.2.1 q.2.2)) := by
  have hclt := (vector_clt ha hb s).continuous_comp
    ((value_continuous b ha hb).prodMk (value_continuous b' ha hb))
  refine limit_of_sub_tendstoInMeasure hclt (fun n ↦
    (sampleGain_measurable s q hm n).prodMk (sampleGain_measurable s q hn n)) ?_
  have hx := gain_expansion s hq ha hb hK hf hm
  have hy := gain_expansion s hq ha hb hK' hg hn
  rw [tendstoInMeasure_iff_norm] at hx hy ⊢
  intro ε he
  let Z := normalizedScore s (scoreVector q.2.1 q.2.2)
  have h₁ : ∀ᶠ i in Face.highProbability P,
      ‖sampleGain s q z i.1 i.2 - value b ha hb (Z i.1 i.2)‖ < ε := by
    simpa only [Face.highProbability_iff, not_lt, sub_zero] using hx ε he
  have h₂ : ∀ᶠ i in Face.highProbability P,
      ‖sampleGain s q y i.1 i.2 - value b' ha hb (Z i.1 i.2)‖ < ε := by
    simpa only [Face.highProbability_iff, not_lt, sub_zero] using hy ε he
  simpa only [Function.comp_apply, Prod.mk_sub_mk, sub_zero, Prod.norm_def,
    ← max_lt_iff, not_lt] using Face.highProbability_iff.mp (h₁.and h₂)

/-- Twice the difference of the gains for any two correctly specified
hold patterns, in particular the full and a nested restricted model. -/
theorem ratio_law (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2)) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hK : q ∈ b.set) (hK' : q ∈ b'.set) {z y : ℕ → Ω → Chart}
    (hf : GlobalChoice s hq b z) (hg : GlobalChoice s hq b' y)
    (hm : ∀ n, AEMeasurable (z n) P) (hn : ∀ n, AEMeasurable (y n) P) :
    TendstoInDistribution (fun n w ↦ 2 * (sampleGain s q z n w - sampleGain s q y n w))
      atTop (fun u ↦ 2 * (value b ha hb u - value b' ha hb u)) (fun _ ↦ P)
      (multivariateGaussian 0 (information q.2.1 q.2.2)) := by
  have h := (joint_gains s hq ha hb hK hK' hf hg hm hn).continuous_comp
    (show Continuous (fun p : ℝ × ℝ ↦ 2 * (p.1 - p.2)) by fun_prop)
  exact h

end Asymptotics.FKMLRegular
