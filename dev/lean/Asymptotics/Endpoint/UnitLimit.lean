module

public import Asymptotics.Endpoint.UnitProfile
public import Asymptotics.Face.ExactSelection
public import Asymptotics.Face.BoundProbability
public import Asymptotics.Basic.Limit
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-!
# Joint limit, exact contact and finer endpoint error

The reference experiment records a maximum gap, an efficient Gaussian
step and a regular coordinate. The maximum gap passes through unchanged.
The same positive part controls both the depth and the finer clearance.

## Deviations

The joint reference law and profile comparisons are hypotheses. Only
the step marginal must be a nondegenerate centered Gaussian. Independence
of the maximum gap from the scores, when available, is preserved.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal ENNReal

namespace Asymptotics.Endpoint.UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {z t c y r g : ℕ → Ω → ℝ} {k : ℝ} {v : ℝ≥0}

/-- Validity of the local comparisons, allowing failures of vanishing probability. -/
def Approximates (P : Measure Ω) (z r t c y : ℕ → Ω → ℝ) (k : ℝ) : Prop :=
  ∀ δ > (0 : ℝ), ∀ᶠ nw in Face.highProbability P,
    Comparison (z nw.1 nw.2) (r nw.1 nw.2) k (t nw.1 nw.2) (c nw.1 nw.2) (y nw.1 nw.2) δ

private theorem agreement (hv : v ≠ 0)
    (hz : TendstoInDistribution z atTop id (fun _ ↦ P) (gaussianReal 0 v))
    (hc : Approximates P z r t c y k) {x : ℕ → Ω → ℝ} (hx : x = t ∨ x = c) :
    Tendsto (fun n ↦ P {w | ¬ (x n w = 0 ↔ z n w ≤ 0)}) atTop (𝓝 0) := by
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  apply Face.ExactSelection.sign_bridge hz (measure_singleton _) (B := fun n ↦ {w | x n w = 0})
  intro ε hε
  let δ := min (1 / 2) (min ε (ε ^ 2))
  have hd : 0 < δ := by unfold δ; positivity
  refine ⟨fun n ↦ {w | Comparison (z n w) (r n w) k (t n w) (c n w) (y n w) δ},
    Face.highProbability_iff.mp (hc δ hd), ?_⟩
  intro n w hw he
  have h := (show Comparison _ _ _ _ _ _ _ from hw)
  have h₁ : δ ≤ 1 / 2 := min_le_left _ _
  have h₂ : δ ≤ min ε (ε ^ 2) := min_le_right _ _
  have hs := h.sign h₁ (lt_of_le_of_lt (h₂.trans (min_le_left _ _)) he)
    (lt_of_le_of_lt (h₂.trans (min_le_right _ _)) (by nlinarith [sq_abs (z n w)]))
  rcases hx with rfl | rfl
  · exact hs
  · exact (h.contact h₁).trans hs

/-- The joint observation includes the scaled maximum gap, the shape
depth, the other regular coordinate, clearance and exact contact. -/
noncomputable def report (g t y c : ℝ) : ℝ × ℝ × ℝ × ℝ × ℝ :=
  (g, t, y, c, if c = 0 then 1 else 0)

noncomputable def limit (k : ℝ) (u : ℝ × ℝ × ℝ) : ℝ × ℝ × ℝ × ℝ × ℝ :=
  (u.1, max u.2.1 0, u.2.2 + k * max u.2.1 0, max u.2.1 0,
    if u.2.1 ≤ 0 then 1 else 0)

omit [IsProbabilityMeasure P] in
private theorem close (hz : BoundedInProbability P z) (hc : Approximates P z r t c y k)
    (hs : Tendsto (fun n ↦ P {w | ¬ (c n w = 0 ↔ z n w ≤ 0)}) atTop (𝓝 0))
    (g : ℕ → Ω → ℝ) :
    TendstoInMeasure P (fun n w ↦ report (g n w) (t n w) (y n w) (c n w) -
      limit k (g n w, z n w, r n w)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun _ hq ↦ Eventually.of_forall fun _ ↦ hq.trans_le bot_le, ?_⟩
  intro η hη
  have hη' : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R, hR, ht⟩ := hz _ hη'
  obtain ⟨δ, hd, hu⟩ := approximation k hR hε
  have ha : ∀ᶠ nw in Face.highProbability P, c nw.1 nw.2 = 0 ↔ z nw.1 nw.2 ≤ 0 := hs
  have hb := Face.highProbability_iff.mp ((hc δ hd).and ha)
  filter_upwards [ht, hb.eventually (Iio_mem_nhds hη')] with n hn he
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he).trans_le (ENNReal.add_halves η).le)
  intro w hw
  by_cases h : R < ‖z n w‖
  · exact Or.inl h
  right
  rintro ⟨hcomp, hsign⟩
  obtain ⟨ha, hb, hd⟩ := hu _ _ _ _ _ (not_lt.mp h) hcomp
  change c n w = 0 ↔ z n w ≤ 0 at hsign
  simp only [mem_ofPred_eq, sub_zero] at hw
  apply (not_lt.mpr hw)
  simp only [report, limit, Prod.mk_sub_mk, sub_self, hsign,
    Prod.norm_def, norm_zero, Real.norm_eq_abs, max_lt_iff]
  exact ⟨hε, ha, hd, hb, hε⟩

/-- One comparison gives the coupled limiting experiment and both
selection probabilities. The input law may contain dependent scores. -/
theorem joint {W : Type*} [MeasurableSpace W] {Q : Measure W} [IsProbabilityMeasure Q]
    {U : W → ℝ × ℝ × ℝ}
    (h : TendstoInDistribution (fun n w ↦ (g n w, z n w, r n w)) atTop U (fun _ ↦ P) Q)
    (hv : v ≠ 0) (hl : HasLaw (fun u ↦ (U u).2.1) (gaussianReal 0 v) Q)
    (hc : Approximates P z r t c y k)
    (ht : ∀ n, AEMeasurable (t n) P) (hy : ∀ n, AEMeasurable (y n) P)
    (hm : ∀ n, AEMeasurable (c n) P) :
    TendstoInDistribution (fun n w ↦ report (g n w) (t n w) (y n w) (c n w))
      atTop (limit k ∘ U) (fun _ ↦ P) Q ∧
    Tendsto (fun n ↦ P {w | t n w = 0}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | c n w = 0}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | ¬ (c n w = 0 ↔ t n w = 0)}) atTop (𝓝 0) := by
  let := nullSingletonClass_gaussianReal (μ := 0) hv
  let s := fun u : ℝ × ℝ × ℝ ↦ u.2.1
  have hsc : Continuous s := continuous_fst.comp continuous_snd
  have hz : TendstoInDistribution z atTop id (fun _ ↦ P) (gaussianReal 0 v) := by
    have ha := h.continuous_comp hsc
    refine ⟨ha.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
    have := ha.aemeasurable_limit
    have he : (⟨Q.map (s ∘ U), inferInstance⟩ : ProbabilityMeasure ℝ) =
        ⟨(gaussianReal 0 v).map id, inferInstance⟩ :=
      Subtype.ext (by
        change Q.map (s ∘ U) = (gaussianReal 0 v).map id
        rw [Measure.map_id]
        exact hl.map_eq)
    exact he ▸ ha.tendsto
  have hs := agreement hv hz hc (x := c) (Or.inr rfl)
  refine ⟨?_, Face.ExactSelection.gaussian_probability hv hz (B := fun n ↦ {w | t n w = 0})
    (agreement hv hz hc (Or.inl rfl)),
    Face.ExactSelection.gaussian_probability hv hz (B := fun n ↦ {w | c n w = 0}) hs, ?_⟩
  · have ha : ∀ᵐ u ∂Q, s (U u) ≠ 0 := by
      have hzero : (gaussianReal 0 v) {0} = 0 := measure_singleton _
      rw [← hl.map_eq, Measure.map_apply_of_aemeasurable hl.aemeasurable
        (measurableSet_singleton _)] at hzero
      simp only [ae_iff, ne_eq, not_not]
      exact hzero
    have hf : Measurable (limit k) := by
      unfold limit
      exact measurable_fst.prodMk (by
        refine Measurable.prodMk (by fun_prop) (Measurable.prodMk (by fun_prop)
          (Measurable.prodMk (by fun_prop) ?_))
        exact Measurable.ite (measurableSet_le hsc.measurable measurable_const)
          measurable_const measurable_const)
    have hcont : ∀ᵐ u ∂Q, ContinuousAt (limit k) (U u) := by
      let F := fun (a : ℝ) (u : ℝ × ℝ × ℝ) ↦
        (u.1, max u.2.1 0, u.2.2 + k * max u.2.1 0, max u.2.1 0, a)
      have hF (a) : Continuous (F a) := by unfold F; fun_prop
      filter_upwards [ha] with u hu
      rcases lt_or_gt_of_ne hu with hneg | hpos
      · apply (hF 1).continuousAt.congr
        filter_upwards [hsc.continuousAt.eventually (gt_mem_nhds hneg)] with v hv
        simp only [limit, F, ite_eq_left (show v.2.1 ≤ 0 from le_of_lt hv)]
      · apply (hF 0).continuousAt.congr
        filter_upwards [hsc.continuousAt.eventually (lt_mem_nhds hpos)] with v hv
        simp only [limit, F, ite_eq_right (not_le.mpr (show 0 < v.2.1 from hv))]
    refine limit_of_sub_tendstoInMeasure (h.comp_of_ae_continuousAt_eval hf hcont) ?_
      (close (boundedInProbability_of_limit hz) hc hs g)
    intro n
    have hi : Measurable (fun x : ℝ ↦ if x = 0 then (1 : ℝ) else 0) :=
      Measurable.ite (measurableSet_eq_fun measurable_id measurable_const)
        measurable_const measurable_const
    exact (h.forall_aemeasurable n).fst.prodMk ((ht n).prodMk ((hy n).prodMk
      ((hm n).prodMk (hi.comp_aemeasurable (hm n)))))
  · exact Face.highProbability_iff.mp
      ((hc (1 / 2) (by norm_num)).mono fun _ h ↦ h.contact le_rfl)

/-- Specialization to the product of a gap law and a score experiment. -/
theorem of_product {E : Type*} [NormedAddCommGroup E] [MeasurableSpace E] [BorelSpace E]
    {G : Measure ℝ} [IsProbabilityMeasure G] {Q : Measure E} [IsProbabilityMeasure Q]
    {b : ℕ → Ω → E} {f l : E → ℝ}
    (h : TendstoInDistribution (fun n w ↦ (g n w, b n w)) atTop id (fun _ ↦ P) (G.prod Q))
    (hf : Continuous f) (hl : Continuous l) (hv : v ≠ 0) (hz : HasLaw f (gaussianReal 0 v) Q)
    (hc : Approximates P (fun n w ↦ f (b n w)) (fun n w ↦ l (b n w)) t c y k)
    (ht : ∀ n, AEMeasurable (t n) P) (hy : ∀ n, AEMeasurable (y n) P)
    (hm : ∀ n, AEMeasurable (c n) P) :
    TendstoInDistribution (fun n w ↦ report (g n w) (t n w) (y n w) (c n w))
      atTop (fun u : ℝ × E ↦ limit k (u.1, f u.2, l u.2)) (fun _ ↦ P) (G.prod Q) ∧
    Tendsto (fun n ↦ P {w | t n w = 0}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | c n w = 0}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {w | ¬ (c n w = 0 ↔ t n w = 0)}) atTop (𝓝 0) := by
  have hq : HasLaw (fun u : ℝ × E ↦ f u.2) (gaussianReal 0 v) (G.prod Q) := by
    apply hz.comp (show HasLaw Prod.snd Q (G.prod Q) from ?_)
    exact ⟨measurable_snd.aemeasurable, by rw [Measure.map_snd_prod, measure_univ, one_smul]⟩
  have h' := h.continuous_comp (g := fun u : ℝ × E ↦ (u.1, f u.2, l u.2))
    (continuous_fst.prodMk ((hf.comp continuous_snd).prodMk (hl.comp continuous_snd)))
  exact joint (g := g) (U := fun u : ℝ × E ↦ (u.1, f u.2, l u.2)) h' hv hq hc ht hy hm

end Asymptotics.Endpoint.UnitProfile

end
