module

public import Asymptotics.Families.FKMLPivotWeak
import all Asymptotics.Families.FKMLMixedHeldPole
import Asymptotics.Families.FKMLMixedLocation
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint weak limits for a fractional endpoint and the fast FKML shape

## Deviations
Issue #114. The slow shape is held fixed. The reference has the joint
peak law and is feasible with bounded pole score with high probability.
Comparison with it is assumed on bounded sets with relative clearance.
The clearance itself follows from the two pole scores.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.FKMLRegular Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {t r : ℝ} {q : Chart} {Q B : ℕ → Ω → Chart}

theorem pivot_score_law (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    (multivariateGaussian 0 (info t r)).map (fun v : V ↦ ⟪v,pivotVector k t⟫) =
      gaussianReal 0 (pivotInfo k t r).toNNReal := by
  rw [multivariateGaussian_map_inner (moments ht hr).posDef.posSemidef, pivotInfo,
    real_inner_comm, Matrix.inner_toEuclideanCLM]

theorem pivot_target_law (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    (multivariateGaussian 0 (info t r)).map
      (fun v : V ↦ ⟪v,pivotVector k t⟫ / pivotInfo k t r) =
      gaussianReal 0 ((pivotInfo k t r)⁻¹).toNNReal := by
  let J := pivotInfo k t r
  have hJ : 0 < J := pivotInfo_pos k ht hr
  have he : Measurable (fun v : V ↦ ⟪v,pivotVector k t⟫) :=
    (continuous_id.inner continuous_const).measurable
  have hf : Measurable (fun x : ℝ ↦ x / J) := by fun_prop
  rw [← Function.comp_def (fun x : ℝ ↦ x / J) (fun v : V ↦ ⟪v,pivotVector k t⟫),
    ← Measure.map_map hf he, pivot_score_law k ht hr, gaussianReal_map_div_const, zero_div]
  congr 1
  apply NNReal.eq
  rw [NNReal.coe_div, Real.coe_toNNReal _ hJ.le, Real.coe_toNNReal _ (inv_nonneg.mpr hJ.le)]
  change J / J ^ 2 = J⁻¹
  field_simp

private theorem clearance_scalar {x z K R : ℝ} (hx : 0 < x) (hz : 0 < x + z)
    (hK : 0 < K) (hR : x ≤ R) (h : z ≤ 0 → (x + z)⁻¹ - x⁻¹ ≤ K) :
    x ≤ (1 + K * R) * (x + z) := by
  have h' : (x + z)⁻¹ ≤ x⁻¹ + K := by
    rcases le_total z 0 with h₁|h₁
    · linarith only [h h₁]
    exact (inv_anti₀ hx (le_add_of_nonneg_right h₁)).trans (le_add_of_nonneg_right hK.le)
  have h'' := mul_le_mul_of_nonneg_right h' hx.le
  rw [inv_mul_eq_div, add_mul, inv_mul_cancel₀ hx.ne'] at h''
  exact (div_le_iff₀ hz).mp (h''.trans (add_le_add_right
    (mul_le_mul_of_nonneg_left hR hK.le) _))

/-- The nearest pole alone bounds the loss of relative clearance. For a
negative shift every other pole changes in the same direction. -/
private theorem reference_clearance (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (g : IIDSample P (gapLaw t r)) {n : ℕ} {w : Ω} {z R L : ℝ}
    (hn : 0 < n) (hw : ∀ i, 0 < g.obs i w) (hL : 0 < L)
    (hmin : |(n : ℝ) ^ t * Threshold.sampleMin g n w| ≤ R)
    (htruth : |residualAt g n w 0| ≤ L) (hf : Accurate g n w z 1) :
    let x := (n : ℝ) ^ t * Threshold.sampleMin g n w
    0 < x + z ∧ |x| ≤ (1 + (1 + L) / (1 / t - 1) * R) * (x + z) := by
  let D (j : ℕ) := Edge.scale 1 (1 / t) n * g.obs j w
  have hD (j : ℕ) : 0 < D j := by
    unfold D Edge.scale
    exact mul_pos (rpow_pos_of_pos (by positivity) _) (hw j)
  have hα := sub_pos.mpr (exponent ht).1
  obtain ⟨i, hi, he⟩ := Finset.exists_mem_eq_inf'
    (Finset.nonempty_range_iff.mpr hn.ne') (fun i ↦ g.obs i w)
  have he' : Threshold.sampleMin g n w = g.obs i w := by
    simpa [Threshold.sampleMin, hn.ne'] using he
  have hxi : (n : ℝ) ^ t * Threshold.sampleMin g n w = D i := by
    simp [D, Edge.scale, he']
  have hzi : 0 < D i + z := hf.1 i (Finset.mem_range.mp hi)
  dsimp only
  rw [hxi, abs_of_pos (hD i)] at hmin ⊢
  refine ⟨hzi, clearance_scalar (hD i) hzi (by positivity) hmin ?_⟩
  intro hz
  let F (j : ℕ) := (D j + z)⁻¹ - (D j)⁻¹
  have hsum : F i ≤ ∑ j ∈ Finset.range n, F j := by
    apply Finset.single_le_sum _ hi
    intro j hj
    exact sub_nonneg.mpr (inv_anti₀ (hf.1 j (Finset.mem_range.mp hj)) (add_le_of_nonpos_right hz))
  have heq : (1 / t - 1) * (∑ j ∈ Finset.range n, F j) =
      residualAt g n w z - residualAt g n w 0 := by
    simp only [F, D, Finset.sum_sub_distrib, residualAt, Edge.score, add_zero]
    ring
  have hz' : |residualAt g n w z| < 1 := hf.2
  rw [le_div_iff₀ hα,mul_comm]
  apply (mul_le_mul_of_nonneg_left hsum hα.le).trans
  rw [heq]
  linarith only [(abs_lt.mp hz').2, (abs_le.mp htruth).1]

variable [IsProbabilityMeasure P]

private theorem project_peak {g : IIDSample P (gapLaw t r)} {Y : ℕ → Ω → ℝ}
    {Z : ℕ → Ω → V} (hp : PeakLaw g Y Z) {f : V → ℝ} (hf : Continuous f)
    {μ : Measure ℝ} [IsProbabilityMeasure μ]
    (hμ : (multivariateGaussian 0 (info t r)).map f = μ) :
    TendstoInDistribution (fun n w ↦ (Y n w, f (Z n w))) atTop
      (Prod.map (poissonRoot (1 / t)) id) (fun _ ↦ P) ((poissonLaw (1 / t)).prod μ) := by
  unfold PeakLaw at hp
  have hj : TendstoInDistribution (fun n w ↦ (Y n w, f (Z n w))) atTop
      (Prod.map (poissonRoot (1 / t)) f) (fun _ ↦ P)
      ((poissonLaw (1 / t)).prod (multivariateGaussian 0 (info t r))) :=
    hp.continuous_comp (continuous_fst.fst.prodMk (hf.comp continuous_snd))
  refine ⟨hj.forall_aemeasurable, ((measurable_poissonRoot _).prodMap measurable_id).aemeasurable,
    ?_⟩
  have he : ((poissonLaw (1 / t)).prod (multivariateGaussian 0 (info t r))).map
      (Prod.map (poissonRoot (1 / t)) f) =
      ((poissonLaw (1 / t)).prod μ).map (Prod.map (poissonRoot (1 / t)) id) := by
    rw [← Measure.map_prod_map _ _ (measurable_poissonRoot _) hf.measurable,
      ← Measure.map_prod_map _ _ (measurable_poissonRoot _) measurable_id, hμ, Measure.map_id]
  have hl := hj.tendsto
  rw! [he] at hl
  exact hl

/-- Joint endpoint and tangent score limit for either orientation. -/
theorem pivot_peak_central (s : IIDSample P unitLaw) (d k : Bool)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {Y : ℕ → Ω → ℝ} (hp : PeakLaw (gaps s d q) Y (central s d q)) :
    TendstoInDistribution (fun n w ↦ (Y n w, pivotCentral s d q k n w)) atTop
      (Prod.map (poissonRoot (1 / (orient d q).2.1)) id) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 (pivotInfo k (orient d q).2.1 (orient d q).2.2).toNNReal)) :=
  project_peak hp (continuous_id.inner continuous_const) (pivot_score_law k ht hr)

/-- Dividing the tangent score by its information yields the independent
Gaussian coordinate with reciprocal information variance. -/
theorem pivot_peak_target (s : IIDSample P unitLaw) (d k : Bool)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {Y : ℕ → Ω → ℝ} (hp : PeakLaw (gaps s d q) Y (central s d q)) :
    TendstoInDistribution (fun n w ↦ (Y n w, pivotTarget s d q k n w)) atTop
      (Prod.map (poissonRoot (1 / (orient d q).2.1)) id) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 ((pivotInfo k (orient d q).2.1 (orient d q).2.2)⁻¹).toNNReal)) :=
  project_peak hp ((continuous_id.inner continuous_const).div_const _) (pivot_target_law k ht hr)

/-- Transfer the joint law to the two-parameter estimate. The minimum gap
and the pole score at truth are tight, so a bounded fitted pole score
suffices to justify the relative clearance in the comparison. -/
theorem pivot_limit_of_peak_close (s : IIDSample P unitLaw) (d k : Bool)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hpB : PeakLaw (gaps s d q) (scaledShift d q B) (central s d q))
    (haB : ∀ᶠ i in highProbability P, Accurate (gaps s d q) i.1 i.2 (scaledShift d q B i.1 i.2) 1)
    (hc : pivotClose s d q k Q B) :
    TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, pivotError d q Q n w)) atTop
      (Prod.map (poissonRoot (1 / (orient d q).2.1)) id) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 ((pivotInfo k (orient d q).2.1 (orient d q).2.2)⁻¹).toNNReal)) := by
  have hj := pivot_peak_target s d k ht hr hpB
  have hQ (n : ℕ) : AEMeasurable (fun w ↦ (scaledShift d q Q n w, pivotError d q Q n w)) P := by
    refine (shift_measurable d q hm n).prodMk ?_
    unfold pivotError
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  refine limit_of_sub_tendstoInMeasure hj hQ ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  let F (n : ℕ) (w : Ω) := (scaledShift d q Q n w, pivotError d q Q n w) -
    (scaledShift d q B n w, pivotTarget s d q k n w)
  suffices ∀ᶠ i in highProbability P, ‖F i.1 i.2‖ < ε by
    simpa only [sub_zero, not_lt] using highProbability_iff.mp this
  let g := gaps s d q
  let t := (orient d q).2.1
  have hr' : (orient d q).2.2 ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have hmin : BoundedInProbability P (minLS s d q) := min_tight ht hr' g
  apply highProbability_of_bounded hmin
  intro R hR
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (hj.continuous_comp continuous_snd))
  intro T hT
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (hj.continuous_comp continuous_fst))
  intro S hS
  apply highProbability_of_bounded (truth_tight ht hr' g)
  intro L hL
  refine highProbability_of_ae_imp haB ?_ ?_
  · intro n
    have hb := hj.forall_aemeasurable n
    have hm' := (Threshold.aemeasurable_sampleMin g n).const_mul ((n : ℝ) ^ t)
    have ho (i) := (g.law i).aemeasurable
    have hme : AEMeasurable (fun w ↦ ‖residualAt g n w 0‖) P := by
      unfold residualAt Edge.score
      fun_prop
    simp only [imp_iff_not_or, ofPred_or]
    apply (nullMeasurableSet_le hme aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hb.fst.norm aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hb.snd.norm aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hm'.norm aemeasurable_const).compl.union
    exact nullMeasurableSet_lt ((hQ n).sub hb).norm aemeasurable_const
  have hα : 0 < 1 / t - 1 := sub_pos.mpr (exponent ht).1
  let M := 1 + (1 + L) / (1 / t - 1) * R
  have hM : 0 < M := by unfold M; positivity
  have hobs : ∀ᵐ w ∂P, ∀ i, 0 < g.obs i w :=
    ae_all_iff.mpr fun i ↦ ((g.law i).ae_iff
      (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr
      (gap_pos_ae (by linarith [ht.1]) hr')
  filter_upwards [hc (S + T + R + M) (by positivity) ε hε, hobs] with w hw ho
  filter_upwards [hw,eventually_gt_atTop 0] with n hn hn' ha hl hs ht' hr''
  simp only [Function.comp_apply, Real.norm_eq_abs] at hl hs ht' hr''
  obtain ⟨hpos,hclear⟩ := reference_clearance ht g hn' ho hL hr'' hl ha
  unfold F
  rw [Prod.mk_sub_mk, Prod.norm_def, max_lt_iff, Real.norm_eq_abs, Real.norm_eq_abs]
  apply hn (hs.trans (by linarith)) (ht'.trans (by linarith)) (hr''.trans (by linarith))
  exact hclear.trans (mul_le_mul_of_nonneg_right
    (le_add_of_nonneg_left (show 0 ≤ S + T + R by positivity)) hpos.le)

end Asymptotics.FKMLMixed
