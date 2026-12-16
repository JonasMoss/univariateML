module

public import Asymptotics.Families.GEVUnitCurvature
import Asymptotics.Local.MovingSupport
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.GEVScore

set_option linter.style.header false

/-!
# Uniform quadratic comparison at the true endpoint

The empirical curvature is a random continuous function on [1,2]. Its
strong law gives a relative quadratic error on a fixed neighborhood,
so the exponent can be chosen after observing the data.

## Deviations

Only the exponent varies. Endpoint shifts are treated separately.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitScale

open Face UnitProfile

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {n : ℕ} {a b d e : ℝ}

noncomputable def objective (D : Fin n → ℝ) (a u b : ℝ) := ∑ i, term a (D i) u b

noncomputable def info (a : ℝ) := heldChordInformation a 1 a

theorem info_pos (ha : 0 < a) : 0 < info a := heldChordInformation_pos_one_le ha le_rfl _

theorem uniform_curvature (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ η > (0 : ℝ), ∀ᶠ nw in highProbability P, ∀ b : ℝ, 1 ≤ b → b < 1 + η →
      |(∑ i : Fin nw.1, curvature a (s.obs i nw.2) b) - nw.1 * info a| ≤ nw.1 * ε := by
  let K := Icc (1 : ℝ) 2
  let : CompactSpace K := isCompact_iff_compactSpace.mp isCompact_Icc
  let o : K := ⟨1, le_rfl, one_le_two⟩
  have : Nonempty K := ⟨o⟩
  let V : ℝ → C(K,ℝ) := fun d ↦ ⟨fun b ↦ if 0 < d then curvature a d b else 0, by
    by_cases hd : 0 < d
    · simp only [ite_eq_left hd]
      apply continuous_iff_continuousAt.mpr
      intro b
      have hb : 0 < (b : ℝ) := one_pos.trans_le b.prop.1
      have hr : ContinuousAt (fun y : K ↦ d/(a*y)) b := by fun_prop (disch := positivity)
      have hp := hr.rpow (continuous_subtype_val.continuousAt (x := b)) (Or.inr hb)
      dsimp [curvature]
      exact ContinuousAt.add (by fun_prop (disch := positivity))
        (hp.mul (by fun_prop (disch := positivity)))
    simp only [ite_eq_right hd]
    exact continuous_const⟩
  have hm : Measurable V := ContinuousMap.measurable_iff_eval.mpr fun b ↦ by
    change Measurable (fun d ↦ if 0 < d then curvature a d b else 0)
    exact Measurable.ite measurableSet_Ioi (by unfold curvature; fun_prop) measurable_const
  have hi : Integrable V (distanceLaw a 1) := by
    refine (envelope_integrable ha).mono' hm.aestronglyMeasurable ?_
    filter_upwards [(edgeLaw ha one_pos).distance_pos] with d hd
    apply (ContinuousMap.norm_le _ (by positivity)).mpr
    intro b
    change ‖if 0 < d then curvature a d b else 0‖ ≤ _
    rw [ite_eq_left hd, Real.norm_eq_abs]
    exact curvature_bound ha hd b.prop.1 b.prop.2
  let F := ∫ d, V d ∂distanceLaw a 1
  have hF : F o = info a := by
    let L : C(K,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ o
    change L F = _
    unfold F
    rw [← L.integral_comp_comm hi, info, ← curvature_integral ha]
    apply integral_congr_ae
    filter_upwards [(edgeLaw ha one_pos).distance_pos] with d hd
    exact ite_eq_left hd
  have hc : Consistent P (empiricalMean s V) F :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦ by
      unfold empiricalMean
      exact ((Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
        hm.comp_aemeasurable (s.law i).aemeasurable).const_smul (n : ℝ)⁻¹).aestronglyMeasurable)
      (s.empiricalMean_tendsto_ae hm hi)
  have hs : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (p := fun x ↦ 0 < x) (by fun_prop)).mpr (edgeLaw ha one_pos).distance_pos
  obtain ⟨r,hr,hr'⟩ := Metric.continuousAt_iff.mp (F.continuous.continuousAt (x := o))
    _ (half_pos hε)
  refine ⟨min 1 r, by positivity, ?_⟩
  filter_upwards [(highProbability_tendsto hc).eventually (Metric.ball_mem_nhds _ (half_pos hε)),
    highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    highProbability_of_ae (P := P) (Q := fun nw ↦ ∀ i, 0 < s.obs i nw.2)
      (Eventually.of_forall fun _ ↦ hs)] with nw h hn hd
  intro b hb hb'
  let x : K := ⟨b,hb,by linarith [min_le_left (1 : ℝ) r]⟩
  have hx : dist x o < r := by
    change dist b (1 : ℝ) < r
    rw [Real.dist_eq, abs_of_nonneg (sub_nonneg.mpr hb)]
    linarith [min_le_right (1 : ℝ) r]
  have ht : dist (empiricalMean s V nw.1 nw.2 x) (F o) < ε := by
    refine lt_of_le_of_lt (dist_triangle _ (F x) _) ?_
    have hh : dist (empiricalMean s V nw.1 nw.2 x) (F x) < ε/2 :=
      (ContinuousMap.dist_apply_le_dist x).trans_lt h
    linarith [hr' hx]
  have he : empiricalMean s V nw.1 nw.2 x =
      (nw.1 : ℝ)⁻¹ * ∑ i : Fin nw.1, curvature a (s.obs i nw.2) b := by
    rw [empiricalMean, ← Fin.sum_univ_eq_sum_range, ContinuousMap.smul_apply,
      ContinuousMap.sum_apply, smul_eq_mul]
    congr 1
    exact Finset.sum_congr rfl fun i _ ↦ ite_eq_left (hd i)
  rw [hF, he, Real.dist_eq] at ht
  have hn' : 0 < (nw.1 : ℝ) := by positivity
  have H := mul_le_mul_of_nonneg_left ht.le hn'.le
  rwa [← abs_of_pos hn', ← abs_mul, abs_of_pos hn', mul_sub, mul_inv_cancel_left₀ hn'.ne'] at H


omit [IsProbabilityMeasure P] in
theorem score_sum (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) (hn : 0 < n) (w : Ω) :
    ∑ i : Fin n, slope a (s.obs i w) 1 = sqrt n * (info a * step s n w) := by
  have hJ := info_pos ha
  unfold step
  rw [show heldChordInformation a 1 a = info a from rfl, mul_div_cancel₀ _ hJ.ne']
  simp only [normalizedScore, PiLp.smul_apply, smul_eq_mul, WithLp.ofLp_sum, Finset.sum_apply,
    ← Fin.sum_univ_eq_sum_range, slope_one ha, Finset.sum_add_distrib, ← Finset.mul_sum]
  have hN : 0 < sqrt (n : ℝ) := by positivity
  field_simp

omit [IsProbabilityMeasure P] in
theorem fixed_expansion (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) (hn : 0 < n)
    (w : Ω) (hd : ∀ i : Fin n, 0 < s.obs i w) (hb : 1 ≤ b) {ε : ℝ} (hε : 0 < ε)
    (hc : ∀ x ∈ Icc 1 b,
      |(∑ i : Fin n, curvature a (s.obs i w) x) - n * info a| ≤ n * ε) :
    let D := fun i : Fin n ↦ s.obs i w
    let t := sqrt n * (b-1)
    |2 * (objective D a 0 b - objective D a 0 1) -
      info a * (2 * step s n w * t - t^2)| ≤ 2 * ε * t^2 := by
  intro D t
  let f (x : ℝ) := objective D a 0 x
  let g (x : ℝ) := ∑ i, slope a (D i) x
  let h (x : ℝ) := ∑ i, curvature a (D i) x
  let y (x : ℝ) := 1 + x * (b-1)
  have hy (x) (hx : x ∈ Icc (0 : ℝ) 1) : y x ∈ Icc 1 b :=
    ⟨by unfold y; nlinarith [hx.1], by unfold y; nlinarith [hx.2]⟩
  have dy (x : ℝ) : HasDerivAt y (b-1) x := by
    simpa only [one_mul] using (((hasDerivAt_id' x).mul_const (b-1)).const_add 1)
  have H := MovingSupport.scalar_segment_remainder
    (f := f ∘ y) (g := fun x ↦ g (y x) * (b-1)) (h := fun x ↦ -h (y x) * (b-1)^2)
    (c := -(n * info a) * (b-1)^2) (ε := n * ε * (b-1)^2) (by positivity)
    (by
      intro x hx
      have hy' := one_pos.trans_le (hy x hx).1
      have hf : HasDerivAt f (g (y x)) (y x) :=
        HasDerivAt.fun_sum fun i _ ↦ (derivatives ha (hd i) hy').1
      exact hf.comp x (dy x))
    (by
      intro x hx
      have hy' := one_pos.trans_le (hy x hx).1
      have hg : HasDerivAt g (-h (y x)) (y x) := by
        unfold h
        rw [← Finset.sum_neg_distrib]
        exact HasDerivAt.fun_sum fun i _ ↦ (derivatives ha (hd i) hy').2
      rw [sq, ← mul_assoc]
      exact (hg.comp x (dy x)).mul_const _)
    (by
      intro x hx
      rw [← sub_mul, abs_mul, neg_sub_neg, abs_sub_comm, abs_of_nonneg (sq_nonneg (b-1))]
      exact mul_le_mul_of_nonneg_right (hc _ (hy x hx)) (sq_nonneg _))
  have ht : t^2 = n * (b-1)^2 := by unfold t; rw [mul_pow, sq_sqrt (by positivity)]
  have hg : g 1 = sqrt n * (info a * step s n w) := score_sum ha s hn w
  simp only [Function.comp_apply, y, one_mul, add_sub_cancel, zero_mul, add_zero, hg] at H
  rw [ht]
  unfold t
  unfold f at H
  exact abs_le.mpr ⟨by linarith only [(abs_le.mp H).1], by linarith only [(abs_le.mp H).2]⟩

end Asymptotics.Endpoint.GEV.UnitScale

end
