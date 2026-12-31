module

public import Asymptotics.Families.FKMLScaleUnboundedPeak
import all Asymptotics.Families.FKMLMixedScale
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint fractional endpoint and Gaussian log-scale law with unbounded opposite tail

## Deviations
Issue #114. The two shapes are held at truth. The opposite shape is
nonpositive, including the logarithmic case. The relative score error
is absorbed first for localization and then for the joint limit.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLRegular Asymptotics.FKMLGlobal Asymptotics.FKMLFractional
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

private theorem normalized {n : ℕ} {M η H z δ I X : ℝ} (hn : 0 < n)
    (h : |X - n * z * I| ≤ n * (M * |H| + η * |z|))
    (he : M * n * |H| ≤ √(n : ℝ) * δ) :
    |(√(n : ℝ))⁻¹ * X - √(n : ℝ) * z * I| ≤ δ + η * |√(n : ℝ) * z| := by
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn
  have ha := sqrt_pos.mpr hn0
  apply le_of_mul_le_mul_left _ ha
  rw [← abs_of_pos ha, ← abs_mul, abs_of_pos ha, mul_sub, mul_inv_cancel_left₀ ha.ne',
    ← mul_assoc _ _ I, ← mul_assoc, mul_self_sqrt hn0.le, abs_mul, abs_of_pos ha]
  linarith only [h,he,congrArg (fun y ↦ η * |z| * y) (sq_sqrt hn0.le)]

private theorem log_error {a x R ε : ℝ} (hR : 0 < R) (hε : 0 < ε)
    (h : max (2 * R) (2 * R ^ 2 / ε) < a) (hb : |a * (x - 1)| ≤ R) :
    |a * log x - a * (x - 1)| < ε := by
  have h₁ : 2 * R < a := (le_max_left _ _).trans_lt h
  have h₂ : 2 * R ^ 2 / ε < a := (le_max_right _ _).trans_lt h
  have ha : 0 < a := by linarith
  have hx : 1 / 2 ≤ x := by
    apply le_of_mul_le_mul_left _ ha
    linarith [(abs_le.mp hb).1]
  rw [← mul_sub,abs_mul,abs_of_pos ha]
  apply (mul_le_mul_of_nonneg_left (log_linear hx) ha.le).trans_lt
  apply lt_of_mul_lt_mul_left _ ha.le
  have hb' := pow_le_pow_left₀ (abs_nonneg _) hb 2
  rw [sq_abs,mul_pow] at hb'
  nlinarith only [hb',(div_lt_iff₀ hε).mp h₂]

private theorem absorb_scale {X Z R I : ℝ} (hI : 0 < I) (hX : |X| ≤ R)
    (h : |X - Z * I| ≤ 1 + I / 2 * |Z|) : |Z| ≤ 2 * (R+1) / I := by
  rw [le_div_iff₀ hI]
  have ht := abs_sub X (X - Z * I)
  rw [sub_sub_cancel, abs_mul, abs_of_pos hI] at ht
  linarith only [hX, ht, h]

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {Q : ℕ → Ω → Chart}

private theorem log_approx (s : IIDSample P unitLaw) (d : Bool)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Icc (-1 : ℝ) 0)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hp : PeakLaw (gaps s d q) (scaledShift d q Q) (central s d q))
    (hrate : ∀ η > (0 : ℝ), ∃ M > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let x := orient d q
      let H := shift x (orient d (Q n w))
      let z := (Q n w).1.2 / q.1.2 - 1
      |(∑ i ∈ Finset.range n, S x.2.1 x.2.2 ((fromSide s d).obs i w)) -
        n * z * info x.2.1 x.2.2 0 0| ≤ n * (M * |H| + η * |z|)) :
    Tendsto (fun i ↦ block d q Q i.1 i.2 0 - central s d q i.1 i.2 0 /
      info (orient d q).2.1 (orient d q).2.2 0 0) (highProbability P) (𝓝 0) := by
  let I := info (orient d q).2.1 (orient d q).2.2 0 0
  have hI : 0 < I := (moments ht ⟨hr.1, by linarith [hr.2]⟩).posDef.diag_pos
  unfold PeakLaw at hp
  have ha := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0
  have hc := hp.continuous_comp (ha.comp continuous_snd)
  rw [Metric.tendsto_nhds]
  intro ε hε
  simp only [Real.dist_eq,sub_zero]
  apply highProbability_of_bounded (boundedInProbability_of_limit hc)
  intro R hR
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (hp.continuous_comp continuous_fst.fst))
  intro K hK
  let B := 2 * (R + 1) / I
  have hB : 0 < B := by unfold B; positivity
  let δ := ε * I / 4
  have hδ : 0 < δ := by unfold δ; positivity
  obtain ⟨M,_,hM⟩ := hrate _ (half_pos hI)
  obtain ⟨L,_,hL⟩ := hrate _ (div_pos hδ hB)
  have hs := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  refine highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro)) ?_ ?_
  · intro n
    have hy := shift_measurable d q hm n
    have hz : AEMeasurable (fun w ↦ block d q Q n w 0) P :=
      ha.measurable.comp_aemeasurable (block_measurable d q hm n)
    have hx : AEMeasurable (fun w ↦ central s d q n w 0) P := hc.forall_aemeasurable n
    simp only [Function.comp_apply,imp_iff_not_or,ofPred_or]
    apply (nullMeasurableSet_le hy.norm aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hx.norm aemeasurable_const).compl.union
    exact nullMeasurableSet_lt
      (continuous_abs.measurable.comp_aemeasurable (hz.sub (hx.div_const I))) aemeasurable_const
  filter_upwards [hM,hL] with w hm' hl'
  filter_upwards [hm',hl',gap_rate (R := K) (M := M) ht.1 zero_lt_one,
    gap_rate (R := K) (M := L) ht.1 hδ, eventually_gt_atTop 0,
    hs.eventually (eventually_gt_atTop (max (2 * B) (2 * B^2 / (ε / 2))))]
    with n hn hl hg hg' hn' hs' _ hk hr'
  rw [Real.norm_eq_abs] at hk hr'
  let Z := √(n : ℝ) * ((Q n w).1.2 / q.1.2 - 1)
  let X := central s d q n w 0
  have hu : |X - Z * I| ≤ 1 + I / 2 * |Z| := by
    unfold X
    rw [norm_central]
    exact normalized hn' hn (hg _ hk)
  have hb : |Z| ≤ B := absorb_scale hI hr' hu
  have hv : |X - Z * I| ≤ δ + δ / B * |Z| := by
    unfold X
    rw [norm_central]
    exact normalized hn' hl (hg' _ hk)
  have ht' : |Z - X / I| ≤ ε / 2 := by
    rw [abs_sub_comm, show X / I - Z = (X - Z * I) / I by
      rw [sub_div, mul_div_cancel_right₀ _ hI.ne'], abs_div, abs_of_pos hI, div_le_iff₀ hI]
    have h := mul_le_mul_of_nonneg_left hb (div_pos hδ hB).le
    rw [div_mul_cancel₀ _ hB.ne'] at h
    unfold δ at hv h
    linarith only [hv,h]
  have he : block d q Q n w 0 = √(n : ℝ) * log ((Q n w).1.2 / q.1.2) := by
    cases d <;> simp [block,vector,orient]
  have hz : |block d q Q n w 0 - Z| < ε / 2 := by
    rw [he]
    exact log_error hB (half_pos hε) hs' hb
  change |block d q Q n w 0 - X / I| < ε
  apply (abs_sub_le _ Z _).trans_lt
  linarith only [ht',hz]

/-- For fixed shapes, the global endpoint and log-scale errors converge
jointly to the Poisson root and an independent normal score divided by
its information. Either end may be the fractional one. -/
theorem unbounded_joint (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Icc (-1 : ℝ) 0)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, block d q Q n w 0)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / (orient d q).2.1) z.1,
        z.2 0 / info (orient d q).2.1 (orient d q).2.2 0 0)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  have hp := unbounded_peak s d hq ht hr hm hf
  have hs := log_approx s d ht hr hm hp (fun _ hη ↦ scale_relative s d hq ht hr hf hη)
  unfold PeakLaw at hp
  let I := info (orient d q).2.1 (orient d q).2.2 0 0
  have ha := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0
  have hj := hp.continuous_comp (continuous_fst.fst.prodMk ((ha.comp continuous_snd).div_const I))
  refine limit_of_sub_tendstoInMeasure hj (fun n ↦
    (shift_measurable d q hm n).prodMk (ha.measurable.comp_aemeasurable
      (block_measurable d q hm n))) ?_
  have hm' : TendstoInMeasure P (fun n w ↦ block d q Q n w 0 - central s d q n w 0 / I)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simpa only [not_lt] using highProbability_iff.mp (Metric.tendsto_nhds.mp hs ε hε)
  have h0 : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0 : ℝ)) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  simpa only [Function.comp_def, Prod.mk_sub_mk, sub_self] using pair_small h0 hm'

/-- Joint endpoint and log-scale limit throughout the mixed regime, with both shapes fixed. -/
theorem mixed_scale_joint (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hf : GlobalFit s hq none (some q.2.1) (some q.2.2) Q) :
    TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, block d q Q n w 0)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / (orient d q).2.1) z.1,
        z.2 0 / info (orient d q).2.1 (orient d q).2.2 0 0)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  rcases le_or_gt (orient d q).2.2 0 with h | h
  · exact unbounded_joint s d hq ht ⟨hr.1, h⟩ hm hf
  exact scale_joint s d hq ht ⟨h, hr.2⟩ hm hf

end Asymptotics.FKMLMixed
