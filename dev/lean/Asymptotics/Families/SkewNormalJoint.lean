module
public import Asymptotics.Basic.RowMean
public import Asymptotics.Basic.IIDMixing
public import Asymptotics.Families.SkewNormalRace
public import Asymptotics.Families.HalfNormalSelectionWidth
public import Asymptotics.Families.LeftLayerRaceScoreBound
import Mathlib.Probability.Independence.InfinitePi

set_option linter.style.header false

/-! # Half-normal scale and the edge race

The ordered observations share exponential clocks across all sample sizes.
Their ordinary and quadratic means converge almost surely on this coupling.
Replacing a growing prefix of clocks costs o(1) in the normalized quadratic
mean. This makes its Gaussian limit independent of every fixed measurable
observable of the entire race, including the hard selection indicator.

## Deviations

These statements concern the observations on the race coupling. The fitted
scale requires a separate profile correction.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewNormalJoint
open Twopiece4GedPathLaw SkewNormalRace SkewNormalQuantile
open HalfStudentNormalConfine (Q)
open HalfNormalSelectionRate (c c_pos)
open HalfNormalProfileRate (m q quadraticMean)
open LeftLayerSmallSplice LeftLayerRaceScoreBound
open LeftGammaJointRace (odd even even_meas odd_meas even_law even_odd_law)

variable {b : ℝ}

private noncomputable def productSample (ν : Measure ℝ) [IsProbabilityMeasure ν] :
    IIDSample (Measure.infinitePi (fun _ : ℕ ↦ ν)) ν where
  obs i ω := ω i
  independent := by
    rw [iIndepFun_iff_map_fun_eq_infinitePi_map (by fun_prop)]
    change (Measure.infinitePi (fun _ : ℕ ↦ ν)).map id = _
    rw [Measure.map_id]
    simp_rw [Measure.infinitePi_map_eval]
  law i := (measurePreserving_eval_infinitePi (fun _ : ℕ ↦ ν) i).hasLaw

private theorem mean_law (hb : 0 < b) {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P (Q b))
    {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) :
    IdentDistrib (fun x ↦ (n : ℝ)⁻¹ * ∑ i, f (obs b n x i)) (empiricalMean s f n)
      stdExpSpace P := by
  let F (y : Fin n → ℝ) := (n : ℝ)⁻¹ * ∑ i, f (y i)
  have hF : Measurable F := by unfold F; fun_prop
  have he : empiricalMean s f n = fun w ↦ F (fun i ↦ s.obs i.val w) := by
    funext w
    unfold F empiricalMean
    rw [Fin.sum_univ_eq_sum_range (f := fun i ↦ f (s.obs i w))]
    rfl
  rw [he]
  refine ⟨(hF.comp (obs_measurable hb n)).aemeasurable,
    hF.comp_aemeasurable (AEMeasurable.of_eval fun i ↦ (s.law i.val).aemeasurable),
    (iid_law hb s hF ?_).symm⟩
  intro σ y
  exact congrArg (fun a : ℝ ↦ (n : ℝ)⁻¹ * a) (Equiv.sum_comp σ (fun i ↦ f (y i)))

private theorem mean_power_ae (hb : 0 < b) (k : ℕ) :
    ∀ᵐ x ∂stdExpSpace, Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹ * ∑ i, obs b n x i ^ k)
      atTop (𝓝 (∫ z, z ^ k ∂Q b)) := by
  let B := sqrt 2 * b
  have hB : 0 < B := by positivity
  let _ : IsProbabilityMeasure (Q b) :=
    SgedHalfFaceExperiment.half_probability (by norm_num : (0 : ℝ) < 2) hB
  have hf : Measurable (fun x : ℝ ↦ x ^ k) := by fun_prop
  refine RowMean.tendsto (productSample (Q b)) hf ?_
    (mean_law hb (productSample (Q b)) hf)
  apply (integrable_norm_rpow_iff hf.aestronglyMeasurable (by norm_num) (by norm_num)).mp
  have hk : -1 < ((k * 4 : ℕ) : ℝ) := by linarith [Nat.cast_nonneg (α := ℝ) (k * 4)]
  have h := (HalfFaceGedBulk.power_integrable (v := 2) (by norm_num) hB hk).const_mul (B ^ (k * 4))
  convert h using 1
  · funext z
    rw [Real.rpow_natCast, div_pow, mul_div_cancel₀ _ (pow_ne_zero _ hB.ne')]
    norm_num [Real.norm_eq_abs, pow_mul]
    rw [pow_abs, (show Even (4 : ℕ) from ⟨2, rfl⟩).pow_abs]
  · rfl

theorem first_ae (hb : 0 < b) :
    ∀ᵐ x ∂stdExpSpace, Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹ * ∑ i, obs b n x i)
      atTop (𝓝 (m (sqrt 2 * b))) := by
  simpa only [pow_one, Q, HalfNormalProfileRate.moment_one (show 0 < sqrt 2 * b by positivity)]
    using mean_power_ae hb 1

private theorem q_eq : q (sqrt 2 * b) = b^2 := by
  rw [q, mul_pow, sq_sqrt (by norm_num)]
  ring

theorem square_ae (hb : 0 < b) :
    ∀ᵐ x ∂stdExpSpace, Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹ * ∑ i, obs b n x i ^ 2)
      atTop (𝓝 (b^2)) := by
  simpa only [Q, HalfNormalProfileRate.moment_two (show 0 < sqrt 2 * b by positivity), q_eq]
    using mean_power_ae hb 2

noncomputable def bulk (b : ℝ) (n : ℕ) (x : ℕ → ℝ) :=
  sqrt n * ((n : ℝ)⁻¹ * ∑ i, obs b n x i ^ 2 - b^2)

theorem bulk_measurable (hb : 0 < b) (n : ℕ) : Measurable (bulk b n) := by
  have h := obs_measurable hb n
  unfold bulk
  fun_prop

theorem bulk_clt (hb : 0 < b) :
    TendstoInDistribution (bulk b) atTop id (fun _ ↦ stdExpSpace)
      (gaussianReal 0 (2 * b^4).toNNReal) := by
  let B := sqrt 2 * b
  have hB : 0 < B := by positivity
  let _ : IsProbabilityMeasure (Q b) :=
    SgedHalfFaceExperiment.half_probability (by norm_num : (0 : ℝ) < 2) hB
  let s := productSample (Q b)
  let P := Measure.infinitePi (fun _ : ℕ ↦ Q b)
  have hz := (HalfFaceGedBulk.score_clt (v := 2) (by norm_num) hB s).continuous_comp
    (g := fun z : ℝ ↦ B^3 / 2 * z) (by fun_prop)
  have hZ : TendstoInDistribution (fun (n : ℕ) ω ↦ sqrt n * (quadraticMean s n ω - b^2))
      atTop (fun z : ℝ ↦ B^3 / 2 * z) (fun _ ↦ P)
      (gaussianReal 0 (2/B^2).toNNReal) := by
    apply hz.congr
    · intro n
      exact ae_of_all _ fun ω ↦ by
        by_cases hn : n = 0
        · subst n; simp [normalizedScore]
        · change B^3 / 2 * normalizedScore s (HalfFaceGedBulk.score 2 B) n ω =
            sqrt n * (quadraticMean s n ω - b^2)
          rw [← q_eq]
          exact (HalfNormalMLE.score_moment hB s (Nat.pos_of_ne_zero hn) ω).symm
    · exact ae_of_all _ fun _ ↦ rfl
  have he : (gaussianReal 0 (2/B^2).toNNReal).map (fun z ↦ B^3 / 2 * z) =
      gaussianReal 0 (2 * b^4).toNNReal := by
    rw [gaussianReal_map_const_mul, mul_zero]
    congr 1
    apply NNReal.eq
    rw [NNReal.coe_mul, Real.toNNReal_of_nonneg (show 0 ≤ 2/B^2 by positivity),
      Real.toNNReal_of_nonneg (show 0 ≤ 2*b^4 by positivity)]
    change (B^3 / 2)^2 * (2 / B^2) = 2 * b^4
    calc
      _ = (B^2)^2 / 2 := by field_simp
      _ = _ := by unfold B; rw [mul_pow, sq_sqrt (by norm_num)]; ring
  refine ⟨fun n ↦ (bulk_measurable hb n).aemeasurable, aemeasurable_id, ?_⟩
  have hT : TendstoInDistribution (fun (n : ℕ) ω ↦ sqrt n * (quadraticMean s n ω - b^2))
      atTop id (fun _ ↦ P) (gaussianReal 0 (2 * b^4).toNNReal) := by
    refine ⟨hZ.forall_aemeasurable, aemeasurable_id, ?_⟩
    simpa only [he, Measure.map_id] using hZ.tendsto
  refine hT.tendsto.congr fun n ↦ Subtype.ext ?_
  exact ((mean_law hb s (f := fun z ↦ z^2) (by fun_prop) n).comp
    (show Measurable (fun u : ℝ ↦ sqrt n * (u - b^2)) by fun_prop)).map_eq.symm

private theorem square_bound (hb : 0 < b) {t u : ℝ} (ht : 0 ≤ t) (hu : 0 ≤ u) :
    |H b t ^ 2 - H b u ^ 2| ≤ (1 + t + u) / (c b)^2 * |t - u| := by
  have hc := c_pos hb
  have hs : c b * |H b t + H b u| ≤ 1 + t + u := by
    rw [abs_of_nonneg (add_nonneg (H_nonneg hb t) (H_nonneg hb u)), mul_add]
    linarith [H_upper hb ht, H_upper hb hu]
  rw [sq_sub_sq, abs_mul, div_mul_eq_mul_div, le_div_iff₀ (by positivity)]
  exact (show _ = c b * |H b t + H b u| * (c b * |H b t - H b u|) by ring).trans_le
    (mul_le_mul hs (H_lipschitz hb ht hu) (by positivity) (by positivity))

private theorem bulk_splice (hb : 0 < b) :
    ∀ᵐ w ∂stdExpSpace, Tendsto (fun n ↦ bulk b n (smallSplice n w) - bulk b n (odd w))
      atTop (𝓝 0) := by
  have he (n : ℕ) (hn : 0 < n) (x : ℕ → ℝ) :
      bulk b n x = markedScore (fun t ↦ (H b t)^2) n x - sqrt n * b^2 := by
    have h : 0 < (n : ℝ) := by exact_mod_cast hn
    have h' := sqrt_pos.mpr h
    unfold bulk markedScore obs
    rw [mul_sub, ← mul_assoc, show sqrt n * (n : ℝ)⁻¹ = (sqrt n)⁻¹ by
      field_simp; exact sq_sqrt h.le]
    rfl
  filter_upwards [marked_splice_ae (sq_pos_of_pos (c_pos hb)) (f := fun t ↦ (H b t)^2)
    (square_bound hb)] with w hw
  apply hw.congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  rw [he n hn, he n hn, sub_sub_sub_cancel_right]

/-- The fluctuation of the second moment is asymptotically independent of
any fixed measurable function of the spacings. -/
theorem joint (hb : 0 < b)
    {E : Type*} [NormedAddCommGroup E] [SecondCountableTopology E]
    [CompleteSpace E] [MeasurableSpace E] [BorelSpace E]
    {Y : (ℕ → ℝ) → E} (hY : Measurable Y) :
    TendstoInDistribution (fun n x ↦ (Y x, bulk b n x)) atTop
      (fun p : (ℕ → ℝ) × ℝ ↦ (Y p.1, p.2))
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (gaussianReal 0 (2 * b^4).toNNReal)) := by
  refine IIDMixing.joint_of_splice (U := smallSplice) (V := even) (W := odd)
    (fun n ↦ ⟨small_meas n, small_law n⟩) ⟨even_meas, even_law⟩ odd_meas
    even_odd_law ?_ (bulk_measurable hb) (bulk_clt hb) (bulk_splice hb) hY
  refine ae_of_all _ fun w ↦ tendsto_pi_nhds.mpr fun i ↦ ?_
  apply tendsto_const_nhds.congr'
  filter_upwards [prefix_tends.eventually (eventually_gt_atTop i)] with n hn
  exact (ite_eq_left hn).symm

theorem joint_moving (hb : 0 < b)
    {E : Type*} [NormedAddCommGroup E] [SecondCountableTopology E]
    [CompleteSpace E] [MeasurableSpace E] [BorelSpace E] {Y : (ℕ → ℝ) → E}
    {A : ℕ → (ℕ → ℝ) → E} (hY : Measurable Y)
    (hA : ∀ n, AEMeasurable (A n) stdExpSpace)
    (h : ∀ᵐ x ∂stdExpSpace, Tendsto (fun n ↦ A n x) atTop (𝓝 (Y x))) :
    TendstoInDistribution (fun n x ↦ (A n x, bulk b n x)) atTop
      (fun p : (ℕ → ℝ) × ℝ ↦ (Y p.1, p.2))
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (gaussianReal 0 (2 * b^4).toNNReal)) := by
  have hpair (n : ℕ) := (hA n).prodMk (bulk_measurable hb n).aemeasurable
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ (joint hb hY) ?_ hpair
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hpair n).sub ((joint hb hY).forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [h] with x hx
  have hl : Tendsto (fun n ↦ A n x - Y x) atTop (𝓝 0) := by
    simpa only [sub_self] using hx.sub_const (Y x)
  have hr : Tendsto (fun n ↦ bulk b n x - bulk b n x) atTop (𝓝 0) := by
    simpa only [sub_self] using (tendsto_const_nhds (f := atTop) (x := (0 : ℝ)))
  exact hl.prodMk_nhds hr

end Asymptotics.SkewNormalJoint
end
