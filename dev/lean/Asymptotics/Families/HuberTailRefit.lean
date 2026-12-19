module

public import Asymptotics.Families.HuberTailLikelihood
public import Asymptotics.Basic.Limit
import TauCeti.MeasureTheory.Constructions.BorelSpace.ContinuousMap
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # Stability of the Huber tail gain under nuisance refitting

Move the left endpoint down by two overshoot units. The squared excess
at this lower cutoff controls every perturbation of the bump on the
original window, including observations crossing a join. Its expected
sum grows at most quadratically in the reference cutoff.

## Deviations

Standard normal truth and a fixed lower bound on the shift. This controls
the change of the tail term uniformly on root-n neighborhoods. The
plug-in results assume root-n tightness. Localization of the global
optimizer remains open.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments LeftHuberNormalNoise
open GB2Cubic (Window Paths width width_bounds)
noncomputable section

variable {b : ℕ → ℝ} {T R : ℝ}
local notation "N" => gaussianReal 0 1

theorem Base.pow_div_sqrt (hb : Base b) (k : ℕ) :
    Tendsto (fun n : ℕ ↦ (b n)^k / sqrt n) atTop (𝓝 0) := by
  have hp := (tendsto_pow_atTop (by decide : 2 ≠ 0)).comp hb.1
  have ht := (tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero k (1/2)
    (by norm_num)).comp hp
  have hd := (hb.2.const_mul (sqrt (2*π))).pos_mul_atTop
    (by positivity) ((tendsto_pow_atTop (by decide : 5 ≠ 0)).comp hb.1)
  have h := (ht.div_atTop hd).sqrt
  rw [sqrt_zero] at h
  apply h.congr'
  filter_upwards [hb.1.eventually (eventually_gt_atTop 0),
    eventually_gt_atTop (0:ℕ)] with n hn hn'
  have hπ : 0 < sqrt (2*π) := by positivity
  rw [← sqrt_sq (show 0 ≤ (b n)^k / sqrt n by positivity)]
  congr 1
  simp only [Function.comp_apply,Real.rpow_natCast,weight,div_pow,sq_sqrt (Nat.cast_nonneg _),
    show -(1/2:ℝ) * (b n)^2 = -((b n)^2/2) by ring,exp_neg,← pow_mul,mul_comm 2 k]
  field_simp

private theorem bump_change {a c l r z y : ℝ} (ha : 1 ≤ a) (hl : l ≤ 2 * a)
    (hc : l + 2 / a ≤ c) (hr : 0 ≤ r) (hs : 4 * r * a ^ 2 ≤ 1)
    (hy : |y - z| ≤ r * (|z| + 1)) :
    |bump c y - bump c z| ≤ 16*r*a^2 * bump l z := by
  have ha' : 0 < a := by linarith
  have ht : 0 ≤ 4*r*a^2 := by positivity
  let w := max (|z|-l) 0
  have hw : 0 ≤ w := le_max_right _ _
  have hz : |z|-l ≤ w := le_max_left _ _
  have hd (v : ℝ) (hv : w ≤ v) (hv' : 1/a ≤ v) :
      |y-z| ≤ 4*r*a^2*v := by
    have hv0 := hw.trans hv
    have hav := (div_le_iff₀ ha').mp hv'
    have h₁ : a ≤ a^2*v := by nlinarith only [mul_le_mul_of_nonneg_left hav ha'.le]
    have h₂ : v ≤ a^2*v :=
      le_mul_of_one_le_left hv0 (one_le_pow₀ ha)
    apply hy.trans
    rw [show 4*r*a^2*v = r*(4*(a^2*v)) by ring]
    exact mul_le_mul_of_nonneg_left (by linarith) hr
  have hyy := abs_sub_abs_le_abs_sub y z
  by_cases h : w ≤ 1/a
  · have hm := (hd _ h le_rfl).trans (mul_le_of_le_one_left (by positivity) hs)
    rw [show 2/a = 1/a + 1/a by ring] at hc
    rw [bump,bump,max_eq_right (show |y|-c ≤ 0 by linarith),
      max_eq_right (show |z|-c ≤ 0 by linarith),sub_self,abs_zero]
    unfold bump
    positivity
  have hd' := hd w le_rfl (le_of_not_ge h)
  have hm := hd'.trans (mul_le_of_le_one_left hw hs)
  have hlc : l ≤ c := by linarith [show 0 ≤ 2/a by positivity]
  let x := max (|y|-c) 0
  let u := max (|z|-c) 0
  have hx : x ≤ 2*w := max_le (by linarith) (by linarith)
  have hu : u ≤ w := max_le (by linarith) hw
  have hxu : |x-u| ≤ 4*r*a^2*w := by
    apply (abs_max_sub_max_le_abs _ _ _).trans
    rw [sub_sub_sub_cancel_right]
    apply le_trans _ hd'
    exact abs_abs_sub_abs_le_abs_sub _ _
  have hsum : |x+u| ≤ 4*w := by
    have hx0 : 0 ≤ x := le_max_right _ _
    have hu0 : 0 ≤ u := le_max_right _ _
    rw [abs_of_nonneg (by positivity)]
    linarith
  change |x^2/2 - u^2/2| ≤ 16*r*a^2*(w^2/2)
  rw [← sub_div,sq_sub_sq,abs_div,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2)]
  calc
    _ ≤ (4*w)*(4*r*a^2*w)/2 := by gcongr
    _ = _ := by ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A single envelope for the entire upper cutoff window and all
perturbations of the standardized observations at root-n scale. -/
def refitBound (b : ℕ → ℝ) (A R : ℝ) (sample : IIDSample P N) (n : ℕ) (ω : Ω) :=
  16*(R / sqrt n)*(b n)^2 *
    ∑ i ∈ Finset.range n, bump (level b n (A-2)) (sample.obs i ω)

omit [IsProbabilityMeasure P] in
theorem refitBound_nonneg (b : ℕ → ℝ) (A : ℝ) (hR : 0 ≤ R)
    (sample : IIDSample P N) (n : ℕ) (ω : Ω) :
    0 ≤ refitBound b A R sample n ω := by unfold refitBound bump; positivity

theorem refitBound_limit (hb : Base b) (A : ℝ) (hR : 0 ≤ R)
    (sample : IIDSample P N) :
    TendstoInMeasure P (refitBound b A R sample) atTop (fun _ ↦ 0) := by
  let U := exp (-(A-2)/3)
  have hU : 0 < U := exp_pos _
  have he : shift U = A-2 := by unfold shift U; rw [log_exp]; ring
  obtain ⟨K,hK,hg⟩ := good_eventually hb U
  rw [tendstoInMeasure_iff_measureReal_norm]
  intro ε hε
  have h := (hb.pow_div_sqrt 4).const_mul (16*R*K*U^3/ε)
  rw [mul_zero] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (.of_forall fun n ↦ measureReal_nonneg) ?_
  filter_upwards [hg,level_eq hb (A-2)] with n hn hl
  have hm := hn.one _ hU le_rfl
  simp only [raw,ite_eq_left hU,he,← hl] at hm
  let f := bump (level b n (A-2))
  have hi : Integrable f N := (bump_memLp (level_pos b n _)).integrable (by norm_num)
  have hy (i : ℕ) : Integrable (fun ω ↦ f (sample.obs i ω)) P :=
    (sample.law i).integrable_comp hi
  have hz (i : ℕ) : (∫ ω,f (sample.obs i ω) ∂P) = ∫ z,f z ∂N :=
    (sample.law i).integral_comp hi.aestronglyMeasurable
  have hp := refitBound_nonneg b A hR sample n
  have hI : Integrable (refitBound b A R sample n) P :=
    (integrable_finsetSum _ fun i _ ↦ hy i).const_mul _
  have hM := mul_meas_ge_le_integral_of_nonneg (ae_of_all _ hp) hI ε
  simp only [sub_zero, norm_of_nonneg (hp _)]
  apply le_of_mul_le_mul_left _ hε
  apply hM.trans
  unfold refitBound
  rw [integral_const_mul,integral_finsetSum _ (fun i _ ↦ hy i)]
  simp only [hz,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  refine (mul_le_mul_of_nonneg_left hm (by positivity : 0 ≤ 16*(R / sqrt n)*(b n)^2)).trans ?_
  exact le_of_eq (by field_simp)

omit [IsProbabilityMeasure P] in
/-- Uniformly over all finite cutoffs above the moving left endpoint,
even allowing each observation its own perturbation. -/
theorem refitBound_uniform (hb : Base b) (A : ℝ) (hR : 0 ≤ R)
    (sample : IIDSample P N) :
    ∀ᶠ n in atTop, ∀ (ω : Ω) (c : ℝ) (y : ℕ → ℝ),
      cutoff (b n) A ≤ c →
      (∀ i ∈ Finset.range n, |y i - sample.obs i ω| ≤ R / sqrt n * (|sample.obs i ω|+1)) →
      |(∑ i ∈ Finset.range n, bump c (y i)) -
        ∑ i ∈ Finset.range n, bump c (sample.obs i ω)| ≤ refitBound b A R sample n ω := by
  have ht : Tendsto (fun n ↦ (A-2) / b n) atTop (𝓝 0) := tendsto_const_nhds.div_atTop hb.1
  have hu := (hb.pow_div_sqrt 2).const_mul (4*R)
  rw [mul_zero] at hu
  filter_upwards [level_eq hb (A-2),hb.1.eventually (eventually_ge_atTop 1),
    ht.eventually (gt_mem_nhds zero_lt_one),hu.eventually (gt_mem_nhds zero_lt_one)]
    with n hl ha ht' hu' ω c y hc hy
  rw [refitBound,Finset.mul_sum,← Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  apply Finset.sum_le_sum
  intro i hi
  apply bump_change ha _ _ (by positivity) _ (hy i hi)
  · rw [hl,cutoff]
    linarith
  · rw [hl]
    apply le_trans _ hc
    unfold cutoff
    exact le_of_eq (by ring)
  · rw [show 4*(R/sqrt n)*(b n)^2 = 4*R*((b n)^2/sqrt n) by ring]
    exact hu'.le

/-- The log gain against the normal at the same location and scale.
The residual at the fitted nuisance parameters is `a*z + d`. -/
def refitted (hb : Base b) (hT : 0 < T) (sample : IIDSample P N)
    (n : ℕ) (ω : Ω) (a d : ℝ) : Paths :=
  let K := (good_eventually hb T).choose
  ⟨fun s ↦ ∑ i ∈ Finset.range n, (row b T K n s (a * sample.obs i ω + d) -
      log (mass b T K n s)),
    continuous_finsetSum _ fun i _ ↦ (row_cont b T K n (a * sample.obs i ω + d)).sub
      ((mass_cont hT b K n).log fun s ↦ (mass_pos hT b K n s).ne')⟩

omit [IsProbabilityMeasure P] in
theorem refitted_eq (hb : Base b) (hT : 0 < T) (sample : IIDSample P N) :
    ∀ᶠ n in atTop, ∀ (ω : Ω) (a d : ℝ) (s : Window), 0 < width T s →
      refitted hb hT sample n ω a d s =
        ∑ i ∈ Finset.range n, gain (cutoff (b n) (shift (width T s))) (a*sample.obs i ω+d) := by
  filter_upwards [(good_eventually hb T).choose_spec.2] with n hg ω a d s hs
  have hc := hg.cut _ hs (width_bounds hT s).2
  simp only [refitted,ContinuousMap.coe_mk,mass,row_eq hT hg hs,level,max_eq_right hc,
    gain_eq (zero_lt_one.trans_le hc),LeftHuberNormalExperiment.Z]

omit [IsProbabilityMeasure P] in
theorem refitted_zero (hb : Base b) (hT : 0 < T) (sample : IIDSample P N)
    (n : ℕ) (ω : Ω) (a d : ℝ) {s : Window} (hs : width T s = 0) :
    refitted hb hT sample n ω a d s = 0 := by
  simp [refitted,mass,row_zero hs]

omit [IsProbabilityMeasure P] in
/-- The supremum norm error admits the same vanishing envelope for
all root-n local nuisance values and the whole closed tail interval. -/
theorem refitted_uniform (hb : Base b) (hT : 0 < T) (hR : 0 ≤ R) (sample : IIDSample P N) :
    ∀ᶠ n : ℕ in atTop, ∀ (ω : Ω) (a d : ℝ), |a-1| ≤ R / sqrt n → |d| ≤ R / sqrt n →
      ‖refitted hb hT sample n ω a d - likelihood hb hT sample n ω‖ ≤
        refitBound b (shift T) R sample n ω := by
  filter_upwards [refitBound_uniform hb (shift T) hR sample,
    (good_eventually hb T).choose_spec.2] with n h hg ω a d ha hd
  apply (ContinuousMap.norm_le _ (refitBound_nonneg b _ hR sample n ω)).mpr
  intro s
  rw [ContinuousMap.sub_apply,Real.norm_eq_abs]
  rcases (width_bounds hT s).1.eq_or_lt with hz|hs
  · rw [refitted_zero hb hT sample n ω a d hz.symm,likelihood_zero hb hT sample n ω hz.symm,
      sub_zero,abs_zero]
    exact refitBound_nonneg b _ hR sample n ω
  simp only [refitted,likelihood,ContinuousMap.coe_mk,Finset.sum_sub_distrib,
    sub_sub_sub_cancel_right,row_eq hT hg hs,level,max_eq_right (hg.cut _ hs (width_bounds hT s).2)]
  apply h ω _ (fun i ↦ a * sample.obs i ω + d) (cut_mono hg.pos hs (width_bounds hT s).2)
  intro i _
  rw [show a * sample.obs i ω + d - sample.obs i ω = (a-1)*sample.obs i ω + d by ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul,mul_add,mul_one]
  exact add_le_add (mul_le_mul_of_nonneg_right ha (abs_nonneg _)) hd

omit [IsProbabilityMeasure P] in
/-- Standardized location and scale version. The affine residual is
`(z - m) / σ`; every scale in the box is eventually positive. -/
theorem refitted_locScale_uniform (hb : Base b) (hT : 0 < T) (hR : 0 ≤ R)
    (sample : IIDSample P N) :
    ∀ᶠ n : ℕ in atTop, ∀ (ω : Ω) (m σ : ℝ), |m| ≤ R / sqrt n → |σ-1| ≤ R / sqrt n →
      ‖refitted hb hT sample n ω (1/σ) (-m/σ) - likelihood hb hT sample n ω‖ ≤
        refitBound b (shift T) (2*R) sample n ω := by
  have ht : Tendsto (fun n : ℕ ↦ R / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [refitted_uniform hb hT (show 0 ≤ 2*R by positivity) sample,
    ht.eventually (gt_mem_nhds (by norm_num : (0:ℝ)<1/2))] with n h hn ω m σ hm hσ
  have hσ' : 1/2 ≤ σ := by linarith [(abs_le.mp hσ).1]
  have hp : 0 < σ := by linarith
  have hd : R/sqrt n/σ ≤ 2*R/sqrt n := by
    rw [div_le_iff₀ hp, mul_div_assoc]
    nlinarith [show 0 ≤ R / sqrt n by positivity]
  apply h
  · rw [show 1/σ - 1 = (1-σ)/σ by field_simp,abs_div,abs_of_pos hp,abs_sub_comm]
    exact (div_le_div_of_nonneg_right hσ hp.le).trans hd
  rw [abs_div,abs_neg,abs_of_pos hp]
  exact (div_le_div_of_nonneg_right hm hp.le).trans hd

omit [IsProbabilityMeasure P] in
theorem refitted_aemeasurable (hb : Base b) (hT : 0 < T) (sample : IIDSample P N)
    (n : ℕ) {a d : Ω → ℝ} (ha : AEMeasurable a P) (hd : AEMeasurable d P) :
    AEMeasurable (fun ω ↦ refitted hb hT sample n ω (a ω) (d ω)) P := by
  apply ContinuousMap.aemeasurable_iff_eval.mpr
  intro s
  let K := (good_eventually hb T).choose
  change AEMeasurable (fun ω ↦ ∑ i ∈ Finset.range n,
    (row b T K n s (a ω * sample.obs i ω + d ω) - log (mass b T K n s))) P
  exact Finset.aemeasurable_fun_sum _ fun i _ ↦
    ((row_meas b T K n s).comp_aemeasurable
      ((ha.mul (sample.law i).aemeasurable).add hd)).sub_const _

omit [IsProbabilityMeasure P] in
private theorem transfer_bound {x y : ℕ → Ω → ℝ} {F : ℕ → Ω → Paths}
    (ht : BoundedInProbability P (fun n ω ↦ (sqrt n * x n ω, sqrt n * y n ω)))
    (h : ∀ R : ℝ, 0 ≤ R → ∃ B : ℕ → Ω → ℝ, TendstoInMeasure P B atTop (fun _ ↦ 0) ∧
      ∀ᶠ n : ℕ in atTop, ∀ ω, |x n ω| ≤ R / sqrt n → |y n ω| ≤ R / sqrt n →
        ‖F n ω‖ ≤ B n ω) :
    TendstoInMeasure P F atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simp only [sub_zero]
  refine tendsto_order.2 ⟨fun _ hq ↦ Eventually.of_forall fun _ ↦ hq.trans_le bot_le, ?_⟩
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨R,hR,hr⟩ := ht _ hη'
  obtain ⟨B,hB,hb⟩ := h R hR
  have hε' := tendstoInMeasure_iff_norm.mp hB ε hε
  simp only [sub_zero] at hε'
  filter_upwards [hr,hb,hε'.eventually (Iio_mem_nhds hη'),
    eventually_gt_atTop (0:ℕ)] with n hn hBn he hn'
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he).trans_le (ENNReal.add_halves η).le)
  intro ω hω
  by_cases hlarge : R < ‖(sqrt n * x n ω, sqrt n * y n ω)‖
  · exact Or.inl hlarge
  have hp : 0 < sqrt n := by positivity
  have hsmall := le_of_not_gt hlarge
  rw [Prod.norm_def,max_le_iff] at hsmall
  have hd {u : ℝ} (hu : ‖sqrt n * u‖ ≤ R) : |u| ≤ R / sqrt n := by
    rwa [le_div_iff₀ hp,mul_comm,← abs_of_pos hp,← abs_mul,← Real.norm_eq_abs]
  exact Or.inr ((show ε ≤ ‖F n ω‖ from hω).trans
    ((hBn ω (hd hsmall.1) (hd hsmall.2)).trans (le_abs_self _)))

/-- Data-dependent affine refits need only be tight on the root-n scale. -/
theorem refitted_sub_tendsto (hb : Base b) (hT : 0 < T) (sample : IIDSample P N)
    {a d : ℕ → Ω → ℝ}
    (ht : BoundedInProbability P (fun n ω ↦ (sqrt n * (a n ω - 1), sqrt n * d n ω))) :
    TendstoInMeasure P (fun n ω ↦ refitted hb hT sample n ω (a n ω) (d n ω) -
      likelihood hb hT sample n ω) atTop (fun _ ↦ 0) := by
  apply transfer_bound (x := fun n ω ↦ a n ω - 1) (y := d) ht
  intro R hR
  refine ⟨_,refitBound_limit hb (shift T) hR sample,?_⟩
  filter_upwards [refitted_uniform hb hT hR sample] with n hn ω
  exact hn ω _ _

/-- A root-n tight location and scale estimate leaves the entire
tail gain path unchanged up to a term vanishing in probability. -/
theorem refitted_locScale_sub_tendsto (hb : Base b) (hT : 0 < T) (sample : IIDSample P N)
    {m σ : ℕ → Ω → ℝ}
    (ht : BoundedInProbability P (fun n ω ↦ (sqrt n * m n ω, sqrt n * (σ n ω - 1)))) :
    TendstoInMeasure P (fun n ω ↦ refitted hb hT sample n ω (1 / σ n ω) (-m n ω / σ n ω) -
      likelihood hb hT sample n ω) atTop (fun _ ↦ 0) := by
  apply transfer_bound (x := m) (y := fun n ω ↦ σ n ω - 1) ht
  intro R hR
  refine ⟨_,refitBound_limit hb (shift T) (show 0 ≤ 2*R by positivity) sample,?_⟩
  filter_upwards [refitted_locScale_uniform hb hT hR sample] with n hn ω
  exact hn ω _ _

end
end Asymptotics.HuberTail
end
