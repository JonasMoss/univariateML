module

public import UnivariateML.Family.SS3LowerShape
public import UnivariateML.Family.SS3Normal
public import UnivariateML.Family.Student2Half
public import UnivariateML.Family.TwoPiece2Normal
public import UnivariateML.Family.SS3VariableHalf
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Geometry of the held-mean, held-sd skew Student half faces

At finite shape the supported join moves outward with shape. At the
normal end a comparison at fixed skew bounds the thin-side contact
ratios, and the normal collar realizes the bound.
-/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3HeldMoments

open TwoPieceStudent SS3HeldMomentsShape SS3Normal
open SS3HeldShapeSkew (value logLik loss)

noncomputable section

def momentRatio (q : ℝ) : ℝ := (q-2)*halfMoment q^2

private theorem m_pos {q : ℝ} (hq : 2 < q) : 0 < halfMoment q := by
  unfold halfMoment
  exact div_pos (Gamma_pos_of_pos (by linarith))
    (mul_pos (sqrt_pos.2 pi_pos) (Gamma_pos_of_pos (by linarith)))

private theorem ratio_pos {q : ℝ} (hq : 2 < q) : 0 < momentRatio q :=
  mul_pos (sub_pos.mpr hq) (sq_pos_of_pos (m_pos hq))

private def ratioLog (q : ℝ) : ℝ :=
  log (q-2) - 2*TDist.logNormalizer (q-1) - log (q-1) - 2*log π

private theorem ratioLog_eq {q : ℝ} (hq : 2 < q) : ratioLog q = log (momentRatio q) := by
  have hq₁ : 0 < q-1 := by linarith
  have ha := Gamma_pos_of_pos (show 0 < (q-1)/2 by linarith)
  have hb := Gamma_pos_of_pos (show 0 < q/2 by linarith)
  have hp := sqrt_pos.2 pi_pos
  unfold ratioLog momentRatio halfMoment TDist.logNormalizer
  rw [log_mul (sub_pos.mpr hq).ne' (by positivity),
    log_pow,log_div ha.ne' (mul_pos hp hb).ne',log_mul hp.ne' hb.ne',
    log_sqrt pi_pos.le, log_mul hq₁.ne' pi_ne_zero,
    show (q-1+1)/2 = q/2 by ring]
  push_cast
  ring

private theorem ratioLog_deriv {q : ℝ} (hq : 2 < q) :
    HasDerivAt ratioLog (1/(q-2)-2*deriv TDist.logNormalizer (q-1)-1/(q-1)) q := by
  have hq₁ : 0 < q-1 := by linarith
  have h := (Student2Half.student_log_normalizer_score_bounds hq₁).1
  have dNorm := (differentiableAt_of_deriv_ne_zero h.ne').hasDerivAt
  have dN := dNorm.comp q ((hasDerivAt_id q).sub_const 1)
  have d₁ := ((hasDerivAt_id q).sub_const 2).log (sub_pos.mpr hq).ne'
  have d₂ := ((hasDerivAt_id q).sub_const 1).log hq₁.ne'
  unfold ratioLog
  simpa only [Function.comp_def,id_eq,mul_one, Pi.sub_apply] using
    ((d₁.sub (dN.const_mul 2)).sub d₂).sub_const (2*log π)

private theorem ratioLog_deriv_pos {q : ℝ} (hq : 2 < q) : 0 < deriv ratioLog q := by
  have ha : 0 < q-2 := sub_pos.mpr hq
  have hb : 0 < q-1 := by linarith
  have h := (Student2Half.student_log_normalizer_score_bounds hb).2
  rw [(ratioLog_deriv hq).deriv]
  have hpos : 0 < 1/(q-2)-2*(1/(4*(q-1)^2))-1/(q-1) := by
    have he : 1/(q-2)-2*(1/(4*(q-1)^2))-1/(q-1) =
        q/(2*(q-2)*(q-1)^2) := by
      field_simp [ha.ne',hb.ne']
      ring
    rw [he]
    positivity
  linarith

/-- The ratio of squared half mean to variance is strictly increasing
in shape. The public Student normalizer score bound gives strictness
without differentiating the skewed likelihood. -/
theorem momentRatio_strictMono : StrictMonoOn momentRatio (Ioi 2) := by
  have hs : StrictMonoOn ratioLog (Ioi 2) :=
    strictMonoOn_of_deriv_pos (convex_Ioi _) (fun q hq ↦
      (ratioLog_deriv hq).continuousAt.continuousWithinAt)
      (fun q hq ↦ ratioLog_deriv_pos (by rw [interior_Ioi] at hq; exact hq))
  intro q hq r hr hqr
  have hh := hs hq hr hqr
  rw [ratioLog_eq hq,ratioLog_eq hr] at hh
  exact (log_lt_log_iff (ratio_pos hq) (ratio_pos hr)).mp hh

private theorem ratio_limit : Tendsto momentRatio atTop (𝓝 (normalHalfMoment^2)) := by
  have hz := (tendsto_inv_atTop_zero.const_mul 2).const_sub (1 : ℝ)
  rw [mul_zero,sub_zero] at hz
  have hh := hz.mul (halfMoment_limit.pow 2)
  rw [one_mul] at hh
  apply hh.congr'
  filter_upwards [eventually_gt_atTop (2 : ℝ)] with q hq
  simp only [mul_pow,sq_sqrt (by linarith : 0 ≤ q)]
  unfold momentRatio
  field_simp [show q ≠ 0 by linarith]

/-- At every finite shape the moment ratio is strictly below its normal
limit. The inequality is uniform in the skew fraction. -/
theorem momentRatio_lt_normal {q : ℝ} (hq : 2 < q) : momentRatio q < normalHalfMoment^2 := by
  have hs : 2 < q+1 := by linarith
  have h := momentRatio_strictMono hq hs (lt_add_one q)
  have he := ge_of_tendsto ratio_limit ((eventually_ge_atTop (q+1)).mono
    fun r hr ↦ momentRatio_strictMono.monotoneOn hs (hs.trans_le hr) hr)
  exact h.trans_le he

private def normalizedVariance (r w : ℝ) : ℝ := (1-r)*(1-2*w)^2+w*(1-w)

private theorem variance_eq {q w : ℝ} (hq : 2 < q) :
    normalizedVariance (momentRatio q) w = (q-2)*varianceFraction q w := by
  unfold normalizedVariance momentRatio varianceFraction
  field_simp [(sub_pos.mpr hq).ne']

private theorem shift_eq {μ q σ w : ℝ} (hq : 2 < q) (_hσ : 0 < σ) (hw : w ∈ Icc 0 1) :
    SS3HeldMomentsShape.join μ q σ w =
      μ-σ*(1-2*w)*sqrt (momentRatio q)/sqrt (normalizedVariance (momentRatio q) w) := by
  rw [variance_eq hq,sqrt_mul (sub_nonneg.mpr hq.le)]
  unfold momentRatio SS3HeldMomentsShape.join inverseWidth
  rw [sqrt_mul (sub_nonneg.mpr hq.le),sqrt_sq (m_pos hq).le]
  have hv := (sqrt_pos.2 (varianceFraction_pos hq hw)).ne'
  field_simp [(sqrt_pos.2 (sub_pos.mpr hq)).ne',_hσ.ne',hv]

private theorem shift_mono {a b σ w : ℝ} (_ha : 0 < a) (hab : a ≤ b)
    (hσ : 0 < σ) (hw : 0 ≤ 1-2*w) (hV : 0 < normalizedVariance b w) :
    σ*(1-2*w)*sqrt a/sqrt (normalizedVariance a w) ≤
      σ*(1-2*w)*sqrt b/sqrt (normalizedVariance b w) := by
  have hv : normalizedVariance b w ≤ normalizedVariance a w := by
    unfold normalizedVariance
    exact add_le_add_left (mul_le_mul_of_nonneg_right (sub_le_sub_left hab _) (sq_nonneg _)) _
  exact div_le_div₀ (by positivity) (mul_le_mul_of_nonneg_left (sqrt_le_sqrt hab)
    (mul_nonneg hσ.le hw)) (sqrt_pos.2 hV) (sqrt_le_sqrt hv)

/-- In the right-half collar the finite-shape join is at least the
normal join at the same skew. This gives the lower comparison needed
to bound the thin-side contact ratio at the normal corner. -/
theorem right_join_ge_normal (μ : ℝ) {q σ w : ℝ} (hq : 2 < q) (hσ : 0 < σ)
    (hw : w ∈ Icc (0 : ℝ) (1/2)) :
    μ-normalHalfMoment*(1-2*w)/normalInverseWidth σ w ≤ SS3HeldMomentsShape.join μ q σ w := by
  have hw' : w ∈ Icc (0 : ℝ) 1 := ⟨hw.1,hw.2.trans (by norm_num)⟩
  have hV := normalVariance_pos hw'
  have hm : 0 ≤ normalHalfMoment := sqrt_nonneg _
  have h := shift_mono (ratio_pos hq) (momentRatio_lt_normal hq).le hσ (by linarith [hw.2]) hV
  rw [sqrt_sq hm] at h
  rw [shift_eq hq hσ hw']
  unfold normalInverseWidth
  have he : normalHalfMoment*(1-2*w)/(sqrt (normalVariance w)/σ) =
      σ*(1-2*w)*normalHalfMoment/sqrt (normalVariance w) := by
    rw [div_div_eq_mul_div]
    congr 1
    ring
  rw [he]
  exact sub_le_sub_left h _

/-- The right half join at held mean and standard deviation moves
strictly outward as finite shape increases. -/
theorem right_half_join_strictAnti (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) :
    StrictAntiOn (fun q ↦ SS3HeldMomentsShape.join μ q σ 0) (Ioi 2) := by
  intro a ha b hb hab
  have hw : (0 : ℝ) ∈ Icc 0 1 := by norm_num
  change SS3HeldMomentsShape.join μ b σ 0 < SS3HeldMomentsShape.join μ a σ 0
  rw [shift_eq hb hσ hw,shift_eq ha hσ hw]
  apply sub_lt_sub_left
  have hr := momentRatio_strictMono ha hb hab
  have hvb : 0 < normalizedVariance (momentRatio b) 0 := by
    rw [variance_eq hb]
    exact mul_pos (sub_pos.mpr hb) (varianceFraction_pos hb hw)
  have hva : 0 < normalizedVariance (momentRatio a) 0 := by
    rw [variance_eq ha]
    exact mul_pos (sub_pos.mpr ha) (varianceFraction_pos ha hw)
  have hv : normalizedVariance (momentRatio b) 0 ≤ normalizedVariance (momentRatio a) 0 := by
    simp [normalizedVariance]
    linarith
  have ha₀ := ratio_pos ha
  simp only [mul_zero,sub_zero,mul_one]
  calc
    σ*sqrt (momentRatio a)/sqrt (normalizedVariance (momentRatio a) 0) <
        σ*sqrt (momentRatio b)/sqrt (normalizedVariance (momentRatio a) 0) :=
      div_lt_div_of_pos_right (mul_lt_mul_of_pos_left
        (sqrt_lt_sqrt ha₀.le hr) hσ) (sqrt_pos.2 hva)
    _ ≤ _ := div_le_div_of_nonneg_left (by positivity) (sqrt_pos.2 hvb) (sqrt_le_sqrt hv)


def normalJoin (μ σ w : ℝ) : ℝ := μ-normalHalfMoment*(1-2*w)/normalInverseWidth σ w

def normalContactPenalty : ℝ := normalHalfMoment^2 / (8*(1-normalHalfMoment^2)^2)

private theorem normal_inv_pos {σ w : ℝ} (hσ : 0 < σ) (hw : w ∈ Icc 0 1) :
    0 < normalInverseWidth σ w := div_pos (sqrt_pos.2 (normalVariance_pos hw)) hσ

private theorem normal_inv_cont (σ : ℝ) : Continuous (normalInverseWidth σ) := by
  unfold normalInverseWidth normalVariance
  fun_prop

private theorem normal_join_lt {μ σ w : ℝ} (hσ : 0 < σ) (hw : w ∈ Ioo (0 : ℝ) (1/2)) :
    normalJoin μ σ 0 < normalJoin μ σ w := by
  let H := 1-normalHalfMoment^2
  let z := 1-2*w
  have hh : 0 < H := by simpa [H,normalVariance] using normalVariance_pos (w := 0) (by norm_num)
  have hz : 0 < z := by dsimp [z]; linarith [hw.2]
  have hm : 0 < normalHalfMoment := sqrt_pos.2 (by positivity)
  have hv : 0 < normalVariance w := normalVariance_pos ⟨hw.1.le,hw.2.le.trans (by norm_num)⟩
  have hv' : H*z^2 < normalVariance w := by
    unfold normalVariance H z
    linarith [mul_pos hw.1 (sub_pos.mpr (hw.2.trans (by norm_num : (1/2 : ℝ) < 1)))]
  have h := sqrt_lt_sqrt (by positivity : 0 ≤ H*z^2) hv'
  rw [sqrt_mul hh.le,sqrt_sq hz.le] at h
  have he : normalInverseWidth σ 0 = sqrt H/σ := by simp [normalInverseWidth,normalVariance,H]
  unfold normalJoin
  rw [he]
  simp only [mul_zero,sub_zero,mul_one]
  apply sub_lt_sub_left
  change normalHalfMoment*z/(sqrt (normalVariance w)/σ) < normalHalfMoment/(sqrt H/σ)
  apply (div_lt_div_iff₀ (div_pos (sqrt_pos.2 hv) hσ) (div_pos (sqrt_pos.2 hh) hσ)).mpr
  rw [← mul_div_assoc,← mul_div_assoc]
  apply div_lt_div_of_pos_right _ hσ
  convert mul_lt_mul_of_pos_left h hm using 1
  ring

private theorem contact_square (μ σ : ℝ) (hσ : 0 < σ) :
    Tendsto (fun w : ℝ ↦ ((normalJoin μ σ w-normalJoin μ σ 0) *
      normalInverseWidth σ w/w)^2) (𝓝[Ioo 0 1] 0) (𝓝 (2*normalContactPenalty)) := by
  let L := 𝓝[Ioo (0 : ℝ) 1] 0
  have hw : Tendsto id L (𝓝 0) := nhdsWithin_le_nhds
  have hmem : ∀ᶠ w in L, w ∈ Ioo 0 1 := self_mem_nhdsWithin
  have hz : normalJoin μ σ 0 = μ-TwoPieceNormal.halfMean*
      (σ/sqrt (1-TwoPieceNormal.halfMean^2)) := by
    unfold normalJoin normalInverseWidth normalVariance
    simp [normalHalfMoment,TwoPieceNormal.halfMean,div_div_eq_mul_div,mul_comm]
    ring
  have h := (TwoPieceNormal.heldMeanSd_rightContact μ hσ).const_mul 2
  change Tendsto _ L (𝓝 (2*normalContactPenalty)) at h
  apply h.congr'
  filter_upwards [hmem,hw.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1/2))] with w hm ht
  have hU := normal_inv_pos hσ ⟨hm.1.le,hm.2.le⟩
  have hp := normal_join_lt (μ := μ) hσ ⟨hm.1,ht⟩
  have he : TwoPieceNormal.residual μ w (sqrt (TwoPieceNormal.varianceFraction w)/σ)
      (μ-TwoPieceNormal.halfMean*(σ/sqrt (1-TwoPieceNormal.halfMean^2))) =
      (normalJoin μ σ 0-normalJoin μ σ w)*normalInverseWidth σ w := by
    rw [← hz]
    unfold TwoPieceNormal.residual normalJoin
    have hh : sqrt (TwoPieceNormal.varianceFraction w)/σ = normalInverseWidth σ w := rfl
    rw [hh]
    change (_-μ)*normalInverseWidth σ w + normalHalfMoment*(1-2*w) = _
    field_simp [hU.ne']
    ring
  simp only [he,ite_eq_left (mul_neg_of_neg_of_pos (sub_neg.mpr hp) hU),div_pow]
  field_simp [hm.1.ne']
  ring

private theorem joint_join_normal {ι : Type*} {l : Filter ι} (μ σ : ℝ) {q w : ι → ℝ} {a : ℝ}
    (hσ : 0 < σ) (ha : a ∈ Icc 0 1) (hq : Tendsto q l atTop) (hw : Tendsto w l (𝓝 a)) :
    Tendsto (fun t ↦ SS3HeldMomentsShape.join μ (q t) σ (w t)) l (𝓝 (normalJoin μ σ a)) := by
  have hA := heldSd_width_limit (σ := σ) hq hw
  have hM := (halfMoment_limit.comp hq).mul ((hw.const_mul 2).const_sub 1)
  have h := ((hM.div hA (normal_inv_pos hσ ha).ne')).const_sub μ
  apply h.congr'
  filter_upwards [hq.eventually_gt_atTop 0] with t ht
  change μ-(sqrt (q t)*halfMoment (q t)*(1-2*w t))/
    (sqrt (q t)*inverseWidth (q t) σ (w t)) = _
  rw [mul_assoc,mul_div_mul_left _ _ (sqrt_pos.2 ht).ne']
  rfl

/-- With both moments held, the Gaussian face is a joint limit at all
interior skew fractions. The width and location preserve their holds. -/
theorem normal_face {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ)
    {q w : ι → ℝ} {a : ℝ} (ha : a ∈ Ioo 0 1) (hq : Tendsto q l atTop) (hw : Tendsto w l (𝓝 a)) :
    Tendsto (fun t ↦ objective x μ (q t) σ (w t)) l
      (𝓝 (normalValue x a (normalJoin μ σ a) (normalInverseWidth σ a))) := by
  have ha' : a ∈ Icc 0 1 := ⟨ha.1.le,ha.2.le⟩
  apply (moving_normal_face x (normal_inv_pos hσ ha') ha hq
    (joint_join_normal μ σ hσ ha' hq hw) (heldSd_width_limit hq hw) hw).congr'
  filter_upwards [hq.eventually_gt_atTop 0] with t ht
  simp only [objective,mul_div_cancel_left₀ _ (sqrt_pos.2 ht).ne']


private theorem ordinary_eq (x : Fin n → ℝ) {q u c w : ℝ} (hq : 0 < q) (hu : 0 < u) :
    let A := sqrt q*u
    let r (i : Fin n) := (x i-c)*A
    value x q w (c,u) =
      exp (n*(log 2+TDist.logNormalizer q+log A) -
        ∑ i, (q+1)/2*log (1+(r i/side w (r i))^2/q)) := by
  intro A r
  unfold value logLik logPeak
  congr 1
  have hp : log A = log q/2+log u := by
    unfold A
    rw [log_mul (sqrt_pos.2 hq).ne' hu.ne',log_sqrt hq.le]
  rw [hp, ← Finset.mul_sum]
  simp only [add_assoc]
  congr 2
  apply Finset.sum_congr rfl
  intro i _
  unfold loss
  have hr : r i = ((x i-c)*u)*sqrt q := by unfold r A; ring
  have h : 0 < sqrt q := sqrt_pos.2 hq
  have hs : side w (r i) = side w ((x i-c)*u) := by
    unfold side
    rw [hr]
    simp only [mul_neg_iff,h.not_gt,h,and_false,and_true,false_or]
  rw [hs,hr,show (x i-c)*u*sqrt q/side w ((x i-c)*u) =
      (((x i-c)*u)/side w ((x i-c)*u))*sqrt q by ring,
    mul_pow,sq_sqrt hq.le,mul_div_cancel_right₀ _ hq.ne']

def rightNormalHalf (x : Fin n → ℝ) (μ σ : ℝ) : ℝ :=
  let c := normalJoin μ σ 0
  let A := normalInverseWidth σ 0
  if ∀ i, c ≤ x i then
    exp (n*(log 2-log (2*π)/2+log A) -
      ∑ i, (((x i-c)*A)^2/2 + if x i = c then normalContactPenalty else 0))
  else 0

private theorem rightNormalHalf_exp (x : Fin n → ℝ) (μ σ : ℝ)
    (hs : ∀ i, normalJoin μ σ 0 ≤ x i) :
    rightNormalHalf x μ σ =
      exp (n*(log 2-log (2*π)/2+log (normalInverseWidth σ 0)) -
        ∑ i, (((x i-normalJoin μ σ 0)*normalInverseWidth σ 0)^2/2 +
          if x i = normalJoin μ σ 0 then normalContactPenalty else 0)) := by
  rw [rightNormalHalf,ite_eq_left hs]

/-- The Gaussian half-corner has the forced contact penalty, uniformly
over the relative rates of the shape and skew limits. -/
theorem right_normal_half_upper {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ σ : ℝ)
    (hσ : 0 < σ) {q w : ι → ℝ} (hq : Tendsto q l atTop) (hw : Tendsto w l (𝓝[Ioo 0 1] 0)) :
    ∀ B > rightNormalHalf x μ σ, ∀ᶠ t in l, objective x μ (q t) σ (w t) < B := by
  intro B hB
  let z := normalJoin μ σ 0
  let c (t : ι) := SS3HeldMomentsShape.join μ (q t) σ (w t)
  let u (t : ι) := inverseWidth (q t) σ (w t)
  let A (t : ι) := sqrt (q t)*u t
  let a := normalInverseWidth σ 0
  let hw₀ := (tendsto_nhdsWithin_iff.mp hw).1
  let hw' := (tendsto_nhdsWithin_iff.mp hw).2
  have ha : 0 < a := normal_inv_pos hσ (by norm_num)
  have hA : Tendsto A l (𝓝 a) := heldSd_width_limit hq hw₀
  have hc : Tendsto c l (𝓝 z) := joint_join_normal μ σ hσ (by norm_num) hq hw₀
  by_cases hsup : ∀ i, z ≤ x i
  · let R (i : Fin n) (t : ι) :=
      if x i = z then ((normalJoin μ σ (w t)-z)*A t/w t)^2
      else (((x i-c t)*A t)/(1-w t))^2
    let Q (i : Fin n) : ℝ := if x i = z then 2*normalContactPenalty else ((x i-z)*a)^2
    have hN := (normal_inv_cont σ).continuousAt.tendsto.comp hw₀
    have hr : Tendsto (fun t ↦ A t/normalInverseWidth σ (w t)) l (𝓝 1) := by
      have h := hA.div hN ha.ne'
      rwa [div_self ha.ne'] at h
    have hW : Tendsto (fun t ↦ 1-w t) l (𝓝 1) := by
      simpa only [sub_zero] using hw₀.const_sub 1
    have hR (i : Fin n) : Tendsto (R i) l (𝓝 (Q i)) := by
      by_cases hi : x i = z
      · simp only [R,Q,hi,ite_true]
        have h := ((contact_square μ σ hσ).comp hw).mul (hr.pow 2)
        rw [one_pow,mul_one] at h
        apply h.congr'
        filter_upwards [hw'] with t hw
        have hn := normal_inv_pos hσ ⟨hw.1.le,hw.2.le⟩
        simp only [Function.comp_apply]
        unfold z
        field_simp [hw.1.ne',hn.ne']
      · simp only [R,Q,hi,ite_false]
        have h := ((((tendsto_const_nhds (x := x i)).sub hc).mul hA).div hW one_ne_zero).pow 2
        rwa [div_one] at h
    have hK (i : Fin n) := kernel_limit (hR i) hq (.of_forall fun t ↦ by unfold R; split <;> positivity)
    have hP := ((((normalizer_limit.comp hq).const_add (log 2)).add
      ((continuousAt_log ha.ne').tendsto.comp hA)).const_mul (n : ℝ))
    have ht := continuous_exp.continuousAt.tendsto.comp (hP.sub (tendsto_finsetSum Finset.univ fun i _ ↦ hK i))
    have hlim : exp (n*(log 2 + -(log (2*π)/2)+log a) - ∑ i, Q i/2) = rightNormalHalf x μ σ := by
      rw [rightNormalHalf_exp x μ σ hsup]
      rw [show log 2 + -(log (2*π)/2) = log 2-log (2*π)/2 by ring]
      congr 2
      apply Finset.sum_congr rfl
      intro i _
      by_cases hi : x i = z
      · simp [Q,hi,z,normalContactPenalty]
      · simp [Q,hi,z,a]
    rw [hlim] at ht
    have hsign : ∀ᶠ t in l, ∀ i : Fin n, x i ≠ z → c t < x i := by
      rw [eventually_all]
      intro i
      by_cases hi : x i = z
      · exact .of_forall fun _ h ↦ (h hi).elim
      · exact (hc.eventually (gt_mem_nhds (lt_of_le_of_ne (hsup i) (Ne.symm hi)))).mono fun _ h _ ↦ h
    filter_upwards [ht.eventually (gt_mem_nhds hB),hq.eventually_gt_atTop 2,hw',
      hw₀.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1/2)),hsign] with t hlt hq hw hw₁ hsign
    apply lt_of_le_of_lt _ hlt
    have hu : 0 < u t := div_pos
      (sqrt_pos.2 (varianceFraction_pos hq ⟨hw.1.le,hw.2.le⟩)) hσ
    have hq₀ : 0 < q t := by linarith
    have hpos : 0 < A t := mul_pos (sqrt_pos.2 hq₀) hu
    change value x (q t) (w t) (c t,u t) ≤ _
    rw [ordinary_eq x hq₀ hu]
    apply exp_le_exp.mpr
    apply sub_le_sub_left
    apply Finset.sum_le_sum
    intro i _
    apply mul_le_mul_of_nonneg_left _ (by linarith)
    apply log_le_log (by unfold R; split <;> positivity)
    apply add_le_add_right
    apply div_le_div_of_nonneg_right _ hq₀.le
    change R i t ≤ (((x i-c t)*A t)/side (w t) ((x i-c t)*A t))^2
    by_cases hi : x i = z
    · have hn : z < normalJoin μ σ (w t) := normal_join_lt hσ ⟨hw.1,hw₁⟩
      have hh : normalJoin μ σ (w t) ≤ c t := right_join_ge_normal μ hq hσ ⟨hw.1.le,hw₁.le⟩
      have hp : (x i-c t)*A t < 0 := mul_neg_of_neg_of_pos (sub_neg.mpr (hi ▸ hn.trans_le hh)) hpos
      have hR : 0 ≤ (normalJoin μ σ (w t)-z)*A t/w t :=
        div_nonneg (mul_nonneg (sub_nonneg.mpr hn.le) hpos.le) hw.1.le
      have hp' : (z-c t)*A t < 0 := by rwa [hi] at hp
      simp only [R,hi,ite_true,side,ite_eq_left hp']
      rw [show (z-c t)*A t/w t = -((c t-z)*A t/w t) by ring,neg_sq]
      exact pow_le_pow_left₀ hR (div_le_div_of_nonneg_right
        (mul_le_mul_of_nonneg_right (sub_le_sub_right hh _) hpos.le) hw.1.le) 2
    · have hp := mul_pos (sub_pos.mpr (hsign i hi)) hpos
      simp only [R,hi,ite_false,side,ite_eq_right hp.not_gt,le_rfl]
  · rw [rightNormalHalf,ite_eq_right hsup] at hB
    push Not at hsup
    have hs : Tendsto (fun t ↦ 1/A t) l (𝓝 (1/a)) :=
      (tendsto_const_nhds (x := (1 : ℝ))).div hA ha.ne'
    have hW : Tendsto (fun t ↦ (1/A t)*(1-w t)) l (𝓝 (1/a)) := by
      have h := hs.mul (hw₀.const_sub 1)
      rwa [sub_zero,mul_one] at h
    have h := (SS3VariableHalf.right_half_envelope x (one_div_pos.mpr ha) hc hs
      (hq.eventually_gt_atTop 2) hw
      ((SS3VariableHalf.broad_profiles x (one_div_pos.mpr ha) hc hW).2 hq)).2.2 hsup
    have ht := h.eventually (gt_mem_nhds hB)
    filter_upwards [ht,hq.eventually_gt_atTop 2,hw'] with t ht hq hw
    have hu : 0 < u t := div_pos (sqrt_pos.2 (varianceFraction_pos hq ⟨hw.1.le,hw.2.le⟩)) hσ
    have hq₀ : 0 < q t := by linarith
    unfold SS3HeldSkew.objective SS3HeldSkew.denominatorInverse at ht
    have hp : 1/(sqrt (q t)*(1/A t)) = u t := by
      unfold A
      field_simp [(sqrt_pos.2 hq₀).ne',hu.ne']
    rw [hp] at ht
    exact ht


def ordinaryWidth (q σ w : ℝ) : ℝ :=
  1/(sqrt q*inverseWidth q σ w)

def rightFiniteHalf (x : Fin n → ℝ) (μ q σ : ℝ) : ℝ :=
  let z := SS3HeldMomentsShape.join μ q σ 0
  if ∀ i, z ≤ x i then SS3VariableHalf.broad x z (ordinaryWidth q σ 0) q else 0

private theorem finite_joint {ι : Type*} {l : Filter ι} (μ σ : ℝ) {q w : ι → ℝ} {b a : ℝ}
    (hσ : 0 < σ) (hb : 2 < b) (ha : a ∈ Icc 0 1) (hq : Tendsto q l (𝓝 b)) (hw : Tendsto w l (𝓝 a)) :
    Tendsto (fun t ↦ SS3HeldMomentsShape.join μ (q t) σ (w t)) l
      (𝓝 (SS3HeldMomentsShape.join μ b σ a)) ∧
    Tendsto (fun t ↦ ordinaryWidth (q t) σ (w t)) l (𝓝 (ordinaryWidth b σ a)) := by
  have hM := ((SS3Collapse.halfMoment_continuousAt (by linarith : 1 < b)).tendsto.comp hq)
  have hD := hq.sub_const 2
  have hR := (tendsto_const_nhds (x := (1 : ℝ))).div hD (sub_pos.mpr hb).ne'
  have hZ := (hw.const_mul 2).const_sub 1
  have hV := ((hR.sub (hM.pow 2)).mul (hZ.pow 2)).add
    ((hw.mul (hw.const_sub 1)).div hD (sub_pos.mpr hb).ne')
  have hU : Tendsto (fun t ↦ inverseWidth (q t) σ (w t)) l (𝓝 (inverseWidth b σ a)) :=
    hV.sqrt.div_const σ
  have hu : 0 < inverseWidth b σ a := div_pos (sqrt_pos.2 (varianceFraction_pos hb ha)) hσ
  exact ⟨((hM.mul hZ).div hU hu.ne').const_sub μ,
    (tendsto_const_nhds (x := (1 : ℝ))).div (hq.sqrt.mul hU)
      (mul_pos (sqrt_pos.2 (by linarith)) hu).ne'⟩

private theorem half_eq (x : Fin n → ℝ) (μ q σ w : ℝ) (hq : 2 < q) (hσ : 0 < σ)
    (hw : w ∈ Ioo 0 1) :
    SS3HeldSkew.objective x w (SS3HeldMomentsShape.join μ q σ w,ordinaryWidth q σ w,q) =
      objective x μ q σ w := by
  have hu := div_pos (sqrt_pos.2 (varianceFraction_pos hq ⟨hw.1.le,hw.2.le⟩)) hσ
  unfold objective SS3HeldSkew.objective SS3HeldSkew.denominatorInverse ordinaryWidth
  congr 2
  field_simp [hu.ne',(sqrt_pos.2 (by linarith : 0 < q)).ne']

/-- At finite limiting shape, full contact height bounds the joint
held-moment half face. Unsupported data give zero. -/
theorem right_finite_half_upper {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ σ : ℝ)
    (hσ : 0 < σ) {q w : ι → ℝ} {b : ℝ} (hb : 2 < b) (hq : Tendsto q l (𝓝 b))
    (hw : Tendsto w l (𝓝[Ioo 0 1] 0)) :
    ∀ B > rightFiniteHalf x μ b σ, ∀ᶠ t in l, objective x μ (q t) σ (w t) < B := by
  intro B hB
  let c := fun t ↦ SS3HeldMomentsShape.join μ (q t) σ (w t)
  let z := SS3HeldMomentsShape.join μ b σ 0
  let a := ordinaryWidth b σ 0
  let u := fun t ↦ ordinaryWidth (q t) σ (w t)
  have hw₀ := (tendsto_nhdsWithin_iff.mp hw).1
  have hw' := (tendsto_nhdsWithin_iff.mp hw).2
  obtain ⟨hc,hu⟩ := finite_joint μ σ hσ hb (by norm_num) hq hw₀
  have hq' := hq.eventually (lt_mem_nhds hb)
  have ha : 0 < a := one_div_pos.mpr (mul_pos (sqrt_pos.2 (by linarith))
    (div_pos (sqrt_pos.2 (varianceFraction_pos hb (by norm_num))) hσ))
  have hR : Tendsto (fun t ↦ u t*(1-w t)) l (𝓝 a) := by
    have h := hu.mul (hw₀.const_sub 1)
    rwa [sub_zero,mul_one] at h
  have hB' := (SS3VariableHalf.broad_profiles x ha hc hR).1 b (by linarith) hq
  have h := SS3VariableHalf.right_half_envelope x ha hc hu hq' hw hB'
  have hg : ∀ᶠ t in l, SS3HeldSkew.objective x (w t) (c t,u t,q t) < B := by
    by_cases hsup : ∀ i, z ≤ x i
    · rw [rightFiniteHalf,ite_eq_left hsup] at hB
      exact h.1 B hB
    · rw [rightFiniteHalf,ite_eq_right hsup] at hB
      push Not at hsup
      exact (h.2.2 hsup).eventually (gt_mem_nhds hB)
  filter_upwards [hg,hq',hw'] with t hg hq hw
  rwa [half_eq x μ _ σ _ hq hσ hw] at hg

private theorem normal_profile_eq (x : Fin n → ℝ) (μ σ w : ℝ)
    (hσ : 0 < σ) (hw : w ∈ Ioo 0 1) :
    normalValue x w (normalJoin μ σ w) (normalInverseWidth σ w) =
      exp (TwoPiece2Normal.heldMeanSd x μ σ w) := by
  let A := normalInverseWidth σ w
  have ha : 0 < A := normal_inv_pos hσ ⟨hw.1.le,hw.2.le⟩
  have hm : 0 < normalHalfMoment := sqrt_pos.2 (by positivity)
  have hP : log normalHalfMoment = log 2-log (2*π)/2 := by
    unfold normalHalfMoment
    rw [log_sqrt (by positivity),log_div two_ne_zero pi_ne_zero,log_mul two_ne_zero pi_ne_zero]
    ring
  have he (i : Fin n) : TwoPieceNormal.residual μ w A (x i) = (x i-normalJoin μ σ w)*A := by
    unfold TwoPieceNormal.residual normalJoin
    change (x i-μ)*A+normalHalfMoment*(1-2*w) =
      (x i-(μ-normalHalfMoment*(1-2*w)/A))*A
    field_simp [ha.ne']
    ring
  unfold normalValue TwoPiece2Normal.heldMeanSd TwoPieceNormal.heldMeanSkew
  change exp _ = exp (n*log (normalHalfMoment*A) -
    ∑ i, (TwoPieceNormal.residual μ w A (x i))^2 /
      (2*(if TwoPieceNormal.residual μ w A (x i) < 0 then w else 1-w)^2))
  rw [log_mul hm.ne' ha.ne',hP,Finset.mul_sum]
  congr 2
  apply Finset.sum_congr rfl
  intro i _
  rw [he]
  unfold side
  rw [div_pow]
  ring

private theorem normal_right_reach (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ) {M : ℝ}
    (hM : ∀ q w, 2 < q → w ∈ Ioo 0 1 → objective x μ q σ w ≤ M) :
    rightNormalHalf x μ σ ≤ M := by
  let L := 𝓝[Ioo (0 : ℝ) 1] 0
  have : L.NeBot := mem_closure_iff_nhdsWithin_neBot.mp
    (by rw [closure_Ioo zero_ne_one]; norm_num)
  have hmem : ∀ᶠ w in L, w ∈ Ioo 0 1 := self_mem_nhdsWithin
  have hm (w : ℝ) (hw : w ∈ Ioo 0 1) :
      exp (TwoPiece2Normal.heldMeanSd x μ σ w) ≤ M := by
    rw [← normal_profile_eq x μ σ w hσ hw]
    exact le_of_tendsto (normal_face x μ σ hσ hw tendsto_id (w := fun _ ↦ w) tendsto_const_nhds)
      ((eventually_gt_atTop 2).mono fun q hq ↦ hM q w hq hw)
  let a := normalInverseWidth σ 0
  let z := normalJoin μ σ 0
  by_cases hsup : ∀ i, z ≤ x i
  · have h := (TwoPiece2Normal.heldMeanSd_halfTraces x μ hσ false).1
    have hA : 0 < a := normal_inv_pos hσ (by norm_num)
    have hP : log normalHalfMoment = log 2-log (2*π)/2 := by
      unfold normalHalfMoment
      rw [log_sqrt (by positivity),log_div two_ne_zero pi_ne_zero,log_mul two_ne_zero pi_ne_zero]
      ring
    have hEq : σ/sqrt (1-TwoPieceNormal.halfMean^2) = 1/a := by
      simp [a,normalInverseWidth,normalVariance,normalHalfMoment,TwoPieceNormal.halfMean,one_div]
    have hz : μ-TwoPieceNormal.halfMean*(σ/sqrt (1-TwoPieceNormal.halfMean^2)) = z := by
      rw [hEq]
      change μ-normalHalfMoment*(1/a) = μ-normalHalfMoment*(1-2*0)/a
      ring
    have hLog : TwoPieceNormal.halfLogLik x z (1/a) -
        ((Finset.univ.filter fun i ↦ x i = z).card : ℝ)*normalContactPenalty =
        n*(log 2-log (2*π)/2+log a) -
          ∑ i, (((x i-z)*a)^2/2 + if x i = z then normalContactPenalty else 0) := by
      unfold TwoPieceNormal.halfLogLik TwoPieceNormal.endpointSquares
      rw [one_div,div_inv_eq_mul,log_mul (show TwoPieceNormal.halfMean ≠ 0 from (sqrt_pos.2 (by positivity)).ne')
        hA.ne',show log TwoPieceNormal.halfMean = log normalHalfMoment from rfl,hP]
      rw [Finset.sum_add_distrib,show (∑ i, if x i = z then normalContactPenalty else 0) =
        ((Finset.univ.filter fun i ↦ x i = z).card : ℝ)*normalContactPenalty by
          simp [Finset.sum_ite,nsmul_eq_mul]]
      rw [show (∑ i, ((x i-z)*a)^2/2) = (∑ i, (x i-z)^2) / (2*(1/a)^2) by
        simp_rw [mul_pow, mul_div_assoc]
        rw [← Finset.sum_mul]
        field_simp [hA.ne']]
      ring
    change (∀ i, μ-TwoPieceNormal.halfMean*(σ/sqrt (1-TwoPieceNormal.halfMean^2)) ≤ x i) →
      Tendsto (TwoPiece2Normal.heldMeanSd x μ σ) L (𝓝
        (TwoPieceNormal.halfLogLik x (μ-TwoPieceNormal.halfMean*(σ/sqrt (1-TwoPieceNormal.halfMean^2)))
          (σ/sqrt (1-TwoPieceNormal.halfMean^2)) -
          ((Finset.univ.filter fun i ↦ x i = μ-TwoPieceNormal.halfMean*
            (σ/sqrt (1-TwoPieceNormal.halfMean^2))).card : ℝ)*normalContactPenalty)) at h
    rw [hz,hEq] at h
    have ht := continuous_exp.continuousAt.tendsto.comp (h hsup)
    change Tendsto _ L (𝓝 (exp (TwoPieceNormal.halfLogLik x z (1/a) -
      ((Finset.univ.filter fun i ↦ x i = z).card : ℝ)*normalContactPenalty))) at ht
    rw [hLog, ← rightNormalHalf_exp x μ σ hsup] at ht
    exact le_of_tendsto ht (hmem.mono fun w hw ↦ hm w hw)
  · rw [rightNormalHalf,ite_eq_right hsup]
    exact (exp_pos _).le.trans (hM 3 (1/2) (by norm_num) (by norm_num))


private theorem finite_right_reach (x : Fin n → ℝ) (μ b σ : ℝ) (hσ : 0 < σ) (hb : 2 < b) {M : ℝ}
    (hM : ∀ q w, 2 < q → w ∈ Ioo 0 1 → objective x μ q σ w ≤ M) :
    rightFiniteHalf x μ b σ ≤ M := by
  let z (r : ℝ) := SS3HeldMomentsShape.join μ r σ 0
  let s (r : ℝ) := ordinaryWidth r σ 0
  let F (r : ℝ) := SS3VariableHalf.broad x (z r) (s r) r
  have h_a (r : ℝ) (hr : 2 < r) : 0 < s r :=
    one_div_pos.mpr (mul_pos (sqrt_pos.2 (by linarith))
      (div_pos (sqrt_pos.2 (varianceFraction_pos hr (by norm_num))) hσ))
  by_cases hsup : ∀ i, z b ≤ x i
  · rw [rightFiniteHalf,ite_eq_left hsup]
    have hq : Tendsto id (𝓝[>] b) (𝓝 b) := nhdsWithin_le_nhds
    obtain ⟨hZ,hS⟩ := finite_joint μ σ hσ hb (by norm_num) hq
      (w := fun _ ↦ 0) tendsto_const_nhds
    have hF := (SS3VariableHalf.broad_profiles x (h_a b hb) hZ hS).1 b (by linarith) hq
    apply le_of_tendsto hF
    have hmem : ∀ᶠ r in 𝓝[>] b, r ∈ Ioi b := self_mem_nhdsWithin
    filter_upwards [hmem] with r hr
    have hr' : 2 < r := hb.trans hr
    have hjoin : z r < z b := right_half_join_strictAnti μ hσ hb hr' hr
    let L := 𝓝[Ioo (0 : ℝ) 1] 0
    have : L.NeBot := mem_closure_iff_nhdsWithin_neBot.mp
      (by rw [closure_Ioo zero_ne_one]; norm_num)
    have hw : Tendsto id L (𝓝 0) := nhdsWithin_le_nhds
    have hmem' : ∀ᶠ w in L, w ∈ Ioo 0 1 := self_mem_nhdsWithin
    obtain ⟨hC,hW⟩ := finite_joint μ σ hσ hr' (by norm_num) (q := fun _ ↦ r) tendsto_const_nhds hw
    have hW' : Tendsto (fun w ↦ ordinaryWidth r σ w*(1-w)) L (𝓝 (s r)) := by
      have h := hW.mul (hw.const_sub 1)
      rwa [sub_zero,mul_one] at h
    have hB := (SS3VariableHalf.broad_profiles x (h_a r hr') hC hW').1 r (by linarith) tendsto_const_nhds
    have h := (SS3VariableHalf.right_half_envelope x (h_a r hr') hC hW (.of_forall fun _ ↦ hr')
      (w := id) tendsto_id hB).2.1
    have hsupport : ∀ᶠ w in L, ∀ i, SS3HeldMomentsShape.join μ r σ w ≤ x i := by
      rw [eventually_all]
      intro i
      exact (hC.eventually (gt_mem_nhds (hjoin.trans_le (hsup i)))).mono fun _ h ↦ h.le
    apply le_of_tendsto (h hsupport)
    filter_upwards [hmem'] with w hw
    simp only [id_eq]
    rw [half_eq x μ r σ w hr' hσ hw]
    exact hM r w hr' hw
  · rw [rightFiniteHalf,ite_eq_right hsup]
    exact (exp_pos _).le.trans (hM 3 (1/2) (by norm_num) (by norm_num))

def halfFace (x : Fin n → ℝ) (μ σ : ℝ) (b : Option ℝ) (left : Bool) : ℝ :=
  let y := if left then fun i ↦ -x i else x
  let m := if left then -μ else μ
  match b with
  | none => rightNormalHalf y m σ
  | some b => rightFiniteHalf y m b σ

/-- The two held-moment half collars use full contact at finite shape
and the penalized height at normal shape. -/
theorem half_upper {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ)
    {q w : ι → ℝ} {b : Option ℝ} (hb : ∀ v, b = some v → 2 < v)
    (hq : SS3VariableHalf.shapeLimit q l b) (left : Bool)
    (hw : Tendsto w l (𝓝[Ioo 0 1] (if left then 1 else 0))) :
    ∀ B > halfFace x μ σ b left, ∀ᶠ t in l, objective x μ (q t) σ (w t) < B := by
  have right (y : Fin n → ℝ) (m : ℝ) {w : ι → ℝ} (hw : Tendsto w l (𝓝[Ioo 0 1] 0)) :
      ∀ B > halfFace y m σ b false, ∀ᶠ t in l, objective y m (q t) σ (w t) < B := by
    cases b with
    | none => exact right_normal_half_upper y m σ hσ hq hw
    | some b => exact right_finite_half_upper y m σ hσ (hb b rfl) hq.2 hw
  cases left
  · exact right x μ hw
  · intro B hB
    have ht := right (fun i ↦ -x i) (-μ) (SS3VariableHalf.reflect_filter hw) B hB
    exact ht.mono fun t ht ↦ by rwa [SS3HeldMomentsShape.reflect] at ht

def domain : Set (ℝ × ℝ) := Ioi 2 ×ˢ Ioo 0 1

def objectiveChart (x : Fin n → ℝ) (μ σ : ℝ) (p : ℝ × ℝ) : ℝ := objective x μ p.1 σ p.2

def boundaryValue (x : Fin n → ℝ) (μ σ B : ℝ) : Prop :=
  B = 0 ∨ (∃ w ∈ Ioo 0 1, B = normalValue x w (normalJoin μ σ w) (normalInverseWidth σ w)) ∨
    (∃ b : Option ℝ, (∀ q, b = some q → 2 < q) ∧ ∃ left, B = halfFace x μ σ b left) ∨
    (TDist.exponent x μ 2 = 0 ∧ ∃ w ∈ Icc 0 1, B = SS3Collapse.heldMeanHeight x μ 2 w)

private theorem continuous_objective (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ) :
    ContinuousOn (objectiveChart x μ σ) domain := by
  intro p hp
  have hq : 2 < p.1 := hp.1
  have hw : p.2 ∈ Ioo (0 : ℝ) 1 := hp.2
  have hW : DifferentiableAt ℝ (fun p : ℝ × ℝ ↦ p.2) p := differentiableAt_snd
  have hQ : DifferentiableAt ℝ (fun p : ℝ × ℝ ↦ p.1) p := differentiableAt_fst
  have hU := SS3VariableShape.inverseWidth_differentiableAt (σ := σ) hQ hW hq ⟨hw.1.le,hw.2.le⟩
  have hu : 0 < inverseWidth p.1 σ p.2 :=
    div_pos (sqrt_pos.2 (varianceFraction_pos hq ⟨hw.1.le,hw.2.le⟩)) hσ
  have hZ := (hW.const_mul 2).const_sub (1 : ℝ)
  have hM := (SS3VariableShape.halfMoment_differentiableAt (by linarith : 1 < p.1)).comp p hQ
  have hC : DifferentiableAt ℝ (fun p : ℝ × ℝ ↦ SS3HeldMomentsShape.join μ p.1 σ p.2) p := by
    unfold SS3HeldMomentsShape.join
    simp only [div_eq_mul_inv]
    exact ((hM.mul hZ).mul (hU.inv hu.ne')).const_sub μ
  exact (SS3VariableShape.value_differentiableAt x hQ hC hU hW
    (by linarith) hu hw).continuousAt.continuousWithinAt

private theorem closed_skew {w : ℕ → ℝ} {a : EReal}
    (hw : Tendsto (fun j ↦ (w j : EReal)) atTop (𝓝 a))
    (hmem : ∀ᶠ j in atTop, w j ∈ Ioo 0 1) :
    ∃ b ∈ Icc (0 : ℝ) 1, Tendsto w atTop (𝓝 b) := by
  cases a using EReal.rec with
  | bot =>
    obtain ⟨j,hj,hbad⟩ := (hmem.and
      ((EReal.tendsto_coe_nhds_bot_iff.mp hw).eventually_le_atBot 0)).exists
    exact (hj.1.not_ge hbad).elim
  | top =>
    obtain ⟨j,hj,hbad⟩ := (hmem.and
      ((EReal.tendsto_coe_nhds_top_iff.mp hw).eventually_ge_atTop 1)).exists
    exact (hj.2.not_ge hbad).elim
  | coe b =>
    have hb := EReal.tendsto_coe.mp hw
    exact ⟨b,⟨ge_of_tendsto hb (hmem.mono fun _ h ↦ h.1.le),
      le_of_tendsto hb (hmem.mono fun _ h ↦ h.2.le)⟩,hb⟩

/-- Every feasible sequence has an interior convergent subsequence
or a subsequence bounded by one of the admitted boundary heights. -/
theorem exhausts (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ)
    (he : 0 ≤ TDist.exponent x μ 2) :
    SS3Sequence.Exhausts domain (objectiveChart x μ σ) (boundaryValue x μ σ) := by
  intro p hp
  let f : ℕ → EReal × EReal := fun j ↦ ((p j).1,(p j).2)
  obtain ⟨z,φ,hφ,hf⟩ := CompactSpace.tendsto_subseq f
  let q := fun j ↦ (p (φ j)).1
  let w := fun j ↦ (p (φ j)).2
  have hQ : ∀ᶠ j in atTop, 2 < q j := .of_forall fun j ↦ (hp (φ j)).1
  have hW : ∀ᶠ j in atTop, w j ∈ Ioo 0 1 := .of_forall fun j ↦ (hp (φ j)).2
  have hq : Tendsto (fun j ↦ (q j : EReal)) atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp hf
  have hw : Tendsto (fun j ↦ (w j : EReal)) atTop (𝓝 z.2) := (continuous_snd.tendsto z).comp hf
  obtain ⟨a,ha,hw'⟩ := closed_skew hw hW
  refine ⟨φ,hφ,?_⟩
  have hh (b : Option ℝ) (hb : ∀ v, b = some v → 2 < v) (hql : SS3VariableHalf.shapeLimit q atTop b)
      (left : Bool) (h : a = (if left then 1 else 0)) :
      ∃ B, boundaryValue x μ σ B ∧ ∀ A > B, ∀ᶠ j in atTop, objectiveChart x μ σ (p (φ j)) < A :=
    ⟨_,.inr (.inr (.inl ⟨b,hb,left,rfl⟩)),
        half_upper x μ σ hσ hb hql left (tendsto_nhdsWithin_iff.mpr ⟨h ▸ hw',hW⟩)⟩
  generalize z.1 = zq at hq
  cases zq using EReal.rec with
  | bot =>
    obtain ⟨j,hj,hbad⟩ := (hQ.and ((EReal.tendsto_coe_nhds_bot_iff.mp hq).eventually_le_atBot 2)).exists
    exact (hj.not_ge hbad).elim
  | top =>
    have hq' := EReal.tendsto_coe_nhds_top_iff.mp hq
    have hnone (v : ℝ) (hv : (none : Option ℝ) = some v) : 2 < v := by cases hv
    rcases eq_endpoints_or_mem_Ioo_of_mem_Icc ha with h | h | h
    · exact .inr (hh none hnone hq' false h)
    · exact .inr (hh none hnone hq' true h)
    · have hN := normal_face x μ σ hσ h hq' hw'
      exact .inr ⟨_,.inr (.inl ⟨a,h,rfl⟩),fun A hA ↦ hN.eventually (gt_mem_nhds hA)⟩
  | coe b =>
    have hb := EReal.tendsto_coe.mp hq
    have hb' := ge_of_tendsto hb (hQ.mono fun _ ht ↦ ht.le)
    rcases hb'.eq_or_lt with hEq | hb₀
    · subst b
      have h := SS3LowerShape.heldMean_lower_shape x μ hσ ha
        (tendsto_nhdsWithin_iff.mpr ⟨hb,hQ⟩) hw' hW
      rcases he.eq_or_lt with he | he
      · exact .inr ⟨_,.inr (.inr (.inr ⟨he.symm,a,ha,rfl⟩)),
          fun A hA ↦ (h.2.1 he.symm).eventually (gt_mem_nhds hA)⟩
      · exact .inr ⟨0,.inl rfl,fun A hA ↦ (h.1 he).eventually (gt_mem_nhds hA)⟩
    · have hsome (v : ℝ) (hv : some b = some v) : 2 < v := Option.some.inj hv ▸ hb₀
      rcases eq_endpoints_or_mem_Ioo_of_mem_Icc ha with h | h | h
      · exact .inr (hh (some b) hsome ⟨hb₀.le,hb⟩ false h)
      · exact .inr (hh (some b) hsome ⟨hb₀.le,hb⟩ true h)
      · exact .inl ⟨(b,a),⟨hb₀,h⟩,hb.prodMk_nhds hw'⟩


private theorem boundary_trace (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ) {B M : ℝ}
    (hb : boundaryValue x μ σ B) (hM : ∀ p ∈ domain, objectiveChart x μ σ p ≤ M) : B ≤ M := by
  have hm (q w : ℝ) (hq : 2 < q) (hw : w ∈ Ioo 0 1) : objective x μ q σ w ≤ M :=
    hM (q,w) ⟨hq,hw⟩
  rcases hb with rfl | ⟨w,hw,rfl⟩ | ⟨b,hb,left,rfl⟩ | ⟨he,w,hw,rfl⟩
  · exact (exp_pos _).le.trans (hm 3 (1/2) (by norm_num) (by norm_num))
  · exact le_of_tendsto (normal_face x μ σ hσ hw tendsto_id (w := fun _ : ℝ ↦ w) tendsto_const_nhds)
      ((eventually_gt_atTop 2).mono fun q hq ↦ hm q w hq hw)
  · have hright (y : Fin n → ℝ) (m : ℝ)
        (h : ∀ q w, 2 < q → w ∈ Ioo 0 1 → objective y m q σ w ≤ M) :
        halfFace y m σ b false ≤ M := by
      cases b with
      | none => exact normal_right_reach y m σ hσ h
      | some q => exact finite_right_reach y m q σ hσ (hb q rfl) h
    cases left
    · exact hright x μ hm
    · apply hright (fun i ↦ -x i) (-μ)
      intro q w hq hw
      have h := hm q (1-w) hq ⟨sub_pos.mpr hw.2,sub_lt_self _ hw.1⟩
      rw [← SS3HeldMomentsShape.reflect,sub_sub_cancel] at h
      exact h
  · let D := Ioo (0 : ℝ) (1/4)
    let l := 𝓝[D] (0 : ℝ)
    have hl : l.NeBot := mem_closure_iff_nhdsWithin_neBot.mp
      (by change (0 : ℝ) ∈ closure (Ioo 0 (1/4))
          rw [closure_Ioo (by norm_num : (0 : ℝ) ≠ 1/4)]
          norm_num)
    have ht : ∀ᶠ t in l, t ∈ D := self_mem_nhdsWithin
    have h0 : Tendsto (fun t : ℝ ↦ t) l (𝓝 0) := nhdsWithin_le_nhds
    let skew (t : ℝ) := (1-2*t)*w+t
    have hs : Tendsto skew l (𝓝 w) := by
      have hC : Continuous skew := by unfold skew; fun_prop
      have h := hC.continuousAt.tendsto.comp h0
      have he : skew 0 = w := by simp [skew]
      rw [he] at h
      exact h
    have hs' : ∀ᶠ t in l, skew t ∈ Ioo 0 1 := by
      filter_upwards [ht] with t ht
      have h₀ : 0 < t := ht.1
      have h₁ : t < 1/4 := ht.2
      unfold skew
      constructor
      · exact add_pos_of_nonneg_of_pos (mul_nonneg (by linarith) hw.1) h₀
      · have hh := mul_le_mul_of_nonneg_left hw.2 (show 0 ≤ 1-2*t by linarith)
        linarith
    let q (t : ℝ) := 2+t
    have hqc : Tendsto q l (𝓝 2) := by simpa only [add_zero] using h0.const_add 2
    have hqp : ∀ᶠ t in l, 2 < q t := ht.mono fun t ht ↦ lt_add_of_pos_right _ ht.1
    have hq : Tendsto q l (𝓝[>] 2) := tendsto_nhdsWithin_iff.mpr ⟨hqc,hqp⟩
    have h := (SS3LowerShape.heldMean_lower_shape x μ hσ hw hq hs hs').2.1 he
    exact le_of_tendsto h ((hqp.and hs').mono fun t h ↦ hm (q t) (skew t) h.1 h.2)

private theorem negative_unbounded (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ)
    (he : TDist.exponent x μ 2 < 0) : ¬ BddAbove (objectiveChart x μ σ '' domain) := by
  have hw : (1/2 : ℝ) ∈ Ioo 0 1 := by norm_num
  have ha : (1/2 : ℝ) ∈ Icc 0 1 := ⟨hw.1.le,hw.2.le⟩
  have h := (SS3LowerShape.heldMean_lower_shape x μ hσ ha (q := id)
    (w := fun _ : ℝ ↦ 1/2) tendsto_id tendsto_const_nhds (.of_forall fun _ ↦ hw)).2.2 he hw
  rintro ⟨B,hB⟩
  have hQ : ∀ᶠ q in 𝓝[>] (2 : ℝ), 2 < q := self_mem_nhdsWithin
  obtain ⟨q,hq,hq'⟩ := (hQ.and (h.eventually_gt_atTop B)).exists
  exact hq'.not_ge (hB ⟨(q,1/2),⟨hq,hw⟩,rfl⟩)

/-- With both moments held, the envelope consists of the matched
Gaussian, constrained halves with their contact heights, and collapse
at shape two. The divergence test uses the multiplicity at the held mean. -/
theorem failure (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ) :
    let D := domain
    let f := objectiveChart x μ σ
    let F := {B | boundaryValue x μ σ B}
    ((¬ BddAbove (f '' D)) ↔ TDist.exponent x μ 2 < 0) ∧
    ((0 ≤ TDist.exponent x μ 2) →
      IsLUB F (sSup F) ∧
      ((¬ ∃ p ∈ D, IsMaxOn f D p) ↔ IsLUB (f '' D) (sSup F) ∧ ∀ p ∈ D, f p < sSup F)) := by
  intro D f F
  constructor
  · constructor
    · intro h
      by_contra! he
      exact h (SS3Sequence.bddAbove (continuous_objective x μ σ hσ) (exhausts x μ σ hσ he))
    · exact negative_unbounded x μ σ hσ
  · intro he
    exact SS3Sequence.nonattainment_iff (continuous_objective x μ σ hσ) (exhausts x μ σ hσ he)
      ⟨0,.inl rfl⟩ (fun _ hb _ hM ↦ boundary_trace x μ σ hσ hb hM)

/-- At held mean and standard deviation, a finite shape-and-skew score
zero tying or beating every admitted boundary value characterizes attainment. -/
theorem criterion (x : Fin n → ℝ) (μ σ : ℝ) (hσ : 0 < σ) :
    (∃ p ∈ domain, IsMaxOn (objectiveChart x μ σ) domain p) ↔
      BddAbove (objectiveChart x μ σ '' domain) ∧ ∃ p ∈ domain,
        fderiv ℝ (objectiveChart x μ σ) p = 0 ∧
        ∀ B, boundaryValue x μ σ B → B ≤ objectiveChart x μ σ p := by
  constructor
  · rintro ⟨p,hp,hm⟩
    have hb : BddAbove (objectiveChart x μ σ '' domain) :=
      ⟨objectiveChart x μ σ p,by rintro _ ⟨z,hz,rfl⟩; exact hm hz⟩
    have ho : IsOpen domain := isOpen_Ioi.prod isOpen_Ioo
    exact ⟨hb,p,hp,(hm.isLocalMax (ho.mem_nhds hp)).fderiv_eq_zero,
      fun _ hb ↦ boundary_trace x μ σ hσ hb fun _ hz ↦ hm hz⟩
  · rintro ⟨hbound,p,hp,_,hb⟩
    have he := le_of_not_gt fun h ↦ (failure x μ σ hσ).1.mpr h hbound
    exact SS3Sequence.max_of_witness (continuous_objective x μ σ hσ) (exhausts x μ σ hσ he) hp hb

end
end UnivariateML.SS3HeldMoments

end
