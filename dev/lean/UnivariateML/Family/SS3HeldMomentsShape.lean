module

public import UnivariateML.Family.SS3HeldShapeSkew
public import UnivariateML.Generic.SS3Interval
public import UnivariateML.Generic.SS3Sides
public import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
import Mathlib.Analysis.Calculus.Deriv.Slope
import Mathlib.Analysis.Real.Pi.Bounds
import Mathlib.Analysis.SpecialFunctions.Sqrt

set_option linter.style.header false

/-! # Skew Student with mean, shape and standard deviation held -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3HeldMomentsShape

open TwoPieceStudent SS3HeldShapeSkew

noncomputable section

variable {n : ℕ}

def varianceFraction (q w : ℝ) : ℝ :=
  (1 / (q-2) - halfMoment q ^ 2) * (1-2*w)^2 + w*(1-w)/(q-2)

def inverseWidth (q σ w : ℝ) : ℝ := sqrt (varianceFraction q w) / σ

def join (μ q σ w : ℝ) : ℝ := μ - halfMoment q * (1-2*w) / inverseWidth q σ w

def objective (x : Fin n → ℝ) (μ q σ w : ℝ) : ℝ :=
  value x q w (join μ q σ w, inverseWidth q σ w)

private theorem halfMoment_pos {q : ℝ} (hq : 2 < q) : 0 < halfMoment q := by
  unfold halfMoment
  exact div_pos (Gamma_pos_of_pos (by linarith))
    (mul_pos (sqrt_pos.2 pi_pos) (Gamma_pos_of_pos (by linarith)))

private theorem halfVariance_pos {q : ℝ} (hq : 2 < q) :
    0 < 1 / (q-2) - halfMoment q ^ 2 := by
  let a := (q-2)/2
  have ha : 0 < a := by dsimp [a]; linarith
  have hb : 0 < a+1 := by positivity
  have hm := convexOn_log_Gamma.2 (show a ∈ Ioi 0 from ha)
    (show a+1 ∈ Ioi 0 from hb) (by norm_num : 0 ≤ (1/2 : ℝ))
    (by norm_num : 0 ≤ (1/2 : ℝ)) (by norm_num : (1/2 : ℝ)+1/2 = 1)
  simp only [smul_eq_mul, Function.comp_apply] at hm
  rw [show 1/2*a+1/2*(a+1) = (q-1)/2 by dsimp [a]; ring,
    show a+1 = q/2 by dsimp [a]; ring] at hm
  have hA := Gamma_pos_of_pos ha
  have hC := Gamma_pos_of_pos (show 0 < q/2 by linarith)
  have hB := Gamma_pos_of_pos (show 0 < (q-1)/2 by linarith)
  have he : Gamma (q/2) = a * Gamma a := by
    rw [← Gamma_add_one ha.ne']
    congr 1
    dsimp [a]
    ring
  have hsq : Gamma ((q-1)/2)^2 ≤ Gamma a * Gamma (q/2) := by
    apply (log_le_log_iff (pow_pos hB 2) (mul_pos hA hC)).mp
    rw [log_pow, log_mul hA.ne' hC.ne']
    linarith
  have hratio : halfMoment q ^ 2 ≤ 1 / (π*a) := by
    unfold halfMoment
    rw [div_pow, mul_pow, sq_sqrt pi_pos.le]
    apply (div_le_iff₀ (mul_pos pi_pos (sq_pos_of_pos hC))).2
    calc
      _ ≤ Gamma a * Gamma (q/2) := hsq
      _ = 1 / (π*a) * (π * Gamma (q/2)^2) := by
        rw [he]
        field_simp
  have hstrict : 1 / (π*a) < 1 / (q-2) := by
    apply one_div_lt_one_div_of_lt (sub_pos.mpr hq)
    have hp : 2*a < π*a := mul_lt_mul_of_pos_right (by linarith [pi_gt_three]) ha
    change q-2 < π*a
    linarith only [hp, show 2*a = q-2 by dsimp [a]; ring]
  exact sub_pos.mpr (hratio.trans_lt hstrict)

/-- The prescribed variance supplies positive finite widths on the entire
closed skew interval, including the two half-family endpoints. -/
theorem varianceFraction_pos {q w : ℝ} (hq : 2 < q) (hw : w ∈ Icc (0 : ℝ) 1) :
    0 < varianceFraction q w := by
  rcases eq_or_ne w 0 with rfl | h0
  · simpa [varianceFraction] using halfVariance_pos hq
  rcases eq_or_ne w 1 with rfl | h1
  · convert halfVariance_pos hq using 1 <;> norm_num [varianceFraction]
  have ha := halfVariance_pos hq
  have hb := mul_pos (lt_of_le_of_ne hw.1 h0.symm) (sub_pos.mpr (lt_of_le_of_ne hw.2 h1))
  exact add_pos_of_nonneg_of_pos (mul_nonneg ha.le (sq_nonneg _))
    (div_pos hb (sub_pos.mpr hq))

private theorem width_pos {q σ w : ℝ} (hq : 2 < q) (hσ : 0 < σ)
    (hw : w ∈ Icc (0 : ℝ) 1) : 0 < inverseWidth q σ w :=
  div_pos (sqrt_pos.2 (varianceFraction_pos hq hw)) hσ

private theorem continuous_width (q σ : ℝ) : Continuous (inverseWidth q σ) := by
  unfold inverseWidth varianceFraction
  fun_prop

def signedResidual (y μ q σ w : ℝ) : ℝ :=
  (y-μ) * inverseWidth q σ w + halfMoment q * (1-2*w)

private theorem residual_eq {y μ q σ w : ℝ} (hu : inverseWidth q σ w ≠ 0) :
    (y-join μ q σ w) * inverseWidth q σ w = signedResidual y μ q σ w := by
  unfold join signedResidual
  field_simp
  ring

private theorem residual_zero {y μ q σ : ℝ} (hq : 2 < q) (hσ : 0 < σ) :
    signedResidual y μ q σ 0 = (y-join μ q σ 0) * inverseWidth q σ 0 :=
  (residual_eq (width_pos hq hσ (by norm_num)).ne').symm

def contactRatio (q : ℝ) : ℝ :=
  halfMoment q * (1/(q-2)) / (2 * (1/(q-2)-halfMoment q^2))

private theorem contactRatio_pos {q : ℝ} (hq : 2 < q) : 0 < contactRatio q :=
  div_pos (mul_pos (halfMoment_pos hq) (one_div_pos.mpr (sub_pos.mpr hq)))
    (mul_pos (by norm_num) (halfVariance_pos hq))

private theorem residual_derivative {μ q σ : ℝ} (hq : 2 < q) (hσ : 0 < σ) :
    HasDerivAt (signedResidual (join μ q σ 0) μ q σ) (-contactRatio q) 0 := by
  let a := 1/(q-2)-halfMoment q^2
  let b := 1/(q-2)
  have ha : 0 < a := halfVariance_pos hq
  have hv : HasDerivAt (varianceFraction q) (b-4*a) 0 := by
    unfold varianceFraction
    have h := (((hasDerivAt_id (0 : ℝ)).const_mul 2).const_sub 1).pow 2
    have h' := ((hasDerivAt_id (0 : ℝ)).mul ((hasDerivAt_id (0 : ℝ)).const_sub 1)).div_const (q-2)
    convert (h.const_mul a).add h' using 1
    · rfl
    · dsimp [a,b,id]
      ring
  have he : varianceFraction q 0 = a := by simp [varianceFraction, a]
  have hu := (HasDerivAt.sqrt hv (show varianceFraction q 0 ≠ 0 by rw [he]; exact ha.ne')).div_const σ
  have h := (hu.const_mul (join μ q σ 0-μ)).add
    ((((hasDerivAt_id (0 : ℝ)).const_mul 2).const_sub 1).const_mul (halfMoment q))
  convert h using 1
  · rfl
  rw [he]
  unfold join inverseWidth contactRatio
  rw [he]
  simp only [mul_zero, sub_zero, mul_one]
  have hs := sq_sqrt ha.le
  have hs' := (sqrt_pos.2 ha).ne'
  change -(halfMoment q * b / (2*a)) =
    (μ - halfMoment q / (sqrt a / σ) - μ) * ((b-4*a)/(2*sqrt a)/σ) +
      halfMoment q * (-2)
  field_simp [ha.ne', hσ.ne', hs']
  nlinarith [congrArg (fun t ↦ t * halfMoment q * a) hs,
    congrArg (fun t ↦ t * halfMoment q * b) hs]

def rightLogFace (x : Fin n → ℝ) (μ q σ : ℝ) : ℝ :=
  n * (logPeak q + log (inverseWidth q σ 0)) -
    (q+1)/2 * ∑ i, log (1 + (if x i = join μ q σ 0
      then contactRatio q else signedResidual (x i) μ q σ 0)^2)

def halfFace (x : Fin n → ℝ) (μ q σ : ℝ) (left : Bool) : ℝ :=
  let y := if left then fun i ↦ -x i else x
  let m := if left then -μ else μ
  if ∀ i, join m q σ 0 ≤ y i then exp (rightLogFace y m q σ) else 0

private theorem right_trace (x : Fin n → ℝ) (μ q σ : ℝ) (hq : 2 < q) (hσ : 0 < σ) :
    Tendsto (objective x μ q σ) (𝓝[Ioo 0 1] 0) (𝓝 (halfFace x μ q σ false)) := by
  classical
  let L := 𝓝[Ioo (0 : ℝ) 1] 0
  let R (i : Fin n) := signedResidual (x i) μ q σ
  let u₀ := inverseWidth q σ 0
  have hu₀ : 0 < u₀ := width_pos hq hσ (by norm_num)
  have hw : Tendsto (fun w : ℝ ↦ w) L (𝓝 0) := nhdsWithin_le_nhds
  have hw' : ∀ᶠ w in L, w ∈ Ioo (0 : ℝ) 1 := self_mem_nhdsWithin
  have hU : Tendsto (inverseWidth q σ) L (𝓝 u₀) :=
    (continuous_width q σ).continuousAt.tendsto.comp hw
  have hR (i : Fin n) : Tendsto (R i) L (𝓝 (R i 0)) := by
    have hc : Continuous (R i) := by unfold R signedResidual inverseWidth varianceFraction; fun_prop
    exact hc.continuousAt.tendsto.comp hw
  have hP := ((tendsto_const_nhds (x := logPeak q)).add
    ((continuousAt_log hu₀.ne').tendsto.comp hU)).const_mul (n : ℝ)
  let F (w : ℝ) := n * (logPeak q + log (inverseWidth q σ w)) -
    (q+1)/2 * ∑ i, loss w (R i w)
  have hobj : (fun w ↦ exp (F w)) =ᶠ[L] objective x μ q σ := by
    filter_upwards [hw'] with w h
    unfold objective value logLik F R
    simp only [residual_eq (width_pos hq hσ ⟨h.1.le,h.2.le⟩).ne']
  change Tendsto _ L _
  refine Tendsto.congr' hobj ?_
  by_cases hs : ∀ i, join μ q σ 0 ≤ x i
  · rw [show halfFace x μ q σ false = exp (rightLogFace x μ q σ) by simp [halfFace, hs]]
    apply continuous_exp.continuousAt.tendsto.comp
    have ht (i : Fin n) : Tendsto (fun w ↦ loss w (R i w)) L
        (𝓝 (log (1 + (if x i = join μ q σ 0 then contactRatio q else R i 0)^2))) := by
      rcases (hs i).lt_or_eq with h | h
      · have hp : 0 < R i 0 := by
          dsimp [R]
          rw [residual_zero hq hσ]
          exact mul_pos (sub_pos.mpr h) hu₀
        have h1 := (tendsto_const_nhds (x := (1 : ℝ))).sub hw
        simp only [sub_zero] at h1
        have hr : Tendsto (fun w ↦ R i w / (1-w)) L (𝓝 (R i 0)) := by
          have hh := (hR i).div h1 one_ne_zero
          rw [div_one] at hh
          exact hh
        have hl := (continuousAt_log (show 1+(R i 0)^2 ≠ 0 by positivity)).tendsto.comp
          ((hr.pow 2).const_add 1)
        simp only [h.ne', ite_false]
        apply hl.congr'
        filter_upwards [(hR i).eventually (lt_mem_nhds hp)] with w hw
        simp [loss, side, hw.not_gt]
      · have hz : R i 0 = 0 := by
          dsimp [R]
          rw [residual_zero hq hσ, ← h, sub_self, zero_mul]
        have hd : HasDerivAt (R i) (-contactRatio q) 0 := by
          simpa only [R, ← h] using residual_derivative (μ := μ) (σ := σ) hq hσ
        have hd' : Tendsto (fun w ↦ R i w / w) L (𝓝 (-contactRatio q)) := by
          simpa only [slope, vsub_eq_sub, sub_zero, zero_add, hz, smul_eq_mul, div_eq_mul_inv, mul_comm] using
            hd.tendsto_slope_zero_right.mono_left
              (nhdsWithin_mono _ (show Ioo (0 : ℝ) 1 ⊆ Ioi 0 from fun _ h ↦ h.1))
        have hl : Tendsto (fun w ↦ log (1 + (R i w / w)^2)) L
            (𝓝 (log (1 + (-contactRatio q)^2))) :=
          (continuousAt_log (by positivity)).tendsto.comp ((hd'.pow 2).const_add 1)
        simp only [← h, ite_true, neg_sq] at hl ⊢
        apply hl.congr'
        filter_upwards [hw', hd'.eventually (gt_mem_nhds (neg_lt_zero.mpr (contactRatio_pos hq)))]
          with w hw hd
        have hn := (div_neg_iff.mp hd).resolve_left (fun h ↦ hw.1.not_gt h.2) |>.1
        simp [loss, side, hn]
    exact hP.sub ((tendsto_finsetSum Finset.univ fun i _ ↦ ht i).const_mul _)
  · rw [show halfFace x μ q σ false = 0 by simp [halfFace, hs]]
    push Not at hs
    obtain ⟨i,hi⟩ := hs
    have hn : R i 0 < 0 := by
      dsimp [R]
      rw [residual_zero hq hσ]
      exact mul_neg_of_neg_of_pos (sub_neg.mpr hi) hu₀
    have hwpos : Tendsto (fun w : ℝ ↦ w) L (𝓝[>] 0) :=
      tendsto_nhdsWithin_iff.mpr ⟨hw, hw'.mono fun _ h ↦ h.1⟩
    have hr : Tendsto (fun w ↦ log (1 + (R i w / w)^2)) L atTop := by
      have hmul := ((hR i).pow 2).pos_mul_atTop (sq_pos_of_ne_zero hn.ne)
        ((tendsto_pow_atTop (by decide : (2 : ℕ) ≠ 0)).comp hwpos.inv_tendsto_nhdsGT_zero)
      apply (tendsto_log_atTop.comp (tendsto_atTop_add_const_left L 1 hmul)).congr
      intro w
      simp only [Function.comp_apply, Pi.inv_apply, div_eq_mul_inv, mul_pow]
    have hterm : Tendsto (fun w ↦ loss w (R i w)) L atTop := by
      apply hr.congr'
      filter_upwards [(hR i).eventually (gt_mem_nhds hn)] with w hw
      simp [loss, side, hw]
    have hsum : Tendsto (fun w ↦ ∑ j, loss w (R j w)) L atTop :=
      tendsto_atTop_mono (fun w ↦ Finset.single_le_sum (f := fun j ↦ loss w (R j w))
        (fun j _ ↦ log_nonneg (le_add_of_nonneg_right (sq_nonneg _))) (Finset.mem_univ i)) hterm
    apply tendsto_exp_atBot.comp
    exact (hP.add_atBot (hsum.const_mul_atTop_of_neg (show -((q+1)/2) < 0 by linarith))).congr
      fun _ ↦ by dsimp [F]; ring


private theorem loss_reflect (w r : ℝ) : loss (1-w) (-r) = loss w r := by
  rcases lt_trichotomy r 0 with h | rfl | h
  · have hn : ¬ -r < 0 := by linarith
    simp [loss,side,h,hn,neg_div]
  · simp [loss]
  · have hn : -r < 0 := by linarith
    simp [loss,side,h.not_gt,hn,neg_div]

theorem reflect (x : Fin n → ℝ) (μ q σ w : ℝ) :
    objective (fun i ↦ -x i) (-μ) q σ (1-w) = objective x μ q σ w := by
  have hV : varianceFraction q (1-w) = varianceFraction q w := by
    unfold varianceFraction
    ring
  have hU : inverseWidth q σ (1-w) = inverseWidth q σ w := by
    unfold inverseWidth
    rw [hV]
  have hC : join (-μ) q σ (1-w) = -join μ q σ w := by
    unfold join
    rw [hU, show 1-2*(1-w) = -(1-2*w) by ring, mul_neg, neg_div]
    ring
  unfold objective value logLik
  simp only [hU,hC,show ∀ a b : ℝ, -a - -b = -(a-b) by intros; ring,
    neg_mul,loss_reflect]

/-- At both skew endpoints the held-mean path has the forced contact
penalty, with the same penalty for each tied observation. Unsupported
profiles have value zero, including when the sample is constant. -/
theorem half_traces (x : Fin n → ℝ) (μ q σ : ℝ) (hq : 2 < q) (hσ : 0 < σ) (left : Bool) :
    Tendsto (objective x μ q σ) (𝓝[Ioo 0 1] (if left then 1 else 0))
      (𝓝 (halfFace x μ q σ left)) := by
  cases left
  · exact right_trace x μ q σ hq hσ
  · let L := 𝓝[Ioo (0 : ℝ) 1] 1
    have ht : Tendsto (fun w : ℝ ↦ 1-w) L (𝓝[Ioo 0 1] 0) := by
      apply tendsto_nhdsWithin_iff.mpr
      refine ⟨?_, ?_⟩
      · have hc : Continuous (fun w : ℝ ↦ 1-w) := continuous_const.sub continuous_id
        have hh : Tendsto (fun w : ℝ ↦ 1-w) L (𝓝 (1-1)) :=
          hc.continuousAt.continuousWithinAt
        simpa only [sub_self] using hh
      · exact (show ∀ᶠ w in L, w ∈ Ioo (0 : ℝ) 1 from self_mem_nhdsWithin).mono
          fun w hw ↦ ⟨sub_pos.mpr hw.2, sub_lt_self _ hw.1⟩
    exact ((right_trace (fun i ↦ -x i) (-μ) q σ hq hσ).comp ht).congr (reflect x μ q σ)

private theorem differentiableAt_objective (x : Fin n → ℝ) (μ q σ : ℝ)
    (hq : 2 < q) (hσ : 0 < σ) {w : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) :
    DifferentiableAt ℝ (objective x μ q σ) w := by
  let u := inverseWidth q σ
  have hv : 0 < varianceFraction q w := varianceFraction_pos hq ⟨hw.1.le,hw.2.le⟩
  have hu : 0 < u w := width_pos hq hσ ⟨hw.1.le,hw.2.le⟩
  have hvd : DifferentiableAt ℝ (varianceFraction q) w := by unfold varianceFraction; fun_prop
  have hud : DifferentiableAt ℝ u w := (hvd.sqrt hv.ne').div_const _
  let c := join μ q σ
  have hcd : DifferentiableAt ℝ c w := by
    unfold c join
    apply DifferentiableAt.const_sub
    exact (by fun_prop : DifferentiableAt ℝ (fun t ↦ halfMoment q * (1-2*t)) w).div hud hu.ne'
  let r (i : Fin n) (t : ℝ) := (x i-c t)*u t
  have hr (i) : DifferentiableAt ℝ (r i) w := (hcd.const_sub _).mul hud
  change DifferentiableAt ℝ (fun t ↦ exp (n * (logPeak q + log (u t)) -
    (q+1)/2 * ∑ i, loss t (r i t))) w
  apply DifferentiableAt.exp
  have hsum : DifferentiableAt ℝ (fun t ↦ ∑ i, loss t (r i t)) w := by
    apply DifferentiableAt.fun_sum
    intro i _
    exact SS3Sides.differentiableAt_loss (hr i) differentiableAt_id
      hw.1.ne' (sub_pos.mpr hw.2).ne'
  exact (((hud.log hu.ne').const_add _).const_mul _).sub (hsum.const_mul _)

/-- With shape and both moments held, all excluded likelihood heights are
the two explicit skew traces. The likelihood is bounded and the compact
width range excludes collapse for every sample. -/
theorem failure (x : Fin n → ℝ) (μ q σ : ℝ) (hq : 2 < q) (hσ : 0 < σ) :
    BddAbove (objective x μ q σ '' Ioo 0 1) ∧
      (∀ left : Bool, Tendsto (objective x μ q σ) (𝓝[Ioo 0 1] (if left then 1 else 0))
        (𝓝 (halfFace x μ q σ left))) ∧
      ∃ a b : ℝ, 0 < a ∧ ∀ w ∈ Icc 0 1, a ≤ inverseWidth q σ w ∧ inverseWidth q σ w ≤ b := by
  have hC : ContinuousOn (objective x μ q σ) (Ioo 0 1) :=
    fun _ hw ↦ (differentiableAt_objective x μ q σ hq hσ hw).continuousAt.continuousWithinAt
  have htr := half_traces x μ q σ hq hσ
  refine ⟨(SS3Interval.criterion hC (htr false) (htr true)).1, htr, ?_⟩
  have hK : IsCompact (Icc (0 : ℝ) 1) := isCompact_Icc
  have hne : (Icc (0 : ℝ) 1).Nonempty := ⟨0, by norm_num⟩
  have hU := (continuous_width q σ).continuousOn (s := Icc 0 1)
  obtain ⟨a, ha, ham⟩ := hK.exists_isMinOn hne hU
  obtain ⟨b, hb, hbm⟩ := hK.exists_isMaxOn hne hU
  exact ⟨_,_,width_pos hq hσ ha,fun _ hw ↦ ⟨ham hw,hbm hw⟩⟩

/-- A skew fit attains its maximum exactly when a finite skew score zero
reaches both held-moment half heights, including equality ties. -/
theorem criterion (x : Fin n → ℝ) (μ q σ : ℝ) (hq : 2 < q) (hσ : 0 < σ) :
    (∃ w ∈ Ioo 0 1, IsMaxOn (objective x μ q σ) (Ioo 0 1) w) ↔
      BddAbove (objective x μ q σ '' Ioo 0 1) ∧
        ∃ w ∈ Ioo 0 1, deriv (objective x μ q σ) w = 0 ∧
          max (halfFace x μ q σ false) (halfFace x μ q σ true) ≤ objective x μ q σ w := by
  have hC : ContinuousOn (objective x μ q σ) (Ioo 0 1) :=
    fun _ hw ↦ (differentiableAt_objective x μ q σ hq hσ hw).continuousAt.continuousWithinAt
  have htr := half_traces x μ q σ hq hσ
  have h := SS3Interval.criterion hC (htr false) (htr true)
  constructor
  · rintro ⟨w,hw,hm⟩
    have hh : IsLocalMax (objective x μ q σ) w := hm.isLocalMax (isOpen_Ioo.mem_nhds hw)
    have he (left : Bool) : halfFace x μ q σ left ≤ objective x μ q σ w := by
      have hne : (𝓝[Ioo (0 : ℝ) 1] (if left then 1 else 0)).NeBot :=
        mem_closure_iff_nhdsWithin_neBot.mp (by
          rw [closure_Ioo zero_ne_one]
          cases left <;> norm_num)
      have hmem : ∀ᶠ t in 𝓝[Ioo (0 : ℝ) 1] (if left then 1 else 0), t ∈ Ioo 0 1 :=
        self_mem_nhdsWithin
      exact le_of_tendsto (htr left) (hmem.mono fun _ ht ↦ hm ht)
    exact ⟨h.1,w,hw,hh.deriv_eq_zero,max_le (he false) (he true)⟩
  · rintro ⟨_, w,hw,_,hmax⟩
    exact h.2.mpr ⟨w,hw,(max_le_iff.mp hmax).1,(max_le_iff.mp hmax).2⟩

end
end UnivariateML.SS3HeldMomentsShape

end
