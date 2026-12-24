module

public import Asymptotics.Families.FKMLHeldUnshifted
import all Asymptotics.Families.FKMLJointMixed
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Negligibility of the aggregate shape score on a fractional endpoint scale

A bound on the sum of reciprocal distances also controls each logarithm.
The preliminary localization window therefore suffices to remove fitted
endpoint shifts on scales strictly larger than the square-root scale.

## Deviations
The reciprocal weight bounds at the restricted fit are inputs.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology Asymptotics.Face
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLJoint
open Asymptotics.FKMLJoint.Mixed
namespace Asymptotics.FKMLHeld

variable {t r K L a C M h k : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {Q : ℕ → Ω → Chart} {S : Set Chart} {n : ℕ}

private theorem vanish (ha : 1 / 2 < a) (K L : ℝ) :
    Tendsto (fun n : ℕ ↦ logWindow n * factor K L n * n / (n:ℝ)^a) atTop (𝓝 0) := by
  let b := (a+1/2)/2
  have h := Mixed.rate_zero (show 1/2 < b by unfold b; linarith) K L
  have hh := h.mul h
  rw [zero_mul] at hh
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
  · filter_upwards with n
    unfold logWindow factor logCap
    positivity
  filter_upwards [(Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).eventually
    (eventually_ge_atTop 1),eventually_gt_atTop 0] with n hl hn
  change 1 ≤ log (n:ℝ) at hl
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hs : √(log (n:ℝ)) ≤ factor K L n := by
    have hu : √(log (n:ℝ)) ≤ log (n:ℝ) := by
      nlinarith [Real.sq_sqrt (zero_le_one.trans hl)]
    unfold factor logCap
    linarith [abs_nonneg (log K),abs_nonneg (log L),le_abs_self (log (n:ℝ))]
  have hf : 0 < factor K L n := by unfold factor logCap; positivity
  rw [logWindow,Real.sqrt_div (zero_le_one.trans hl)]
  refine le_trans (b := factor K L n / √(n:ℝ) * factor K L n * n / (n:ℝ)^a)
    (by gcongr) ?_
  apply le_of_eq
  unfold Mixed.rate
  have he : (n:ℝ)^(b-1/2) * (n:ℝ)^(b-1/2) = (n:ℝ)^a / √(n:ℝ) := by
    rw [← Real.rpow_add hn',show b-1/2+(b-1/2)=a-1/2 by unfold b; ring,
      Real.rpow_sub hn',← Real.sqrt_eq_rpow]
  rw [div_mul_div_comm,he]
  field_simp
  rw [Real.sq_sqrt hn'.le]

private theorem estimate (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hK : 0 < K) (hL : 0 < L) (hC : 0 < C) (hn : 0 < (n : ℝ))
    {p : ℕ → ℝ} (hsmall : |h| ≤ 1) (hsmall' : |k| ≤ 1)
    (hi : Interior t r (fun j ↦ inside (p j)) n h)
    (hj : Interior r t (fun j ↦ 1 - inside (p j)) n k)
    (hs : (∑ j ∈ Finset.range n, Mixed.weight (gap t r (inside (p j))) h) ≤ K * n)
    (hs' : (∑ j ∈ Finset.range n, Mixed.weight (gap r t (1 - inside (p j))) k) ≤ L * n)
    (hw : |h| + |k| ≤ 2 * M * logWindow n)
    {f g : ℕ → ℝ × ℝ}
    (hb : ∀ j < n, let y := gap t r (inside (p j))
                    let z := gap r t (1 - inside (p j))
                    ‖vec (f j) - vec (g j)‖ ≤ C * (|h| + |k|) *
                      (1 + |log y| + |log z| + |log (y + h)| + |log (z + k)|) *
                      (1 + y⁻¹ + z⁻¹ + (y + h)⁻¹ + (z + k)⁻¹)) :
    ‖(∑ j ∈ Finset.range n, f j) - ∑ j ∈ Finset.range n, g j‖ ≤
      (2*C*M*(1+K+L)) * (logWindow n * factor K L n * n) := by
  let Y (j : ℕ) := gap t r (inside (p j))
  let Z (j : ℕ) := gap r t (1-inside (p j))
  have hu (j : ℕ) : 1-inside (p j) ∈ Ioo (0:ℝ) 1 :=
    ⟨sub_pos.mpr (inside_mem _).2,sub_lt_self _ (inside_mem _).1⟩
  have ha (j : ℕ) (hj' : j ∈ Finset.range n) :
      ‖vec (f j) - vec (g j)‖ ≤ C * (|h|+|k|) * factor K L n *
        (1 + Mixed.weight (Y j) h + Mixed.weight (Z j) k) := by
    have hj0 := Finset.mem_range.mp hj'
    have h1 : |log (Y j)| + |log (Y j+h)| ≤ 2*logCap K n :=
      one_side ht hr hK hn (fun j ↦ inside_mem (p j)) hsmall hi hs hj'
    have h2 : |log (Z j)| + |log (Z j+k)| ≤ 2*logCap L n :=
      one_side hr ht hL hn hu hsmall' hj hs' hj'
    have h3 : 0 < Y j := (hi j hj0).1
    have h4 : 0 < Y j+h := (hi j hj0).2
    have h5 : 0 < Z j := (hj j hj0).1
    have h6 : 0 < Z j+k := (hj j hj0).2
    have hb' : ‖vec (f j) - vec (g j)‖ ≤ C * (|h|+|k|) *
        (1+|log (Y j)|+|log (Z j)|+|log (Y j+h)|+|log (Z j+k)|) *
        (1+(Y j)⁻¹+(Z j)⁻¹+(Y j+h)⁻¹+(Z j+k)⁻¹) := hb j hj0
    apply hb'.trans
    rw [show 1+(Y j)⁻¹+(Z j)⁻¹+(Y j+h)⁻¹+(Z j+k)⁻¹ =
      1 + Mixed.weight (Y j) h + Mixed.weight (Z j) k by unfold Mixed.weight; ring]
    apply mul_le_mul_of_nonneg_right _ (by unfold Mixed.weight; positivity)
    exact mul_le_mul_of_nonneg_left (by unfold factor; linarith only [h1,h2]) (by positivity)
  have hsum := (norm_sum_le _ _).trans (Finset.sum_le_sum ha)
  rw [← Finset.mul_sum,Finset.sum_add_distrib,Finset.sum_add_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul,mul_one] at hsum
  have hfac : 0 ≤ factor K L n := by unfold factor logCap; positivity
  have hwt : (n:ℝ) + (∑ j ∈ Finset.range n, Mixed.weight (Y j) h) +
      (∑ j ∈ Finset.range n, Mixed.weight (Z j) k) ≤ (1+K+L)*n := by
    unfold Y Z
    linarith only [hs,hs']
  have hu' (x : Pair) : ‖x‖ ≤ ‖vec x‖ := by
    rw [Prod.norm_def]
    exact max_le (PiLp.norm_apply_le (vec x) 0) (PiLp.norm_apply_le (vec x) 1)
  have he (x y : Pair) : vec (x-y) = vec x - vec y := by
    ext j
    fin_cases j <;> rfl
  apply (hu' _).trans
  rw [he,Mixed.vec_sum]
  refine (hsum.trans ((mul_le_mul_of_nonneg_left hwt (by positivity)).trans
    (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_left hw hC.le) hfac) (by positivity)))).trans_eq ?_
  ring

theorem sharp [IsProbabilityMeasure P] (s : IIDSample P unitLaw) (ht : t ∈ Frac)
    (hr : r ∈ Frac) (hc : trueParam t r ∈ S) (h : Held s t r S Q)
    (hK : 0 < K) (hL : 0 < L)
    (hleft : ∀ᶠ i in highProbability P,
      Interior t r (fun j ↦ inside (s.obs j i.2)) i.1 (toChart t r (Q i.1 i.2)).1.1 ∧
      (∑ j ∈ Finset.range i.1, Mixed.weight (gap t r (inside (s.obs j i.2)))
        (toChart t r (Q i.1 i.2)).1.1) ≤ K * i.1)
    (hright : ∀ᶠ i in highProbability P,
      Interior r t (fun j ↦ 1 - inside (s.obs j i.2)) i.1 (toChart t r (Q i.1 i.2)).1.2 ∧
      (∑ j ∈ Finset.range i.1, Mixed.weight (gap r t (1 - inside (s.obs j i.2)))
        (toChart t r (Q i.1 i.2)).1.2) ≤ L * i.1)
    {a : ℝ} (ha : 1 / 2 < a) :
    Tendsto (fun i ↦ ‖∑ j ∈ Finset.range i.1,
      fittedScore t r (toChart t r (Q i.1 i.2)) (s.obs j i.2)‖ / (i.1:ℝ)^a)
      (highProbability P) (𝓝 0) := by
  have h0 := unshifted s ht hr hc h ha
  obtain ⟨M,hM,hw⟩ := window s ht hr hc h
  obtain ⟨C,hC,U,hU,hbound⟩ := mixed_bound ht hr
  have hlim := chart_limit s ht hr hc h
  have hn : Tendsto (fun i : ℕ × Ω ↦ i.1) (highProbability P) atTop :=
    fun _ ha ↦ highProbability_atTop P ha
  have he := (((vanish ha K L).const_mul (2*C*M*(1+K+L))).comp hn).add h0
  rw [mul_zero,zero_add] at he
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
    (Eventually.of_forall fun i ↦ by positivity)
  filter_upwards [hleft,hright,hw,hlim.eventually hU,
    hlim.eventually (Metric.ball_mem_nhds _ zero_lt_one),highProbability_atTop P
    (eventually_gt_atTop 0)] with i hi hj hwi hu hball hni
  let q := toChart t r (Q i.1 i.2)
  have hsmall : ‖q - truth t r‖ ≤ 1 := by
    rw [← dist_eq_norm]
    exact (Metric.mem_ball.mp hball).le
  have h1 : |q.1.1| ≤ ‖q - truth t r‖ := by simp [truth,Prod.norm_def,Real.norm_eq_abs]
  have h2 : |q.1.2| ≤ ‖q - truth t r‖ := by simp [truth,Prod.norm_def,Real.norm_eq_abs]
  have hw' : |q.1.1| + |q.1.2| ≤ 2 * M * logWindow i.1 := by
    rw [mul_assoc,two_mul]
    exact add_le_add (h1.trans hwi) (h2.trans hwi)
  let f := fun j ↦ fittedScore t r q (s.obs j i.2)
  let g := fun j ↦ fittedScore t r ((0,0),q.2) (s.obs j i.2)
  have hb := estimate (p:=fun j ↦ s.obs j i.2) (f:=f) (g:=g)
    ht hr hK hL hC (Nat.cast_pos.mpr hni) (h1.trans hsmall) (h2.trans hsmall)
    hi.1 hj.1 hi.2 hj.2 hw' (fun j hj' ↦ hbound q hu _ (hi.1 j hj').2 (hj.1 j hj').2)
  have hm := (norm_le_norm_sub_add (∑ j ∈ Finset.range i.1, f j)
    (∑ j ∈ Finset.range i.1, g j)).trans (add_le_add hb le_rfl)
  have hm' := div_le_div_of_nonneg_right hm (by positivity : 0 ≤ (i.1:ℝ)^a)
  rw [add_div,mul_div_assoc] at hm'
  exact hm'

end Asymptotics.FKMLHeld
