module

public import Asymptotics.Families.FKMLJointJacobian
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Bounds for integration by parts in probability coordinates

The probability displacement vanishes fast enough at both ends to
multiply the log-diverging score without leaving a boundary term.

## Deviations
Both shapes are in (1/3, 1). Directions use the maximum norm.
-/

public section
noncomputable section
open Real Set MeasureTheory Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLJoint

variable {a b p : ℝ} {v : Pair}

theorem L_pos (p : ℝ) : 0 < L p := by unfold L; positivity

theorem L_flip (p : ℝ) : L (1-p) = L p := by
  simp only [L,sub_sub_cancel]
  ring

theorem L_integrable : Integrable (fun p ↦ L p ^ 2) unitLaw := by
  have hi : MemLp L 2 unitLaw :=
    ((memLp_const (1:ℝ)).add log_memLp.abs).add (log_memLp.comp_measurePreserving flip).abs
  exact hi.integrable_sq

private theorem flux_le (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hp : p ∈ Ioo (0 : ℝ) 1) :
    |flux a b p| ≤ 24 * L p * p * (1-p) := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have ha0 : 0 < a := by linarith [ha.1]
  have h := numerator_wide ha hb hp
  have hj := jac_pos (r := b) ha0 hp
  rw [flux,abs_of_nonneg (div_nonneg h.1 hj.le),div_le_iff₀ hj]
  have h1 := L_pos p
  have h2 : 1 + |log p| ≤ L p := le_add_of_nonneg_right (abs_nonneg _)
  unfold jac
  rcases le_total p (1/2) with hs|hs
  · apply h.2.1.trans
    rw [show p ^ a = p ^ (a-1) * p by rw [Real.rpow_sub_one hx.ne',div_mul_cancel₀ _ hx.ne']]
    calc
      _ ≤ 24 * L p * p * (1-p) * (a * p ^ (a-1)) := by
        have h3 : 2 + |log p| ≤ 24 * L p * (1-p) * a := by
          nlinarith [abs_nonneg (log p),mul_le_mul_of_nonneg_left
            (show (1:ℝ)/6 ≤ (1-p)*a by nlinarith [ha.1]) h1.le]
        convert mul_le_mul_of_nonneg_right h3
          (show 0 ≤ p ^ (a-1) * p by positivity) using 1
        ring
      _ ≤ _ := by gcongr; exact le_add_of_nonneg_right (by positivity)
  · apply h.2.2.trans
    rw [show (1-p) ^ b = (1-p) ^ (b-1) * (1-p) by
      rw [Real.rpow_sub_one hy.ne',div_mul_cancel₀ _ hy.ne']]
    calc
      _ ≤ 24 * L p * p * (1-p) * (a * (1-p) ^ (b-1)) := by
        have h3 : 4 + 2 * |log p| ≤ 24 * L p * p * a := by
          nlinarith [abs_nonneg (log p),mul_le_mul_of_nonneg_left
            (show (1:ℝ)/6 ≤ p*a by nlinarith [ha.1]) h1.le]
        convert mul_le_mul_of_nonneg_right h3
          (show 0 ≤ (1-p) ^ (b-1) * (1-p) by positivity) using 1
        ring
      _ ≤ _ := by gcongr; exact le_add_of_nonneg_left (by positivity)

theorem velocity_bound (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hv : ‖v‖ ≤ 1) : |project v (displacement a b p)| ≤ 48 * L p * p * (1-p) := by
  rw [Prod.norm_def,max_le_iff,Real.norm_eq_abs,Real.norm_eq_abs] at hv
  have h := flux_le ha hb hp
  have k := flux_le hb ha (show 1-p ∈ Ioo (0:ℝ) 1 from
    ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩)
  rw [L_flip,sub_sub_cancel] at k
  unfold project displacement
  apply (abs_add_le _ _).trans
  simp only [abs_mul,abs_neg]
  linarith [mul_le_mul_of_nonneg_right hv.1 (abs_nonneg (flux a b p)),
    mul_le_mul_of_nonneg_right hv.2 (abs_nonneg (flux b a (1-p)))]

theorem score_le (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ‖score a b p‖ ≤ 21 * L p := by
  have h := component_bound_wide ha hb hp
  have k := component_bound_wide hb ha (show 1-p ∈ Ioo (0:ℝ) 1 from
    ⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩)
  rw [score,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs]
  unfold L
  apply max_le <;> dsimp <;> linarith [abs_nonneg (log p),abs_nonneg (log (1-p))]

private theorem boundary_L :
    Tendsto (fun x : ℝ ↦ 1008 * L x ^ 2 * x * (1-x)) (𝓝[>] 0) (𝓝 0) := by
  have hx : Tendsto (fun x : ℝ ↦ x) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have h := (tendsto_log_mul_rpow_nhdsGT_zero (show (0:ℝ) < 1/2 by norm_num)).abs
  have hy := (tendsto_const_nhds (x := (1:ℝ))).sub hx
  have hz := (hy.log (by norm_num)).abs
  have hs := hx.sqrt
  have ht := ((hs.add h).add (hz.mul hs)).pow 2
  have hc := (ht.const_mul 1008).mul hy
  norm_num at hc
  apply hc.congr'
  filter_upwards [self_mem_nhdsWithin] with x hx
  change 0 < x at hx
  rw [← Real.sqrt_eq_rpow,abs_of_nonneg (sqrt_nonneg _)]
  unfold L
  linear_combination 1008 * (1 + |log x| + |log (1-x)|)^2 * (1-x) * Real.sq_sqrt hx.le

theorem boundary_score (ha : a ∈ ShapeRange) (hb : b ∈ ShapeRange) (hv : ‖v‖ ≤ 1) :
    let g := fun x ↦ project v (displacement a b x) • score a b x
    Tendsto g (𝓝[>] 0) (𝓝 0) ∧ Tendsto g (𝓝[<] 1) (𝓝 0) := by
  have h (x : ℝ) (hx : x ∈ Ioo (0:ℝ) 1) :
      ‖project v (displacement a b x) • score a b x‖ ≤ 1008 * L x ^ 2 * x * (1-x) := by
    rw [norm_smul,Real.norm_eq_abs]
    apply (mul_le_mul (velocity_bound ha hb hx hv) (score_le ha hb hx) (norm_nonneg _)
      ((abs_nonneg _).trans (velocity_bound ha hb hx hv))).trans_eq
    ring
  have hf : Tendsto (fun x : ℝ ↦ 1-x) (𝓝[<] 1) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]
    constructor
    · simpa using ((show Continuous (fun x : ℝ ↦ 1-x) by fun_prop).continuousAt
        (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
    filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
  constructor
  · apply squeeze_zero_norm' _ boundary_L
    filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with x hx using h x hx
  apply squeeze_zero_norm' _ (boundary_L.comp hf)
  filter_upwards [Ioo_mem_nhdsLT zero_lt_one] with x hx
  simp only [Function.comp_apply,L_flip,sub_sub_cancel]
  exact (h x hx).trans_eq (by ring)

end Asymptotics.FKMLJoint
