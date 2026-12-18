module

public import Asymptotics.Families.LeftGB2DoubleParetoExperiment

set_option linter.style.header false

/-! # Width increments at a double Pareto join

The smoothing profile is zero at the sharp join. Its width increments
are bounded by an exponential envelope at the largest width under
consideration. The square of this envelope has integral proportional
to that width. This gives a quadratic modulus on the cube-root scale.

## Deviations

The join is centered at zero and the two sharp rates are held fixed.
-/

@[expose] public section
open Real Filter Topology MeasureTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoMoment LeftGB2DoubleParetoDrift GB2DoubleParetoEnvelope
noncomputable section

def layer (u x : ℝ) := u * kernel (x/u)

theorem bump_eq (A B u x : ℝ) : bump A B u x = (A+B) * layer u x := by
  simp [bump,GB2DoubleParetoLayerDegenerate.residual,layer,kernel]

@[simp] theorem layer_zero (x : ℝ) : layer 0 x = 0 := by simp [layer]

theorem layer_bounds {u : ℝ} (hu : 0 ≤ u) (x : ℝ) :
    0 ≤ layer u x ∧ layer u x ≤ u := by
  exact ⟨mul_nonneg hu (kernel_pos _).le, mul_le_of_le_one_right hu
    ((kernel_bound _).trans (exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg _))))⟩

theorem layer_mono {s t : ℝ} (hs : 0 ≤ s) (hst : s < t) (x : ℝ) :
    layer s x < layer t x := by
  have ht := hs.trans_lt hst
  rcases hs.eq_or_lt with rfl|hs
  · rw [layer_zero]
    exact mul_pos ht (kernel_pos _)
  refine lt_of_le_of_lt (mul_le_mul_of_nonneg_left ?_ hs.le)
    (mul_lt_mul_of_pos_right hst (kernel_pos (x/t)))
  unfold kernel
  rw [abs_div,abs_div,abs_of_pos hs,abs_of_pos ht]
  exact log_le_log (by positivity) (add_le_add_right (exp_le_exp.mpr
    (neg_le_neg (div_le_div_of_nonneg_left (abs_nonneg _) hs hst.le))) _)

private theorem soft_diff {a b : ℝ} (h : a ≤ b) :
    log (1+exp (-a)) - log (1+exp (-b)) ≤ exp (-a) * (b-a) := by
  have he : exp (-b) ≤ exp (-a) := exp_le_exp.mpr (neg_le_neg h)
  calc
    _ = log ((1+exp (-a))/(1+exp (-b))) := (log_div (by positivity) (by positivity)).symm
    _ ≤ (1+exp (-a))/(1+exp (-b)) - 1 := log_le_sub_one_of_pos (by positivity)
    _ = (exp (-a)-exp (-b))/(1+exp (-b)) := by field_simp; ring
    _ ≤ exp (-a)-exp (-b) := div_le_self (sub_nonneg.mpr he) (by linarith [exp_pos (-b)])
    _ ≤ _ := by
      have hx := mul_le_mul_of_nonneg_left (add_one_le_exp (a-b)) (exp_pos (-a)).le
      rw [← exp_add,show -a+(a-b) = -b by ring] at hx
      linarith

private theorem layer_diff {s t T : ℝ} (hs : 0 ≤ s) (hst : s < t) (ht : t ≤ T) (x : ℝ) :
    layer t x - layer s x ≤ (t-s) * (2 * exp (-|x|/(2*T))) := by
  have ht' := hs.trans_lt hst
  have hT := ht'.trans_le ht
  let z := |x|/t
  have hz : 0 ≤ z := by unfold z; positivity
  have h₁ : layer t x - layer s x ≤ (t-s) * ((1+z)*exp (-z)) := by
    have hk : kernel (x/t) ≤ exp (-z) := by
      simpa only [z,abs_div,abs_of_pos ht'] using kernel_bound (x/t)
    have hh : s*(kernel (x/t)-kernel (x/s)) ≤ (t-s)*z*exp (-z) := by
      rcases hs.eq_or_lt with rfl|hs
      · rw [zero_mul]
        positivity
      have h := mul_le_mul_of_nonneg_left
        (soft_diff (div_le_div_of_nonneg_left (abs_nonneg x) hs hst.le)) hs.le
      unfold kernel z
      rw [abs_div,abs_div,abs_of_pos ht',abs_of_pos hs]
      refine h.trans_eq ?_
      field_simp
    unfold layer
    linarith only [hh,mul_le_mul_of_nonneg_left hk (sub_nonneg.mpr hst.le)]
  refine h₁.trans (mul_le_mul_of_nonneg_left ?_ (sub_nonneg.mpr hst.le))
  calc
    _ ≤ (2*exp (z/2))*exp (-z) := by
      gcongr
      linarith [add_one_le_exp (z/2)]
    _ ≤ _ := by
      rw [mul_assoc,← exp_add,show z/2 + -z = -(z/2) by ring,neg_div]
      apply mul_le_mul_of_nonneg_left _ (by norm_num)
      apply exp_le_exp.mpr
      rw [neg_le_neg_iff,show z/2 = |x|/(2*t) by unfold z; ring]
      exact div_le_div_of_nonneg_left (abs_nonneg x) (by positivity) (by linarith)

theorem layer_increment {s t T : ℝ} (hs : 0 ≤ s) (ht : 0 ≤ t)
    (hsT : s ≤ T) (htT : t ≤ T) (x : ℝ) :
    |layer s x - layer t x| ≤ |s-t| * (2 * exp (-|x|/(2*T))) := by
  rcases lt_trichotomy s t with h|h|h
  · rw [abs_sub_comm,abs_of_pos (sub_pos.mpr (layer_mono hs h x)),
      abs_of_neg (sub_neg.mpr h),neg_sub]
    exact layer_diff hs h htT x
  · subst t; simp
  · rw [abs_of_pos (sub_pos.mpr (layer_mono ht h x)),abs_of_pos (sub_pos.mpr h)]
    exact layer_diff ht h hsT x

theorem layer_measurable (u : ℝ) : Measurable (layer u) := by
  unfold layer kernel
  fun_prop

theorem layer_scale {r : ℝ} (hr : 0 < r) (u x : ℝ) :
    layer (r*u) (r*x) = r*layer u x := by
  unfold layer
  rw [mul_div_mul_left _ _ hr.ne',mul_assoc]

end
end Asymptotics.GB2Cubic
end
