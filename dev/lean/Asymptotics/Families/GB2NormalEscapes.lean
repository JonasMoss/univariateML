module

public import Asymptotics.Families.GB2NormalChart
public import Asymptotics.Families.GB2DoubleParetoEnvelope
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-! # The remaining log-scale GB2 endpoint laws

Double Pareto and either one-sided Pareto have piecewise affine log
densities with at most one kink. Thus one of two fixed second differences
vanishes, whereas both are strictly negative for Gaussian log densities.

## Deviations

One-sided supports include the cut. Their log densities have affine
extensions to the whole line, used for evaluation only on the support.
-/

@[expose] public section
open Real Set MeasureTheory
namespace Asymptotics.GB2Normal
open GB2DoubleParetoEnvelope

/-- The two-sided exponential and the two one-sided exponential limits
on the log observation scale. The support is part of the trial. -/
def Escape (D : Set ℝ) (g : ℝ → ℝ) : Prop :=
  (∃ a b m : ℝ, 0 < a ∧ 0 < b ∧ D = univ ∧ g = limitLog a b m) ∨
  (∃ a m : ℝ, 0 < a ∧ D = Ici m ∧ g = fun y ↦ log a - a*(y-m)) ∨
  (∃ a m : ℝ, 0 < a ∧ D = Iic m ∧ g = fun y ↦ log a - a*(m-y))

private theorem limit_concave {a b : ℝ} (ha : 0 < a) (hb : 0 < b) (m : ℝ) :
    ConcaveOn ℝ univ (limitLog a b m) := by
  have h : Convex ℝ (univ : Set ℝ) := convex_univ
  have hl := ((convexOn_const m h).sub (concaveOn_id h)).sup (convexOn_const 0 h)
  have hr := ((convexOn_id h).sub (concaveOn_const m h)).sup (convexOn_const 0 h)
  exact ((concaveOn_const (log (a*b/(a+b))) h).sub (hl.smul ha.le)).sub (hr.smul hb.le)

theorem escape_valid {D : Set ℝ} {g : ℝ → ℝ} (he : Escape D g) :
    MeasurableSet D ∧ Measurable g ∧ ConcaveOn ℝ D g ∧
    IntegrableOn (fun z ↦ exp (g z)) D volume ∧ (∫ z in D, exp (g z)) = 1 := by
  rcases he with ⟨a,b,m,ha,hb,rfl,rfl⟩|⟨a,m,ha,rfl,rfl⟩|⟨a,m,ha,rfl,rfl⟩
  · have hm := (continuous_limit a b m).measurable
    have hn := limit_normalized ha hb m
    have hi : Integrable (fun z ↦ exp (limitLog a b m z)) :=
      (lintegral_ofReal_ne_top_iff_integrable hm.exp.aestronglyMeasurable
        (ae_of_all _ fun _ ↦ (exp_pos _).le)).mp (by rw [hn]; simp)
    refine ⟨MeasurableSet.univ,hm,limit_concave ha hb m,hi.integrableOn,?_⟩
    rw [Measure.restrict_univ]
    rw [← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ fun _ ↦ (exp_pos _).le)] at hn
    exact ENNReal.ofReal_eq_one.mp hn
  · have h : Convex ℝ (Ici m) := convex_Ici m
    refine ⟨measurableSet_Ici,by fun_prop,
      (concaveOn_const (log a) h).sub (((convexOn_id h).sub (concaveOn_const m h)).smul ha.le),?_⟩
    have e (z : ℝ) : exp (log a - a*(z-m)) = (a / exp (-a*m)) * exp (-a*z) := by
      rw [show log a - a*(z-m) = log a - (-a*m) + -a*z by ring,exp_add,exp_sub,exp_log ha]
    simp_rw [e]
    constructor
    · rw [integrableOn_Ici_iff_integrableOn_Ioi]
      exact (integrableOn_exp_mul_Ioi (neg_neg_of_pos ha) m).const_mul _
    rw [integral_const_mul,integral_Ici_eq_integral_Ioi,integral_exp_mul_Ioi (neg_neg_of_pos ha)]
    field_simp
  · have h : Convex ℝ (Iic m) := convex_Iic m
    refine ⟨measurableSet_Iic,by fun_prop,
      (concaveOn_const (log a) h).sub (((convexOn_const m h).sub (concaveOn_id h)).smul ha.le),?_⟩
    have e (z : ℝ) : exp (log a - a*(m-z)) = (a / exp (a*m)) * exp (a*z) := by
      rw [show log a - a*(m-z) = log a - a*m + a*z by ring,exp_add,exp_sub,exp_log ha]
    simp_rw [e]
    refine ⟨(integrableOn_exp_mul_Iic ha m).const_mul _,?_⟩
    rw [integral_const_mul,integral_exp_mul_Iic ha]
    field_simp

/-- One of the test intervals is entirely on a single affine branch. -/
theorem escape_kink {D : Set ℝ} {g : ℝ → ℝ} (he : Escape D g) :
    g (-2) + g 0 = 2 * g (-1) ∨ g 0 + g 2 = 2 * g 1 := by
  rcases he with ⟨a,b,m,ha,hb,rfl,rfl⟩|⟨a,m,ha,rfl,rfl⟩|⟨a,m,ha,rfl,rfl⟩
  · rcases le_total 0 m with hm|hm
    · have e (y : ℝ) (hy : y ≤ 0) : limitLog a b m y = log (a*b/(a+b)) - a*(m-y) := by
        rw [limitLog,max_eq_left (sub_nonneg.mpr (hy.trans hm)),
          max_eq_right (sub_nonpos.mpr (hy.trans hm)),mul_zero,sub_zero]
      left
      rw [e _ (by norm_num),e _ le_rfl,e _ (by norm_num)]
      ring
    have e (y : ℝ) (hy : 0 ≤ y) : limitLog a b m y = log (a*b/(a+b)) - b*(y-m) := by
      rw [limitLog,max_eq_right (sub_nonpos.mpr (hm.trans hy)),
        max_eq_left (sub_nonneg.mpr (hm.trans hy)),mul_zero,sub_zero]
    right
    rw [e _ le_rfl,e _ (by norm_num),e _ (by norm_num)]
    ring
  · left; ring
  · left; ring

end Asymptotics.GB2Normal
end
