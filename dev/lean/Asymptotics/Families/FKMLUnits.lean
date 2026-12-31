module

public import Asymptotics.Families.FKMLGlobalBase
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Changing physical units of an FKML fit

Issue #142. A positive affine change acts on observations and on both
physical coefficients. The log likelihood changes by the same finite
constant for every candidate, including contact and zero-density cases.

## Deviations
None. The equalities for the coefficient errors need no support or
consistency assumption on the fitted parameter.
-/

@[expose] public section
noncomputable section
open Real Set Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLUnits

variable {p q : Chart} {k : ℝ}

/-- Put the true location at one and multiply all lengths by `k`. -/
def change (p : Chart) (k x : ℝ) := 1 + k * (x - p.1.1)

def units (p : Chart) (k : ℝ) (q : Chart) : Chart :=
  ((change p k q.1.1, k * q.1.2), q.2)

def restore (p : Chart) (k : ℝ) (z : Chart) : Chart :=
  ((p.1.1 + (z.1.1 - 1) / k, z.1.2 / k), z.2)

theorem continuous_units (p : Chart) (k : ℝ) : Continuous (units p k) := by
  unfold units change
  fun_prop

theorem restore_units (p : Chart) (hk : 0 < k) (q : Chart) :
    restore p k (units p k q) = q := by
  simp [restore,units,change,hk.ne']

theorem units_restore (p : Chart) (hk : 0 < k) (z : Chart) :
    units p k (restore p k z) = z := by
  simp [restore,units,change,mul_div_cancel₀ _ hk.ne']

theorem units_domain (p : Chart) (hk : 0 < k) (q : Chart) :
    units p k q ∈ domain ↔ q ∈ domain := by
  simp only [domain,mem_ofPred_eq,units,mul_pos_iff_of_pos_left hk]

theorem units_physical (p : Chart) (k : ℝ) (q : Chart) (u : ℝ) :
    physical (units p k q) u = change p k (physical q u) := by
  simp only [physical,units,change]
  ring

theorem units_contact (p : Chart) (hk : 0 < k) (q : Chart) (x : ℝ) :
    contact (units p k q) (change p k x) ↔ contact q x := by
  have hl : change p k x = change p k q.1.1 - k * q.1.2 ↔ x = q.1.1 - q.1.2 := by
    conv_rhs => rw [← mul_right_inj' hk.ne']
    unfold change
    constructor <;> intro h <;> linarith
  have hr : change p k x = change p k q.1.1 + k * q.1.2 ↔ x = q.1.1 + q.1.2 := by
    conv_rhs => rw [← mul_right_inj' hk.ne']
    unfold change
    constructor <;> intro h <;> linarith
  simp only [contact,units,hl,hr]

theorem units_density (p : Chart) (hk : 0 < k) (hq : q ∈ domain) (x : ℝ) :
    density (change p k x) (units p k q) = density x q * k⁻¹ := by
  by_cases h : ∃ u ∈ Ioo (0:ℝ) 1, physical q u = x
  · obtain ⟨u,hu,rfl⟩ := h
    rw [← units_physical, density_on ((units_domain p hk q).mpr hq) hu, density_on hq hu]
    simp only [weight,units,mul_assoc,mul_inv_rev]
  have h' : ¬ ∃ u ∈ Ioo (0:ℝ) 1, physical (units p k q) u = change p k x := by
    simpa only [units_physical,change,add_right_inj,mul_right_inj' hk.ne',sub_left_inj] using h
  rw [density,dite_eq_right h',density,dite_eq_right h,units_contact p hk]
  split
  · simp only [units,← mul_assoc]
    rw [mul_right_comm,mul_inv_rev,mul_comm]
  rw [zero_mul]

theorem units_logE (p : Chart) (hk : 0 < k) (hq : q ∈ domain) (x : ℝ) :
    logE (change p k x) (units p k q) = logE x q + (log k⁻¹ : ℝ) := by
  simp only [logE,AffinityWindow.logL,units_density p hk hq]
  by_cases h : density x q = 0
  · simp [h]
  simp [h,hk.ne',Real.log_mul h (inv_ne_zero hk.ne')]

theorem units_total (p : Chart) (hk : 0 < k) (hq : q ∈ domain) (x : ℕ → ℝ) (n : ℕ) :
    (∑ j ∈ Finset.range n, logE (change p k (x j)) (units p k q)) =
      (∑ j ∈ Finset.range n, logE (x j) q) + ((n • log k⁻¹ : ℝ) : EReal) := by
  simp only [units_logE p hk hq,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,
    EReal.coe_nsmul]

/-- True scale `c` in the canonical experiment, true scale `p.1.2` in the data. -/
def standard (c : ℝ) (p : Chart) := units p (c / p.1.2)

theorem standard_self (c : ℝ) (hp : p ∈ domain) :
    standard c p p = ((1,c),p.2) := by
  simp [standard,units,change,hp.1.ne']

/-- Errors in original coefficient order. Rates may differ in every coordinate. -/
def errors (r p q : Chart) : Chart :=
  ((r.1.1 * (q.1.1 - p.1.1),r.1.2 * (q.1.2 - p.1.2)),
    r.2.1 * (q.2.1 - p.2.1),r.2.2 * (q.2.2 - p.2.2))

def lengths (k : ℝ) (z : Chart) : Chart := ((k*z.1.1,k*z.1.2),z.2)

theorem errors_units (p : Chart) (hk : 0 < k) (r q : Chart) :
    lengths k⁻¹ (errors r (units p k p) (units p k q)) = errors r p q := by
  simp only [lengths,errors,units,change,Prod.mk.injEq,and_true]
  constructor <;> field_simp
  ring

/-- Inward movement at a contact point, with either side at shape one. -/
theorem contact_displacement {m σ : ℝ} (hσ : 0 < σ) (t : ℝ) (q : Chart) :
    let x := standard 1 ((m,σ),1,t) q
    let y := standard 1 ((m,σ),t,1) q
    σ * (x.1.1-x.1.2/x.2.1) = (q.1.1-q.1.2/q.2.1) - (m-σ) ∧
    σ * (2-(y.1.1+y.1.2/y.2.2)) = (m+σ) - (q.1.1+q.1.2/q.2.2) := by
  simp only [standard,units,change,div_eq_mul_inv]
  constructor <;> field_simp <;> ring

/-- Convert a reported signed coefficient error in the unit-scale experiment.
For a report written as inward motion, negate the corresponding identity. -/
theorem contact_errors {m σ : ℝ} (hσ : 0 < σ) (a b r : ℝ) (q : Chart) :
    let z := standard 1 ((m,σ),a,b) q
    σ * (r*(z.1.1-1)) = r*(q.1.1-m) ∧ σ * (r*(z.1.2-1)) = r*(q.1.2-σ) ∧ z.2 = q.2 := by
  simp only [standard,units,change,and_true]
  constructor <;> field_simp
  ring

end Asymptotics.FKMLUnits
