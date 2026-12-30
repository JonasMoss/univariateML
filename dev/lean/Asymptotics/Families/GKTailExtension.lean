module

public import Asymptotics.Families.GKTailFit
public import Asymptotics.Families.GKBounds
import all Asymptotics.Families.GKConsistency
import all UnivariateML.Family.GKFit

set_option linter.style.header false

/-!
# Smooth extension of the g-and-k model through zero tail

The derivative of the skew transform is at least 1/500. The extra
term in the Jacobian factor has magnitude at most 4 times the absolute
tail. Thus a small negative tail preserves monotonicity. The inverse
is bounded by a quadratic in the standardized data even on the extension.

## Deviations

Negative tails are used to differentiate through zero only. They are
excluded from every estimation domain.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKTail.Regular

noncomputable section

variable {p q : Param} {g z : ℝ}

def Ext : Set Param := {p | 0 < p.1.2 ∧ -(1 / 4000) < p.2}

theorem ext_open : IsOpen Ext :=
  (isOpen_lt (continuous_const (y := (0:ℝ)))
    (show Continuous (fun p : Param ↦ p.1.2) by fun_prop)).inter
    (isOpen_lt (continuous_const (y := -(1 / 4000:ℝ))) continuous_snd)

theorem extend (hp : p ∈ D) : p ∈ Ext := ⟨hp.1, (by norm_num : -(1 / 4000:ℝ) < 0).trans_le hp.2⟩

theorem M_lower {k : ℝ} (hk : -(1 / 4000) < k) (g z : ℝ) :
    1 / 1000 ≤ M (GK.shape g) k z := by
  unfold M
  have h := mul_le_mul_of_nonneg_right hk.le ((GK.regular g).monoP z)
  linarith [GKFit.slope g z, GKConsistency.skew_bound g z]

theorem pos_jac (hp : p ∈ Ext) (g z : ℝ) : 0 < jac (GK.shape g) p.1.2 p.2 z :=
  mul_pos (mul_pos hp.1 (exp_pos _)) ((by norm_num : (0:ℝ) < 1 / 1000).trans_le
    (M_lower hp.2 g z))

theorem deriv_Q (g z : ℝ) (p : Param) :
    HasDerivAt (Q g p) (jac (GK.shape g) p.1.2 p.2 z) z :=
  derivative _ _ _ _ (GK.deriv_B g z) (GK.deriv_L g z)

theorem increasing (hp : p ∈ Ext) (g : ℝ) : StrictMono (Q g p) := by
  apply strictMono_of_deriv_pos
  intro z
  rw [(deriv_Q g z p).deriv]
  exact pos_jac hp g z

theorem absB (g z : ℝ) : |z| / 5 ≤ |(GK.shape g).B z| := by
  dsimp [GK.shape]
  rw [abs_mul, abs_of_pos (by positivity :
    0 < (9 * exp (g * z) + 1) / (5 * (exp (g * z) + 1)))]
  by_cases hz : z = 0
  · simp [hz]
  field_simp
  linarith [exp_pos (g * z)]

theorem inner_bound {k : ℝ} (hk : -(1 / 4000) < k) (g z : ℝ) :
    |z| ≤ 1 + 50 * (exp (k * (GK.shape g).L z) * (GK.shape g).B z) ^ 2 := by
  by_cases hz : |z| ≤ 1
  · exact hz.trans (le_add_of_nonneg_right (by positivity))
  let L := (GK.shape g).L z
  have hl : 0 ≤ L := log_nonneg (by nlinarith)
  have he : exp (-(2 * (k * L))) ≤ 2 * |z| := by
    apply le_of_sq_le_sq _ (by positivity)
    rw [← exp_nat_mul]
    have h := exp_le_exp.mpr (show (2:ℕ) * -(2 * (k * L)) ≤ L by
      push_cast; nlinarith [mul_le_mul_of_nonneg_right hk.le hl])
    refine h.trans ?_
    unfold L
    dsimp [GK.shape]
    rw [exp_log (by positivity)]
    nlinarith [sq_abs z]
  rw [mul_pow]
  have hh := mul_le_mul_of_nonneg_left he (abs_nonneg z)
  have hb := pow_le_pow_left₀ (by positivity : 0 ≤ |z| / 5) (absB g z) 2
  rw [sq_abs] at hb
  have hm : |z| * exp (-(2 * (k * L))) ≤ 50 * (GK.shape g).B z ^ 2 := by nlinarith
  rw [exp_neg] at hm
  have h' := mul_le_mul_of_nonneg_right hm (exp_pos (2 * (k * L))).le
  rw [mul_assoc, inv_mul_cancel₀ (exp_pos _).ne', mul_one, two_mul, exp_add] at h'
  unfold L at h'
  nlinarith

theorem inv_bound (hp : p ∈ Ext) (g z : ℝ) :
    |z| ≤ 1 + 50 * ((Q g p z - p.1.1) / p.1.2) ^ 2 := by
  rw [Q, forward, add_sub_cancel_left, mul_assoc, mul_div_cancel_left₀ _ hp.1.ne']
  exact inner_bound hp.2 g z

theorem onto (hp : p ∈ Ext) (g : ℝ) : Function.Surjective (Q g p) := by
  intro x
  let b := 2 + 50 * ((x - p.1.1) / p.1.2) ^ 2
  have hb : 0 < b := by unfold b; positivity
  have h0 : Q g p 0 = p.1.1 := by simp [Q, forward, GK.shape]
  have hc : Continuous (Q g p) :=
    continuous_iff_continuousAt.mpr fun z ↦ (deriv_Q g z p).continuousAt
  suffices h : x ∈ Icc (Q g p (-b)) (Q g p b) from by
    obtain ⟨z, _, hz⟩ := intermediate_value_Icc (neg_le_self hb.le) hc.continuousOn h
    exact ⟨z, hz⟩
  change Q g p (-b) ≤ x ∧ x ≤ Q g p b
  constructor
  · by_contra! hn
    have hneg : Q g p (-b) ≤ p.1.1 := ((increasing hp g).monotone
      (neg_nonpos.mpr hb.le)).trans_eq h0
    have h := inv_bound hp g (-b)
    rw [abs_neg, abs_of_pos hb, div_pow] at h
    have h' := div_le_div_of_nonneg_right
      (show (Q g p (-b) - p.1.1) ^ 2 ≤ (x - p.1.1) ^ 2 by nlinarith) (sq_nonneg p.1.2)
    have he' : b = 2 + 50 * ((x - p.1.1) ^ 2 / p.1.2 ^ 2) := by simp [b, div_pow]
    linarith
  · by_contra! hn
    have hpos : p.1.1 ≤ Q g p b := h0.symm.trans_le ((increasing hp g).monotone hb.le)
    have h := inv_bound hp g b
    rw [abs_of_pos hb, div_pow] at h
    have h' := div_le_div_of_nonneg_right
      (show (Q g p b - p.1.1) ^ 2 ≤ (x - p.1.1) ^ 2 by nlinarith) (sq_nonneg p.1.2)
    have he' : b = 2 + 50 * ((x - p.1.1) ^ 2 / p.1.2 ^ 2) := by simp [b, div_pow]
    linarith

theorem eval (hp : p ∈ Ext) (g x : ℝ) : Q g p (inv g x p) = x :=
  Function.rightInverse_invFun (onto hp g) x

theorem inverse (hp : p ∈ Ext) (g z : ℝ) : inv g (Q g p z) p = z :=
  Function.leftInverse_invFun (increasing hp g).injective z

def logD (g x : ℝ) (p : Param) := score (GK.shape g) p.1.2 p.2 (inv g x p)

theorem logD_eq (hp : p ∈ D) (g x : ℝ) : logD g x p = L g x p :=
  (L_inv hp g x).symm

theorem inv_cont (g x : ℝ) : ContinuousOn (inv g x) Ext := by
  intro p hp
  apply tendsto_order.2
  constructor
  · intro y hy
    have h : Q g p y < x := ((increasing hp g) hy).trans_eq (eval hp g x)
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (((continuous_Q g y).tendsto p).eventually (Iio_mem_nhds h))] with q hq hu
    exact (increasing hq g).lt_iff_lt.mp (lt_of_lt_of_eq hu (eval hq g x).symm)
  · intro y hy
    have h : x < Q g p y := (eval hp g x).symm.trans_lt ((increasing hp g) hy)
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (((continuous_Q g y).tendsto p).eventually (Ioi_mem_nhds h))] with q hq hu
    exact (increasing hq g).lt_iff_lt.mp ((eval hq g x).trans_lt hu)


theorem inv_data (hp : p ∈ Ext) (g : ℝ) : Continuous (fun x ↦ inv g x p) := by
  let e := (increasing hp g).orderIsoOfSurjective _ (onto hp g)
  have he : (fun x ↦ inv g x p) = e.symm := by
    funext x
    obtain ⟨z, rfl⟩ := onto hp g x
    exact (inverse hp g z).trans (e.symm_apply_apply z).symm
  rw [he]
  exact e.symm.continuous

theorem log_data (hp : p ∈ Ext) (g : ℝ) : Continuous (fun x ↦ logD g x p) := by
  have hi := inv_data hp g
  unfold logD score
  refine Continuous.sub (by fun_prop) (Continuous.log ?_ (fun x ↦ (pos_jac hp g _).ne'))
  unfold jac
  have hr := GK.regular g
  exact (continuous_const.mul (continuous_const.mul (hr.contL.comp hi)).rexp).mul
    ((hr.contD.comp hi).add (continuous_const.mul ((hr.contP.comp hi).mul (hr.contB.comp hi))))

def density (g : ℝ) (p : Param) (x : ℝ) := (sqrt (2 * π))⁻¹ * exp (logD g x p)

theorem pdf_eq (hp : p ∈ Ext) (g z : ℝ) :
    jac (GK.shape g) p.1.2 p.2 z * density g p (Q g p z) = gaussianPDFReal 0 1 z := by
  rw [density, logD, inverse hp, score, exp_sub, exp_log (pos_jac hp g z), gaussianPDFReal_def]
  simp only [NNReal.coe_one, mul_one, sub_zero]
  have hj := pos_jac hp g z
  field_simp

theorem subst_Q (hp : p ∈ Ext) (g : ℝ) (f : ℝ → ℝ) :
    (∫ x, f x) = ∫ z, jac (GK.shape g) p.1.2 p.2 z * f (Q g p z) := by
  have he : Q g p '' univ = univ := by rw [image_univ, (onto hp g).range_eq]
  have hh := integral_image_eq_integral_abs_deriv_smul MeasurableSet.univ
    (fun z _ ↦ (deriv_Q g z p).hasDerivWithinAt) (increasing hp g).injective.injOn f
  simpa only [he, setIntegral_univ, abs_of_pos (pos_jac hp g _), smul_eq_mul] using hh

theorem normalized (hp : p ∈ Ext) (g : ℝ) : (∫ x, density g p x) = 1 := by
  rw [subst_Q hp g]
  simp_rw [pdf_eq hp]
  exact integral_gaussianPDFReal_eq_one _ (by norm_num)

theorem cdf (hp : p ∈ Ext) (g x : ℝ) :
    (∫ y in Iic x, density g p y) = Φ (inv g x p) := by
  obtain ⟨z, rfl⟩ := onto hp g x
  rw [inverse hp, ← integral_indicator measurableSet_Iic, subst_Q hp g, Φ,
    ← integral_indicator_one measurableSet_Iic, integral_gaussianReal_eq_integral_smul
      (by norm_num)]
  apply integral_congr_ae
  refine ae_of_all _ fun y ↦ ?_
  dsimp only
  by_cases h : y ≤ z
  · have hh := (increasing hp g).monotone h
    rw [indicator_of_mem (mem_Iic.mpr hh), indicator_of_mem (mem_Iic.mpr h),
      pdf_eq hp, smul_eq_mul, Pi.one_apply, mul_one]
  · have hh : ¬ Q g p y ≤ Q g p z := fun hh ↦ h ((increasing hp g).le_iff_le.mp hh)
    rw [indicator_of_notMem (show Q g p y ∉ Iic (Q g p z) from hh),
      indicator_of_notMem (show y ∉ Iic z from h), mul_zero, smul_zero]

end
end Asymptotics.GKTail.Regular
end
