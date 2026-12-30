module

public import Asymptotics.Families.GKConsistency
public import UnivariateML.Family.GKTail
import all Asymptotics.Families.GQuantileTransport
import Mathlib.LinearAlgebra.Matrix.Notation

set_option linter.style.header false

/-!
# The g-and-k likelihood with varying tail

Use the public median, scale and tail as parameters. The normalizing
constant cancels in log likelihood differences. The inverse quantile
is continuous in these coordinates because the endpoints of every
bracketing interval continue to bracket the observation nearby.

## Deviations

Skew is fixed. All comparisons use the nonnegative tail branch.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport
open scoped Matrix ENNReal

namespace Asymptotics.GKTail

noncomputable section

abbrev Param := (ℝ × ℝ) × ℝ

def D : Set Param := {p | 0 < p.1.2 ∧ 0 ≤ p.2}

def loc (p : Param) : GQuantileWald.V := !₂[p.1.1, p.1.2]

def Q (g : ℝ) (p : Param) := forward (GK.shape g) p.1.1 p.1.2 p.2

def inv (g x : ℝ) (p : Param) := Function.invFun (Q g p) x

def L (g x : ℝ) (p : Param) := GQuantileWald.L (base (GK.shape g) p.2) x (loc p)

def μ (g : ℝ) (p : Param) := law (GK.shape g) p.2 (loc p)

variable {p q : Param} {g z : ℝ}

theorem loc_mem (hp : p ∈ D) : loc p ∈ GQuantileWald.D := hp.1

theorem mono (hp : p ∈ D) (g : ℝ) : StrictMono (Q g p) :=
  GK.increasing _ _ hp.1 hp.2

theorem surj (hp : p ∈ D) (g : ℝ) : Function.Surjective (Q g p) :=
  fun x ↦ GKFit.inverse_exists x p.1.1 g hp.1 hp.2

theorem eval_inv (hp : p ∈ D) (g x : ℝ) : Q g p (inv g x p) = x :=
  Function.rightInverse_invFun (surj hp g) x

theorem inv_eval (hp : p ∈ D) (g z : ℝ) : inv g (Q g p z) p = z :=
  Function.leftInverse_invFun (mono hp g).injective z

theorem Q_cont (hp : p ∈ D) (g : ℝ) : Continuous (Q g p) :=
  (GKConsistency.transport g hp.2).cont (loc p)

theorem continuous_Q (g z : ℝ) : Continuous (fun p ↦ Q g p z) := by
  unfold Q forward
  fun_prop

theorem continuous_inv (g x : ℝ) : ContinuousOn (inv g x) D := by
  intro p hp
  apply tendsto_order.2
  constructor
  · intro y hy
    have h : Q g p y < x := ((mono hp g) hy).trans_eq (eval_inv hp g x)
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (((continuous_Q g y).tendsto p).eventually (Iio_mem_nhds h))] with q hq hu
    exact (mono hq g).lt_iff_lt.mp (lt_of_lt_of_eq hu (eval_inv hq g x).symm)
  · intro y hy
    have h : x < Q g p y := (eval_inv hp g x).symm.trans_lt ((mono hp g) hy)
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (((continuous_Q g y).tendsto p).eventually (Ioi_mem_nhds h))] with q hq hu
    exact (mono hq g).lt_iff_lt.mp ((eval_inv hq g x).trans_lt hu)

theorem L_eval (hp : p ∈ D) (g z : ℝ) :
    L g (Q g p z) p = score (GK.shape g) p.1.2 p.2 z :=
  (GKConsistency.transport g hp.2).score_eq (loc_mem hp) z

theorem L_inv (hp : p ∈ D) (g x : ℝ) :
    L g x p = score (GK.shape g) p.1.2 p.2 (inv g x p) := by
  simpa only [eval_inv hp] using L_eval hp g (inv g x p)

theorem L_cont (hp : p ∈ D) (g : ℝ) : Continuous (fun x ↦ L g x p) :=
  (((GKConsistency.transport g hp.2).base_cont.comp
    ((continuous_id.sub continuous_const).div_const _))).sub continuous_const

theorem continuous_L (g x : ℝ) : ContinuousOn (L g x) D := by
  apply ContinuousOn.congr _ (fun p hp ↦ L_inv hp g x)
  unfold score
  have hi := continuous_inv g x
  apply ContinuousOn.sub (by fun_prop)
  apply ContinuousOn.log
  · have hd := (GK.regular g).contD
    have hl := (GK.regular g).contL
    have hb := (GK.regular g).contB
    have ht := (GK.regular g).contP
    unfold jac
    fun_prop
  · exact fun p hp ↦ ((GK.regular g).positive hp.1 hp.2 _).ne'

theorem prob (hp : p ∈ D) (g : ℝ) : IsProbabilityMeasure (μ g p) :=
  (Measure.isProbabilityMeasure_map_iff (Q_cont hp g).measurable.aemeasurable).mpr inferInstance

theorem atomless (hp : p ∈ D) (g x : ℝ) : μ g p {x} = 0 := by
  obtain ⟨z, rfl⟩ := surj hp g x
  change (gaussianReal 0 1).map (Q g p) {Q g p z} = 0
  rw [Measure.map_apply (Q_cont hp g).measurable (measurableSet_singleton _),
    show Q g p ⁻¹' {Q g p z} = {z} by ext y; exact (mono hp g).injective.eq_iff]
  exact gaussianReal_absolutelyContinuous 0 one_ne_zero (measure_singleton _)

theorem entropy (hp : p ∈ D) (g : ℝ) : Integrable (fun x ↦ L g x p) (μ g p) :=
  (GKConsistency.transport g hp.2).entropy (loc_mem hp)
    (fun z ↦ GKConsistency.entropy_bound g z hp.2)

def dens (g : ℝ) (p : Param) (x : ℝ) := (sqrt (2 * π))⁻¹ * exp (L g x p)

theorem pdf (hp : p ∈ D) (g z : ℝ) :
    jac (GK.shape g) p.1.2 p.2 z * dens g p (Q g p z) = gaussianPDFReal 0 1 z :=
  (GKConsistency.transport g hp.2).pdf (loc_mem hp) z

theorem change (hp : p ∈ D) (g : ℝ) (f : ℝ → ℝ) :
    (∫ x, f x) = ∫ z, jac (GK.shape g) p.1.2 p.2 z * f (Q g p z) :=
  (GKConsistency.transport g hp.2).change (loc_mem hp) f

theorem ratio (hp : p ∈ D) (hq : q ∈ D) (g : ℝ) :
    (∫ x, exp (L g x q - L g x p) ∂μ g p) = 1 := by
  have hc : Continuous (fun x ↦ exp (L g x q - L g x p)) :=
    ((L_cont hq g).sub (L_cont hp g)).rexp
  change (∫ x, exp (L g x q - L g x p) ∂(gaussianReal 0 1).map (Q g p)) = 1
  rw [integral_map (Q_cont hp g).measurable.aemeasurable hc.aestronglyMeasurable,
    integral_gaussianReal_eq_integral_smul (by norm_num)]
  calc
    _ = ∫ x, dens g q x := by
      rw [change hp g (dens g q)]
      apply integral_congr_ae
      refine ae_of_all _ fun z ↦ ?_
      dsimp only
      rw [← pdf hp g z, smul_eq_mul, exp_sub]
      unfold dens
      field_simp
    _ = 1 := by
      rw [change hq g]
      simp_rw [pdf hq]
      exact integral_gaussianPDFReal_eq_one _ (by norm_num)

end
end Asymptotics.GKTail
end
