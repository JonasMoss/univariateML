module

public import Asymptotics.Families.GKSkewLogistic
import Mathlib.Analysis.Calculus.FDeriv.OfCompLeft

set_option linter.style.header false

/-!
# Inverse quantile derivative with free skew

The affine chart records which coefficients are fitted. The Jacobian
of the map sending a parameter and a normal coordinate to the same
parameter and an observation is triangular. Its inverse gives the
latent-coordinate derivative, including the skew component.

## Deviations

The derivative is calculated on the same open extension across zero
tail as in the held-skew results. Only nonnegative tails are fitted.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds (M)
open RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKSkew.Regular

open GKTail
open GKTail.Regular (Ext ext_open extend pos_jac M_lower M_pos' inv_bound
  eval inverse increasing inv_data log_data logD logD_eq Grow Smooth R)

noncomputable section

structure Chart (d : ℕ) where
  m : ℝ
  s : ℝ
  k : ℝ
  a : EuclideanSpace ℝ (Fin d)
  b : EuclideanSpace ℝ (Fin d)
  c : EuclideanSpace ℝ (Fin d)
  e : EuclideanSpace ℝ (Fin d)

variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {x : ℝ} {q : EuclideanSpace ℝ (Fin d)}
  {K : Set (EuclideanSpace ℝ (Fin d))}

def par (C : Chart d) (q : V) : Param :=
  ((C.m + ⟪C.a, q⟫, C.s + ⟪C.b, q⟫), C.k + ⟪C.c, q⟫)

def skew (C : Chart d) (q : V) := ⟪C.e, q⟫
def dom (C : Chart d) := par C ⁻¹' Ext
def fit (C : Chart d) := par C ⁻¹' D

theorem par_cont (C : Chart d) : Continuous (par C) := by unfold par; fun_prop
theorem skew_cont (C : Chart d) : Continuous (skew C) := (innerSL ℝ C.e).continuous
theorem dom_open (C : Chart d) : IsOpen (dom C) := ext_open.preimage (par_cont C)

def Z (C : Chart d) (x : ℝ) (q : V) := inv (skew C q) x (par C q)

def J (C : Chart d) (x : ℝ) (q : V) :=
  jac (GK.shape (skew C q)) (par C q).1.2 (par C q).2 (Z C x q)

def delta (C : Chart d) (z : ℝ) (q : V) :=
  let A := GK.shape (skew C q)
  let E := exp ((par C q).2 * A.L z)
  C.a + (E * A.B z) • C.b + ((par C q).1.2 * E * A.L z * A.B z) • C.c +
    ((par C q).1.2 * E * z * z * slope (skew C q * z)) • C.e

def dZ (C : Chart d) (x : ℝ) (q : V) :=
  (-(J C x q)⁻¹) • delta C (Z C x q) q

def ell (C : Chart d) (x : ℝ) (q : V) := logD (skew C q) x (par C q)

theorem deriv_m (C : Chart d) (q : V) :
    HasFDerivAt (fun r ↦ (par C r).1.1) (innerSL ℝ C.a) q :=
  ((innerSL ℝ C.a).hasFDerivAt).const_add C.m

theorem deriv_s (C : Chart d) (q : V) :
    HasFDerivAt (fun r ↦ (par C r).1.2) (innerSL ℝ C.b) q :=
  ((innerSL ℝ C.b).hasFDerivAt).const_add C.s

theorem deriv_k (C : Chart d) (q : V) :
    HasFDerivAt (fun r ↦ (par C r).2) (innerSL ℝ C.c) q :=
  ((innerSL ℝ C.c).hasFDerivAt).const_add C.k

theorem deriv_g (C : Chart d) (q : V) :
    HasFDerivAt (skew C) (innerSL ℝ C.e) q := (innerSL ℝ C.e).hasFDerivAt

theorem cont_Z (C : Chart d) (x : ℝ) : ContinuousOn (Z C x) (dom C) := by
  have hc (y : ℝ) : Continuous (fun q ↦ Q (skew C q) (par C q) y) := by
    have hs := skew_cont C
    have ht := par_cont C
    unfold Q forward
    dsimp only [GK.shape]
    fun_prop (disch := intros; positivity)
  intro p hp
  apply tendsto_order.2
  constructor
  · intro y hy
    have h : Q (skew C p) (par C p) y < x :=
      ((increasing hp (skew C p)) hy).trans_eq (eval hp _ x)
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (((hc y).tendsto p).eventually (Iio_mem_nhds h))] with q hq hu
    exact (increasing hq (skew C q)).lt_iff_lt.mp (lt_of_lt_of_eq hu (eval hq _ x).symm)
  · intro y hy
    have h : x < Q (skew C p) (par C p) y :=
      (eval hp _ x).symm.trans_lt ((increasing hp (skew C p)) hy)
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (((hc y).tendsto p).eventually (Ioi_mem_nhds h))] with q hq hu
    exact (increasing hq (skew C q)).lt_iff_lt.mp ((eval hq _ x).trans_lt hu)

private theorem jacobian (C : Chart d) (q : V) (z : ℝ) :
    HasFDerivAt (fun w : V × ℝ ↦ Q (skew C w.1) (par C w.1) w.2)
      ((innerSL ℝ (delta C z q)).comp (ContinuousLinearMap.fst ℝ V ℝ) +
        jac (GK.shape (skew C q)) (par C q).1.2 (par C q).2 z • ContinuousLinearMap.snd ℝ V ℝ)
      (q, z) := by
  have hd := (ContinuousLinearMap.fst ℝ V ℝ).hasFDerivAt (x := (q, z))
  have hz := (ContinuousLinearMap.snd ℝ V ℝ).hasFDerivAt (x := (q, z))
  have hm := (deriv_m C q).comp (q, z) hd
  have hs := (deriv_s C q).comp (q, z) hd
  have hk := (deriv_k C q).comp (q, z) hd
  have hg := (deriv_g C q).comp (q, z) hd
  have hl := (GK.deriv_L 0 z).comp_hasFDerivAt (q, z) hz
  have hf := (deriv_factor (skew C q * z)).comp_hasFDerivAt (q, z) (hg.mul hz)
  simp only [Q, forward, shape_B, shape_L]
  refine (hm.add ((hs.mul (hk.mul hl).exp).mul (hz.mul hf))).congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro w
  simp [delta, jac, shape_B, shape_D, shape_L, shape_P, head]
  ring

theorem deriv_Z {q : V} (x : ℝ) (hq : q ∈ dom C) :
    HasFDerivAt (Z C x) (innerSL ℝ (dZ C x q)) q := by
  let F (w : V × ℝ) := (w.1, Q (skew C w.1) (par C w.1) w.2)
  let G (w : V) := (w, Z C x w)
  let P := ContinuousLinearMap.fst ℝ V ℝ
  let R := ContinuousLinearMap.snd ℝ V ℝ
  let D := innerSL ℝ (delta C (Z C x q) q)
  let H := P.prod (D.comp P + J C x q • R)
  let A := P.prod ((J C x q)⁻¹ • (R - D.comp P))
  have hf : HasFDerivAt F H (G q) :=
    P.hasFDerivAt.prodMk (jacobian C q (Z C x q))
  have hj : 0 < J C x q := pos_jac hq (skew C q) _
  have hl : Function.LeftInverse A H := by
    rintro ⟨v, u⟩
    simp [A, H, P, R, hj.ne']
  have hc : ContinuousAt G q :=
    continuousAt_id.prodMk ((cont_Z C x).continuousAt ((dom_open C).mem_nhds hq))
  have he : F ∘ G =ᶠ[𝓝 q] fun w ↦ (w, x) := by
    filter_upwards [(dom_open C).mem_nhds hq] with w hw
    exact Prod.ext rfl (eval hw (skew C w) x)
  have hg := HasFDerivAt.of_comp_of_leftInverse hc hf
    ((hasFDerivAt_id q).prodMk (hasFDerivAt_const x q)) he hl
  refine (R.hasFDerivAt.comp q hg).congr_fderiv ?_
  ext v
  simp [R, A, P, D, dZ]



end
end Asymptotics.GKSkew.Regular
end
