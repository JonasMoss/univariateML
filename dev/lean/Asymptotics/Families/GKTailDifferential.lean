module

public import Asymptotics.Families.GKTailExtension
import all Asymptotics.Families.GKBounds
import Mathlib.Analysis.Calculus.FDeriv.OfCompLeft

set_option linter.style.header false

/-!
# Inverse and score derivatives for a free g-and-k tail

Use affine coordinates for the fitted parameters. The derivative of
the joint map sending (parameter, latent value) to (parameter, datum)
is triangular with positive final diagonal. Its explicit left inverse
determines the derivative of the latent coordinate.

## Deviations

All charts here have skew fixed. The open differentiability domain
includes a small negative interval solely for local analysis.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKTail.Regular

noncomputable section

structure Chart (d : ℕ) where
  m : ℝ
  s : ℝ
  a : EuclideanSpace ℝ (Fin d)
  b : EuclideanSpace ℝ (Fin d)
  c : EuclideanSpace ℝ (Fin d)


variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {g x : ℝ} {q : V}


def par (C : Chart d) (q : V) : Param :=
  ((C.m + ⟪C.a, q⟫, C.s + ⟪C.b, q⟫), ⟪C.c, q⟫)

def dom (C : Chart d) := par C ⁻¹' Ext

def fit (C : Chart d) := par C ⁻¹' D

theorem par_cont (C : Chart d) : Continuous (par C) := by unfold par; fun_prop

theorem dom_open (C : Chart d) : IsOpen (dom C) := ext_open.preimage (par_cont C)

def Z (C : Chart d) (g x : ℝ) (q : V) := inv g x (par C q)

def J (C : Chart d) (g x : ℝ) (q : V) :=
  jac (GK.shape g) (par C q).1.2 (par C q).2 (Z C g x q)

def delta (C : Chart d) (g z : ℝ) (q : V) :=
  let E := exp ((par C q).2 * (GK.shape g).L z)
  C.a + (E * (GK.shape g).B z) • C.b +
    ((par C q).1.2 * E * (GK.shape g).L z * (GK.shape g).B z) • C.c

def dZ (C : Chart d) (g x : ℝ) (q : V) :=
  (-(J C g x q)⁻¹) • delta C g (Z C g x q) q

def ell (C : Chart d) (g x : ℝ) (q : V) := logD g x (par C q)

theorem shape_jet (g : ℝ) :
    ∃ j : Jet (GK.shape g), Bounds j 0 ∧ Continuous j.d2D ∧ Continuous j.d2P := by
  refine ⟨GKBounds.jet g, GKBounds.jet_bounds g le_rfl, ?_, ?_⟩
  · dsimp only [GKBounds.jet, GKBounds.a, GKBounds.w, GKBounds.v, GKBounds.u]
    fun_prop (disch := intros; positivity)
  · dsimp only [GKBounds.jet, GKBounds.t]
    fun_prop (disch := intros; positivity)

def jet (g : ℝ) := (shape_jet g).choose

theorem jet_bounds (g : ℝ) :
    Bounds (jet g) 0 ∧ Continuous (jet g).d2D ∧ Continuous (jet g).d2P :=
  (shape_jet g).choose_spec

def grad (C : Chart d) (g x : ℝ) (q : V) :=
  let z := Z C g x q
  let A := GK.shape g
  let k := (par C q).2
  (-z - (jet g).α k z) • dZ C g x q - ((par C q).1.2)⁻¹ • C.b -
    (A.L z + A.P z * A.B z / M A k z) • C.c

theorem deriv_m (C : Chart d) (q : V) :
    HasFDerivAt (fun r ↦ (par C r).1.1) (innerSL ℝ C.a) q :=
  ((innerSL ℝ C.a).hasFDerivAt).const_add C.m

theorem deriv_s (C : Chart d) (q : V) :
    HasFDerivAt (fun r ↦ (par C r).1.2) (innerSL ℝ C.b) q :=
  ((innerSL ℝ C.b).hasFDerivAt).const_add C.s

theorem deriv_k (C : Chart d) (q : V) :
    HasFDerivAt (fun r ↦ (par C r).2) (innerSL ℝ C.c) q :=
  (innerSL ℝ C.c).hasFDerivAt

theorem cont_Z (C : Chart d) (g x : ℝ) : ContinuousOn (Z C g x) (dom C) :=
  (inv_cont g x).comp (par_cont C).continuousOn (fun _ h ↦ h)

private theorem jacobian (C : Chart d) (g : ℝ) (q : V) (z : ℝ) :
    HasFDerivAt (fun w : V × ℝ ↦ Q g (par C w.1) w.2)
      ((innerSL ℝ (delta C g z q)).comp (ContinuousLinearMap.fst ℝ V ℝ) +
        jac (GK.shape g) (par C q).1.2 (par C q).2 z • ContinuousLinearMap.snd ℝ V ℝ)
      (q, z) := by
  have hd := (ContinuousLinearMap.fst ℝ V ℝ).hasFDerivAt (x := (q, z))
  have hz := (ContinuousLinearMap.snd ℝ V ℝ).hasFDerivAt (x := (q, z))
  have hm := (deriv_m C q).comp (q, z) hd
  have hs := (deriv_s C q).comp (q, z) hd
  have hk := (deriv_k C q).comp (q, z) hd
  have hl := (GK.deriv_L g z).comp_hasFDerivAt (q, z) hz
  have hb := (GK.deriv_B g z).comp_hasFDerivAt (q, z) hz
  refine (hm.add ((hs.mul (hk.mul hl).exp).mul hb)).congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro w
  simp [delta, jac]
  ring

theorem deriv_Z {q : V} (g x : ℝ) (hq : q ∈ dom C) :
    HasFDerivAt (Z C g x) (innerSL ℝ (dZ C g x q)) q := by
  let F (w : V × ℝ) := (w.1, Q g (par C w.1) w.2)
  let G (w : V) := (w, Z C g x w)
  let P := ContinuousLinearMap.fst ℝ V ℝ
  let R := ContinuousLinearMap.snd ℝ V ℝ
  let D := innerSL ℝ (delta C g (Z C g x q) q)
  let H := P.prod (D.comp P + J C g x q • R)
  let A := P.prod ((J C g x q)⁻¹ • (R - D.comp P))
  have hf : HasFDerivAt F H (G q) :=
    P.hasFDerivAt.prodMk (jacobian C g q (Z C g x q))
  have hj : 0 < J C g x q := pos_jac hq g _
  have hl : Function.LeftInverse A H := by
    rintro ⟨v, u⟩
    simp [A, H, P, R, hj.ne']
  have hc : ContinuousAt G q :=
    continuousAt_id.prodMk ((cont_Z C g x).continuousAt ((dom_open C).mem_nhds hq))
  have he : F ∘ G =ᶠ[𝓝 q] fun w ↦ (w, x) := by
    filter_upwards [(dom_open C).mem_nhds hq] with w hw
    exact Prod.ext rfl (eval hw g x)
  have hg := HasFDerivAt.of_comp_of_leftInverse hc hf
    ((hasFDerivAt_id q).prodMk (hasFDerivAt_const x q)) he hl
  refine (R.hasFDerivAt.comp q hg).congr_fderiv ?_
  ext v
  simp [R, A, P, D, dZ]

theorem M_pos' {k : ℝ} (hk : -(1 / 4000) < k) (g z : ℝ) : 0 < M (GK.shape g) k z :=
  lt_of_lt_of_le (by norm_num) (M_lower hk g z)

theorem deriv_ell {q : V} (g x : ℝ) (hq : q ∈ dom C) :
    HasFDerivAt (ell C g x) (innerSL ℝ (grad C g x q)) q := by
  let A := GK.shape g
  let z := Z C g x q
  let k := (par C q).2
  have hs := deriv_s C q
  have hk := deriv_k C q
  have hz := deriv_Z g x hq
  have hL := (GK.deriv_L g z).comp_hasFDerivAt q hz
  have hD := ((jet g).firstD z).comp_hasFDerivAt q hz
  have hB := (GK.deriv_B g z).comp_hasFDerivAt q hz
  have hP := ((jet g).firstP z).comp_hasFDerivAt q hz
  have hm := hD.add (hk.mul (hP.mul hB))
  have hp : par C q ∈ Ext := hq
  have hp' := M_pos' hp.2 g z
  have he : ell C g x =ᶠ[𝓝 q] fun w ↦ -(Z C g x w ^ 2) / 2 -
      (log (par C w).1.2 + (par C w).2 * A.L (Z C g x w) +
        log (M A (par C w).2 (Z C g x w))) := by
    filter_upwards [(dom_open C).mem_nhds hq] with w hw
    have ho : par C w ∈ Ext := hw
    change -(Z C g x w ^ 2) / 2 - log ((par C w).1.2 *
      exp ((par C w).2 * A.L (Z C g x w)) * M A (par C w).2 (Z C g x w)) = _
    rw [log_mul (mul_pos ho.1 (exp_pos _)).ne' (M_pos' ho.2 g _).ne',
      log_mul ho.1.ne' (exp_pos _).ne', log_exp]
  have h := (((hz.pow 2).neg.mul_const (2:ℝ)⁻¹).sub
    (((hs.log hp.1.ne').add (hk.mul hL)).add (hm.log hp'.ne')))
  simp only [div_eq_mul_inv] at he
  refine (h.congr_of_eventuallyEq he).congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [grad, Jet.α, Jet.dM, M, z, div_eq_mul_inv]
  ring

end
end Asymptotics.GKTail.Regular
end
