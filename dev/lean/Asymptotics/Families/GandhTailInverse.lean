module

public import Asymptotics.Families.GandhTailFit
public import Asymptotics.Families.GQuantileDerivatives
import all Asymptotics.Families.GandhTailModel
import Mathlib.Analysis.Calculus.FDeriv.OfCompLeft
import Mathlib.Analysis.Calculus.FDeriv.WithLp

/-!
# Differentiating the Tukey inverse quantile with a varying tail

The augmented forward map retains the three parameters. Its derivative
has an explicit triangular inverse, so differentiability of the inverse
coordinate follows from continuity and the forward derivative.

## Deviations

This interior calculation requires a positive tail and positive scale.
The skew g can vanish.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

namespace Asymptotics.GandhTail

noncomputable section

variable {p q : Param} {g z : ℝ}

abbrev E := EuclideanSpace ℝ (Fin 3)

abbrev pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

def pack (u : E) : Param := ((u 0,u 1),u 2)

def O : Set E := {u | 0 < u 1 ∧ 0 < u 2}

variable {u : E}

theorem pack_mem (hu : u ∈ O) : pack u ∈ D := ⟨hu.1,hu.2.le⟩

theorem open_O : IsOpen O :=
  (isOpen_lt continuous_const (pr 1).continuous).inter
    (isOpen_lt continuous_const (pr 2).continuous)

theorem cont_pack : Continuous pack :=
  ((pr 0).continuous.prodMk (pr 1).continuous).prodMk (pr 2).continuous

def Z (g x : ℝ) (u : E) := inv g x (pack u)

theorem in_range (hu : u ∈ O) (g x : ℝ) : x ∈ range (Q g (pack u)) :=
  UnivariateML.GandhTail.inverse_exists x _ g hu.1 hu.2

theorem at_Z (hu : u ∈ O) (g x : ℝ) : Q g (pack u) (Z g x u) = x :=
  eval_inv (in_range hu g x)

theorem joint_Z (g : ℝ) : ContinuousOn (Function.uncurry (Z g)) (univ ×ˢ O) := by
  rintro ⟨x,u⟩ ⟨_,hu⟩
  exact (joint_inv (pack_mem hu) (in_range hu g x)).comp (x := (x,u)) (f := fun r : ℝ × E ↦
    (r.1,pack r.2)) ((continuous_fst.prodMk (cont_pack.comp continuous_snd)).continuousWithinAt)
      (fun _ h ↦ ⟨trivial,pack_mem h.2⟩)

def B (g : ℝ) := (Gandh.shape g).B

def J (g t z : ℝ) := exp (g*z) + t * (z * B g z)

theorem J_pos (g z : ℝ) (hu : u ∈ O) : 0 < J g (u 2) z :=
  add_pos_of_pos_of_nonneg (exp_pos _) (mul_nonneg hu.2.le ((Gandh.regular g).monoP _))

def dZ (g z : ℝ) (u : E) : E →L[ℝ] ℝ :=
  -(J g (u 2) z)⁻¹ •
    ((exp (-(u 2 * (z^2/2))) * (u 1)⁻¹) • pr 0 +
     (B g z * (u 1)⁻¹) • pr 1 + (z^2/2 * B g z) • pr 2)

theorem dZ_apply (g z : ℝ) (u v : E) :
    dZ g z u v = -(J g (u 2) z)⁻¹ *
      ((exp (-(u 2 * (z^2/2))) * (u 1)⁻¹ * v 0 + B g z * (u 1)⁻¹ * v 1) +
        z^2/2 * B g z * v 2) := by
  simp [dZ,pr]
  ring

theorem deriv_Z (hu : u ∈ O) (g x : ℝ) : HasFDerivAt (Z g x) (dZ g (Z g x u) u) u := by
  let z := Z g x u
  let A := ContinuousLinearMap.fst ℝ E ℝ
  let C := ContinuousLinearMap.snd ℝ E ℝ
  let F := fun r : E × ℝ ↦ (r.1,Q g (pack r.1) r.2)
  let G := fun v : E ↦ (v,Z g x v)
  have hc : ContinuousAt G u := by
    have ht : ContinuousOn (Z g x) O :=
      (joint_Z g).comp (continuousOn_const.prodMk continuousOn_id) (fun _ h ↦ ⟨trivial,h⟩)
    exact continuousAt_id.prodMk (ht.continuousAt (open_O.mem_nhds hu))
  have h0 := ((pr 0).comp A).hasFDerivAt (x := G u)
  have h1 := ((pr 1).comp A).hasFDerivAt (x := G u)
  have h2 := ((pr 2).comp A).hasFDerivAt (x := G u)
  have hz := C.hasFDerivAt (x := G u)
  have hB := (Gandh.deriv_B g z).comp_hasFDerivAt (G u) hz
  have hL := (Gandh.deriv_L g z).comp_hasFDerivAt (G u) hz
  have hf := (A.hasFDerivAt (x := G u)).prodMk
    (h0.add ((h1.mul ((h2.mul hL).exp)).mul hB))
  let R : E × ℝ →L[ℝ] E × ℝ := A.prod ((dZ g z u).comp A +
    (jac (Gandh.shape g) (u 1) (u 2) z)⁻¹ • C)
  have he : F ∘ G =ᶠ[𝓝 u] (fun v ↦ (v,x)) := by
    filter_upwards [open_O.mem_nhds hu] with v hv
    exact Prod.ext rfl (at_Z hv g x)
  have hD := HasFDerivAt.of_comp_of_leftInverse (f := F) (f'symm := R) hc hf
    ((hasFDerivAt_id u).prodMk (hasFDerivAt_const x u)) he
  have hs := hu.1
  have hj := J_pos g z hu
  have l := hD (by
    rintro ⟨v,a⟩
    refine Prod.ext rfl ?_
    simp only [R,ContinuousLinearMap.prod_apply,add_apply,
      ContinuousLinearMap.comp_apply,smul_apply,smul_eq_mul,dZ_apply]
    rw [show jac (Gandh.shape g) (u 1) (u 2) z = u 1 * exp (u 2 * (z^2/2)) * J g (u 2) z from rfl]
    simp [A,C,G,pr,Gandh.shape,z,exp_neg]
    dsimp only [z] at hj
    field_simp
    unfold J B
    simp only [Gandh.shape]
    ring)
  have h := C.hasFDerivAt.comp u l
  refine h.congr_fderiv ?_
  ext v
  simp [R,A,C,z]

end
end Asymptotics.GandhTail
end
