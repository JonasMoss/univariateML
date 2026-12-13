module

public import Mathlib.Basic.Real.Basic
public import Mathlib.RingTheory.AlgebraicIndependent.TranscendenceBasis
import Mathlib.RingTheory.Smooth.Field
import Mathlib.Algebra.TrivSqZeroExt.Ideal

set_option linter.style.header false

/-!
# Detecting transcendental real numbers by field derivations

A transcendental real can be included in a transcendence basis. Give each basis
element a unit infinitesimal part. Formal smoothness lifts this map through the
projection of the dual numbers, giving a field derivation on all the reals.
This detects algebraic critical values without quantifier elimination.

## Deviations

None. The derivations are purely algebraic and need not be continuous.
-/

public section

open TrivSqZeroExt MvPolynomial
open scoped IntermediateField.algebraAdjoinAdjoin

namespace UnivariateML

/-- A real number killed by all field derivations is algebraic over the rationals. -/
theorem algebraic_of_derivations_zero {x : ℝ}
    (h : ∀ D : ℝ → ℝ, D 1 = 0 → (∀ a b, D (a + b) = D a + D b) →
      (∀ a b, D (a * b) = a * D b + b * D a) → D x = 0) :
    IsAlgebraic ℚ x := by
  by_contra hx
  have hi : AlgebraicIndepOn ℚ id ({x} : Set ℝ) :=
    algebraicIndependent_unique_type_iff.mpr hx
  obtain ⟨s, hs, hb⟩ := exists_isTranscendenceBasis_superset hi
  let z : s → ℝ := Subtype.val
  let A := Algebra.adjoin ℚ (Set.range z)
  let K := IntermediateField.adjoin ℚ (Set.range z)
  have : Algebra.IsAlgebraic K ℝ := hb.isAlgebraic_field
  have : Algebra.FormallyEtale K ℝ := Algebra.FormallyEtale.of_isSeparable K ℝ
  have : Algebra.FormallySmooth A K :=
    Algebra.FormallySmooth.of_isLocalization (nonZeroDivisors A)
  have : Algebra.FormallySmooth A ℝ := Algebra.FormallySmooth.comp A K ℝ
  let v : s → TrivSqZeroExt ℝ ℝ := fun i ↦ (z i, 1)
  let e : MvPolynomial s ℚ ≃ₐ[ℚ] A := hb.1.aevalEquiv
  let j := (MvPolynomial.aeval (R := ℚ) v).comp e.symm.toAlgHom
  have hproj : (fstHom ℚ ℝ ℝ).comp (aeval v) = aeval (R := ℚ) z := by
    apply MvPolynomial.algHom_ext
    intro i
    rw [AlgHom.comp_apply, aeval_X, aeval_X]
    rfl
  have hj (a : A) : (j a).fst = algebraMap A ℝ a := by
    obtain ⟨p, rfl⟩ := e.surjective a
    simp only [j, AlgHom.comp_apply, AlgEquiv.coe_toAlgHom, AlgEquiv.symm_apply_apply]
    exact DFunLike.congr_fun hproj p
  let := j.toRingHom.toAlgebra
  let g : TrivSqZeroExt ℝ ℝ →ₐ[A] ℝ :=
    { (fstHom ℚ ℝ ℝ).toRingHom with commutes' := hj }
  have hg : Function.Surjective g := fun a ↦ ⟨(a, 0), rfl⟩
  have hk : IsNilpotent (RingHom.ker g) := ⟨2, kerIdeal_sq ℝ ℝ⟩
  let f := Algebra.FormallySmooth.liftOfSurjective (AlgHom.id A ℝ) g hg hk
  have hf (a : ℝ) : (f a).fst = a :=
    Algebra.FormallySmooth.liftOfSurjective_apply (AlgHom.id A ℝ) g hg hk a
  have hz := h (fun a ↦ (f a).snd) (by simp) (by simp) (by
    intro a b
    simp only [map_mul, snd_mul, hf, op_smul_eq_smul, smul_eq_mul])
  let i : s := ⟨x, hs (Set.mem_singleton x)⟩
  have hx' : algebraMap A ℝ (e (X i)) = x := by
    change aeval (R := ℚ) z (X i) = x
    rw [aeval_X]
  have hfx : f x = v i := by
    rw [← hx', f.commutes]
    change j (e (X i)) = v i
    simp [j]
  rw [hfx] at hz
  exact one_ne_zero hz

end UnivariateML
