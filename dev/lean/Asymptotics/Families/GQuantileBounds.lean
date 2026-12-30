module

public import Asymptotics.Families.GQuantileWeighted
import all Asymptotics.Families.GQuantileTransport
import Mathlib.MeasureTheory.Function.JacobianOneDim

/-!
# Log-derivative formulae in the generating normal coordinate

We differentiate the standardized log density along the forward map.
Both derivatives are expressible through the first and second logarithmic
derivatives of the Jacobian, avoiding derivatives of a chosen inverse.

## Deviations

These formulae concern the observation coordinate with shapes fixed.
-/

@[expose] public section

open Set MeasureTheory ProbabilityTheory Real UnivariateML.GQuantile
open Asymptotics.GQuantileWald Asymptotics.GQuantileTransport
open Asymptotics.GQuantileWeighted Asymptotics.GQuantileDerivatives

namespace Asymptotics.GQuantileBounds

noncomputable section

variable {s : Shape} {k : ℝ} {p : V}

theorem density_integrable (ht : Transport s k) (hp : p ∈ D) (w : ℝ → ℝ)
    (hw : Continuous w) (hi : Integrable (fun x ↦ exp (L (base s k) x p) * w x)) :
    Integrable w (law s k p) := by
  rw [law, integrable_map_measure hw.aestronglyMeasurable
    (ht.cont p).measurable.aemeasurable, gaussianReal_of_var_ne_zero _ one_ne_zero,
    integrable_withDensity_iff_integrable_smul' (measurable_gaussianPDF _ _)
      (ae_of_all _ fun _ ↦ gaussianPDF_lt_top)]
  have he : tform s k p '' univ = univ := by
    rw [image_univ, (ht.surj hp).range_eq]
  have hh := integrableOn_image_iff_integrableOn_abs_deriv_smul MeasurableSet.univ
    (fun z _ ↦ (ht.deriv p z).hasDerivWithinAt) (ht.increasing hp).injective.injOn
    (fun x ↦ exp (L (base s k) x p) * w x)
  rw [he, integrableOn_univ, integrableOn_univ] at hh
  refine ((hh.mp hi).const_mul (sqrt (2 * π))⁻¹).congr (ae_of_all _ fun z ↦ ?_)
  simp only [smul_eq_mul, abs_of_pos (ht.reg.positive
    (show 0 < p 1 from hp) ht.nonneg z), toReal_gaussianPDF, Function.comp_apply,
    ← ht.pdf hp z, density]
  ring

/-- The derivatives of the slope functions along the Gaussian coordinate. -/
structure Jet (s : Shape) where
  dD : ℝ → ℝ
  d2D : ℝ → ℝ
  dP : ℝ → ℝ
  d2P : ℝ → ℝ
  firstD : ∀ z, HasDerivAt s.D (dD z) z
  secondD : ∀ z, HasDerivAt dD (d2D z) z
  firstP : ∀ z, HasDerivAt s.P (dP z) z
  secondP : ∀ z, HasDerivAt dP (d2P z) z

def M (s : Shape) (k z : ℝ) := s.D z + k * (s.P z * s.B z)

def Jet.dM (j : Jet s) (k z : ℝ) :=
  j.dD z + k * (j.dP z * s.B z + s.P z * s.D z)

def Jet.d2M (j : Jet s) (k z : ℝ) :=
  j.d2D z + k * (j.d2P z * s.B z + 2 * j.dP z * s.D z + s.P z * j.dD z)

def Jet.α (j : Jet s) (k z : ℝ) := k * s.P z + j.dM k z / M s k z

def Jet.β (j : Jet s) (k z : ℝ) :=
  k * j.dP z + j.d2M k z / M s k z - (j.dM k z / M s k z) ^ 2

variable (j : Jet s)

theorem M_pos (ht : Transport s k) (z : ℝ) : 0 < M s k z :=
  add_pos_of_pos_of_nonneg (ht.reg.monoD _) (mul_nonneg ht.nonneg (ht.reg.monoP _))

private theorem deriveM (ht : Transport s k) (z : ℝ) : HasDerivAt (M s k) (j.dM k z) z :=
  (j.firstD z).add (((j.firstP z).mul (ht.derivB z)).const_mul _)

private theorem deriveα (ht : Transport s k) (z : ℝ) : HasDerivAt (j.α k) (j.β k z) z := by
  have h2 : HasDerivAt (j.dM k) (j.d2M k z) z := by
    convert (j.secondD z).add ((((j.secondP z).mul (ht.derivB z)).add
      ((j.firstP z).mul (j.firstD z))).const_mul k) using 1 <;> try rfl
    unfold Jet.d2M
    ring
  have hm := M_pos ht z
  convert ((j.firstP z).const_mul k).add (h2.div (deriveM j ht z) hm.ne') using 1 <;> try rfl
  unfold Jet.β
  field_simp
  ring

private theorem deriveJ (ht : Transport s k) (z : ℝ) :
    HasDerivAt (jac s 1 k) (jac s 1 k z * j.α k z) z := by
  have hm := M_pos ht z
  convert (((ht.derivL z).const_mul k).exp.const_mul 1).mul (deriveM j ht z) using 1 <;> try rfl
  change 1 * exp (k * s.L z) * M s k z * (k * s.P z + j.dM k z / M s k z) = _
  field_simp

theorem first (ht : Transport s k) (hf : ContDiff ℝ 2 (base s k)) (z : ℝ) :
    deriv (base s k) (forward s 0 1 k z) * jac s 1 k z = -z - j.α k z := by
  have hJ := ht.reg.positive zero_lt_one ht.nonneg z
  have h1 := ((hf.differentiable (by norm_num) _).hasDerivAt).comp z
    (derivative 0 1 k z (ht.derivB z) (ht.derivL z))
  have e : base s k ∘ forward s 0 1 k = score s 1 k := funext ht.base_eq
  rw [e] at h1
  have h2 := ((((hasDerivAt_id' z).pow 2).neg).div_const 2).sub
    ((deriveJ j ht z).log hJ.ne')
  have he := h1.unique h2
  rw [he]
  norm_num
  field_simp

theorem second (ht : Transport s k) (hf : ContDiff ℝ 2 (base s k)) (z : ℝ) :
    deriv (deriv (base s k)) (forward s 0 1 k z) * jac s 1 k z ^ 2 =
      -1 - j.β k z - (-z - j.α k z) * j.α k z := by
  have h1 : ContDiff ℝ 1 (deriv (base s k)) := hf.deriv'
  have h2 := (((h1.differentiable (by norm_num) _).hasDerivAt).comp z
    (derivative 0 1 k z (ht.derivB z) (ht.derivL z))).mul (deriveJ j ht z)
  have e : (deriv (base s k) ∘ forward s 0 1 k) * jac s 1 k =
      fun x ↦ -x - j.α k x := funext (first j ht hf)
  rw [e] at h2
  have he := h2.unique ((hasDerivAt_id' z).neg.sub (deriveα j ht z))
  simp only [Function.comp_apply] at he
  rw [← first j ht hf z]
  linarith

def UB (u : ℝ → ℝ) : Prop := ∃ C : ℝ, ∀ x, |u x| ≤ C

namespace UB

variable {u v : ℝ → ℝ}

theorem const (c : ℝ) : UB (fun _ ↦ c) := ⟨|c|, fun _ ↦ le_rfl⟩

theorem add (h : UB u) (g : UB v) : UB (fun z ↦ u z + v z) := by
  obtain ⟨C,hc⟩ := h
  obtain ⟨D,hd⟩ := g
  exact ⟨C+D,fun z ↦ (abs_add_le _ _).trans (add_le_add (hc z) (hd z))⟩

theorem sub (h : UB u) (g : UB v) : UB (fun z ↦ u z - v z) := by
  obtain ⟨C,hc⟩ := h
  obtain ⟨D,hd⟩ := g
  exact ⟨C+D,fun z ↦ (abs_sub _ _).trans (add_le_add (hc z) (hd z))⟩

theorem mul (h : UB u) (g : UB v) : UB (fun z ↦ u z * v z) := by
  obtain ⟨C,hc⟩ := h
  obtain ⟨D,hd⟩ := g
  refine ⟨C*D, fun z ↦ ?_⟩
  rw [abs_mul]
  exact mul_le_mul (hc z) (hd z) (abs_nonneg _) ((abs_nonneg _).trans (hc z))

theorem scale (h : UB u) (c : ℝ) : UB (fun z ↦ c * u z) := (const c).mul h

theorem sq (h : UB u) : UB (fun z ↦ (u z) ^ 2) := by
  simp only [pow_two]
  exact h.mul h

theorem along (h : UB u) (v : ℝ → ℝ) : UB (fun z ↦ u (v z)) := by
  obtain ⟨C,hc⟩ := h
  exact ⟨C,fun z ↦ hc (v z)⟩

theorem eq (h : UB u) (e : ∀ z, v z = u z) : UB v := (funext e).symm ▸ h

end UB

def R (x : ℝ) := 1 + |x|

theorem R_one (z : ℝ) : 1 ≤ R z := by simp [R]

theorem R_pos (z : ℝ) : 0 < R z := zero_lt_one.trans_le (R_one z)

theorem invR : UB (fun z ↦ (R z)⁻¹) := by
  refine ⟨1,fun z ↦ ?_⟩
  rw [abs_of_pos (inv_pos.mpr (R_pos _))]
  exact inv_le_one_of_one_le₀ (R_one _)

theorem idR : UB (fun z ↦ z / R z) := by
  refine ⟨1,fun z ↦ ?_⟩
  rw [abs_div,abs_of_pos (R_pos z),div_le_iff₀ (R_pos z)]
  simp [R]

theorem ratioD (ht : Transport s k) : UB (fun z ↦ s.D z / M s k z) := by
  refine ⟨1,fun z ↦ ?_⟩
  rw [abs_of_pos (div_pos (ht.reg.monoD _) (M_pos ht _)), div_le_iff₀ (M_pos ht z),one_mul]
  exact le_add_of_nonneg_right (mul_nonneg ht.nonneg (ht.reg.monoP _))

structure Bounds {s : Shape} (j : Jet s) (k : ℝ) : Prop where
  B : UB (fun z ↦ s.B z / M s k z / R z)
  D1 : UB (fun z ↦ j.dD z / M s k z / R z)
  D2 : UB (fun z ↦ j.d2D z / M s k z / R z)
  P : UB (fun z ↦ s.P z / R z)
  P1 : UB j.dP
  P2 : UB j.d2P

theorem bounds (ht : Transport s k) (h : Bounds j k) :
    UB (fun z ↦ (-z - j.α k z) / R z) ∧
    UB (fun z ↦ (-1 - j.β k z - (-z - j.α k z) * j.α k z) / R z ^ 2) := by
  have hD := ratioD ht
  have hm : UB (fun z ↦ j.dM k z / M s k z / R z) := by
    refine (h.D1.add (((h.P1.mul h.B).add (h.P.mul hD)).scale k)).eq ?_
    intro z
    unfold Jet.dM
    ring
  have hn : UB (fun z ↦ j.d2M k z / M s k z / R z ^ 2) := by
    refine ((h.D2.mul invR).add (((((h.P2.mul h.B).mul invR).add
      (((h.P1.scale 2).mul hD).mul invR.sq)).add (h.P.mul h.D1)).scale k)).eq ?_
    intro z
    unfold Jet.d2M
    ring
  have ha : UB (fun z ↦ j.α k z / R z) := by
    refine ((h.P.scale k).add hm).eq ?_
    intro z
    unfold Jet.α
    ring
  have hb : UB (fun z ↦ j.β k z / R z ^ 2) := by
    refine ((((h.P1.scale k).mul invR.sq).add hn).sub hm.sq).eq ?_
    intro z
    unfold Jet.β
    ring
  have h1 : UB (fun z ↦ (-z - j.α k z) / R z) := by
    refine ((idR.scale (-1)).sub ha).eq ?_
    intro z
    ring
  refine ⟨h1,(((invR.sq.scale (-1)).sub hb).sub (h1.mul ha)).eq ?_⟩
  intro z
  ring

theorem UB.pow {u : ℝ → ℝ} (hu : UB u) (n : ℕ) : UB (fun z ↦ u z ^ n) := by
  induction n with
  | zero => simpa using UB.const 1
  | succ n ih => simp only [pow_succ]; exact ih.mul hu

theorem weighted (ht : Transport s k) (hf : ContDiff ℝ 2 (base s k)) (h : Bounds j k)
    {m : ℕ} (hj : UB (fun z ↦ R (forward s 0 1 k z) * R z / jac s 1 k z /
      R (forward s 0 1 k z) ^ m)) : ∃ A : ℝ, Weighted (base s k) A (m*2) := by
  let F := forward s 0 1 k
  let f := base s k
  obtain ⟨h1,h2⟩ := bounds j ht h
  have hs1 : UB (fun z ↦ R (F z) * deriv f (F z) / R (F z) ^ (m*2)) := by
    refine ((h1.mul hj).mul ((invR.along F).pow m)).eq ?_
    intro z
    rw [← first j ht hf z, pow_mul]
    have hz := ht.reg.positive zero_lt_one ht.nonneg z
    have hy := R_pos z
    have hx := R_pos (F z)
    change R (F z) * deriv f (F z) / (R (F z) ^ m) ^ 2 =
      deriv f (F z) * jac s 1 k z / R z *
      (R (F z) * R z / jac s 1 k z / R (F z) ^ m) * ((R (F z))⁻¹) ^ m
    rw [inv_pow]
    field_simp
  have hs2 : UB (fun z ↦ R (F z) ^ 2 * deriv (deriv f) (F z) / R (F z) ^ (m*2)) := by
    refine (h2.mul hj.sq).eq ?_
    intro z
    rw [← second j ht hf z, pow_mul]
    have hz := ht.reg.positive zero_lt_one ht.nonneg z
    have hy := R_pos z
    have hx := R_pos (F z)
    change R (F z) ^ 2 * deriv (deriv f) (F z) / (R (F z) ^ m) ^ 2 =
      deriv (deriv f) (F z) * jac s 1 k z ^ 2 / R z ^ 2 *
      (R (F z) * R z / jac s 1 k z / R (F z) ^ m) ^ 2
    field_simp
  obtain ⟨A,hA⟩ := hs1
  obtain ⟨B,hB⟩ := hs2
  refine ⟨max A B, fun x ↦ ?_⟩
  obtain ⟨z,hz⟩ : ∃ z, F z = x := ht.onto x
  specialize hA z
  specialize hB z
  dsimp only at hA hB
  rw [hz,abs_div,abs_mul,abs_of_pos (R_pos _),abs_of_pos (pow_pos (R_pos _) _),
    div_le_iff₀ (pow_pos (R_pos _) _)] at hA
  rw [hz,abs_div,abs_mul,abs_of_pos (pow_pos (R_pos _) _),abs_of_pos (pow_pos (R_pos _) _),
    div_le_iff₀ (pow_pos (R_pos _) _)] at hB
  have ha := hA.trans (mul_le_mul_of_nonneg_right (le_max_left A B)
    (pow_pos (R_pos x) (m*2)).le)
  have hb := hB.trans (mul_le_mul_of_nonneg_right (le_max_right A B)
    (pow_pos (R_pos x) (m*2)).le)
  have h0 := R_one x
  have hx : |x| ≤ R x := by unfold R; linarith
  have h' : R x ≤ R x ^ 2 := by nlinarith
  simp only [abs_mul,abs_pow]
  exact ⟨(le_mul_of_one_le_left (abs_nonneg _) h0).trans ha,
    (mul_le_mul_of_nonneg_right hx (abs_nonneg _)).trans ha,
    (le_mul_of_one_le_left (abs_nonneg _) (h0.trans h')).trans hb,
    (mul_le_mul_of_nonneg_right (hx.trans h') (abs_nonneg _)).trans hb,
    (mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (abs_nonneg _) hx 2) (abs_nonneg _)).trans hb⟩

end
end Asymptotics.GQuantileBounds
end
