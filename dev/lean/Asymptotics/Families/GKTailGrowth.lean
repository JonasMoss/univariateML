module

public import Asymptotics.Families.GKTailExtension

set_option linter.style.header false

/-!
# Polynomial growth calculus for the g-and-k score

Use powers of two plus the absolute observation to absorb constants,
products and sums. The first derivative calculus keeps a continuous
representative of the parameter derivative. Applied to the score this
supplies the observed Hessian without expanding it in coordinates.

## Deviations

All bounds are uniform over a local parameter set. No global growth
restriction on the scale or exponent is asserted.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKTail.Regular

noncomputable section

variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {K : Set (EuclideanSpace ℝ (Fin d))} {E F : Type*}
  [NormedAddCommGroup E] [NormedAddCommGroup F]
  {f g : ℝ → EuclideanSpace ℝ (Fin d) → E}
  {a b : ℝ → EuclideanSpace ℝ (Fin d) → ℝ}

def R (x : ℝ) := 2 + |x|

theorem two_le (x : ℝ) : 2 ≤ R x := le_add_of_nonneg_right (abs_nonneg _)

theorem one_le (x : ℝ) : 1 ≤ R x := le_trans (by norm_num) (two_le x)

theorem R_pos (x : ℝ) : 0 < R x := zero_lt_one.trans_le (one_le x)

def Grow (K : Set V) (f : ℝ → V → E) :=
  ∃ n : ℕ, ∀ x q, q ∈ K → ‖f x q‖ ≤ R x ^ n

theorem Grow.const (e : E) : Grow K (fun _ _ ↦ e) := by
  obtain ⟨n, hn⟩ := pow_unbounded_of_one_lt ‖e‖ (by norm_num : (1:ℝ) < 2)
  exact ⟨n, fun x _ _ ↦ hn.le.trans (pow_le_pow_left₀ (by norm_num) (two_le x) n)⟩

theorem Grow.mono {h : ℝ → V → F} (hf : Grow K f)
    (hb : ∀ x q, q ∈ K → ‖h x q‖ ≤ ‖f x q‖) : Grow K h := by
  obtain ⟨n, hn⟩ := hf
  exact ⟨n, fun x q hq ↦ (hb x q hq).trans (hn x q hq)⟩

theorem Grow.bound {M : ℝ} (h : ∀ x q, q ∈ K → ‖f x q‖ ≤ M) : Grow K f :=
  (Grow.const M).mono fun x q hq ↦ (h x q hq).trans (le_abs_self _)

theorem Grow.compact (hc : IsCompact K) {u : V → E}
    (hu : ContinuousOn u K) : Grow K (fun _ q ↦ u q) := by
  obtain ⟨m, hm⟩ := hc.exists_bound_of_continuousOn hu
  exact Grow.bound (M := m) fun _ q hq ↦ hm q hq

theorem Grow.norm (hf : Grow K f) : Grow K (fun x q ↦ ‖f x q‖) :=
  hf.mono fun _ _ _ ↦ (norm_norm _).le

theorem Grow.add (hf : Grow K f) (hg : Grow K g) :
    Grow K (fun x q ↦ f x q + g x q) := by
  obtain ⟨n, hn⟩ := hf
  obtain ⟨m, hm⟩ := hg
  refine ⟨n + m + 1, fun x q hq ↦ ?_⟩
  apply le_trans (norm_add_le _ _)
  have h1 := (hn x q hq).trans (pow_le_pow_right₀ (one_le x) (Nat.le_add_right n m))
  have h2 := (hm x q hq).trans (pow_le_pow_right₀ (one_le x) (Nat.le_add_left m n))
  rw [pow_succ]
  nlinarith [mul_le_mul_of_nonneg_left (two_le x) ((norm_nonneg _).trans h1)]

theorem Grow.neg (hf : Grow K f) : Grow K (fun x q ↦ -f x q) :=
  hf.mono (fun _ _ _ ↦ (norm_neg _).le)

theorem Grow.sub (hf : Grow K f) (hg : Grow K g) :
    Grow K (fun x q ↦ f x q - g x q) := by simpa only [sub_eq_add_neg] using hf.add hg.neg

theorem Grow.product {T : Type*} [NormedAddCommGroup T] {u : ℝ → V → F}
    {h : ℝ → V → T} (hf : Grow K f) (hu : Grow K u)
    (hb : ∀ x q, q ∈ K → ‖h x q‖ ≤ ‖f x q‖ * ‖u x q‖) : Grow K h := by
  obtain ⟨n, hn⟩ := hf
  obtain ⟨m, hm⟩ := hu
  refine ⟨n + m, fun x q hq ↦ ?_⟩
  rw [pow_add]
  exact (hb x q hq).trans (mul_le_mul (hn x q hq) (hm x q hq)
    (norm_nonneg _) (pow_nonneg (R_pos x).le _))

theorem Grow.mul (ha : Grow K a) (hb : Grow K b) :
    Grow K (fun x q ↦ a x q * b x q) := ha.product hb fun _ _ _ ↦ (norm_mul _ _).le

theorem Grow.pow (ha : Grow K a) (n : ℕ) :
    Grow K (fun x q ↦ a x q ^ n) := by
  induction n with
  | zero => simpa using (Grow.const (K := K) (1:ℝ))
  | succ n ih => simpa only [pow_succ] using ih.mul ha

variable [NormedSpace ℝ E]

theorem Grow.smul (ha : Grow K a) (hf : Grow K f) :
    Grow K (fun x q ↦ a x q • f x q) := ha.product hf fun _ _ _ ↦ (norm_smul _ _).le

structure Smooth (K : Set V) (f : ℝ → V → E) : Prop where
  grow : Grow K f
  data : ∀ q ∈ K, Continuous (fun x ↦ f x q)
  deriv : ∃ H : ℝ → V → V →L[ℝ] E, Grow K H ∧
    (∀ q ∈ K, Continuous (fun x ↦ H x q)) ∧
    (∀ x, ContinuousOn (H x) K) ∧
    ∀ x q, q ∈ K → HasFDerivAt (f x) (H x q) q

theorem Smooth.par (hf : Smooth K f) (x : ℝ) : ContinuousOn (f x) K := by
  obtain ⟨_, _, _, _, h⟩ := hf.deriv
  exact fun q hq ↦ (h x q hq).continuousAt.continuousWithinAt

theorem Smooth.linear {u : V → E} {v : V →L[ℝ] E} (hg : Grow K (fun _ q ↦ u q))
    (hd : ∀ q, HasFDerivAt u v q) : Smooth K (fun _ q ↦ u q) :=
  ⟨hg, fun _ _ ↦ continuous_const, fun _ _ ↦ v, Grow.const _, fun _ _ ↦ continuous_const,
    fun _ ↦ continuousOn_const, fun _ q _ ↦ hd q⟩

theorem Smooth.const (e : E) : Smooth K (fun _ _ ↦ e) :=
  Smooth.linear (Grow.const e) (hasFDerivAt_const e)

theorem Smooth.add (hf : Smooth K f) (hg : Smooth K g) :
    Smooth K (fun x q ↦ f x q + g x q) := by
  obtain ⟨_, h1, h2, h3, h4⟩ := hf.deriv
  obtain ⟨_, j1, j2, j3, j4⟩ := hg.deriv
  exact ⟨hf.grow.add hg.grow, fun q h ↦ (hf.data q h).add (hg.data q h),
    _, h1.add j1, fun q h ↦ (h2 q h).add (j2 q h), fun x ↦ (h3 x).add (j3 x),
    fun x q h ↦ (h4 x q h).add (j4 x q h)⟩

theorem Smooth.neg (hf : Smooth K f) : Smooth K (fun x q ↦ -f x q) := by
  obtain ⟨_, h1, h2, h3, h4⟩ := hf.deriv
  exact ⟨hf.grow.neg, fun q h ↦ (hf.data q h).neg,
    _, h1.neg, fun q h ↦ (h2 q h).neg, fun x ↦ (h3 x).neg, fun x q h ↦ (h4 x q h).neg⟩

theorem Smooth.sub (hf : Smooth K f) (hg : Smooth K g) :
    Smooth K (fun x q ↦ f x q - g x q) := by simpa only [sub_eq_add_neg] using hf.add hg.neg

theorem Smooth.smul (ha : Smooth K a) (hf : Smooth K f) :
    Smooth K (fun x q ↦ a x q • f x q) := by
  obtain ⟨A, h1, h2, h3, h4⟩ := ha.deriv
  obtain ⟨B, j1, j2, j3, j4⟩ := hf.deriv
  have hw : Grow K (fun x q ↦ (A x q).smulRight (f x q)) :=
    h1.product hf.grow fun x q _ ↦ (ContinuousLinearMap.norm_smulRight_apply _ _).le
  refine ⟨ha.grow.smul hf.grow, fun q h ↦ (ha.data q h).smul (hf.data q h),
    _, (ha.grow.smul j1).add hw, ?_, ?_, fun x q h ↦ (h4 x q h).smul (j4 x q h)⟩
  · intro q h
    apply ((ha.data q h).smul (j2 q h)).add
    exact ((ContinuousLinearMap.smulRightL ℝ V E).continuous.comp (h2 q h)).clm_apply (hf.data q h)
  · intro x
    apply ((ha.par x).smul (j3 x)).add
    exact ((ContinuousLinearMap.smulRightL ℝ V E).continuous.comp_continuousOn (h3 x)).clm_apply
      (hf.par x)

theorem Smooth.mul (ha : Smooth K a) (hb : Smooth K b) :
    Smooth K (fun x q ↦ a x q * b x q) := ha.smul hb

theorem Smooth.chain (ha : Smooth K a) {u v : ℝ → ℝ}
    (hd : ∀ x q, q ∈ K → HasDerivAt u (v (a x q)) (a x q))
    (hv : ∀ x q, q ∈ K → ContinuousAt v (a x q))
    (h1 : Grow K (fun x q ↦ u (a x q))) (h2 : Grow K (fun x q ↦ v (a x q))) :
    Smooth K (fun x q ↦ u (a x q)) := by
  obtain ⟨A, j1, j2, j3, j4⟩ := ha.deriv
  refine ⟨h1, fun q h ↦ continuous_iff_continuousAt.mpr
    (fun x ↦ (hd x q h).continuousAt.comp (f := fun x ↦ a x q)
        (ha.data q h).continuousAt),
    _, h2.smul j1, ?_, ?_, fun x q h ↦ (hd x q h).comp_hasFDerivAt q (j4 x q h)⟩
  · intro q h
    exact (continuous_iff_continuousAt.mpr fun x ↦
      (hv x q h).comp (f := fun x ↦ a x q)
        (ha.data q h).continuousAt).smul (j2 q h)
  · intro x
    exact (show ContinuousOn (fun q ↦ v (a x q)) K from fun q h ↦
      (hv x q h).comp_continuousWithinAt (ha.par x q h)).smul (j3 x)

theorem Smooth.comp (ha : Smooth K a) {u v : ℝ → ℝ}
    (hd : ∀ t, HasDerivAt u (v t) t) (hv : Continuous v)
    (h1 : Grow K (fun x q ↦ u (a x q))) (h2 : Grow K (fun x q ↦ v (a x q))) :
    Smooth K (fun x q ↦ u (a x q)) :=
  ha.chain (fun _ _ _ ↦ hd _) (fun _ _ _ ↦ hv.continuousAt) h1 h2

theorem Smooth.exp (ha : Smooth K a) (hg : Grow K (fun x q ↦ Real.exp (a x q))) :
    Smooth K (fun x q ↦ Real.exp (a x q)) := ha.comp Real.hasDerivAt_exp Real.continuous_exp hg hg

theorem Smooth.inv (ha : Smooth K a) (hp : ∀ x q, q ∈ K → 0 < a x q)
    (hg : Grow K (fun x q ↦ (a x q)⁻¹)) :
    Smooth K (fun x q ↦ (a x q)⁻¹) := by
  apply ha.chain (v := fun t ↦ -(t⁻¹ ^ 2)) _ _ hg (hg.pow 2).neg
  · intro x q h
    simpa [inv_pow] using hasDerivAt_inv (hp x q h).ne'
  · intro x q h
    exact ((continuousAt_id.inv₀ (hp x q h).ne').pow 2).neg

end
end Asymptotics.GKTail.Regular
end
