module

public import Asymptotics.Families.GandhSkewModel
import Mathlib.Analysis.SpecialFunctions.ExpDeriv
import Mathlib.Analysis.Calculus.FDeriv.Analytic
public import Asymptotics.Families.GandhTailInformation
import Mathlib.Analysis.Calculus.FDeriv.OfCompLeft
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
public import Asymptotics.Families.GandhTailCoordinates
import Mathlib.LinearAlgebra.Matrix.Notation
import Mathlib.Tactic

/-!
# Information and derivatives with both Tukey shapes free

The removable singularity of the divided exponential is resolved by
analyticity of the slope. Differentiate its identity twice. This gives
growth bounds and formulas valid at zero skew as well. The triangular
forward derivative gives the inverse and score. A common integrable
envelope justifies the information identities. Constant directional
flux is zero, and quantile derivatives then identify the parameters.

## Deviations

Local likelihood and positive information are proved for positive
scale and tail. The skew may vanish.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhSkew

namespace Asymptotics.GandhVariable

noncomputable section

variable {g x z : ℝ}

def d0 := dslope exp 0
def d1 := deriv d0
def d2 := deriv d1

theorem a0 (x : ℝ) : AnalyticAt ℝ d0 x := analyticAt_rexp.dslope 0
theorem a1 (x : ℝ) : AnalyticAt ℝ d1 x := (a0 x).deriv
theorem a2 (x : ℝ) : AnalyticAt ℝ d2 x := (a1 x).deriv

theorem slope0 (x : ℝ) : x * d0 x = exp x - 1 := by
  by_cases hx : x = 0
  · simp [hx]
  rw [d0, dslope_of_ne _ hx, slope_def_field, sub_zero, exp_zero]
  field_simp

theorem slope1 (x : ℝ) : d0 x + x * d1 x = exp x := by
  have h := (hasDerivAt_id' x).mul (a0 x).differentiableAt.hasDerivAt
  have he : (fun x : ℝ ↦ x) * d0 = (fun x ↦ exp x - 1) := funext slope0
  rw [he] at h
  simpa only [one_mul, d1] using h.unique ((Real.hasDerivAt_exp x).sub_const 1)

theorem slope2 (x : ℝ) : 2 * d1 x + x * d2 x = exp x := by
  have h := (a0 x).differentiableAt.hasDerivAt.add
    ((hasDerivAt_id' x).mul (a1 x).differentiableAt.hasDerivAt)
  rw [show d0 + (fun x : ℝ ↦ x) * d1 = exp from funext slope1] at h
  simpa only [one_mul, d2, d1, two_mul, add_assoc] using h.unique (Real.hasDerivAt_exp x)

def B (g : ℝ) := Gandh.base g
def G (g z : ℝ) := z^2 * d1 (g*z)
def U (g z : ℝ) := z^3 * d2 (g*z)

theorem derivB {X : Type*} [NormedAddCommGroup X] [NormedSpace ℝ X]
    {f k : X → ℝ} {F K : X →L[ℝ] ℝ} {u : X}
    (hf : HasFDerivAt f F u) (hk : HasFDerivAt k K u) :
    HasFDerivAt (fun v ↦ B (f v) (k v))
      (exp (f u * k u) • K + G (f u) (k u) • F) u := by
  have h := hk.mul ((a0 (f u * k u)).differentiableAt.hasDerivAt.comp_hasFDerivAt u
    (hf.mul hk))
  simp only [B, UnivariateML.GandhSkew.dslope_eq]
  refine h.congr_fderiv ?_
  ext v
  simp [G, d1, ← slope1 (f u * k u)]
  ring

theorem derivG {X : Type*} [NormedAddCommGroup X] [NormedSpace ℝ X]
    {f k : X → ℝ} {F K : X →L[ℝ] ℝ} {u : X}
    (hf : HasFDerivAt f F u) (hk : HasFDerivAt k K u) :
    HasFDerivAt (fun v ↦ G (f v) (k v))
      ((k u * exp (f u * k u)) • K + U (f u) (k u) • F) u := by
  have h := (hk.mul hk).mul ((a1 (f u * k u)).differentiableAt.hasDerivAt.comp_hasFDerivAt u
    (hf.mul hk))
  simp only [G, sq]
  refine h.congr_fderiv ?_
  ext v
  simp [U, d2, ← slope2 (f u * k u)]
  ring

theorem derivGz (g z : ℝ) : HasDerivAt (G g) (z * exp (g*z)) z := by
  have h := ((hasDerivAt_id' z).pow 2).mul
    ((a1 (g*z)).differentiableAt.hasDerivAt.comp z ((hasDerivAt_id' z).const_mul g))
  refine h.congr_deriv ?_
  simp [← slope2 (g*z), d2]
  ring

theorem bound : ∃ C > 0, ∀ x, |d0 x| + |d1 x| + |d2 x| ≤ C * exp |x| := by
  have h : Continuous (fun x ↦ |d0 x| + |d1 x| + |d2 x|) := by
    apply continuous_iff_continuousAt.mpr
    intro y
    exact (((a0 y).continuousAt.abs.add (a1 y).continuousAt.abs).add (a2 y).continuousAt.abs)
  obtain ⟨M, hM⟩ := (isCompact_Icc (a := (-1 : ℝ)) (b := 1)).exists_bound_of_continuousOn
    h.continuousOn
  refine ⟨|M| + 12, by positivity, fun x ↦ ?_⟩
  have h1 : 1 ≤ exp |x| := one_le_exp_iff.mpr (abs_nonneg _)
  by_cases hx : |x| ≤ 1
  · exact (le_abs_self _).trans ((hM x (abs_le.mp hx)).trans ((le_abs_self M).trans
      ((le_add_of_nonneg_right (by norm_num : (0 : ℝ) ≤ 12)).trans
        (le_mul_of_one_le_right (by positivity) h1))))
  have hle (a b : ℝ) (he : x * a = exp x - b) : |a| ≤ exp |x| + |b| := by
    have ht : |a| ≤ |x*a| := by
      rw [abs_mul]
      exact le_mul_of_one_le_left (abs_nonneg _) (le_of_not_ge hx)
    rw [he] at ht
    exact ht.trans ((abs_sub _ _).trans (add_le_add
      ((abs_of_pos (exp_pos _)).trans_le (exp_le_exp.mpr (le_abs_self _))) le_rfl))
  have h0 := hle _ _ (slope0 x)
  have h' := hle (d1 x) (d0 x) (by linarith [slope1 x])
  have h'' := hle (d2 x) (2*d1 x) (by linarith [slope2 x])
  rw [abs_mul, abs_of_pos (by norm_num : (0 : ℝ) < 2)] at h''
  rw [abs_one] at h0
  linarith [mul_nonneg (abs_nonneg M) (exp_pos |x|).le]


/-! ## Inverse and gradient -/

open RealInnerProductSpace

abbrev E := EuclideanSpace ℝ (Fin 4)

abbrev pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

def pack (u : E) : P4 := (((u 0, u 1), u 2), u 3)

def O : Set E := {u | 0 < u 1 ∧ 0 < u 2}

variable {u : E}

theorem pack_mem (hu : u ∈ O) : pack u ∈ domain := ⟨hu.1, hu.2.le⟩

theorem open_O : IsOpen O :=
  (isOpen_lt continuous_const (pr 1).continuous).inter
    (isOpen_lt continuous_const (pr 2).continuous)

theorem cont_pack : Continuous pack :=
  (((pr 0).continuous.prodMk (pr 1).continuous).prodMk (pr 2).continuous).prodMk
    (pr 3).continuous

def Z (x : ℝ) (u : E) := latent x (pack u)

theorem in_range (hu : u ∈ O) (x : ℝ) : x ∈ range (quantile (pack u)) :=
  UnivariateML.GandhTail.inverse_exists x _ (u 3) hu.1 hu.2

theorem at_Z (hu : u ∈ O) (x : ℝ) : quantile (pack u) (Z x u) = x :=
  GandhTail.eval_inv (p := (pack u).1) (g := u 3) (in_range hu x)

theorem joint_Z : ContinuousOn (Function.uncurry Z) (univ ×ˢ O) := by
  rintro ⟨x, u⟩ ⟨_, hu⟩
  exact (cont_latent (pack_mem hu) (in_range hu x)).comp (x := (x, u)) (f := fun r : ℝ × E ↦
    (r.1, pack r.2)) ((continuous_fst.prodMk (cont_pack.comp continuous_snd)).continuousWithinAt)
      (fun _ h ↦ ⟨trivial, pack_mem h.2⟩)

def J (g t z : ℝ) := exp (g*z) + t * (z * B g z)

theorem J_pos (z : ℝ) (hu : u ∈ O) : 0 < J (u 3) (u 2) z :=
  add_pos_of_pos_of_nonneg (exp_pos _) (mul_nonneg hu.2.le ((Gandh.regular (u 3)).monoP _))

def dZ (z : ℝ) (u : E) : E →L[ℝ] ℝ :=
  -(J (u 3) (u 2) z)⁻¹ •
    ((exp (-(u 2 * (z^2/2))) * (u 1)⁻¹) • pr 0 +
     (B (u 3) z * (u 1)⁻¹) • pr 1 + (z^2/2 * B (u 3) z) • pr 2 + G (u 3) z • pr 3)

theorem dZ_apply (z : ℝ) (u v : E) :
    dZ z u v = -(J (u 3) (u 2) z)⁻¹ *
      ((exp (-(u 2 * (z^2/2))) * (u 1)⁻¹ * v 0 + B (u 3) z * (u 1)⁻¹ * v 1) +
        z^2/2 * B (u 3) z * v 2 + G (u 3) z * v 3) := by
  simp [dZ, pr]
  ring

theorem deriv_Z (hu : u ∈ O) (x : ℝ) : HasFDerivAt (Z x) (dZ (Z x u) u) u := by
  let z := Z x u
  let A := ContinuousLinearMap.fst ℝ E ℝ
  let C := ContinuousLinearMap.snd ℝ E ℝ
  let F := fun r : E × ℝ ↦ (r.1, quantile (pack r.1) r.2)
  let G := fun v : E ↦ (v, Z x v)
  have hc : ContinuousAt G u := by
    have ht : ContinuousOn (Z x) O :=
      (joint_Z).comp (continuousOn_const.prodMk continuousOn_id) (fun _ h ↦ ⟨trivial, h⟩)
    exact continuousAt_id.prodMk (ht.continuousAt (open_O.mem_nhds hu))
  have h0 := ((pr 0).comp A).hasFDerivAt (x := G u)
  have h1 := ((pr 1).comp A).hasFDerivAt (x := G u)
  have h2 := ((pr 2).comp A).hasFDerivAt (x := G u)
  have hz := C.hasFDerivAt (x := G u)
  have h3 := ((pr 3).comp A).hasFDerivAt (x := G u)
  have hB := derivB h3 hz
  have hL := (Gandh.deriv_L (u 3) z).comp_hasFDerivAt (G u) hz
  have hf := (A.hasFDerivAt (x := G u)).prodMk
    (h0.add ((h1.mul ((h2.mul hL).exp)).mul hB))
  let R : E × ℝ →L[ℝ] E × ℝ := A.prod ((dZ z u).comp A +
    (jac (Gandh.shape (u 3)) (u 1) (u 2) z)⁻¹ • C)
  have he : F ∘ G =ᶠ[𝓝 u] (fun v ↦ (v, x)) := by
    filter_upwards [open_O.mem_nhds hu] with v hv
    exact Prod.ext rfl (at_Z hv x)
  have hD := HasFDerivAt.of_comp_of_leftInverse (f := F) (f'symm := R) hc hf
    ((hasFDerivAt_id u).prodMk (hasFDerivAt_const x u)) he
  have hs := hu.1
  have hj := J_pos z hu
  have l := hD (by
    rintro ⟨v, a⟩
    refine Prod.ext rfl ?_
    simp only [R, ContinuousLinearMap.prod_apply, add_apply,
      ContinuousLinearMap.comp_apply, smul_apply, smul_eq_mul, dZ_apply]
    rw [show jac (Gandh.shape (u 3)) (u 1) (u 2) z =
      u 1 * exp (u 2 * (z^2/2)) * J (u 3) (u 2) z from rfl]
    simp [A, C, G, pr, Gandh.shape, z, exp_neg]
    dsimp only [z] at hj
    field_simp
    unfold J B
    ring)
  have h := C.hasFDerivAt.comp u l
  refine h.congr_fderiv ?_
  ext v
  simp [R, A, C, z]

def jz (g h z : ℝ) := g * exp (g*z) + h * (B g z + z * exp (g*z))

def slope (g h z : ℝ) := -((1+h)*z + jz g h z * (J g h z)⁻¹)

def directH (g h z : ℝ) := -(z^2/2 + z * B g z * (J g h z)⁻¹)

def jg (g h z : ℝ) := z * exp (g*z) + h * (z * G g z)

def directG (g h z : ℝ) := -(jg g h z * (J g h z)⁻¹)

def du (z : ℝ) (u : E) : E →L[ℝ] ℝ :=
  slope (u 3) (u 2) z • dZ z u + (-(u 1)⁻¹) • pr 1 + directH (u 3) (u 2) z • pr 2 +
    directG (u 3) (u 2) z • pr 3

def grad (x : ℝ) (u : E) :=
  (InnerProductSpace.toDual ℝ E).symm (du (Z x u) u)

def ell (x : ℝ) (u : E) := log (f x (pack u))

theorem dual_grad (x : ℝ) (u : E) : innerSL ℝ (grad x u) = du (Z x u) u :=
  (InnerProductSpace.toDual ℝ E).apply_symm_apply _

theorem direction (x : ℝ) (u v : E) :
    ⟪grad x u, v⟫ =
      slope (u 3) (u 2) (Z x u) * dZ (Z x u) u v +
      (-(u 1)⁻¹) * v 1 + directH (u 3) (u 2) (Z x u) * v 2 +
      directG (u 3) (u 2) (Z x u) * v 3 := by
  change innerSL ℝ (grad x u) v = _
  rw [dual_grad]
  rfl

theorem ell_eq (hu : u ∈ O) (x : ℝ) :
    ell x u = -((Z x u)^2/2) - log (u 1) - u 2 * ((Z x u)^2/2) -
      log (J (u 3) (u 2) (Z x u)) := by
  have h : f x (pack u) =
      exp (score (Gandh.shape (u 3)) (u 1) (u 2) (Z x u)) := by
    exact ite_eq_left (in_range hu x)
  rw [ell, h, log_exp, score, show jac (Gandh.shape (u 3)) (u 1) (u 2) (Z x u) =
    u 1 * exp (u 2 * ((Z x u)^2/2)) * J (u 3) (u 2) (Z x u) from rfl,
    log_mul (mul_pos hu.1 (exp_pos _)).ne' (J_pos _ hu).ne',
    log_mul hu.1.ne' (exp_pos _).ne', log_exp]
  ring

theorem deriv_ell (hu : u ∈ O) (x : ℝ) :
    HasFDerivAt (ell x) (innerSL ℝ (grad x u)) u := by
  rw [dual_grad]
  have h1 := (pr 1).hasFDerivAt (x := u)
  have h2 := (pr 2).hasFDerivAt (x := u)
  have hz := deriv_Z hu x
  have h3 := (pr 3).hasFDerivAt (x := u)
  have hb := derivB h3 hz
  have hl := (Gandh.deriv_L (u 3) (Z x u)).comp_hasFDerivAt u hz
  have hg := (h3.mul hz).exp
  have hj := hg.add (h2.mul (hz.mul hb))
  have h := ((hl.neg.sub (h1.log hu.1.ne')).sub
    (h2.mul hl)).sub (hj.log (J_pos _ hu).ne')
  refine (h.congr_fderiv ?_).congr_of_eventuallyEq ?_
  · ext v
    simp [du, slope, directH, directG, jg, jz, pr, Gandh.shape, J, B]
    ring
  · filter_upwards [open_O.mem_nhds hu] with v hv
    exact ell_eq hv x

/-! ## Growth closure rules -/

section

variable {K : Set E} {F G : Type} [NormedAddCommGroup F] [NormedAddCommGroup G]

structure Mild (K : Set E) (f : ℝ → E → F) : Prop where
  cont : ContinuousOn (Function.uncurry f) (univ ×ˢ K)
  bound : ∃ C : ℝ, 0 ≤ C ∧ ∀ x u, u ∈ K → ‖f x u‖ ≤ exp (C * (1+|Z x u|))

namespace Mild

variable {f h : ℝ → E → F} {r : ℝ → E → ℝ}

theorem bounded (hc : ContinuousOn (Function.uncurry f) (univ ×ˢ K))
    (C : ℝ) (hb : ∀ x u, u ∈ K → ‖f x u‖ ≤ C) : Mild K f := by
  refine ⟨hc, |C|, abs_nonneg _, fun x u hu ↦ (hb x u hu).trans ?_⟩
  linarith [le_abs_self C, add_one_le_exp (|C| * (1+|Z x u|)),
    mul_nonneg (abs_nonneg C) (abs_nonneg (Z x u))]

theorem const (K : Set E) (v : F) : Mild K (fun _ _ ↦ v) :=
  bounded continuousOn_const ‖v‖ (fun _ _ _ ↦ le_rfl)

theorem of_compact (hc : IsCompact K) {a : E → F} (ha : ContinuousOn a K) :
    Mild K (fun _ ↦ a) := by
  obtain ⟨C, hC⟩ := hc.exists_bound_of_continuousOn ha
  exact bounded (ha.comp continuousOn_snd (fun _ h ↦ h.2)) C (fun _ ↦ hC)

theorem add (hf : Mild K f) (hh : Mild K h) :
    Mild K (fun x u ↦ f x u + h x u) := by
  obtain ⟨a, ha, ha'⟩ := hf.bound
  obtain ⟨b, hb, hb'⟩ := hh.bound
  refine ⟨hf.cont.add hh.cont, a+b+1, by positivity, fun x u hu ↦ ?_⟩
  let z := 1+|Z x u|
  have hz : 1 ≤ z := le_add_of_nonneg_right (abs_nonneg _)
  have hz0 : 0 ≤ z := by linarith
  have h1 : exp (a*z) ≤ exp ((a+b)*z) := exp_le_exp.mpr (by gcongr; linarith)
  have h2 : exp (b*z) ≤ exp ((a+b)*z) := exp_le_exp.mpr (by gcongr; linarith)
  have h3 : 2 ≤ exp z := by linarith [add_one_le_exp z]
  change _ ≤ exp ((a+b+1)*z)
  rw [add_mul, one_mul, exp_add]
  exact (norm_add_le _ _).trans ((add_le_add ((ha' x u hu).trans h1)
    ((hb' x u hu).trans h2)).trans (by
      linarith [mul_le_mul_of_nonneg_left h3 (exp_pos ((a+b)*z)).le]))

theorem neg (hf : Mild K f) : Mild K (fun x u ↦ -f x u) := by
  obtain ⟨a, ha, ha'⟩ := hf.bound
  exact ⟨hf.cont.neg, a, ha, fun x u hu ↦ (norm_neg _).trans_le (ha' x u hu)⟩

theorem bilinear {W : Type} [NormedAddCommGroup W]
    {w : ℝ → E → W} {k : ℝ → E → G}
    (hf : Mild K f) (hk : Mild K k)
    (hc : ContinuousOn (Function.uncurry w) (univ ×ˢ K))
    (hn : ∀ x u, ‖w x u‖ ≤ ‖f x u‖ * ‖k x u‖) : Mild K w := by
  obtain ⟨a, ha, ha'⟩ := hf.bound
  obtain ⟨b, hb, hb'⟩ := hk.bound
  refine ⟨hc, a+b, by positivity, fun x u hu ↦ (hn x u).trans ?_⟩
  rw [add_mul, exp_add]
  exact mul_le_mul (ha' x u hu) (hb' x u hu) (norm_nonneg _) (exp_pos _).le

theorem smul [NormedSpace ℝ F] (hr : Mild K r) (hf : Mild K f) :
    Mild K (fun x u ↦ r x u • f x u) :=
  hr.bilinear hf (hr.cont.smul hf.cont) (fun _ _ ↦ (norm_smul _ _).le)

theorem mul {s : ℝ → E → ℝ} (hr : Mild K r) (hs : Mild K s) :
    Mild K (fun x u ↦ r x u * s x u) := hr.smul hs

theorem smulRight [NormedSpace ℝ F] {l : ℝ → E → E →L[ℝ] ℝ} (hl : Mild K l) (hf : Mild K f) :
    Mild K (fun x u ↦ (l x u).smulRight (f x u)) := by
  apply hl.bilinear hf
  · exact (ContinuousLinearMap.smulRightL ℝ E F).continuous₂.comp_continuousOn
      (hl.cont.prodMk hf.cont)
  exact fun _ _ ↦ (ContinuousLinearMap.norm_smulRight_apply _ _).le

theorem congr (hf : Mild K f) (he : ∀ x u, u ∈ K → h x u = f x u) : Mild K h := by
  obtain ⟨a, ha, ha'⟩ := hf.bound
  exact ⟨hf.cont.congr (fun _ hu ↦ he _ _ hu.2), a, ha,
    fun x u hu ↦ by rw [he x u hu]; exact ha' x u hu⟩

end Mild

variable [NormedSpace ℝ F] [NormedSpace ℝ G]

structure Smooth (K : Set E) (f : ℝ → E → F) : Prop extends Mild K f where
  diff : ∀ x u, u ∈ K → DifferentiableAt ℝ (f x) u
  der : Mild K (fun x u ↦ fderiv ℝ (f x) u)

namespace Smooth

variable {f h : ℝ → E → F} {r : ℝ → E → ℝ}

theorem of_deriv (hf : Mild K f) {A : ℝ → E → E →L[ℝ] F}
    (ha : Mild K A) (he : ∀ x u, u ∈ K → HasFDerivAt (f x) (A x u) u) :
    Smooth K f :=
  { toMild := hf
    diff := fun x u hu ↦ (he x u hu).differentiableAt
    der := ha.congr fun x u hu ↦ (he x u hu).fderiv }

theorem const (K : Set E) (v : F) : Smooth K (fun _ _ ↦ v) :=
  of_deriv (Mild.const K v) (Mild.const K 0) (fun _ _ _ ↦ hasFDerivAt_const _ _)

theorem add (hf : Smooth K f) (hh : Smooth K h) :
    Smooth K (fun x u ↦ f x u + h x u) :=
  of_deriv (hf.toMild.add hh.toMild) (hf.der.add hh.der)
    (fun x u hu ↦ (hf.diff x u hu).hasFDerivAt.add (hh.diff x u hu).hasFDerivAt)

theorem neg (hf : Smooth K f) : Smooth K (fun x u ↦ -f x u) :=
  of_deriv hf.toMild.neg hf.der.neg (fun x u hu ↦ (hf.diff x u hu).hasFDerivAt.neg)

theorem smul (hr : Smooth K r) (hf : Smooth K f) :
    Smooth K (fun x u ↦ r x u • f x u) :=
  of_deriv (hr.toMild.smul hf.toMild)
    ((hr.toMild.smul hf.der).add (hr.der.smulRight hf.toMild))
    (fun x u hu ↦ (hr.diff x u hu).hasFDerivAt.smul (hf.diff x u hu).hasFDerivAt)

theorem mul {s : ℝ → E → ℝ} (hr : Smooth K r) (hs : Smooth K s) :
    Smooth K (fun x u ↦ r x u * s x u) := hr.smul hs

theorem sq (hr : Smooth K r) : Smooth K (fun x u ↦ r x u ^ 2) := by
  simp_rw [pow_two]
  exact hr.mul hr

theorem half (hr : Smooth K r) : Smooth K (fun x u ↦ r x u / 2) := by
  simp_rw [div_eq_mul_inv]
  exact hr.mul (const _ _)

theorem exp_of (hr : Smooth K r) (hm : Mild K (fun x u ↦ exp (r x u))) :
    Smooth K (fun x u ↦ exp (r x u)) :=
  of_deriv hm (hm.smul hr.der) fun x u hu ↦ (hr.diff x u hu).hasFDerivAt.exp

theorem inverse (hr : Smooth K r) (hm : Mild K (fun x u ↦ (r x u)⁻¹))
    (hn : ∀ x u, u ∈ K → r x u ≠ 0) : Smooth K (fun x u ↦ (r x u)⁻¹) := by
  apply of_deriv hm ((hm.mul hm).neg.smul hr.der)
  intro x u hu
  refine ((hasDerivAt_inv (hn x u hu)).comp_hasFDerivAt u
    (hr.diff x u hu).hasFDerivAt).congr_fderiv ?_
  simp [pow_two]

theorem linear (hf : Smooth K f) (L : F →L[ℝ] G) :
    Smooth K (fun x u ↦ L (f x u)) := by
  have hc := Mild.const K L
  have hm : Mild K (fun x u ↦ L (f x u)) :=
    hc.bilinear hf.toMild (L.continuous.comp_continuousOn hf.cont) (fun _ _ ↦ L.le_opNorm _)
  have hd : Mild K (fun x u ↦ L.comp (fderiv ℝ (f x) u)) :=
    hc.bilinear hf.der (hc.cont.clm_comp hf.der.cont) (fun _ _ ↦ L.opNorm_comp_le _)
  exact of_deriv hm hd (fun x u hu ↦ L.hasFDerivAt.comp u (hf.diff x u hu).hasFDerivAt)

end Smooth

end

/-! ## Smooth gradient -/

variable {K : Set E}

structure LocalBounds (K : Set E) : Prop where
  coord : ∀ i, ∃ C : ℝ, ∀ u ∈ K, ‖pr i u‖ ≤ C
  inv : ∃ C : ℝ, ∀ u ∈ K, ‖(u 1)⁻¹‖ ≤ C

theorem localBounds {R : Set E} (hc : IsCompact R) (hs : ∀ u ∈ R, 0 < u 1)
    (hk : K ⊆ R) : LocalBounds K := by
  constructor
  · intro i
    obtain ⟨C, hC⟩ := hc.exists_bound_of_continuousOn (pr i).continuous.continuousOn
    exact ⟨C, fun u hu ↦ hC u (hk hu)⟩
  · obtain ⟨C, hC⟩ := hc.exists_bound_of_continuousOn
      ((pr 1).continuous.continuousOn.inv₀ (fun u hu ↦ (hs u hu).ne'))
    exact ⟨C, fun u hu ↦ hC u (hk hu)⟩

theorem interiorBounds (hc : IsCompact K) (hs : K ⊆ O) : LocalBounds K :=
  localBounds hc (fun _ h ↦ (hs h).1) (subset_refl _)

theorem smooth_coord (hc : LocalBounds K) (i : Fin 4) :
    Smooth K (fun _ u ↦ u i) := by
  obtain ⟨C, hC⟩ := hc.coord i
  exact Smooth.of_deriv (Mild.bounded
    ((pr i).continuous.comp continuous_snd).continuousOn C (fun _ ↦ hC))
    (Mild.const K (pr i)) (fun _ _ _ ↦ (pr i).hasFDerivAt)

theorem mild_normal (hs : K ⊆ O) : Mild K Z := by
  refine ⟨joint_Z.mono (prod_mono (subset_refl _) hs), 1, zero_le_one, fun x u _ ↦ ?_⟩
  rw [Real.norm_eq_abs, one_mul]
  linarith [add_one_le_exp (1+|Z x u|)]

theorem mild_abs_exp (hc : LocalBounds K) (hs : K ⊆ O) :
    Mild K (fun x u ↦ exp |u 3 * Z x u|) := by
  obtain ⟨C, hC⟩ := hc.coord 3
  have hz := mild_normal hs
  refine ⟨((smooth_coord hc 3).cont.mul hz.cont).abs.rexp, |C|, abs_nonneg _,
    fun x u hu ↦ ?_⟩
  rw [Real.norm_of_nonneg (exp_pos _).le, exp_le_exp, abs_mul]
  exact mul_le_mul ((Real.norm_eq_abs _).symm.trans_le ((hC _ hu).trans (le_abs_self _)))
    (le_add_of_nonneg_left zero_le_one) (abs_nonneg _) (abs_nonneg _)

theorem mild_slope (hc : LocalBounds K) (hs : K ⊆ O) {f : ℝ → ℝ} (hf : Continuous f)
    (hb : ∀ x, |f x| ≤ |d0 x| + |d1 x| + |d2 x|) :
    Mild K (fun x u ↦ f (u 3 * Z x u)) := by
  obtain ⟨C, hC, h⟩ := bound
  have hz := mild_normal hs
  apply (Mild.const K C).bilinear (mild_abs_exp hc hs)
  · exact hf.comp_continuousOn ((smooth_coord hc 3).cont.mul hz.cont)
  intro x u
  rw [Real.norm_eq_abs, Real.norm_of_nonneg hC.le, Real.norm_of_nonneg (exp_pos _).le]
  exact (hb _).trans (h _)

theorem mild_b (hc : LocalBounds K) (hs : K ⊆ O) :
    Mild K (fun x u ↦ B (u 3) (Z x u)) := by
  have h0 := mild_slope hc hs (f := d0)
    (continuous_iff_continuousAt.mpr fun y ↦ (a0 y).continuousAt)
    (fun y ↦ by linarith [abs_nonneg (d1 y), abs_nonneg (d2 y)])
  simp only [B, UnivariateML.GandhSkew.dslope_eq]
  exact (mild_normal hs).mul h0

theorem mild_G (hc : LocalBounds K) (hs : K ⊆ O) :
    Mild K (fun x u ↦ G (u 3) (Z x u)) := by
  have h1 := mild_slope hc hs (f := d1)
    (continuous_iff_continuousAt.mpr fun y ↦ (a1 y).continuousAt)
    (fun y ↦ by linarith [abs_nonneg (d0 y), abs_nonneg (d2 y)])
  simp only [G, pow_two]
  exact ((mild_normal hs).mul (mild_normal hs)).mul h1

theorem mild_U (hc : LocalBounds K) (hs : K ⊆ O) :
    Mild K (fun x u ↦ U (u 3) (Z x u)) := by
  have h2 := mild_slope hc hs (f := d2)
    (continuous_iff_continuousAt.mpr fun y ↦ (a2 y).continuousAt)
    (fun y ↦ by linarith [abs_nonneg (d0 y), abs_nonneg (d1 y)])
  have hz := mild_normal hs
  simp only [U, pow_succ, pow_zero, one_mul]
  exact (((hz.mul hz).mul hz).mul h2)

theorem mild_linear_exp (hc : LocalBounds K) (hs : K ⊆ O) :
    Mild K (fun x u ↦ exp (u 3 * Z x u)) := by
  obtain ⟨a, ha, h⟩ := (mild_abs_exp hc hs).bound
  refine ⟨((smooth_coord hc 3).cont.mul (mild_normal hs).cont).rexp, a, ha, fun x u hu ↦ ?_⟩
  refine le_trans ?_ (h x u hu)
  simp only [Real.norm_of_nonneg (exp_pos _).le]
  exact exp_le_exp.mpr (le_abs_self _)

theorem mild_invJ (hc : LocalBounds K) (hs : K ⊆ O) :
    Mild K (fun x u ↦ (J (u 3) (u 2) (Z x u))⁻¹) := by
  obtain ⟨a, ha, h⟩ := (mild_abs_exp hc hs).bound
  have hz := mild_normal hs
  have hj := (mild_linear_exp hc hs).add
    ((smooth_coord hc 2).toMild.mul (hz.mul (mild_b hc hs)))
  refine ⟨hj.cont.inv₀ (fun _ h ↦ (J_pos _ (hs h.2)).ne'), a, ha, fun x u hu ↦ ?_⟩
  have hlo : exp (u 3 * Z x u) ≤ J (u 3) (u 2) (Z x u) :=
    le_add_of_nonneg_right (mul_nonneg (hs hu).2.le ((Gandh.regular (u 3)).monoP _))
  refine le_trans ?_ (h x u hu)
  rw [Real.norm_of_nonneg (inv_pos.mpr (J_pos _ (hs hu))).le,
    Real.norm_of_nonneg (exp_pos _).le]
  rw [← one_div]
  refine (one_div_le_one_div_of_le (exp_pos _) hlo).trans ?_
  rw [one_div, ← exp_neg]
  exact exp_le_exp.mpr (neg_le_abs _)

theorem mild_tail_exp (hc : LocalBounds K) (hs : K ⊆ O) :
    Mild K (fun x u ↦ exp (-(u 2 * ((Z x u)^2/2)))) := by
  have hz := (mild_normal hs).cont
  have ht := (smooth_coord hc 2).cont
  refine Mild.bounded (ht.mul ((hz.pow 2).div_const _)).neg.rexp 1 ?_
  intro x u hu
  rw [Real.norm_of_nonneg (exp_pos _).le, exp_le_one_iff]
  exact neg_nonpos.mpr (mul_nonneg (hs hu).2.le (by positivity))

theorem mild_scale_inv (hc : LocalBounds K) (hs : K ⊆ O) :
    Mild K (fun _ u ↦ (u 1)⁻¹) := by
  obtain ⟨C, hC⟩ := hc.inv
  exact Mild.bounded (((pr 1).continuous.comp continuous_snd).continuousOn.inv₀
    (fun _ h ↦ (hs h.2).1.ne')) C (fun _ ↦ hC)

theorem smooth_Z (hc : LocalBounds K) (hs : K ⊆ O) : Smooth K Z := by
  have hz := mild_normal hs
  have hi := mild_scale_inv hc hs
  have hb := mild_b hc hs
  refine Smooth.of_deriv hz (A := fun x u ↦ dZ (Z x u) u) ?_ (fun x _ hu ↦ deriv_Z (hs hu) x)
  have h2 : Mild K (fun x u ↦ (Z x u)^2 / 2) := by
    simp_rw [pow_two, div_eq_mul_inv]
    exact (hz.mul hz).mul (Mild.const _ _)
  exact (mild_invJ hc hs).neg.smul
    ((((((mild_tail_exp hc hs).mul hi).smul (Mild.const _ (pr 0))).add
      ((hb.mul hi).smul (Mild.const _ (pr 1)))).add
        ((h2.mul hb).smul (Mild.const _ (pr 2)))).add
          ((mild_G hc hs).smul (Mild.const _ (pr 3))))

theorem smooth_gradient (hc : LocalBounds K) (hs : K ⊆ O) : Smooth K grad := by
  have hz := smooth_Z hc hs
  have ht := smooth_coord hc 2
  have hg := smooth_coord hc 3
  have hσ := (smooth_coord hc 1).inverse (mild_scale_inv hc hs)
    (fun _ _ hu ↦ (hs hu).1.ne')
  have he := (hg.mul hz).exp_of (mild_linear_exp hc hs)
  have hb : Smooth K (fun x u ↦ B (u 3) (Z x u)) := by
    apply Smooth.of_deriv (mild_b hc hs)
      ((he.toMild.smul hz.der).add ((mild_G hc hs).smul hg.der))
    exact fun x u hu ↦ derivB (hg.diff x u hu).hasFDerivAt (hz.diff x u hu).hasFDerivAt
  have hG : Smooth K (fun x u ↦ G (u 3) (Z x u)) := by
    apply Smooth.of_deriv (mild_G hc hs)
      (((hz.mul he).toMild.smul hz.der).add ((mild_U hc hs).smul hg.der))
    exact fun x u hu ↦ derivG (hg.diff x u hu).hasFDerivAt (hz.diff x u hu).hasFDerivAt
  have hj : Smooth K (fun x u ↦ (J (u 3) (u 2) (Z x u))⁻¹) :=
    (he.add (ht.mul (hz.mul hb))).inverse (mild_invJ hc hs)
      (fun _ _ hu ↦ (J_pos _ (hs hu)).ne')
  have hT := (ht.mul hz.sq.half).neg.exp_of (mild_tail_exp hc hs)
  have hd : Smooth K (fun x u ↦ dZ (Z x u) u) :=
    hj.neg.smul (((((hT.mul hσ).smul (Smooth.const _ (pr 0))).add
      ((hb.mul hσ).smul (Smooth.const _ (pr 1)))).add
        ((hz.sq.half.mul hb).smul (Smooth.const _ (pr 2)))).add
          (hG.smul (Smooth.const _ (pr 3))))
  have hjz := (hg.mul he).add (ht.mul (hb.add (hz.mul he)))
  have hslope := ((((Smooth.const K (1 : ℝ)).add ht).mul hz).add (hjz.mul hj)).neg
  have hH := (hz.sq.half.add ((hz.mul hb).mul hj)).neg
  have hjg := ((hz.mul he).add (ht.mul (hz.mul hG)))
  have hdu : Smooth K (fun x u ↦ du (Z x u) u) :=
    (((hslope.smul hd).add (hσ.neg.smul (Smooth.const _ (pr 1)))).add
      (hH.smul (Smooth.const _ (pr 2)))).add
        ((hjg.mul hj).neg.smul (Smooth.const _ (pr 3)))
  exact hdu.linear (InnerProductSpace.toDual ℝ E).symm.toContinuousLinearEquiv.toContinuousLinearMap

/-! ## Common density envelope -/

open GandhTail (R linear_absorbed)

def trim (u : E) := GandhTail.unpack (pack u).1

def D (g : ℝ) := min (-(B g (-1))) (B g 1)

theorem D_pos (g : ℝ) : 0 < D g :=
  lt_min (neg_pos.mpr (Gandh.regular g).left) (Gandh.regular g).right

theorem D_cont : Continuous D := by
  have h (z : ℝ) : Continuous (fun g ↦ B g z) :=
    UnivariateML.GandhSkew.joint_base continuous_id continuous_const
  exact (h (-1)).neg.min (h 1)

variable {K : Set E} {u : E} {M : ℝ}

structure BoxBound (M : ℝ) (u : E) : Prop where
  median : |u 0| ≤ M
  scale : u 1 ≤ M
  tail : u 2 ≤ M
  logScale : |log (u 1)| ≤ M
  invTail : (u 2)⁻¹ ≤ M
  skew : |u 3| ≤ M
  edge : |log (D (u 3))| ≤ M

theorem box_bound (hc : IsCompact K) (hs : K ⊆ O) :
    ∃ M : ℝ, 0 < M ∧ ∀ u ∈ K, BoxBound M u := by
  let f := fun u : E ↦ |u 0| + u 1 + u 2 + |log (u 1)| + (u 2)⁻¹ + |u 3| + |log (D (u 3))|
  have hf : ContinuousOn f K := by
    have ht := (pr 2).continuous.continuousOn (s := K)
    have hσ := (pr 1).continuous.continuousOn (s := K)
    apply ContinuousOn.add _ (((D_cont.comp (pr 3).continuous).continuousOn.log
      (fun _ _ ↦ (D_pos _).ne')).abs)
    apply ContinuousOn.add _ (pr 3).continuous.abs.continuousOn
    exact (((((pr 0).continuous.abs.continuousOn.add hσ).add ht).add
      (hσ.log (fun _ h ↦ (hs h).1.ne')).abs).add (ht.inv₀ (fun _ h ↦ (hs h).2.ne')))
  obtain ⟨N, hN⟩ := hc.exists_bound_of_continuousOn hf
  refine ⟨|N|+1, by positivity, fun u hu ↦ ?_⟩
  have hm := (le_abs_self (f u)).trans ((hN u hu).trans (le_abs_self N))
  unfold f at hm
  have hσ := (hs hu).1
  have ht := (hs hu).2
  constructor <;> linarith [abs_nonneg (u 0), abs_nonneg (log (u 1)), inv_pos.mpr ht,
    abs_nonneg (u 3), abs_nonneg (log (D (u 3)))]

theorem previous (hm : BoxBound M u) : GandhTail.BoxBound M (trim u) :=
  ⟨hm.median, hm.scale, hm.tail, hm.logScale, hm.invTail⟩

theorem size_upper (hu : u ∈ O) (hm : BoxBound M u) (x : ℝ) :
    R x ≤ (1+2*M) + u 2 * ((Z x u)^2/2) + (1+M)*|Z x u| := by
  refine (GandhTail.size_upper (u := trim u) hu (previous hm) (u 3) x).trans ?_
  exact add_le_add le_rfl
    (mul_le_mul_of_nonneg_right (add_le_add le_rfl hm.skew) (abs_nonneg _))

theorem log_pdf_upper (hu : u ∈ O) (hm : BoxBound M u) (x : ℝ) :
    ell x u ≤ -(Z x u)^2/2 - u 2 * ((Z x u)^2/2) + M + M * |Z x u| := by
  refine (GandhTail.log_pdf_upper (u := trim u) hu (previous hm) (u 3) x).trans ?_
  exact add_le_add le_rfl (mul_le_mul_of_nonneg_right hm.skew (abs_nonneg _))

theorem size_lower (hM : 0 < M) :
    ∃ C : ℝ, ∀ u ∈ O, BoxBound M u → ∀ x : ℝ,
      u 2 * ((Z x u)^2/2) ≤ R x + C := by
  refine ⟨max M (log (1+M) + M + M), fun u hu hm x ↦ ?_⟩
  let g := u 3
  let d := min (-(B g (-1))) (B g 1)
  have hd : 0 < d := lt_min (neg_pos.mpr (Gandh.regular g).left) (Gandh.regular g).right
  have hb : StrictMono (B g) := by
    apply strictMono_of_deriv_pos
    intro z
    have he : HasDerivAt (B g) (exp (g*z)) z := Gandh.deriv_B g z
    rw [he.deriv]
    exact exp_pos _
  let z := Z x u
  have ht := hu.2
  by_cases hz : |z| ≤ 1
  · have hsq := pow_le_pow_left₀ (abs_nonneg z) hz 2
    rw [sq_abs] at hsq
    have hR : 0 ≤ R x := log_nonneg (le_add_of_nonneg_right (abs_nonneg _))
    change u 2 * (z^2/2) ≤ _
    linarith [le_max_left M (log (1+M)+M+M), hm.tail, mul_le_mul_of_nonneg_left hsq ht.le]
  have hdz : d ≤ |B g z| := by
    rcases lt_or_ge z (-1) with h|h
    · exact (min_le_left _ _).trans ((neg_le_neg (hb.monotone h.le)).trans (neg_le_abs _))
    have h1 : 1 ≤ z := le_of_not_ge (fun ha ↦ hz (abs_le.mpr ⟨h, ha⟩))
    exact (min_le_right _ _).trans ((hb.monotone h1).trans (le_abs_self _))
  have hq : u 0 + u 1 * exp (u 2 * (z^2/2)) * B g z = x := at_Z hu x
  have hl : u 1 * exp (u 2 * (z^2/2)) * d ≤ (1+M)*(1+|x|) := by
    have hx := abs_sub x (u 0)
    have he : |x-u 0| = u 1 * exp (u 2 * (z^2/2)) * |B g z| := by
      rw [← hq, add_sub_cancel_left, abs_mul, abs_of_pos (mul_pos hu.1 (exp_pos _))]
    rw [he] at hx
    linarith [mul_nonneg hM.le (abs_nonneg x), hm.median,
      mul_le_mul_of_nonneg_left hdz (mul_pos hu.1 (exp_pos (u 2 * (z^2/2)))).le]
  have h := log_le_log (mul_pos (mul_pos hu.1 (exp_pos _)) hd) hl
  rw [log_mul (mul_pos hu.1 (exp_pos _)).ne' hd.ne',
    log_mul hu.1.ne' (exp_pos _).ne', log_exp, log_mul (by positivity) (by positivity)] at h
  change u 2 * (z^2/2) ≤ log (1+|x|) + _
  have hd' : |log d| ≤ M := hm.edge
  linarith [hd', neg_le_abs (log d), le_max_right M (log (1+M)+M+M), hm.logScale,
    neg_le_abs (log (u 1))]

variable {ε : ℝ}

theorem normal_factor (A : ℝ) (hM : 0 < M) (he : 0 < ε) :
    ∃ C : ℝ, ∀ u ∈ O, BoxBound M u → ∀ x : ℝ,
      A * (1+|Z x u|) ≤ C + ε * R x := by
  obtain ⟨C, hC⟩ := size_lower hM
  refine ⟨A+A^2/(4*(ε/(2*M))) + ε*C, fun u hu hm x ↦ ?_⟩
  have ht : 1 ≤ M * u 2 := by
    simpa only [inv_mul_cancel₀ hu.2.ne'] using mul_le_mul_of_nonneg_right hm.invTail hu.2.le
  have ha : ε/(2*M) ≤ ε * u 2 / 2 := by
    rw [div_le_iff₀ (by positivity)]
    linarith [mul_le_mul_of_nonneg_left ht he.le]
  linarith [mul_le_mul_of_nonneg_left (hC u hu hm x) he.le,
    mul_le_mul_of_nonneg_right ha (sq_nonneg (Z x u)),
    linear_absorbed A (Z x u) (show 0 < ε/(2*M) by positivity)]

theorem density_decay (he : 0 < ε) (he' : ε * M ≤ 1 / 4) :
    ∃ C : ℝ, ∀ u ∈ O, BoxBound M u → ∀ x : ℝ,
      ell x u + (1+2*ε)*R x ≤ C := by
  let b := M + (1+2*ε)*(1+M)
  refine ⟨M+(1+2*ε)*(1+2*M)+b^2/(4*(1/4)), fun u hu hm x ↦ ?_⟩
  have h := linear_absorbed b (Z x u) (show (0 : ℝ) < 1/4 by norm_num)
  have ht := (mul_le_mul_of_nonneg_left hm.tail he.le).trans he'
  unfold b at h ⊢
  linarith only [h, log_pdf_upper hu hm x,
    mul_le_mul_of_nonneg_left (size_upper hu hm x) (show 0 ≤ 1+2*ε by positivity),
    mul_le_mul_of_nonneg_right ht (sq_nonneg (Z x u))]

theorem exp_ell (hu : u ∈ O) (x : ℝ) : exp (ell x u) = f x (pack u) :=
  GandhTail.exp_ell (u := trim u) hu (u 3) x

def H (x : ℝ) (u : E) := fderiv ℝ (grad x) u

theorem mild_total (hc : IsCompact K) (hs : K ⊆ O) :
    Mild K (fun x u ↦ 1 + ‖grad x u‖^2 + ‖H x u‖) := by
  have hn {F : Type} [NormedAddCommGroup F] {f : ℝ → E → F} (hf : Mild K f) :
      Mild K (fun x u ↦ ‖f x u‖) := by
    obtain ⟨a, ha, ha'⟩ := hf.bound
    exact ⟨hf.cont.norm, a, ha, fun x u hu ↦ (norm_norm _).trans_le (ha' x u hu)⟩
  have h := smooth_gradient (interiorBounds hc hs) hs
  simp_rw [pow_two]
  exact ((Mild.const K (1 : ℝ)).add ((hn h.toMild).mul (hn h.toMild))).add (hn h.der)

theorem domination (hc : IsCompact K) (hs : K ⊆ O) (hu : u ∈ K) :
    ∃ W : ℝ → ℝ, Integrable W (ν (pack u)) ∧
      ∀ x v, v ∈ K → ‖H x v‖ + exp (ell x v - ell x u) *
        (1 + ‖grad x v‖ ^ 2 + ‖H x v‖) ≤ W x := by
  obtain ⟨A, _, hA⟩ := (mild_total hc hs).bound
  obtain ⟨M, hM, hm⟩ := box_bound hc hs
  let ε := 1/(4*M)
  have he : 0 < ε := by unfold ε; positivity
  have he' : ε * M ≤ 1 / 4 := by unfold ε; field_simp; exact le_rfl
  obtain ⟨B, hB⟩ := normal_factor A hM he
  obtain ⟨C, hC⟩ := density_decay he he'
  let w (x : ℝ) := exp ((B+C) - (1+ε)*R x - ell x u)
  have hi : Integrable w (ν (pack u)) :=
    GandhTail.integrable_weight (u := trim u) (hs hu) (u 3) (B+C) he
  refine ⟨fun x ↦ w x + w x, hi.add hi, fun x v hv ↦ ?_⟩
  have hb := hA x v hv
  rw [Real.norm_of_nonneg (by positivity)] at hb
  have h1 := hB v (hs hv) (hm v hv) x
  apply add_le_add
  · refine (le_add_of_nonneg_left (show 0 ≤ 1 + ‖grad x v‖^2 by positivity)).trans
      (hb.trans ?_)
    unfold w
    rw [exp_le_exp]
    linarith [hC u (hs hu) (hm u hu) x]
  · refine (mul_le_mul_of_nonneg_left hb (exp_pos _).le).trans ?_
    unfold w
    rw [← exp_add, exp_le_exp]
    linarith [hC v (hs hv) (hm v hv) x]

/-! ## Rank on the ambient space -/

def numerator (u v : E) (z : ℝ) :=
  (exp (-(u 2 * (z^2/2))) * (u 1)⁻¹ * v 0 + B (u 3) z * (u 1)⁻¹ * v 1) +
    z^2/2 * B (u 3) z * v 2 + G (u 3) z * v 3

def flux (u v : E) (z : ℝ) :=
  exp (-(z^2/2)) * (numerator u v z / J (u 3) (u 2) z)

theorem deriv_num (z : ℝ) (u v : E) :
    HasDerivAt (numerator u v)
      (-(u 2 * z) * numerator u v z +
        J (u 3) (u 2) z * ((u 1)⁻¹ * v 1 + z^2/2 * v 2) + z * B (u 3) z * v 2 +
          jg (u 3) (u 2) z * v 3) z := by
  have hl : HasDerivAt (fun y : ℝ ↦ y^2/2) z z := Gandh.deriv_L (u 3) z
  have hb : HasDerivAt (B (u 3)) (exp (u 3*z)) z := Gandh.deriv_B (u 3) z
  have h := (((((hl.const_mul (u 2)).neg.exp.mul_const (u 1)⁻¹).mul_const (v 0)).add
    ((hb.mul_const (u 1)⁻¹).mul_const (v 1))).add ((hl.mul hb).mul_const (v 2))).add
      ((derivGz (u 3) z).mul_const (v 3))
  convert h using 1 <;> try rfl
  unfold numerator J jg
  simp only [Pi.neg_apply]
  ring

theorem deriv_J (g t z : ℝ) : HasDerivAt (J g t) (jz g t z) z := by
  have hb : HasDerivAt (B g) (exp (g*z)) z := Gandh.deriv_B g z
  have h := (((hasDerivAt_id' z).const_mul g).exp).add
    (((hasDerivAt_id' z).mul hb).const_mul t)
  convert h using 1 <;> try rfl
  unfold jz
  ring

theorem flux_constant (hu : u ∈ O) (v : E)
    (h : ∀ z, ⟪grad (quantile (pack u) z) u, v⟫ = 0) :
    ∀ z, flux u v z = flux u v 0 := by
  have hd (z : ℝ) : HasDerivAt (flux u v) 0 z := by
    have he := h z
    have hz : Z (quantile (pack u) z) u = z :=
        GandhTail.inv_eval (p := (pack u).1) (pack_mem hu) (u 3) z
    rw [direction, hz, dZ_apply] at he
    change slope (u 3) (u 2) z * (-(J (u 3) (u 2) z)⁻¹ * numerator u v z) +
      (-(u 1)⁻¹) * v 1 + directH (u 3) (u 2) z * v 2 +
      directG (u 3) (u 2) z * v 3 = 0 at he
    unfold slope directH directG at he
    have hj := J_pos z hu
    have hl : HasDerivAt (fun y : ℝ ↦ y^2/2) z z := Gandh.deriv_L (u 3) z
    have hh := hl.neg.exp.mul ((deriv_num z u v).div (deriv_J (u 3) (u 2) z) hj.ne')
    convert hh using 1 <;> try rfl
    simp only [Pi.neg_apply, Pi.div_apply]
    field_simp at he ⊢
    linear_combination exp (-(z^2/2)) * he
  exact fun z ↦ is_const_of_deriv_eq_zero
    (fun z ↦ (hd z).differentiableAt) (fun z ↦ (hd z).deriv) z 0

theorem flux_vanishes (hu : u ∈ O) (v : E)
    (h : ∀ z, flux u v z = flux u v 0) : ∀ z, numerator u v z = 0 := by
  have h0 : flux u v 0 = 0 := by
    by_contra hn
    have ha := abs_pos.mpr hn
    have hd := (smooth_Z (interiorBounds (isCompact_singleton (x := u))
      (singleton_subset_iff.mpr hu)) (singleton_subset_iff.mpr hu)).der
    obtain ⟨C, hC, hb⟩ := hd.bound
    have hbound (z : ℝ) : |numerator u v z / J (u 3) (u 2) z| ≤
        exp (C * (1+|z|)) * ‖v‖ := by
      have hz : Z (quantile (pack u) z) u = z :=
        GandhTail.inv_eval (p := (pack u).1) (pack_mem hu) (u 3) z
      have ht := hb (quantile (pack u) z) u rfl
      rw [(deriv_Z hu _).fderiv, hz] at ht
      have hi := ((dZ z u).le_opNorm v).trans
        (mul_le_mul_of_nonneg_right ht (norm_nonneg _))
      rw [Real.norm_eq_abs, dZ_apply, neg_mul, abs_neg, mul_comm] at hi
      rw [div_eq_mul_inv]
      exact hi
    let b := C + ‖v‖ + (C+1)^2/2 - log |flux u v 0|
    let z := |b| + 1
    have hf : |flux u v 0| ≤ exp (-(z^2/2) + C*(1+|z|) + ‖v‖) := by
      rw [← h z, flux, abs_mul, abs_of_pos (exp_pos _), exp_add, exp_add, mul_assoc]
      exact mul_le_mul_of_nonneg_left ((hbound z).trans
        (mul_le_mul_of_nonneg_left (by linarith [add_one_le_exp ‖v‖]) (exp_pos _).le))
          (exp_pos _).le
    have hl := log_le_log ha hf
    rw [log_exp] at hl
    have hh : |z| ≤ b := by
      unfold b
      linarith [sq_nonneg (|z|-(C+1)), sq_abs z]
    unfold z at hh
    linarith [le_abs_self b, le_abs_self (|b|+1)]
  intro z
  have he := (h z).trans h0
  rw [flux, mul_eq_zero] at he
  exact (div_eq_zero_iff.mp (he.resolve_left (exp_pos _).ne')).resolve_right (J_pos _ hu).ne'

theorem Mild.cont_x {F : Type} [NormedAddCommGroup F] {K : Set E}
    {f : ℝ → E → F} (h : Mild K f) (hu : u ∈ K) : Continuous (fun x ↦ f x u) :=
  h.cont.comp_continuous (continuous_id.prodMk (continuous_const (y := u)))
    (fun _ ↦ ⟨trivial, hu⟩)

theorem coefficients {v : E} (hs : 0 < u 1) (hn : ∀ z, numerator u v z = 0) :
    v = 0 := by
  have hB0 : B (u 3) 0 = 0 := (Gandh.regular (u 3)).center
  have h0 : v 0 = 0 := by
    simpa [numerator, G, hB0, hs.ne'] using hn 0
  have hd (z : ℝ) := (deriv_num z u v).unique ((hasDerivAt_const z (0 : ℝ)).congr_of_eventuallyEq
    (Eventually.of_forall hn))
  have h1 : v 1 = 0 := by
    simpa [hn, J, jg, hs.ne'] using hd 0
  let k (z : ℝ) := B (u 3) z / exp (u 3*z) + z/2
  have hk (z : ℝ) (hz : z ≠ 0) : k z * v 2 + v 3 = 0 := by
    have hh := hn z
    simp only [numerator, h0, h1, mul_zero, add_zero, zero_add] at hh
    have hder := hd z
    rw [hn, h1, J, jg] at hder
    unfold k
    apply (mul_eq_zero.mp (show (z*exp (u 3*z)) * _ = 0 from ?_)).resolve_left
      (mul_ne_zero hz (exp_pos _).ne')
    have he : z * exp (u 3*z) * (B (u 3) z / exp (u 3*z)) = z * B (u 3) z := by
      field_simp
    rw [mul_add, ← mul_assoc, mul_add, he]
    linear_combination hder - u 2 * z * hh
  have hmono : StrictMono (B (u 3)) := by
    apply strictMono_of_deriv_pos
    intro z
    rw [show deriv (B (u 3)) z = exp (u 3*z) from (Gandh.deriv_B (u 3) z).deriv]
    exact exp_pos _
  have hkpos : 0 < k 1 := add_pos
    (div_pos (hB0.symm.trans_lt (hmono zero_lt_one)) (exp_pos _)) (by norm_num)
  have hkneg : k (-1) < 0 := add_neg
    (div_neg_of_neg_of_pos ((hmono (by norm_num : (-1 : ℝ) < 0)).trans_eq hB0)
      (exp_pos _)) (by norm_num)
  have h2 : v 2 = 0 := by
    apply (mul_eq_zero.mp ?_).resolve_left (sub_ne_zero.mpr (hkneg.trans hkpos).ne)
    linarith [hk 1 one_ne_zero, hk (-1) (by norm_num)]
  have h3 : v 3 = 0 := by simpa [h2] using hk 1 one_ne_zero
  ext i
  fin_cases i
  · exact h0
  · exact h1
  · exact h2
  · exact h3

theorem rank (hu : u ∈ O) (v : E)
    (h : ∀ᵐ x ∂ν (pack u), ⟪grad x u, v⟫ = 0) : v = 0 := by
  have hc : Continuous (fun x ↦ grad x u) := by
    have hh := smooth_gradient (interiorBounds (isCompact_singleton (x := u))
      (singleton_subset_iff.mpr hu)) (singleton_subset_iff.mpr hu)
    exact hh.toMild.cont_x rfl
  have hp := GQuantileDerivatives.full_support (GandhConsistency.transport (u 3) hu.2)
    (GandhTail.loc_mem (p := (pack u).1) (pack_mem hu))
  have hz := hp (fun x ↦ ⟪grad x u, v⟫) (hc.inner continuous_const) h
  have hn := flux_vanishes hu v (flux_constant hu v (fun z ↦ congrFun hz _))
  exact coefficients hu.1 hn

/-! ## Information identities -/

variable {p q : E} {g z : ℝ}

theorem normalized (hp : p ∈ O) (hq : q ∈ O) :
    (∫ x, exp (ell x q - ell x p) ∂ν (pack p)) = 1 := by
  have pp : (pack p).1 ∈ GandhTail.D := pack_mem hp
  have pq : (pack q).1 ∈ GandhTail.D := pack_mem hq
  change (∫ x, exp (ell x q - ell x p) ∂GandhTail.μ (p 3) (pack p).1) = 1
  rw [GandhTail.change (p 3) pp (fun x ↦ exp (ell x q - ell x p))
      (((GandhTail.cont_x pq (q 3)).measurable.log.sub
        (GandhTail.cont_x pp (p 3)).measurable.log).exp),
    ← GandhTail.normal (q 3) pq]
  refine integral_congr_ae (ae_of_all _ fun x ↦ ?_)
  simp only [GandhTail.density, exp_sub, exp_ell hp, exp_ell hq, f, pack]
  have h := (GandhTail.pos_iff (p 3) x (pack p).1).mpr (in_range hp x)
  simp only [pack] at h
  field_simp

def information (p : E) :=
  scoreCovariance (ν (pack p)) (fun x ↦ grad x p)

theorem moments (hp : p ∈ O)
    [IsProbabilityMeasure (ν (pack p))]
    (hd : Continuous (fun x ↦ grad x p))
    (hi : ScoreIdentities (ν (pack p)) (fun x ↦ grad x p) (fun x ↦ H x p)) :
    ScoreMoments (ν (pack p)) (fun x ↦ grad x p) (information p) ∧
      (∫ x, H x p ∂ν (pack p)) =
        -Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) := by
  have hi' (i : Fin 4) : MemLp (fun x ↦ grad x p i) 2 (ν (pack p)) :=
    (memLp_two_iff_integrable_sq (((pr i).continuous.comp
      hd).aestronglyMeasurable)).mpr (hi.coord_sq i)
  have hm (i : Fin 4) : (∫ x, grad x p i ∂ν (pack p)) = 0 := by
    have h := congrArg (fun v : E ↦ v i) hi.centered
    change pr i (∫ x, grad x p ∂ν (pack p)) = 0 at h
    rw [← (pr i).integral_comp_comm hi.integrable] at h
    exact h
  constructor
  · apply ScoreMoments.of_projections hd.measurable
    · intro v
      simp only [PiLp.inner_apply, Real.inner_apply]
      exact memLp_finsetSum _ fun i _ ↦ (hi' i).mul_const (v i)
    · intro v
      simp only [PiLp.inner_apply, Real.inner_apply]
      rw [integral_finsetSum _ (fun i _ ↦ ((hi' i).integrable (by norm_num)).mul_const (v i))]
      simp [MeasureTheory.integral_mul_const, hm]
    · exact rank hp
  · rw [hi.mean]
    congr 1
    apply hi.matrix
    intro i j
    rw [information, scoreCovariance, covariance_eq_sub (hi' i) (hi' j),
      hm i, zero_mul, sub_zero]
    rfl

def interiorPoint (p : E) (hp : p ∈ O) : InteriorPoint E := ⟨O, open_O, p, hp⟩

theorem local_data (hp : p ∈ O) [IsProbabilityMeasure (ν (pack p))] :
    Nonempty (LocalLikelihood (ν := ν (pack p)) (interiorPoint p hp) ell grad H) ∧
    ScoreMoments (ν (pack p)) (fun x ↦ grad x p) (information p) ∧
    (∫ x, H x p ∂ν (pack p)) =
      -Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) := by
  obtain ⟨ρ, hρ, hsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp (open_O.mem_nhds hp)
  have hc := isCompact_closedBall p ρ
  have h0 := Metric.mem_closedBall_self (x := p) hρ.le
  have hs := smooth_gradient (interiorBounds hc hsub) hsub
  obtain ⟨W, hW, hw⟩ := domination hc hsub h0
  have hm (q) (hq : q ∈ Metric.closedBall p ρ) : Measurable (fun x ↦ ell x q) :=
    (GandhTail.cont_x (p := (pack q).1) (pack_mem (hsub hq)) (q 3)).measurable.log
  have hid : ScoreIdentities (ν (pack p)) (fun x ↦ grad x p) (fun x ↦ H x p) := by
    refine dominatedScore (fun x q ↦ exp (ell x q - ell x p)) grad H
      (Metric.closedBall_mem_nhds p hρ) ?_ ?_ (fun _ h ↦ (hs.toMild.cont_x h).measurable)
      (hs.der.cont_x h0).measurable (fun _ h ↦ normalized hp (hsub h))
      (fun _ _ _ ↦ (exp_pos _).le) ?_ (fun x q h ↦ (hs.diff x q h).hasFDerivAt) hW ?_
    · simp
    · exact fun q h ↦ ((hm q h).sub (hm p h0)).exp
    · exact fun x _ h ↦ ((deriv_ell (hsub h) x).sub_const (ell x p)).exp
    · exact fun x q h ↦ (le_add_of_nonneg_left (norm_nonneg _)).trans (hw x q h)
  refine ⟨⟨⟨ρ, hρ, hsub, fun x _ h ↦ deriv_ell (hsub h) x,
    fun x q h ↦ (hs.diff x q h).hasFDerivAt, ?_, fun _ h ↦ (hs.der.cont_x h).measurable,
    W, hW, ?_⟩⟩, moments hp (hs.toMild.cont_x h0) hid⟩
  · intro x
    exact hs.der.cont.comp (f := fun q : E ↦ (x, q)) (by fun_prop) (fun _ h ↦ ⟨trivial, h⟩)
  · exact fun x q h ↦ (le_add_of_nonneg_right (by positivity)).trans (hw x q h)

end
end Asymptotics.GandhVariable
end
