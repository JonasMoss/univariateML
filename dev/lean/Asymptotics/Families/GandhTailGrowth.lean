module

public import Asymptotics.Families.GandhTailGradient

/-!
# Exponential growth bounds in Tukey normal coordinates

A bound by exp(C(1+|z|)) survives addition, multiplication and scalar
multiplication. These closure rules also track continuity jointly in
the observation and parameters, and first parameter derivatives.

## Deviations

The constants are uniform over a specified compact parameter set.
No bound uniform in skew is required.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

namespace Asymptotics.GandhTail

noncomputable section

variable {p q : Param} {g z : ℝ}

variable {K : Set E} {F G : Type} [NormedAddCommGroup F] [NormedAddCommGroup G]

structure Mild (g : ℝ) (K : Set E) (f : ℝ → E → F) : Prop where
  cont : ContinuousOn (Function.uncurry f) (univ ×ˢ K)
  bound : ∃ C : ℝ, 0 ≤ C ∧ ∀ x u, u ∈ K → ‖f x u‖ ≤ exp (C * (1+|Z g x u|))

namespace Mild

variable {f h : ℝ → E → F} {r : ℝ → E → ℝ}

theorem bounded (g : ℝ) (hc : ContinuousOn (Function.uncurry f) (univ ×ˢ K))
    (C : ℝ) (hb : ∀ x u, u ∈ K → ‖f x u‖ ≤ C) : Mild g K f := by
  refine ⟨hc, |C|, abs_nonneg _, fun x u hu ↦ (hb x u hu).trans ?_⟩
  linarith [le_abs_self C,add_one_le_exp (|C| * (1+|Z g x u|)),
    mul_nonneg (abs_nonneg C) (abs_nonneg (Z g x u))]

theorem const (g : ℝ) (K : Set E) (v : F) : Mild g K (fun _ _ ↦ v) :=
  bounded g continuousOn_const ‖v‖ (fun _ _ _ ↦ le_rfl)

theorem of_compact (g : ℝ) (hc : IsCompact K) {a : E → F} (ha : ContinuousOn a K) :
    Mild g K (fun _ ↦ a) := by
  obtain ⟨C,hC⟩ := hc.exists_bound_of_continuousOn ha
  exact bounded g (ha.comp continuousOn_snd (fun _ h ↦ h.2)) C (fun _ ↦ hC)

theorem add (hf : Mild g K f) (hh : Mild g K h) :
    Mild g K (fun x u ↦ f x u + h x u) := by
  obtain ⟨a,ha,ha'⟩ := hf.bound
  obtain ⟨b,hb,hb'⟩ := hh.bound
  refine ⟨hf.cont.add hh.cont, a+b+1, by positivity, fun x u hu ↦ ?_⟩
  let z := 1+|Z g x u|
  have hz : 1 ≤ z := le_add_of_nonneg_right (abs_nonneg _)
  have hz0 : 0 ≤ z := by linarith
  have h1 : exp (a*z) ≤ exp ((a+b)*z) := exp_le_exp.mpr (by gcongr; linarith)
  have h2 : exp (b*z) ≤ exp ((a+b)*z) := exp_le_exp.mpr (by gcongr; linarith)
  have h3 : 2 ≤ exp z := by linarith [add_one_le_exp z]
  change _ ≤ exp ((a+b+1)*z)
  rw [add_mul,one_mul,exp_add]
  exact (norm_add_le _ _).trans ((add_le_add ((ha' x u hu).trans h1)
    ((hb' x u hu).trans h2)).trans (by
      linarith [mul_le_mul_of_nonneg_left h3 (exp_pos ((a+b)*z)).le]))

theorem neg (hf : Mild g K f) : Mild g K (fun x u ↦ -f x u) := by
  obtain ⟨a,ha,ha'⟩ := hf.bound
  exact ⟨hf.cont.neg,a,ha,fun x u hu ↦ (norm_neg _).trans_le (ha' x u hu)⟩

theorem bilinear {W : Type} [NormedAddCommGroup W]
    {w : ℝ → E → W} {k : ℝ → E → G}
    (hf : Mild g K f) (hk : Mild g K k)
    (hc : ContinuousOn (Function.uncurry w) (univ ×ˢ K))
    (hn : ∀ x u, ‖w x u‖ ≤ ‖f x u‖ * ‖k x u‖) : Mild g K w := by
  obtain ⟨a,ha,ha'⟩ := hf.bound
  obtain ⟨b,hb,hb'⟩ := hk.bound
  refine ⟨hc,a+b,by positivity,fun x u hu ↦ (hn x u).trans ?_⟩
  rw [add_mul,exp_add]
  exact mul_le_mul (ha' x u hu) (hb' x u hu) (norm_nonneg _) (exp_pos _).le

theorem smul [NormedSpace ℝ F] (hr : Mild g K r) (hf : Mild g K f) :
    Mild g K (fun x u ↦ r x u • f x u) :=
  hr.bilinear hf (hr.cont.smul hf.cont) (fun _ _ ↦ (norm_smul _ _).le)

theorem mul {s : ℝ → E → ℝ} (hr : Mild g K r) (hs : Mild g K s) :
    Mild g K (fun x u ↦ r x u * s x u) := hr.smul hs

theorem smulRight [NormedSpace ℝ F] {l : ℝ → E → E →L[ℝ] ℝ} (hl : Mild g K l) (hf : Mild g K f) :
    Mild g K (fun x u ↦ (l x u).smulRight (f x u)) := by
  apply hl.bilinear hf
  · exact (ContinuousLinearMap.smulRightL ℝ E F).continuous₂.comp_continuousOn
      (hl.cont.prodMk hf.cont)
  exact fun _ _ ↦ (ContinuousLinearMap.norm_smulRight_apply _ _).le

theorem congr (hf : Mild g K f) (he : ∀ x u, u ∈ K → h x u = f x u) : Mild g K h := by
  obtain ⟨a,ha,ha'⟩ := hf.bound
  exact ⟨hf.cont.congr (fun _ hu ↦ he _ _ hu.2),a,ha,
    fun x u hu ↦ by rw [he x u hu]; exact ha' x u hu⟩

end Mild

variable [NormedSpace ℝ F] [NormedSpace ℝ G]

structure Smooth (g : ℝ) (K : Set E) (f : ℝ → E → F) : Prop extends Mild g K f where
  diff : ∀ x u, u ∈ K → DifferentiableAt ℝ (f x) u
  der : Mild g K (fun x u ↦ fderiv ℝ (f x) u)

namespace Smooth

variable {f h : ℝ → E → F} {r : ℝ → E → ℝ}

theorem of_deriv (hf : Mild g K f) {A : ℝ → E → E →L[ℝ] F}
    (ha : Mild g K A) (he : ∀ x u, u ∈ K → HasFDerivAt (f x) (A x u) u) :
    Smooth g K f :=
  { toMild := hf
    diff := fun x u hu ↦ (he x u hu).differentiableAt
    der := ha.congr fun x u hu ↦ (he x u hu).fderiv }

theorem const (g : ℝ) (K : Set E) (v : F) : Smooth g K (fun _ _ ↦ v) :=
  of_deriv (Mild.const g K v) (Mild.const g K 0) (fun _ _ _ ↦ hasFDerivAt_const _ _)

theorem add (hf : Smooth g K f) (hh : Smooth g K h) :
    Smooth g K (fun x u ↦ f x u + h x u) :=
  of_deriv (hf.toMild.add hh.toMild) (hf.der.add hh.der)
    (fun x u hu ↦ (hf.diff x u hu).hasFDerivAt.add (hh.diff x u hu).hasFDerivAt)

theorem neg (hf : Smooth g K f) : Smooth g K (fun x u ↦ -f x u) :=
  of_deriv hf.toMild.neg hf.der.neg (fun x u hu ↦ (hf.diff x u hu).hasFDerivAt.neg)

theorem smul (hr : Smooth g K r) (hf : Smooth g K f) :
    Smooth g K (fun x u ↦ r x u • f x u) :=
  of_deriv (hr.toMild.smul hf.toMild)
    ((hr.toMild.smul hf.der).add (hr.der.smulRight hf.toMild))
    (fun x u hu ↦ (hr.diff x u hu).hasFDerivAt.smul (hf.diff x u hu).hasFDerivAt)

theorem mul {s : ℝ → E → ℝ} (hr : Smooth g K r) (hs : Smooth g K s) :
    Smooth g K (fun x u ↦ r x u * s x u) := hr.smul hs

theorem sq (hr : Smooth g K r) : Smooth g K (fun x u ↦ r x u ^ 2) := by
  simp_rw [pow_two]
  exact hr.mul hr

theorem half (hr : Smooth g K r) : Smooth g K (fun x u ↦ r x u / 2) := by
  simp_rw [div_eq_mul_inv]
  exact hr.mul (const _ _ _)

theorem exp_of (hr : Smooth g K r) (hm : Mild g K (fun x u ↦ exp (r x u))) :
    Smooth g K (fun x u ↦ exp (r x u)) :=
  of_deriv hm (hm.smul hr.der) fun x u hu ↦ (hr.diff x u hu).hasFDerivAt.exp

theorem inverse (hr : Smooth g K r) (hm : Mild g K (fun x u ↦ (r x u)⁻¹))
    (hn : ∀ x u, u ∈ K → r x u ≠ 0) : Smooth g K (fun x u ↦ (r x u)⁻¹) := by
  apply of_deriv hm ((hm.mul hm).neg.smul hr.der)
  intro x u hu
  refine ((hasDerivAt_inv (hn x u hu)).comp_hasFDerivAt u
    (hr.diff x u hu).hasFDerivAt).congr_fderiv ?_
  simp [pow_two]

theorem linear (hf : Smooth g K f) (L : F →L[ℝ] G) :
    Smooth g K (fun x u ↦ L (f x u)) := by
  have hc := Mild.const g K L
  have hm : Mild g K (fun x u ↦ L (f x u)) :=
    hc.bilinear hf.toMild (L.continuous.comp_continuousOn hf.cont) (fun _ _ ↦ L.le_opNorm _)
  have hd : Mild g K (fun x u ↦ L.comp (fderiv ℝ (f x) u)) :=
    hc.bilinear hf.der (hc.cont.clm_comp hf.der.cont) (fun _ _ ↦ L.opNorm_comp_le _)
  exact of_deriv hm hd (fun x u hu ↦ L.hasFDerivAt.comp u (hf.diff x u hu).hasFDerivAt)

end Smooth

end
end Asymptotics.GandhTail
end
