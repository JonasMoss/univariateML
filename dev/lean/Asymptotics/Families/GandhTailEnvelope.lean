module

public import Asymptotics.Families.GandhTailSize
import Mathlib.Analysis.SpecialFunctions.JapaneseBracket

/-!
# A common integrable majorant for the Tukey derivatives

Choose a small positive ε using the largest allowed tail. Every density
on the compact set decays at least as fast as (1+|x|)^(-1-2ε), and
every derivative factor consumes at most a power ε. The bound permits
different parameters in these two estimates.

## Deviations

The neighborhood must lie strictly inside the positive-tail region.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

namespace Asymptotics.GandhTail

noncomputable section

variable {p q : Param} {g z : ℝ}

variable {K : Set E} {u : E} {M ε : ℝ}

theorem linear_absorbed (b y : ℝ) {a : ℝ} (ha : 0 < a) :
    b * |y| ≤ a*y^2 + b^2/(4*a) := by
  have h := sq_nonneg (2*a*|y|-b)
  rw [sub_sq,mul_pow,sq_abs] at h
  rw [← sub_le_iff_le_add', le_div_iff₀ (by positivity)]
  linarith

theorem normal_factor (g A : ℝ) (hM : 0 < M) (he : 0 < ε) :
    ∃ C : ℝ, ∀ u ∈ O, BoxBound M u → ∀ x : ℝ,
      A * (1+|Z g x u|) ≤ C + ε * R x := by
  obtain ⟨C,hC⟩ := size_lower g hM
  refine ⟨A+A^2/(4*(ε/(2*M))) + ε*C,fun u hu hm x ↦ ?_⟩
  have ht : 1 ≤ M * u 2 := by
    simpa only [inv_mul_cancel₀ hu.2.ne'] using mul_le_mul_of_nonneg_right hm.invTail hu.2.le
  have ha : ε/(2*M) ≤ ε * u 2 / 2 := by
    rw [div_le_iff₀ (by positivity)]
    linarith [mul_le_mul_of_nonneg_left ht he.le]
  linarith [mul_le_mul_of_nonneg_left (hC u hu hm x) he.le,
    mul_le_mul_of_nonneg_right ha (sq_nonneg (Z g x u)),
    linear_absorbed A (Z g x u) (show 0 < ε/(2*M) by positivity)]

theorem density_decay (g : ℝ) (he : 0 < ε) (he' : ε * M ≤ 1 / 4) :
    ∃ C : ℝ, ∀ u ∈ O, BoxBound M u → ∀ x : ℝ,
      ell g x u + (1+2*ε)*R x ≤ C := by
  let b := |g| + (1+2*ε)*(1+|g|)
  refine ⟨M+(1+2*ε)*(1+2*M)+b^2/(4*(1/4)),fun u hu hm x ↦ ?_⟩
  have h := linear_absorbed b (Z g x u) (show (0:ℝ) < 1/4 by norm_num)
  have ht := (mul_le_mul_of_nonneg_left hm.tail he.le).trans he'
  unfold b at h ⊢
  linarith only [h,log_pdf_upper hu hm g x,
    mul_le_mul_of_nonneg_left (size_upper hu hm g x) (show 0 ≤ 1+2*ε by positivity),
    mul_le_mul_of_nonneg_right ht (sq_nonneg (Z g x u))]

def weight (g C ε : ℝ) (u : E) (x : ℝ) := exp (C - (1+ε)*R x - ell g x u)

theorem exp_ell (hu : u ∈ O) (g x : ℝ) : exp (ell g x u) = pdf g x (pack u) :=
  exp_log ((pos_iff _ _ _).mpr (in_range hu g x))

theorem integrable_weight (hu : u ∈ O) (g C : ℝ) (he : 0 < ε) :
    Integrable (weight g C ε u) (μ g (pack u)) := by
  have hp := pack_mem hu
  apply integrable_of_weighted hp
  · have hc := (cont_x hp g).measurable.log
    unfold weight R ell
    fun_prop
  · exact fun _ ↦ (exp_pos _).le
  have hi := integrable_one_add_norm (E := ℝ) (μ := volume) (r := 1+ε) (by simpa)
  refine (hi.const_mul ((sqrt (2*π))⁻¹ * exp C)).congr (ae_of_all _ fun x ↦ ?_)
  dsimp only [density,weight]
  rw [Real.norm_eq_abs,Real.rpow_def_of_pos (by positivity),exp_sub,exp_ell hu,exp_sub]
  rw [show log (1+|x|) * -(1+ε) = -((1+ε)*R x) by unfold R; ring,exp_neg]
  have hp' := (pos_iff _ _ _).mpr (in_range hu g x)
  field_simp

def H (g x : ℝ) (u : E) := fderiv ℝ (grad g x) u

theorem mild_total (hc : IsCompact K) (hs : K ⊆ O) (g : ℝ) :
    Mild g K (fun x u ↦ 1 + ‖grad g x u‖^2 + ‖H g x u‖) := by
  have hn {F : Type} [NormedAddCommGroup F] {f : ℝ → E → F} (hf : Mild g K f) :
      Mild g K (fun x u ↦ ‖f x u‖) := by
    obtain ⟨a,ha,ha'⟩ := hf.bound
    exact ⟨hf.cont.norm,a,ha,fun x u hu ↦ (norm_norm _).trans_le (ha' x u hu)⟩
  have h := smooth_gradient hc hs g
  simp_rw [pow_two]
  exact ((Mild.const g K (1:ℝ)).add ((hn h.toMild).mul (hn h.toMild))).add (hn h.der)

theorem domination (hc : IsCompact K) (hs : K ⊆ O) (hu : u ∈ K) (g : ℝ) :
    ∃ W : ℝ → ℝ, Integrable W (μ g (pack u)) ∧
      ∀ x v, v ∈ K → ‖H g x v‖ + exp (ell g x v - ell g x u) *
        (1 + ‖grad g x v‖ ^ 2 + ‖H g x v‖) ≤ W x := by
  obtain ⟨A,_,hA⟩ := (mild_total hc hs g).bound
  obtain ⟨M,hM,hm⟩ := box_bound hc hs
  let ε := 1/(4*M)
  have he : 0 < ε := by unfold ε; positivity
  have he' : ε * M ≤ 1 / 4 := by unfold ε; field_simp; exact le_rfl
  obtain ⟨B,hB⟩ := normal_factor g A hM he
  obtain ⟨C,hC⟩ := density_decay g he he'
  let w := weight g (B+C) ε u
  have hi := integrable_weight (hs hu) g (B+C) he
  refine ⟨fun x ↦ w x + w x,hi.add hi,fun x v hv ↦ ?_⟩
  have hb := hA x v hv
  rw [Real.norm_of_nonneg (by positivity)] at hb
  have h1 := hB v (hs hv) (hm v hv) x
  apply add_le_add
  · refine (le_add_of_nonneg_left (show 0 ≤ 1 + ‖grad g x v‖^2 by positivity)).trans
      (hb.trans ?_)
    unfold w
    rw [weight,exp_le_exp]
    linarith [hC u (hs hu) (hm u hu) x]
  · refine (mul_le_mul_of_nonneg_left hb (exp_pos _).le).trans ?_
    unfold w
    rw [← exp_add,weight,exp_le_exp]
    linarith [hC v (hs hv) (hm v hv) x]

end
end Asymptotics.GandhTail
end
