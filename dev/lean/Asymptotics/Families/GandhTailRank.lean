module

public import Asymptotics.Families.GandhTailEnvelope

/-!
# Full rank of the Tukey score with a positive tail

For a direction with zero score, the Gaussian density times the
directional derivative of the inverse coordinate is constant. Its
growth bound forces that constant to vanish. The remaining identity
in the forward quantile gives each directional component separately.

## Deviations

The rank proof is for fixed skew and positive tail. No restrictions
on the three remaining coefficients are needed.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

namespace Asymptotics.GandhTail

noncomputable section

variable {p q : Param} {g z : ℝ}

open RealInnerProductSpace

variable {u : E}

def numerator (g : ℝ) (u v : E) (z : ℝ) :=
  (exp (-(u 2 * (z^2/2))) * (u 1)⁻¹ * v 0 + B g z * (u 1)⁻¹ * v 1) +
    z^2/2 * B g z * v 2

def flux (g : ℝ) (u v : E) (z : ℝ) :=
  exp (-(z^2/2)) * (numerator g u v z / J g (u 2) z)

theorem deriv_num (g z : ℝ) (u v : E) :
    HasDerivAt (numerator g u v)
      (-(u 2 * z) * numerator g u v z +
        J g (u 2) z * ((u 1)⁻¹ * v 1 + z^2/2 * v 2) + z * B g z * v 2) z := by
  have hl : HasDerivAt (fun y : ℝ ↦ y^2/2) z z := Gandh.deriv_L g z
  have hb : HasDerivAt (B g) (exp (g*z)) z := Gandh.deriv_B g z
  have h := ((((hl.const_mul (u 2)).neg.exp.mul_const (u 1)⁻¹).mul_const (v 0)).add
    ((hb.mul_const (u 1)⁻¹).mul_const (v 1))).add ((hl.mul hb).mul_const (v 2))
  convert h using 1 <;> try rfl
  unfold numerator J
  simp only [Pi.neg_apply]
  ring

theorem deriv_J (g t z : ℝ) : HasDerivAt (J g t) (jz g t z) z := by
  have hb : HasDerivAt (B g) (exp (g*z)) z := Gandh.deriv_B g z
  have h := (((hasDerivAt_id' z).const_mul g).exp).add
    (((hasDerivAt_id' z).mul hb).const_mul t)
  convert h using 1 <;> try rfl
  unfold jz
  ring

theorem flux_constant (hu : u ∈ O) (g : ℝ) (v : E)
    (h : ∀ z, ⟪grad g (Q g (pack u) z) u, v⟫ = 0) :
    ∀ z, flux g u v z = flux g u v 0 := by
  have hd (z : ℝ) : HasDerivAt (flux g u v) 0 z := by
    have he := h z
    have hz : Z g (Q g (pack u) z) u = z := inv_eval (pack_mem hu) g z
    rw [direction,hz,dZ_apply] at he
    change slope g (u 2) z * (-(J g (u 2) z)⁻¹ * numerator g u v z) +
      (-(u 1)⁻¹) * v 1 + directH g (u 2) z * v 2 = 0 at he
    unfold slope directH at he
    have hj := J_pos g z hu
    have hl : HasDerivAt (fun y : ℝ ↦ y^2/2) z z := Gandh.deriv_L g z
    have hh := hl.neg.exp.mul ((deriv_num g z u v).div (deriv_J g (u 2) z) hj.ne')
    convert hh using 1 <;> try rfl
    simp only [Pi.neg_apply,Pi.div_apply]
    field_simp at he ⊢
    linear_combination exp (-(z^2/2)) * he
  exact fun z ↦ is_const_of_deriv_eq_zero
    (fun z ↦ (hd z).differentiableAt) (fun z ↦ (hd z).deriv) z 0

theorem flux_vanishes (hu : u ∈ O) (g : ℝ) (v : E)
    (h : ∀ z, flux g u v z = flux g u v 0) : ∀ z, numerator g u v z = 0 := by
  have h0 : flux g u v 0 = 0 := by
    by_contra hn
    have ha := abs_pos.mpr hn
    have hd := (smooth_Z (isCompact_singleton (x := u)) (singleton_subset_iff.mpr hu) g).der
    obtain ⟨C,hC,hb⟩ := hd.bound
    have hbound (z : ℝ) : |numerator g u v z / J g (u 2) z| ≤
        exp (C * (1+|z|)) * ‖v‖ := by
      have hz : Z g (Q g (pack u) z) u = z := inv_eval (pack_mem hu) g z
      have ht := hb (Q g (pack u) z) u rfl
      rw [(deriv_Z hu _ _).fderiv,hz] at ht
      have hi := ((dZ g z u).le_opNorm v).trans
        (mul_le_mul_of_nonneg_right ht (norm_nonneg _))
      rw [Real.norm_eq_abs,dZ_apply,neg_mul,abs_neg,mul_comm] at hi
      rw [div_eq_mul_inv]
      exact hi
    let b := C + ‖v‖ + (C+1)^2/2 - log |flux g u v 0|
    let z := |b| + 1
    have hf : |flux g u v 0| ≤ exp (-(z^2/2) + C*(1+|z|) + ‖v‖) := by
      rw [← h z,flux,abs_mul,abs_of_pos (exp_pos _),exp_add,exp_add,mul_assoc]
      exact mul_le_mul_of_nonneg_left ((hbound z).trans
        (mul_le_mul_of_nonneg_left (by linarith [add_one_le_exp ‖v‖]) (exp_pos _).le))
          (exp_pos _).le
    have hl := log_le_log ha hf
    rw [log_exp] at hl
    have hh : |z| ≤ b := by
      unfold b
      linarith [sq_nonneg (|z|-(C+1)),sq_abs z]
    unfold z at hh
    linarith [le_abs_self b,le_abs_self (|b|+1)]
  intro z
  have he := (h z).trans h0
  rw [flux,mul_eq_zero] at he
  exact (div_eq_zero_iff.mp (he.resolve_left (exp_pos _).ne')).resolve_right (J_pos _ _ hu).ne'

theorem Mild.cont_x {F : Type} [NormedAddCommGroup F] {K : Set E}
    {f : ℝ → E → F} (h : Mild g K f) (hu : u ∈ K) : Continuous (fun x ↦ f x u) :=
  h.cont.comp_continuous (continuous_id.prodMk (continuous_const (y := u)))
    (fun _ ↦ ⟨trivial,hu⟩)

theorem rank (hu : u ∈ O) (g : ℝ) (v : E)
    (h : ∀ᵐ x ∂μ g (pack u), ⟪grad g x u, v⟫ = 0) : v = 0 := by
  have hc : Continuous (fun x ↦ grad g x u) := by
    have hh := smooth_gradient (isCompact_singleton (x := u)) (singleton_subset_iff.mpr hu) g
    exact hh.toMild.cont_x rfl
  have hp := GQuantileDerivatives.full_support (GandhConsistency.transport g hu.2)
    (loc_mem (pack_mem hu))
  have hz := hp (fun x ↦ ⟪grad g x u,v⟫) (hc.inner continuous_const) h
  have hn := flux_vanishes hu g v (flux_constant hu g v (fun z ↦ congrFun hz _))
  have h0 : v 0 = 0 := by
    simpa [numerator,show B g 0 = 0 from (Gandh.regular g).center,hu.1.ne'] using hn 0
  have he (z : ℝ) (hz : 0 < z) : (u 1)⁻¹ * v 1 + z^2/2 * v 2 = 0 := by
    have hb : StrictMono (B g) := by
      apply strictMono_of_deriv_pos
      intro y
      rw [B,(Gandh.deriv_B g y).deriv]
      exact (Gandh.regular g).monoD y
    have hpos : 0 < B g z := (show B g 0 = 0 from (Gandh.regular g).center).symm.trans_lt (hb hz)
    apply (mul_eq_zero.mp ?_).resolve_left hpos.ne'
    have hh := hn z
    rw [numerator,h0] at hh
    linarith
  have h2 : v 2 = 0 := by linarith [he 1 one_pos,he 2 (by norm_num)]
  have h1 : v 1 = 0 := by
    have hh := he 1 one_pos
    simpa [h2,hu.1.ne'] using hh
  ext i
  fin_cases i
  · exact h0
  · exact h1
  · exact h2

end
end Asymptotics.GandhTail
end
