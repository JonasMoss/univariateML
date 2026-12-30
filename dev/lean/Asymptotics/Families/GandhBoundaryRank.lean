module

public import Asymptotics.Families.GandhBoundaryIdentity

/-!
# Positive information at the zero-tail face

If the score vanishes in a direction then the corresponding Gaussian
flux is constant. The exponential growth estimate for inverse
derivatives makes this constant zero. Evaluating the remaining
identity at three distinct quantiles determines all three components.

## Deviations

Information and score moments are computed on the normal scale.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhTail

namespace Asymptotics.GandhBoundary

noncomputable section

variable {p q u v : E} {g x z : ℝ}

open RealInnerProductSpace

theorem flux_constant (hu : pack u ∈ D) (g : ℝ) (v : E)
    (h : ∀ z, ⟪grad g (Q g (pack u) z) u, v⟫ = 0) :
    ∀ z, flux g u v z = flux g u v 0 := by
  have hd (z : ℝ) : HasDerivAt (flux g u v) 0 z := by
    have he := h z
    have hz : Z g (Q g (pack u) z) u = z := inv_eval (hu) g z
    rw [direction,hz,dZ_apply] at he
    change GandhTail.slope g (u 2) z * (-(J g (u 2) z)⁻¹ * numerator g u v z) +
      (-(u 1)⁻¹) * v 1 + directH g (u 2) z * v 2 = 0 at he
    unfold GandhTail.slope directH at he
    have hj := jpos g z hu
    have hl : HasDerivAt (fun y : ℝ ↦ y^2/2) z z := Gandh.deriv_L g z
    have hh := hl.neg.exp.mul ((deriv_num g z u v).div (deriv_J g (u 2) z) hj.ne')
    convert hh using 1 <;> try rfl
    simp only [Pi.neg_apply,Pi.div_apply]
    field_simp at he ⊢
    linear_combination exp (-(z^2/2)) * he
  exact fun z ↦ is_const_of_deriv_eq_zero
    (fun z ↦ (hd z).differentiableAt) (fun z ↦ (hd z).deriv) z 0

theorem flux_vanishes (hu : pack u ∈ D) (g : ℝ) (v : E)
    (h : ∀ z, flux g u v z = flux g u v 0) : ∀ z, numerator g u v z = 0 := by
  have h0 : flux g u v 0 = 0 := by
    by_contra hn
    have ha := abs_pos.mpr hn
    obtain ⟨r,hr,_,C,_,hb⟩ := growth hu g
    have hbound (z : ℝ) : |numerator g u v z / J g (u 2) z| ≤
        exp (C * (1+|z|)) * ‖v‖ := by
      have ht := (hb u (Metric.mem_ball_self hr) hu z).2.2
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
  exact (div_eq_zero_iff.mp (he.resolve_left (exp_pos _).ne')).resolve_right (jpos _ _ hu).ne'

theorem rank (hu : pack u ∈ D) (g : ℝ) (v : E)
    (h : ∀ᵐ z ∂N, ⟪S g (u,z),v⟫ = 0) : v = 0 := by
  have hv : (fun z ↦ ⟪S g (u,z),v⟫) =ᵐ[volume] fun _ ↦ 0 :=
    (gaussianReal_absolutelyContinuous' 0 one_ne_zero).ae_eq h
  have hz := Measure.eq_of_ae_eq hv ((S_cont hu g).inner continuous_const) continuous_const
  have hq (z) : ⟪grad g (Q g (pack u) z) u,v⟫ = 0 := by
    rw [S_at hu]
    exact congrFun hz z
  have hn := flux_vanishes hu g v (flux_constant hu g v hq)
  have hs : 0 < u 1 := hu.1
  have h0 : v 0 = 0 := by
    simpa [numerator,show B g 0 = 0 from (Gandh.regular g).center,hs.ne'] using hn 0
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
    simpa [h2,hs.ne'] using hh
  ext i
  fin_cases i
  · exact h0
  · exact h1
  · exact h2

def I (g : ℝ) (p : E) :=
  scoreCovariance N (fun x ↦ S g (p,x))

theorem moments (hp : pack p ∈ D) (g : ℝ) :
    ScoreMoments N (fun x ↦ S g (p,x)) (I g p) ∧
      (∫ x, T g (p,x) ∂N) =
        -Matrix.toEuclideanCLM (𝕜 := ℝ) (I g p) := by
  have hd := S_cont hp g
  have hi := identities hp g
  have hi' (i : Fin 3) : MemLp (fun x ↦ S g (p,x) i) 2 N :=
    (memLp_two_iff_integrable_sq (((pr i).continuous.comp
      hd).aestronglyMeasurable)).mpr (hi.coord_sq i)
  have hm (i : Fin 3) : (∫ x, S g (p,x) i ∂N) = 0 := by
    have h := congrArg (fun v : E ↦ v i) hi.centered
    change pr i (∫ x, S g (p,x) ∂N) = 0 at h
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
      simp [MeasureTheory.integral_mul_const,hm]
    · exact rank hp g
  · rw [hi.mean]
    congr 1
    apply hi.matrix
    intro i j
    rw [I, scoreCovariance, covariance_eq_sub (hi' i) (hi' j),
      hm i, zero_mul, sub_zero]
    rfl


end
end Asymptotics.GandhBoundary
end
