module
public import Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeyFractionalResidual

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.Rate2TukeySignedResidual
open TukeyLambdaRegular

/-- Remove both endpoint poles in a single smooth interior chart,
rather than folding the observations and forgetting their signs. -/
noncomputable def signedResidual (l : ℝ) (hl : 0<l) (x : ℝ) :=
  fractionalLocScore l hl x+(1/l-1)/x-(1/l-1)/(2-x)

theorem signedResidual_reflect {l : ℝ} (hl : 0<l) (h1 : l<1) {x : ℝ}
    (hx : x∈Ioo (0:ℝ) 2) :
    signedResidual l hl (2-x)= -signedResidual l hl x := by
  unfold signedResidual fractionalLocScore
  rw [subuniformPhysicalScore_reflect hl h1 hx,show 2-(2-x)=x by ring]
  ring

theorem signedResidual_eq_left {l : ℝ} (hl : 0<l) (h1 : l<1) {x : ℝ}
    (hx : x∈Ioo (0:ℝ) 2) :
    signedResidual l hl x= -fractionalLeftResidual l x-(1/l-1)/(2-x) := by
  unfold signedResidual fractionalLocScore fractionalLeftResidual
  rw [subuniformPhysicalScore_eq hl h1 hx]
  ring

/-- The lower-order signed residual has the same edge envelope on
both sides. The opposite pole is bounded on each half of the support. -/
theorem signedResidual_near_bound {l : ℝ} (hl : 1/2<l) (h1 : l<1) :
    ∃ C>0,∃ δ>0,∀ x∈Ioo (0:ℝ) δ,
      |signedResidual l (by linarith) x|≤C*x^(1/l-2) ∧
      |signedResidual l (by linarith) (2-x)|≤C*x^(1/l-2) := by
  let hL : 0<l := by linarith
  have hα : 1<1/l := (one_lt_div hL).2 h1
  have hα2 : 1/l<2 := (div_lt_iff₀ hL).2 (by linarith)
  obtain ⟨C,hC,δ,hδ,h⟩ := fractionalLeftResidual_bound_near hL h1
  refine ⟨C+(1/l-1),by linarith,min δ 1,lt_min hδ zero_lt_one,?_⟩
  intro x hx
  have hx1 : x<1 := hx.2.trans_le (min_le_right _ _)
  have hx2 : x∈Ioo (0:ℝ) 2 := ⟨hx.1,by linarith⟩
  have hpow : 1≤x^(1/l-2) := by
    simpa using rpow_le_rpow_of_nonpos hx.1 hx1.le (show 1/l-2≤0 by linarith)
  have hR : |fractionalLeftResidual l x|≤C*x^(1/l-2) :=
    h x ⟨hx.1,hx.2.trans_le (min_le_left _ _)⟩
  have hOpp : |(1/l-1)/(2-x)|≤1/l-1 := by
    rw [abs_of_nonneg (div_nonneg (by linarith) (by linarith))]
    exact div_le_self (by linarith) (by linarith)
  have hsmall : |signedResidual l hL x|≤(C+(1/l-1))*x^(1/l-2) := by
    rw [signedResidual_eq_left hL h1 hx2]
    refine (abs_sub _ _).trans ?_
    rw [abs_neg]
    have hh := mul_le_mul_of_nonneg_left hpow (show 0≤1/l-1 by linarith)
    nlinarith only [hR,hOpp,hh]
  refine ⟨hsmall,?_⟩
  rw [signedResidual_reflect hL h1 hx2,abs_neg]
  exact hsmall

/-- The signed two-pole residual remains differentiable on the
entire feasible interior, including the midpoint. -/
theorem signedResidual_deriv {l : ℝ} (hl : 0<l) (h1 : l<1)
    {x : ℝ} (hx : x∈Ioo (0:ℝ) 2) :
    HasDerivAt (signedResidual l hl)
      (-fractionalLeftResidualD l hl x-(1/l-1)/(2-x)^2) x := by
  have h := (fractionalLeftResidual_deriv hl h1 hx).neg.sub
    ((hasDerivAt_const x (1/l-1)).div ((hasDerivAt_id x).const_sub 2) (by change 2-x≠0; linarith [hx.2]))
  have H : HasDerivAt (fun y ↦ -fractionalLeftResidual l y-(1/l-1)/(2-y))
      (-fractionalLeftResidualD l hl x-(1/l-1)/(2-x)^2) x := by
    convert h using 1
    · rfl
    · simp [id_eq]
  apply H.congr_of_eventuallyEq
  filter_upwards [Ioo_mem_nhds hx.1 hx.2] with y hy
  exact signedResidual_eq_left hl h1 hy

/-- Exact signed principal score for a feasible shifted observation.
The two poles have opposite signs at the same trial location. -/
theorem shifted_score_split {l N x v : ℝ} (hl : 0<l) (hN : 0<N) :
    fractionalLocScore l hl (x-v/N)/N =
      (1/l-1)*((N*(2-x)+v)⁻¹-(N*x-v)⁻¹)+
      signedResidual l hl (x-v/N)/N := by
  unfold signedResidual
  have h1 : N*(x-v/N)=N*x-v := by field_simp [hN.ne'] <;> ring
  have h2 : N*(2-(x-v/N))=N*(2-x)+v := by field_simp [hN.ne'] <;> ring
  rw [←h1,←h2]
  simp only [mul_inv_rev,div_eq_mul_inv]
  ring

#print axioms signedResidual_reflect
#print axioms signedResidual_near_bound
#print axioms signedResidual_deriv
#print axioms shifted_score_split
end Asymptotics.Rate2TukeySignedResidual
