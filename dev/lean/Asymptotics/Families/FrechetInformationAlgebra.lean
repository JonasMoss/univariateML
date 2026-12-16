module

public import Asymptotics.Families.FrechetMajorantBounds
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-!
# Fréchet information in standardized coordinates

## Deviations

The identities use a positive true shape and physical scale.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Frechet

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "d" => LocScale.baseDensity Gumbel.loss

/-- Velocity of the standardized Gumbel observation along a physical direction. -/
@[expose] noncomputable def velocity (k s : ℝ) (h : Param) (z : ℝ) : ℝ :=
  h.1*z/k-h.2.1*k/s*Real.exp (-(k⁻¹*z))-h.2.2*k/s

@[expose] noncomputable def velocityZ (k s : ℝ) (h : Param) (z : ℝ) : ℝ :=
  h.1/k+h.2.1/s*Real.exp (-(k⁻¹*z))

@[expose] noncomputable def velocityZZ (k s : ℝ) (h : Param) (z : ℝ) : ℝ :=
  -h.2.1/(k*s)*Real.exp (-(k⁻¹*z))

/-- The parameter-direction derivative of velocity with z fixed. -/
@[expose] noncomputable def velocityP (k s : ℝ) (h : Param) (z : ℝ) : ℝ :=
  -h.1^2*z/k^2-h.2.1*Real.exp (-(k⁻¹*z))*
    (h.1/s-k*h.2.2/s^2+h.1*z/(k*s))-h.2.2*(h.1/s-k*h.2.2/s^2)

@[expose] noncomputable def velocityPZ (k s : ℝ) (h : Param) (z : ℝ) : ℝ :=
  -h.1^2/k^2+h.2.1*Real.exp (-(k⁻¹*z))*
    (h.1/s-k*h.2.2/s^2+h.1*z/(k*s))/k-
    h.2.1*Real.exp (-(k⁻¹*z))*h.1/(k*s)

@[expose] noncomputable def projectedS (k s : ℝ) (h : Param) (z : ℝ) : ℝ :=
  velocityZ k s h z+(Real.exp (-z)-1)*velocity k s h z

@[expose] noncomputable def projectedSZ (k s : ℝ) (h : Param) (z : ℝ) : ℝ :=
  velocityZZ k s h z-Real.exp (-z)*velocity k s h z+
    (Real.exp (-z)-1)*velocityZ k s h z

theorem velocity_hasDerivAt {k s : ℝ} (hk : 0<k) (h : Param) (z : ℝ) :
    HasDerivAt (velocity k s h) (velocityZ k s h z) z := by
  have he := (((hasDerivAt_id z).const_mul k⁻¹).neg).exp
  have H := ((((hasDerivAt_id z).const_mul h.1).div_const k).sub
    (he.const_mul (h.2.1*k/s))).sub_const (h.2.2*k/s)
  convert H using 1
  · rfl
  · simp [velocityZ,id_eq]
    field_simp [hk.ne']

theorem velocityZ_hasDerivAt (k s : ℝ) (h : Param) (z : ℝ) :
    HasDerivAt (velocityZ k s h) (velocityZZ k s h z) z := by
  have he := (((hasDerivAt_id z).const_mul k⁻¹).neg).exp
  convert (he.const_mul (h.2.1/s)).const_add (h.1/k) using 1
  · rfl
  · simp [velocityZZ,id_eq,div_eq_mul_inv,mul_comm,mul_left_comm,mul_assoc]

theorem velocityP_hasDerivAt (k s : ℝ) (h : Param) (z : ℝ) :
    HasDerivAt (velocityP k s h) (velocityPZ k s h z) z := by
  have he := (((hasDerivAt_id z).const_mul k⁻¹).neg).exp
  have hl := (((hasDerivAt_id z).const_mul h.1).div_const (k*s)).const_add
    (h.1/s-k*h.2.2/s^2)
  have H := ((((hasDerivAt_id z).const_mul (-h.1^2)).div_const (k^2)).sub
    ((he.const_mul h.2.1).mul hl)).sub_const (h.2.2*(h.1/s-k*h.2.2/s^2))
  convert H using 1
  · rfl
  · unfold velocityPZ
    simp only [id_eq,Pi.neg_apply]
    ring

theorem projectedS_hasDerivAt {k s : ℝ} (hk : 0<k) (h : Param) (z : ℝ) :
    HasDerivAt (projectedS k s h) (projectedSZ k s h z) z := by
  have he := (((hasDerivAt_id z).neg).exp).sub_const 1
  convert (velocityZ_hasDerivAt k s h z).add (he.mul (velocity_hasDerivAt hk h z)) using 1
  · rfl
  · unfold projectedSZ
    simp
    ring

theorem projectedS_eq_score {k s : ℝ} (hk : 0<k) (hs : 0<s) (h : Param) (z : ℝ) :
    projectedS k s h z=⟪standardScore k s z,(!₂[h.1,h.2.1,h.2.2] : V)⟫_ℝ := by
  simp [projectedS,velocityZ,velocity,PiLp.inner_apply,Fin.sum_univ_three,standardScore]
  ring

/-- The upper extension agrees with the original strict-support log gap
to second order at the truth. -/
theorem truth_majorant_gap_derivatives {p : Param} (hp : p ∈ positiveDomain)
    {x : ℝ} (hx : p.2.1 < x) (h : Param) :
    majorantGap p x p=x-p.2.1 ∧ majorantGapD p x p h= -h.2.1 ∧
      majorantGapDD p x p h=0 := by
  let y := x-p.2.1
  let c := cutoff p x
  have hy : 0<y := sub_pos.mpr hx
  have hc : 0<c := cutoff_pos hp hx
  have hcy : c<y := by
    have H := min_le_left ((x-p.2.1)/2) (p.2.2/4)
    dsimp [c,cutoff,y]
    linarith
  have hneg : 1-y/c<0 := by rw [sub_neg,lt_div_iff₀ hc]; linarith
  refine ⟨smoothGap_eq hc hcy.le,?_,?_⟩
  · unfold majorantGapD
    rw [(smoothGap_hasDerivAt hc y).deriv,threeHalf_neg hneg]
    ring
  · unfold majorantGapDD
    rw [(smoothGap_deriv_hasDerivAt hc y).deriv,oneHalf_neg hneg]
    ring

/-- The integration-by-parts algebra for the actual truth Hessian. -/
theorem truth_hessian_transport {p : Param} (hp : p ∈ positiveDomain)
    {x : ℝ} (hx : p.2.1 < x) (h : Param) :
    let z := standardize p.1 p.2.1 p.2.2 x
    majorantHessianD p x p h =
      velocityPZ p.1 p.2.2 h z+(Real.exp (-z)-1)*velocityP p.1 p.2.2 h z+
        projectedSZ p.1 p.2.2 h z*velocity p.1 p.2.2 h z := by
  dsimp only
  let y := x-p.2.1
  let k := p.1
  let s := p.2.2
  let z := standardize k p.2.1 s x
  have hk : 0<k := hp.1
  have hs : 0<s := hp.2
  have hy : 0<y := sub_pos.mpr hx
  obtain ⟨hg,hD,hDD⟩ := truth_majorant_gap_derivatives hp hx h
  have hl : majorantLogGap p x p=z/k := by
    unfold majorantLogGap
    rw [hg]
    change Real.log y-Real.log s=z/k
    unfold z standardize
    rw [Real.log_div hy.ne' hs.ne']
    field_simp
  have hlD : majorantLogGapD p x p h= -h.2.1/y-h.2.2/s := by
    unfold majorantLogGapD
    rw [hD,hg]
  have hlDD : majorantLogGapDD p x p h= -(h.2.1/y)^2+(h.2.2/s)^2 := by
    unfold majorantLogGapDD
    rw [hDD,hD,hg]
    ring
  have hq : Real.exp (-(k⁻¹*z))=s/y := by
    unfold z standardize
    rw [show -(k⁻¹*(k*Real.log ((x-p.2.1)/s))) = -Real.log (y/s) by
      dsimp [y]; field_simp]
    rw [Real.exp_neg,Real.exp_log (div_pos hy hs),inv_div]
  have he : majorantExponent p x p= -z := by
    unfold majorantExponent
    rw [hl]
    change -k*(z/k)=_
    field_simp
  change majorantHessianD p x p h = velocityPZ k s h z+(Real.exp (-z)-1)*velocityP k s h z+
    projectedSZ k s h z*velocity k s h z
  unfold majorantHessianD majorantExponentD majorantExponentDD
  rw [hl,hlD,hlDD,he]
  unfold velocityPZ velocityP projectedSZ velocityZZ velocityZ velocity
  rw [hq]
  change -(h.1/k)^2+(h.2.2/s)^2-2*h.1*(-h.2.1/y-h.2.2/s)-
    (1+k)*(-(h.2.1/y)^2+(h.2.2/s)^2)-
    Real.exp (-z)*(-2*h.1*(-h.2.1/y-h.2.2/s)-k*(-(h.2.1/y)^2+(h.2.2/s)^2)+
      (-h.1*(z/k)-k*(-h.2.1/y-h.2.2/s))^2)=_
  field_simp [hk.ne',hs.ne',hy.ne']
  ring

theorem truth_majorant_score {p : Param} (hp : p ∈ positiveDomain)
    {x : ℝ} (hx : p.2.1 < x) (h : Param) :
    majorantScoreD p x p h=projectedS p.1 p.2.2 h (standardize p.1 p.2.1 p.2.2 x) := by
  let y := x-p.2.1
  let k := p.1
  let s := p.2.2
  let z := standardize k p.2.1 s x
  have hk : 0<k := hp.1
  have hs : 0<s := hp.2
  have hy : 0<y := sub_pos.mpr hx
  obtain ⟨hg,hD,hDD⟩ := truth_majorant_gap_derivatives hp hx h
  have hl : majorantLogGap p x p=z/k := by
    unfold majorantLogGap
    rw [hg]
    change Real.log y-Real.log s=z/k
    unfold z standardize
    rw [Real.log_div hy.ne' hs.ne']
    field_simp
  have hlD : majorantLogGapD p x p h= -h.2.1/y-h.2.2/s := by
    unfold majorantLogGapD
    rw [hD,hg]
  have hq : Real.exp (-(k⁻¹*z))=s/y := by
    unfold z standardize
    rw [show -(k⁻¹*(k*Real.log ((x-p.2.1)/s))) = -Real.log (y/s) by
      dsimp [y]; field_simp]
    rw [Real.exp_neg,Real.exp_log (div_pos hy hs),inv_div]
  have he : majorantExponent p x p= -z := by
    unfold majorantExponent
    rw [hl]
    change -k*(z/k)=_
    field_simp
  change majorantScoreD p x p h=projectedS k s h z
  unfold majorantScoreD majorantExponentD
  rw [hl,hlD,he]
  unfold projectedS velocityZ velocity
  rw [hq]
  change h.1/k-h.2.2/s-h.1*(z/k)-(1+k)*(-h.2.1/y-h.2.2/s)-
    Real.exp (-z)*(-h.1*(z/k)-k*(-h.2.1/y-h.2.2/s))=_
  field_simp [hk.ne',hs.ne',hy.ne']
  ring

end Asymptotics.Frechet

end
