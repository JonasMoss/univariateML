module

public import Asymptotics.Families.LomaxConfine
public import Asymptotics.Local.Gaussian
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr
import Mathlib.Tactic.LinearCombination

set_option linter.style.header false

public section

open Real Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Lomax

abbrev Parameter := EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

@[expose] def toPair (p : Parameter) : ℝ × ℝ := (p 0,p 1)
@[expose] def report (p : ℝ × ℝ) : Parameter := WithLp.toLp 2 ![p.1,p.2]

theorem report_toPair (p : Parameter) : report (toPair p) = p := by
  ext i
  fin_cases i <;> rfl

theorem toPair_report (p : ℝ × ℝ) : toPair (report p) = p := rfl

theorem continuous_report : Continuous report := by
  apply (PiLp.continuous_toLp (p := 2) (β := fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_fst
  · exact continuous_snd

@[expose] def reportedDomain : Set Parameter := {p | 0 < p 0 ∧ 0 < p 1}

theorem reportedDomain_open : IsOpen reportedDomain :=
  (isOpen_lt continuous_const (pr 0).continuous).inter
    (isOpen_lt continuous_const (pr 1).continuous)

def reportedInterior (p : Parameter) (hp : p ∈ reportedDomain) : InteriorPoint Parameter :=
  ⟨reportedDomain,reportedDomain_open,p,hp⟩

@[expose] noncomputable def reportedLaw (p : Parameter) := law (toPair p)
@[expose] noncomputable def reportedLogDensity (x : ℝ) (p : Parameter) :=
  safeLogDensity x (toPair p)

@[expose] noncomputable def score (x : ℝ) (p : Parameter) : Parameter :=
  WithLp.toLp 2 ![shapeScore (positiveObs x) (toPair p), rateScore (positiveObs x) (toPair p)]

@[expose] noncomputable def information (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![(p 0)⁻¹^2, 1/(p 1*(p 0+1)); 1/(p 1*(p 0+1)), p 0/((p 1)^2*(p 0+2))]

@[expose] noncomputable def hessianMatrix (x : ℝ) (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  let q := positiveObs x / (1+p 1*positiveObs x)
  !![-(p 0)⁻¹^2, -q; -q, -(p 1)⁻¹^2+(p 0+1)*q^2]

noncomputable def hessian (x : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  op (hessianMatrix x p)

private theorem op_apply (A : Matrix (Fin 2) (Fin 2) ℝ) (v : Parameter) (i : Fin 2) :
    (op A v) i = A i 0*v 0+A i 1*v 1 := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec,dotProduct,Fin.sum_univ_two]

theorem hasFDerivAt_reportedLogDensity {p : Parameter} (hp : p ∈ reportedDomain) (x : ℝ) :
    HasFDerivAt (reportedLogDensity x) (innerSL ℝ (score x p)) p := by
  let y := positiveObs x
  have hy := positiveObs_pos x
  have hk : 0 < p 0 := hp.1
  have hr : 0 < p 1 := hp.2
  have hu : 0 < 1+p 1*y := by positivity
  have h₀ := (pr 0).hasFDerivAt (x := p)
  have h₁ := (pr 1).hasFDerivAt (x := p)
  have hh := (h₀.log hk.ne').add (h₁.log hr.ne') |>.sub
    ((h₀.add_const 1).mul (((h₁.mul_const y).const_add 1).log hu.ne'))
  change HasFDerivAt (fun v : Parameter ↦ log (v 0)+log (v 1)-(v 0+1)*log (1+v 1*y)) _ p
  refine hh.congr_fderiv ?_
  ext v
  simp [score,toPair,shapeScore,rateScore,PiLp.inner_apply,Fin.sum_univ_two,y]
  ring

theorem hasFDerivAt_score {p : Parameter} (hp : p ∈ reportedDomain) (x : ℝ) :
    HasFDerivAt (score x) (hessian x p) p := by
  let y := positiveObs x
  have hy := positiveObs_pos x
  have hk : 0 < p 0 := hp.1
  have hr : 0 < p 1 := hp.2
  have hu : 0 < 1+p 1*y := by positivity
  have h₀ := (pr 0).hasFDerivAt (x := p)
  have h₁ := (pr 1).hasFDerivAt (x := p)
  have hD := (h₁.mul_const y).const_add 1
  have hInv₀ := (hasDerivAt_inv hk.ne').comp_hasFDerivAt p h₀
  have hInv₁ := (hasDerivAt_inv hr.ne').comp_hasFDerivAt p h₁
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have hh := hInv₀.sub (hD.log hu.ne')
    change HasFDerivAt (fun v : Parameter ↦ (v 0)⁻¹-log (1+v 1*y)) _ p
    refine hh.congr_fderiv ?_
    ext v
    change _ = (hessian x p v) 0
    simp [hessian,op_apply,hessianMatrix,smul_apply,sub_apply,y]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    have hh := hInv₁.sub (((h₀.add_const 1).mul_const y).mul ((hasDerivAt_inv hu.ne').comp_hasFDerivAt p hD))
    change HasFDerivAt (fun v : Parameter ↦ (v 1)⁻¹-(v 0+1)*y*(1+v 1*y)⁻¹) _ p
    refine hh.congr_fderiv ?_
    ext v
    change _ = (hessian x p v) 1
    simp [hessian,op_apply,hessianMatrix,smul_apply,sub_apply,y]
    field_simp
    ring

private theorem score_measurable (p : Parameter) : Measurable (fun x ↦ score x p) := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · change Measurable (fun x ↦ shapeScore (positiveObs x) (toPair p))
    have h : Measurable (fun x ↦ shapeScore x (toPair p)) := by unfold shapeScore; fun_prop
    exact h.comp measurable_positiveObs
  · change Measurable (fun x ↦ rateScore (positiveObs x) (toPair p))
    have h : Measurable (fun x ↦ rateScore x (toPair p)) := by unfold rateScore; fun_prop
    exact h.comp measurable_positiveObs

private theorem projection_eq_ae {p : Parameter} (v : Parameter) :
    (fun x ↦ ⟪score x p,v⟫_ℝ) =ᵐ[reportedLaw p]
      fun x ↦ shapeScore x (toPair p)*v 0 + rateScore x (toPair p)*v 1 := by
  filter_upwards [law_support (toPair p)] with x hx
  simp [score,PiLp.inner_apply,Fin.sum_univ_two,positiveObs,hx,mul_comm]

private theorem projection_memLp {p : Parameter} (hp : p ∈ reportedDomain) (v : Parameter) :
    MemLp (fun x ↦ ⟪score x p,v⟫_ℝ) 2 (reportedLaw p) :=
  (memLp_congr_ae (projection_eq_ae (p := p) v)).mpr
    (((score_memLp (p := toPair p) hp).1.mul_const (v 0)).add
    ((score_memLp (p := toPair p) hp).2.mul_const (v 1)))

private theorem projection_mean {p : Parameter} (hp : p ∈ reportedDomain) (v : Parameter) :
    (∫ x, ⟪score x p,v⟫_ℝ ∂reportedLaw p) = 0 := by
  let : IsProbabilityMeasure (reportedLaw p) := law_isProbabilityMeasure (p := toPair p) hp
  let := law_isProbabilityMeasure (p := toPair p) hp
  rw [integral_congr_ae (projection_eq_ae v)]
  change (∫ x, shapeScore x (toPair p)*v 0+rateScore x (toPair p)*v 1 ∂law (toPair p)) = 0
  rw [integral_add (((score_memLp (p := toPair p) hp).1.integrable (by norm_num)).mul_const _)
    (((score_memLp (p := toPair p) hp).2.integrable (by norm_num)).mul_const _),
    integral_mul_const,integral_mul_const,shape_score_mean hp,rate_score_mean hp]
  ring

set_option maxHeartbeats 400000 in
theorem score_variance {p : Parameter} (hp : p ∈ reportedDomain) (v : Parameter) :
    Var[fun x ↦ ⟪score x p,v⟫_ℝ;reportedLaw p] = ⟪op (information p) v,v⟫_ℝ := by
  let : IsProbabilityMeasure (reportedLaw p) := law_isProbabilityMeasure (p := toPair p) hp
  let := law_isProbabilityMeasure (p := toPair p) hp
  let a := fun x ↦ shapeScore x (toPair p)
  let b := fun x ↦ rateScore x (toPair p)
  have ha : MemLp a 2 (law (toPair p)) := (score_memLp (p := toPair p) hp).1
  have hb : MemLp b 2 (law (toPair p)) := (score_memLp (p := toPair p) hp).2
  rw [variance_eq_sub (projection_memLp hp v),projection_mean hp]
  simp only [zero_pow (by decide : 2 ≠ 0),sub_zero]
  have he : (fun x ↦ ⟪score x p,v⟫_ℝ^2) =ᵐ[reportedLaw p]
      fun x ↦ a x^2*(v 0)^2+(2*v 0*v 1)*(a x*b x)+b x^2*(v 1)^2 := by
    filter_upwards [projection_eq_ae (p := p) v] with x hx
    change ⟪score x p,v⟫_ℝ = a x*v 0+b x*v 1 at hx
    rw [hx]
    ring
  change (∫ x, ⟪score x p,v⟫_ℝ^2 ∂reportedLaw p) = _
  rw [integral_congr_ae he]
  let g₀ := fun x ↦ a x^2*(v 0)^2
  let g₁ := fun x ↦ (2*v 0*v 1)*(a x*b x)
  let g₂ := fun x ↦ b x^2*(v 1)^2
  have h₀ : Integrable g₀ (law (toPair p)) := ha.integrable_sq.mul_const _
  have h₁ : Integrable g₁ (law (toPair p)) := (ha.integrable_mul hb).const_mul _
  have h₂ : Integrable g₂ (law (toPair p)) := hb.integrable_sq.mul_const _
  change (∫ x, (g₀+g₁) x+g₂ x ∂law (toPair p)) = _
  rw [integral_add (h₀.add h₁) h₂,integral_add' h₀ h₁]
  dsimp only [g₀,g₁,g₂]
  rw [integral_mul_const,integral_const_mul,integral_mul_const]
  unfold a b
  rw [shape_score_second hp,cross_score_second hp,rate_score_second hp]
  simp [information,op_apply,PiLp.inner_apply,Fin.sum_univ_two,toPair]
  ring

theorem information_posDef {p : Parameter} (hp : p ∈ reportedDomain) :
    (information p).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    fin_cases i <;> fin_cases j <;> rfl
  · intro x hx
    let v : Parameter := WithLp.toLp 2 x
    have hv : v 0 ≠ 0 ∨ v 1 ≠ 0 := by
      by_contra! h
      apply hx
      ext i
      fin_cases i
      · exact h.1
      · exact h.2
    have hh := directional_variance_pos (p := toPair p) hp hv
    have he : Var[fun y ↦ ⟪score y p,v⟫_ℝ;reportedLaw p] =
        Var[fun y ↦ v 0*shapeScore y (toPair p)+v 1*rateScore y (toPair p);law (toPair p)] := by
      apply variance_congr
      filter_upwards [projection_eq_ae (p := p) v] with y hy
      rw [hy,mul_comm (v 0),mul_comm (v 1)]
    rw [← he,score_variance hp,real_inner_comm,Matrix.inner_toEuclideanCLM] at hh
    simpa [v] using hh

theorem scoreMoments {p : Parameter} (hp : p ∈ reportedDomain) :
    ScoreMoments (reportedLaw p) (fun x ↦ score x p) (information p) :=
  ⟨information_posDef hp,score_measurable p,projection_memLp hp,projection_mean hp,score_variance hp⟩

open scoped Matrix.Norms.Elementwise in
private theorem op_continuous : Continuous
    (op : Matrix (Fin 2) (Fin 2) ℝ → Parameter →L[ℝ] Parameter) :=
  (op : Matrix (Fin 2) (Fin 2) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
    |>.continuous_of_finiteDimensional

private theorem hessian_continuousOn (x : ℝ) :
    ContinuousOn (hessian x) reportedDomain := by
  apply op_continuous.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  let y := positiveObs x
  have hy := positiveObs_pos x
  have hc (i : Fin 2) : Continuous (fun p : Parameter ↦ p i) := (pr i).continuous
  have h₀ : ContinuousOn (fun p : Parameter ↦ (p 0)⁻¹) reportedDomain :=
    (hc 0).continuousOn.inv₀ (fun p hp ↦ (show 0 < p 0 from hp.1).ne')
  have h₁ : ContinuousOn (fun p : Parameter ↦ (p 1)⁻¹) reportedDomain :=
    (hc 1).continuousOn.inv₀ (fun p hp ↦ (show 0 < p 1 from hp.2).ne')
  have hq : ContinuousOn (fun p : Parameter ↦ y/(1+p 1*y)) reportedDomain :=
    continuousOn_const.div ((continuous_const.add ((hc 1).mul continuous_const)).continuousOn)
      (fun p hp ↦ by have hr : 0 < p 1 := hp.2; positivity)
  fin_cases i <;> fin_cases j
  · exact (h₀.pow 2).neg
  · exact hq.neg
  · exact hq.neg
  · exact (h₁.pow 2).neg.add (((hc 0).continuousOn.add continuousOn_const).mul (hq.pow 2))

private theorem hessian_entry_measurable (p : Parameter) (i j : Fin 2) :
    Measurable (fun x ↦ hessianMatrix x p i j) := by
  have hq : Measurable (fun x ↦ positiveObs x/(1+p 1*positiveObs x)) :=
    measurable_positiveObs.div (measurable_const.add (measurable_positiveObs.const_mul _))
  fin_cases i <;> fin_cases j
  · exact measurable_const
  · exact hq.neg
  · exact hq.neg
  · exact measurable_const.add ((hq.pow_const 2).const_mul _)

private theorem hessian_measurable (p : Parameter) : Measurable (fun x ↦ hessian x p) := by
  apply op_continuous.measurable.comp
  apply Measurable.of_eval
  intro i
  apply Measurable.of_eval
  exact hessian_entry_measurable p i

private noncomputable def entryBound (loK loR hiK : ℝ) : ℝ :=
  loK⁻¹^2 + loR⁻¹ + loR⁻¹^2 + (hiK+1)*loR⁻¹^2

private theorem hessian_entry_bound {p : Parameter} {loK loR hiK : ℝ}
    (hk : 0 < loK) (hr : 0 < loR) (hkl : loK ≤ p 0) (hrl : loR ≤ p 1)
    (hku : p 0 ≤ hiK) (x : ℝ) (i j : Fin 2) :
    ‖hessianMatrix x p i j‖ ≤ entryBound loK loR hiK := by
  have hk' := hk.trans_le hkl
  have hr' := hr.trans_le hrl
  have hhi := hk'.trans_le hku
  have hq := ratio_bound (positiveObs_pos x) hr hrl
  have hi₀ := inv_le_inv₀ hk' hk |>.mpr hkl
  have hi₁ := inv_le_inv₀ hr' hr |>.mpr hrl
  have hs₀ := pow_le_pow_left₀ (inv_nonneg.mpr hk'.le) hi₀ 2
  have hs₁ := pow_le_pow_left₀ (inv_nonneg.mpr hr'.le) hi₁ 2
  have hs₂ := pow_le_pow_left₀ hq.1 hq.2 2
  have hmul := mul_le_mul (show p 0+1 ≤ hiK+1 by linarith)
    hs₂ (sq_nonneg _) (by linarith)
  unfold entryBound
  fin_cases i <;> fin_cases j
  · change |-(p 0)⁻¹^2| ≤ _
    rw [abs_of_nonpos (neg_nonpos.mpr (sq_nonneg _)),neg_neg]
    nlinarith [inv_nonneg.mpr hr.le,mul_nonneg (show 0≤hiK+1 by linarith) (sq_nonneg loR⁻¹)]
  · change |-(positiveObs x/(1+p 1*positiveObs x))| ≤ _
    rw [abs_neg,abs_of_nonneg hq.1]
    nlinarith [mul_nonneg (show 0≤hiK+1 by linarith) (sq_nonneg loR⁻¹)]
  · change |-(positiveObs x/(1+p 1*positiveObs x))| ≤ _
    rw [abs_neg,abs_of_nonneg hq.1]
    nlinarith [mul_nonneg (show 0≤hiK+1 by linarith) (sq_nonneg loR⁻¹)]
  · change |-(p 1)⁻¹^2 + (p 0+1)*(positiveObs x/(1+p 1*positiveObs x))^2| ≤ _
    refine (abs_add_le _ _).trans ?_
    rw [abs_neg,abs_of_nonneg (sq_nonneg _),abs_of_nonneg (mul_nonneg (by linarith) (sq_nonneg _))]
    nlinarith [sq_nonneg loK⁻¹,inv_nonneg.mpr hr.le]

private theorem norm_hessian_le {p : Parameter} {loK loR hiK : ℝ}
    (hk : 0 < loK) (hr : 0 < loR) (hkl : loK ≤ p 0) (hrl : loR ≤ p 1)
    (hku : p 0 ≤ hiK) (x : ℝ) :
    ‖hessian x p‖ ≤ 4*entryBound loK loR hiK := by
  let B := entryBound loK loR hiK
  have hhi := (hk.trans_le hkl).trans_le hku
  have hB : 0 ≤ B := by unfold B entryBound; positivity
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 2) : ‖hessian x p v i‖ ≤ 2 * B * ‖v‖ := by
    rw [hessian,op_apply]
    refine (norm_add_le _ _).trans ?_
    rw [norm_mul,norm_mul]
    have h (j : Fin 2) : ‖hessianMatrix x p i j‖*‖v j‖ ≤ B*‖v‖ :=
      mul_le_mul (hessian_entry_bound hk hr hkl hrl hku x i j) (PiLp.norm_apply_le v j)
        (norm_nonneg _) hB
    linarith [h 0,h 1]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
  have hh (i : Fin 2) : ‖hessian x p v i‖^2 ≤ (2*B*‖v‖)^2 :=
    pow_le_pow_left₀ (norm_nonneg _) (hrow i) _
  nlinarith [hh 0,hh 1,sq_nonneg (B*‖v‖)]

/-- The Hessian envelope is deterministic on a positive parameter ball. -/
noncomputable def localLikelihood {p : Parameter} (hp : p ∈ reportedDomain) :
    LocalLikelihood (ν := reportedLaw p) (reportedInterior p hp) reportedLogDensity score hessian := by
  let : IsProbabilityMeasure (reportedLaw p) := law_isProbabilityMeasure (p := toPair p) hp
  let r := min (p 0/2) (p 1/2)
  have hk : 0 < p 0 := hp.1
  have hr : 0 < p 1 := hp.2
  have hpos : 0 < r := lt_min (half_pos hk) (half_pos hr)
  have hb (q : Parameter) (hq : q ∈ Metric.closedBall p r) (i : Fin 2) :
      |q i-p i| ≤ r := by
    have hh := (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    exact hh
  have hlo₀ (q : Parameter) (hq : q ∈ Metric.closedBall p r) : p 0/2 ≤ q 0 := by
    linarith [(abs_le.mp (hb q hq 0)).1,min_le_left (p 0/2) (p 1/2)]
  have hlo₁ (q : Parameter) (hq : q ∈ Metric.closedBall p r) : p 1/2 ≤ q 1 := by
    linarith [(abs_le.mp (hb q hq 1)).1,min_le_right (p 0/2) (p 1/2)]
  have hhi₀ (q : Parameter) (hq : q ∈ Metric.closedBall p r) : q 0 ≤ p 0+r := by
    linarith [(abs_le.mp (hb q hq 0)).2]
  have hsub : Metric.closedBall p r ⊆ reportedDomain := fun q hq ↦
    ⟨(half_pos hk).trans_le (hlo₀ q hq),(half_pos hr).trans_le (hlo₁ q hq)⟩
  refine ⟨r,hpos,hsub,fun x _ hq ↦ hasFDerivAt_reportedLogDensity (hsub hq) x,
    fun x _ hq ↦ hasFDerivAt_score (hsub hq) x,
    fun x ↦ (hessian_continuousOn x).mono hsub,
    fun q _ ↦ hessian_measurable q,fun _ ↦ 4*entryBound (p 0/2) (p 1/2) (p 0+r),
    integrable_const _,?_⟩
  intro x q hq
  exact norm_hessian_le (half_pos hk) (half_pos hr) (hlo₀ q hq) (hlo₁ q hq) (hhi₀ q hq) x

private theorem hessian_entry_integrable {p : Parameter} (hp : p ∈ reportedDomain)
    (i j : Fin 2) : Integrable (fun x ↦ hessianMatrix x p i j) (reportedLaw p) := by
  let : IsProbabilityMeasure (reportedLaw p) := law_isProbabilityMeasure (p := toPair p) hp
  exact (integrable_const _).mono' (hessian_entry_measurable p i j).aestronglyMeasurable
    (ae_of_all _ fun x ↦ hessian_entry_bound hp.1 hp.2 le_rfl le_rfl le_rfl x i j)

private theorem integrable_hessian {p : Parameter} (hp : p ∈ reportedDomain) :
    Integrable (fun x ↦ hessian x p) (reportedLaw p) := by
  let : IsProbabilityMeasure (reportedLaw p) := law_isProbabilityMeasure (p := toPair p) hp
  exact (integrable_const _).mono' (hessian_measurable p).aestronglyMeasurable
    (ae_of_all _ fun x ↦ norm_hessian_le hp.1 hp.2 le_rfl le_rfl le_rfl x)

private theorem hessian_entry_mean {p : Parameter} (hp : p ∈ reportedDomain) (i j : Fin 2) :
    (∫ x, hessianMatrix x p i j ∂reportedLaw p) = -(information p i j) := by
  let : IsProbabilityMeasure (reportedLaw p) := law_isProbabilityMeasure (p := toPair p) hp
  let := law_isProbabilityMeasure (p := toPair p) hp
  have hk : 0 < p 0 := hp.1
  have hr : 0 < p 1 := hp.2
  let q := fun x : ℝ ↦ x/(1+p 1*x)
  have hqm : Measurable q := by unfold q;fun_prop
  have hq : MemLp q 2 (reportedLaw p) := by
    refine (memLp_const (p 1)⁻¹).mono' hqm.aestronglyMeasurable ?_
    filter_upwards [law_support (toPair p)] with x hx
    have h := ratio_bound hx hr le_rfl
    change ‖q x‖ ≤ (p 1)⁻¹
    rw [Real.norm_eq_abs,abs_of_nonneg h.1]
    exact h.2
  have hqmean : (∫ x, q x ∂reportedLaw p) = 1/(p 1*(p 0+1)) :=
    (ratio_moments (p := toPair p) hp).1
  have hqsecond : (∫ x, q x^2 ∂reportedLaw p) = 2/((p 1)^2*(p 0+1)*(p 0+2)) :=
    (ratio_moments (p := toPair p) hp).2
  have hsafe : (fun x ↦ q (positiveObs x)) =ᵐ[reportedLaw p] q := by
    filter_upwards [law_support (toPair p)] with x hx
    simp [positiveObs,hx]
  fin_cases i <;> fin_cases j
  · change (∫ _x : ℝ, -(p 0)⁻¹^2 ∂reportedLaw p) = -(p 0)⁻¹^2
    simp
  · change (∫ x, -q (positiveObs x) ∂reportedLaw p) = -(1/(p 1*(p 0+1)))
    rw [integral_neg,integral_congr_ae hsafe,hqmean]
  · change (∫ x, -q (positiveObs x) ∂reportedLaw p) = -(1/(p 1*(p 0+1)))
    rw [integral_neg,integral_congr_ae hsafe,hqmean]
  · change (∫ x, -(p 1)⁻¹^2+(p 0+1)*q (positiveObs x)^2 ∂reportedLaw p) =
      -(p 0/((p 1)^2*(p 0+2)))
    have he : (fun x ↦ -(p 1)⁻¹^2+(p 0+1)*q (positiveObs x)^2) =ᵐ[reportedLaw p]
        fun x ↦ -(p 1)⁻¹^2+(p 0+1)*q x^2 := hsafe.mono fun x hx ↦ by simpa only using congrArg (fun z : ℝ ↦ -(p 1)⁻¹^2+(p 0+1)*z^2) hx
    rw [integral_congr_ae he,integral_add (integrable_const _) (hq.integrable_sq.const_mul _),
      integral_const,integral_const_mul,hqsecond]
    simp only [Measure.real,measure_univ,ENNReal.toReal_one,one_smul]
    field_simp
    ring

/-- Information identity in the shape-rate coordinates. -/
theorem mean_hessian {p : Parameter} (hp : p ∈ reportedDomain) :
    (∫ x, hessian x p ∂reportedLaw p) = -op (information p) := by
  apply ContinuousLinearMap.ext
  intro v
  ext i
  let ev : (Parameter →L[ℝ] Parameter) →L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ Parameter v)
  change ev (∫ x, hessian x p ∂reportedLaw p) = _
  rw [← ev.integral_comp_comm (integrable_hessian hp)]
  change (∫ x, (hessian x p v) i ∂reportedLaw p) = _
  simp_rw [hessian,op_apply]
  rw [integral_add ((hessian_entry_integrable hp i 0).mul_const _)
    ((hessian_entry_integrable hp i 1).mul_const _),integral_mul_const,integral_mul_const,
    hessian_entry_mean hp,hessian_entry_mean hp]
  change _ = -(op (information p) v i)
  rw [op_apply]
  ring

/-- Full-domain consistency, without a compact-fit restriction. -/
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ reportedDomain) (s : IIDSample P (reportedLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability s reportedLogDensity reportedDomain m) :
    Consistent P m.estimate p := by
  have hc : Consistent P m.estimate (report (toPair p)) := by
    apply consistent_chart (p := toPair p) hp s m toPair report continuous_report
      (slack := fun _ _ ↦ 0)
    · exact tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
        (ae_of_all _ fun _ ↦ tendsto_const_nhds)
    · let E : Set Ω := {w | ∀ i, 0 < s.obs i w}
      have hE : P Eᶜ = 0 := mem_ae_iff.mp (sample_positive_ae s)
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
        (Eventually.of_forall fun _ ↦ bot_le)
      apply Eventually.of_forall
      intro n
      refine (measure_mono (t := {w | ¬ (m.estimate n w ∈ reportedDomain ∧
        IsMaxOn (sampleLogLikelihood s reportedLogDensity n w) reportedDomain (m.estimate n w))} ∪ Eᶜ) ?_).trans
        ((measure_union_le _ _).trans_eq (by rw [hE,add_zero]))
      intro w hw
      by_contra hn
      simp only [mem_union,mem_compl_iff,mem_ofPred_eq,not_or,not_not] at hn
      apply hw
      refine ⟨hn.1.1,report_toPair _,?_⟩
      have h := hn.1.2 hp
      change sampleLogLikelihood s reportedLogDensity n w p ≤
        sampleLogLikelihood s reportedLogDensity n w (m.estimate n w) at h
      have hpos : ∀ i, 0 < s.obs i w := hn.2
      unfold sampleLogLikelihood reportedLogDensity safeLogDensity at h
      simp only [positiveObs,ite_eq_left (hpos _)] at h
      unfold meanGap empiricalMean
      exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹))
  simpa only [report_toPair] using hc

/-- Every measurable sequence maximizing the unrestricted Lomax likelihood
with probability tending to one is consistent and asymptotically efficient
in the reported shape-rate coordinates. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ reportedDomain) (sample : IIDSample P (reportedLaw p))
    (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample reportedLogDensity reportedDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hJ := information_posDef hp
  have hunit := (Matrix.isUnit_iff_isUnit_det (information p)).mp hJ.isUnit
  have hmid (x : Parameter) : op (information p) (op (information p)⁻¹ x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ hunit,map_one]
    rfl
  have hleft (x : Parameter) : op (information p)⁻¹ (op (information p) x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul _ hunit,map_one]
    rfl
  let J : Parameter ≃L[ℝ] Parameter :=
    ContinuousLinearEquiv.equivOfInverse (op (information p)) (op (information p)⁻¹) hleft hmid
  have H : WaldLocalLikelihood (Q := multivariateGaussian 0 (information p)⁻¹)
      sample (reportedInterior p hp) reportedLogDensity (fun x ↦ score x p) J id := by
    refine ⟨fun m hm ↦ consistent hp sample m hm,score,hessian,rfl,localLikelihood hp,mean_hessian hp,?_⟩
    exact (scoreMoments hp).inverse_information_clt sample
  have h := H.mle_limit m hmax
  exact ⟨h.2.1,hJ,h.2.2⟩

end Asymptotics.Lomax

end
