module

public import Asymptotics.Families.Disc2BNBinomQuotient
public import Asymptotics.Families.FaceHessianCommon
import all Asymptotics.Families.BNBinomLocal
import all Asymptotics.Families.BNBinomOrdered
import all Asymptotics.Families.Disc2BNBinomQuotient
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace InnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace ContDiff
namespace Asymptotics.Disc2BNBinomAffine
open Asymptotics.YuleSimonRegular (harm harm_nonneg)
abbrev E := EuclideanSpace ℝ (Fin 3)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
open BNBinomLocal (axis inner_axis axis_inner pr_norm_le)

/-- The sum, total denominator, product of the two exchangeable shapes.
The adjacent-cell numerator and denominator are affine in this chart. -/
noncomputable def affine (m a t : ℝ) : E := WithLp.toLp 2 ![2*m,a+2*m,m^2-t]

noncomputable def numerator (j : ℕ) (q : E) := (j:ℝ)^2+q 0*j+q 2
noncomputable def denominator (j : ℕ) (q : E) := q 1+j
noncomputable def numeratorCLM (j : ℕ) : E→L[ℝ]ℝ := (j:ℝ) • pr 0+pr 2
noncomputable def numeratorAxis (j : ℕ) : E := (j:ℝ) • axis 0+axis 2

theorem numerator_deriv (j : ℕ) (q : E) : HasFDerivAt (numerator j) (numeratorCLM j) q := by
  unfold numerator numeratorCLM
  convert ((((pr 0).hasFDerivAt (x:=q)).mul_const (j:ℝ)).add (pr 2).hasFDerivAt).const_add ((j:ℝ)^2) using 1
  ext v
  simp [mul_comm] <;> ring

theorem denominator_deriv (j : ℕ) (q : E) : HasFDerivAt (denominator j) (pr 1) q :=
  ((pr 1).hasFDerivAt (x:=q)).add_const (j:ℝ)

noncomputable def step (j : ℕ) (q : E) :=
  log (numerator j q)-log (denominator j q)-log ((j:ℝ)+1)
noncomputable def stepScore (j : ℕ) (q : E) : E :=
  (numerator j q)⁻¹ • numeratorAxis j-(denominator j q)⁻¹ • axis 1
noncomputable def stepHessian (j : ℕ) (q : E) : E→L[ℝ]E :=
  -(numerator j q)⁻¹^2 • (numeratorCLM j).smulRight (numeratorAxis j)+
    (denominator j q)⁻¹^2 • (pr 1).smulRight (axis 1)

def positive : Set E := {q | 0<q 0 ∧ 0<q 1 ∧ 0<q 2}

theorem positive_open : IsOpen positive := by
  exact (isOpen_lt continuous_const (pr 0).continuous).inter
    ((isOpen_lt continuous_const (pr 1).continuous).inter (isOpen_lt continuous_const (pr 2).continuous))

theorem numerator_pos {q : E} (hq : q∈positive) (j : ℕ) : 0<numerator j q := by
  unfold numerator
  positivity [hq.1,hq.2.2]

theorem denominator_pos {q : E} (hq : q∈positive) (j : ℕ) : 0<denominator j q := by
  unfold denominator
  positivity [hq.2.1]

theorem numerator_inner (j : ℕ) (v : E) : ⟪numeratorAxis j,v⟫_ℝ=numeratorCLM j v := by
  simp [numeratorAxis,numeratorCLM,inner_add_left,axis_inner,real_inner_smul_left]

theorem step_deriv {q : E} (hq : q∈positive) (j : ℕ) :
    HasFDerivAt (step j) (innerSL ℝ (stepScore j q)) q := by
  have H := ((numerator_deriv j q).log (numerator_pos hq j).ne').sub
    ((denominator_deriv j q).log (denominator_pos hq j).ne')
  apply (H.sub_const _).congr_fderiv
  ext v
  simp [stepScore,numerator_inner,axis_inner,real_inner_smul_left]

theorem stepScore_deriv {q : E} (hq : q∈positive) (j : ℕ) :
    HasFDerivAt (stepScore j) (stepHessian j q) q := by
  have H := (hasDerivAt_inv (numerator_pos hq j).ne').comp_hasFDerivAt q (numerator_deriv j q)
  have H' := (hasDerivAt_inv (denominator_pos hq j).ne').comp_hasFDerivAt q (denominator_deriv j q)
  apply ((H.smul_const (numeratorAxis j)).sub (H'.smul_const (axis 1))).congr_fderiv
  ext v i
  simp [stepHessian,div_eq_mul_inv]
  ring

theorem stepHessian_continuousOn (j : ℕ) : ContinuousOn (stepHessian j) positive := by
  unfold stepHessian
  have H : ContinuousOn (fun q : E ↦ (numerator j q)⁻¹) positive := by
    apply ContinuousOn.inv₀
    · unfold numerator; fun_prop
    · exact fun q hq ↦ (numerator_pos hq j).ne'
  have H' : ContinuousOn (fun q : E ↦ (denominator j q)⁻¹) positive := by
    apply ContinuousOn.inv₀
    · unfold denominator; fun_prop
    · exact fun q hq ↦ (denominator_pos hq j).ne'
  exact ((H.pow 2).neg.smul continuousOn_const).add ((H'.pow 2).smul continuousOn_const)

noncomputable def raw (k : ℕ) (q : E) := ∑ j∈Finset.range k,step j q
noncomputable def rawScore (k : ℕ) (q : E) := ∑ j∈Finset.range k,stepScore j q
noncomputable def rawHessian (k : ℕ) (q : E) := ∑ j∈Finset.range k,stepHessian j q

theorem raw_deriv {q : E} (hq : q∈positive) (k : ℕ) :
    HasFDerivAt (raw k) (innerSL ℝ (rawScore k q)) q := by
  unfold raw rawScore
  rw [map_sum]
  exact HasFDerivAt.fun_sum fun j _ ↦ step_deriv hq j

theorem rawScore_deriv {q : E} (hq : q∈positive) (k : ℕ) :
    HasFDerivAt (rawScore k) (rawHessian k q) q :=
  HasFDerivAt.fun_sum fun j _ ↦ stepScore_deriv hq j

theorem rawHessian_continuousOn (k : ℕ) : ContinuousOn (rawHessian k) positive :=
  continuousOn_finsetSum _ fun j _ ↦ stepHessian_continuousOn j

theorem axis_norm (i : Fin 3) : ‖axis i‖=1 := by
  rw [EuclideanSpace.norm_eq]
  fin_cases i <;> simp [axis,Fin.sum_univ_three]

theorem numeratorAxis_bound (j : ℕ) : ‖numeratorAxis j‖≤(j:ℝ)+1 := by
  unfold numeratorAxis
  refine (norm_add_le _ _).trans ?_
  rw [norm_smul,axis_norm,axis_norm,Real.norm_of_nonneg (Nat.cast_nonneg _),mul_one]

theorem numeratorCLM_bound (j : ℕ) : ‖numeratorCLM j‖≤(j:ℝ)+1 := by
  unfold numeratorCLM
  refine (norm_add_le _ _).trans ?_
  rw [norm_smul,Real.norm_of_nonneg (Nat.cast_nonneg _)]
  nlinarith [pr_norm_le 0,pr_norm_le 2,mul_le_mul_of_nonneg_left (pr_norm_le 0) (Nat.cast_nonneg (α:=ℝ) j)]

theorem inv_bounds {q : E} {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1)
    (h0 : 2*κ≤q 0) (h1 : κ≤q 1) (h2 : κ≤q 2) (j : ℕ) :
    0<(numerator j q)⁻¹ ∧ (numerator j q)⁻¹≤κ⁻¹*((j:ℝ)+1)⁻¹^2 ∧
    0<(denominator j q)⁻¹ ∧ (denominator j q)⁻¹≤κ⁻¹*((j:ℝ)+1)⁻¹ := by
  have hj : 0≤(j:ℝ) := Nat.cast_nonneg _
  have hq : q∈positive := ⟨by linarith,by linarith,by linarith⟩
  have hN : κ*((j:ℝ)+1)^2≤numerator j q := by
    unfold numerator
    nlinarith [mul_le_mul_of_nonneg_right h0 hj,mul_le_mul_of_nonneg_right hκ1 (sq_nonneg (j:ℝ))]
  have hD : κ*((j:ℝ)+1)≤denominator j q := by
    unfold denominator
    nlinarith [mul_le_mul_of_nonneg_right hκ1 hj]
  exact ⟨inv_pos.mpr (numerator_pos hq j),
    ((inv_le_inv₀ (numerator_pos hq j) (by positivity : 0<κ*((j:ℝ)+1)^2)).mpr hN).trans_eq (by rw [_root_.mul_inv_rev,inv_pow]; ring),
    inv_pos.mpr (denominator_pos hq j),
    ((inv_le_inv₀ (denominator_pos hq j) (by positivity : 0<κ*((j:ℝ)+1))).mpr hD).trans_eq (by rw [_root_.mul_inv_rev]; ring)⟩

theorem step_bounds {q : E} {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1)
    (h0 : 2*κ≤q 0) (h1 : κ≤q 1) (h2 : κ≤q 2) (j : ℕ) :
    ‖stepScore j q‖≤2*κ⁻¹*((j:ℝ)+1)⁻¹ ∧
    ‖stepHessian j q‖≤2*κ⁻¹^2*((j:ℝ)+1)⁻¹ := by
  obtain ⟨hn0,hn,hd0,hd⟩ := inv_bounds hκ hκ1 h0 h1 h2 j
  let x := (j:ℝ)+1
  have hx : 0<x := by unfold x; positivity
  have hx1 : 1≤x := by unfold x; linarith [Nat.cast_nonneg (α:=ℝ) j]
  have hxi : x⁻¹≤1 := inv_le_one₀ hx |>.mpr hx1
  have hNA : ‖numeratorAxis j‖≤x := numeratorAxis_bound j
  have hNC : ‖numeratorCLM j‖≤x := numeratorCLM_bound j
  constructor
  · unfold stepScore
    apply (norm_sub_le _ _).trans
    rw [norm_smul,norm_smul,Real.norm_of_nonneg hn0.le,Real.norm_of_nonneg hd0.le,axis_norm,mul_one]
    have H : (numerator j q)⁻¹*‖numeratorAxis j‖≤κ⁻¹*x⁻¹ := by
      refine (mul_le_mul hn hNA (norm_nonneg _) (by positivity)).trans_eq ?_
      change κ⁻¹*x⁻¹^2*x=κ⁻¹*x⁻¹
      field_simp
    change _≤2*κ⁻¹*x⁻¹
    linarith [H,hd]
  · unfold stepHessian
    apply (norm_add_le _ _).trans
    rw [norm_smul,norm_smul,Real.norm_eq_abs,abs_neg,abs_of_nonneg (sq_nonneg _),
      Real.norm_of_nonneg (sq_nonneg _),ContinuousLinearMap.norm_smulRight_apply,
      ContinuousLinearMap.norm_smulRight_apply,axis_norm,mul_one]
    have H : (numerator j q)⁻¹^2*(‖numeratorCLM j‖*‖numeratorAxis j‖)≤κ⁻¹^2*x⁻¹^2 := by
      refine (mul_le_mul (pow_le_pow_left₀ hn0.le hn 2)
        (mul_le_mul hNC hNA (norm_nonneg _) hx.le) (by positivity) (by positivity)).trans_eq ?_
      change (κ⁻¹*x⁻¹^2)^2*(x*x)=κ⁻¹^2*x⁻¹^2
      field_simp
    have H' : (denominator j q)⁻¹^2*‖pr 1‖≤κ⁻¹^2*x⁻¹^2 := by
      refine (mul_le_mul (pow_le_pow_left₀ hd0.le hd 2) (pr_norm_le 1) (norm_nonneg _) (by positivity)).trans_eq ?_
      change (κ⁻¹*x⁻¹)^2*1=κ⁻¹^2*x⁻¹^2
      ring
    have H'' : κ⁻¹^2*x⁻¹^2≤κ⁻¹^2*x⁻¹ := by
      apply mul_le_mul_of_nonneg_left _ (sq_nonneg _)
      nlinarith [mul_nonneg (inv_nonneg.mpr hx.le) (sub_nonneg.mpr hxi)]
    change _≤2*κ⁻¹^2*x⁻¹
    linarith only [H,H',H'']

theorem raw_bounds {q : E} {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1)
    (h0 : 2*κ≤q 0) (h1 : κ≤q 1) (h2 : κ≤q 2) (k : ℕ) :
    ‖rawScore k q‖≤2*κ⁻¹*harm k ∧ ‖rawHessian k q‖≤2*κ⁻¹^2*harm k := by
  unfold rawScore rawHessian harm
  constructor
  · apply (norm_sum_le _ _).trans
    rw [Finset.mul_sum]
    exact Finset.sum_le_sum fun j _ ↦ (step_bounds hκ hκ1 h0 h1 h2 j).1
  · apply (norm_sum_le _ _).trans
    rw [Finset.mul_sum]
    exact Finset.sum_le_sum fun j _ ↦ (step_bounds hκ hκ1 h0 h1 h2 j).2

theorem actual_step {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain) (j : ℕ) :
    step j (WithLp.toLp 2 ![p.1+p.2.2,p.1+p.2.1+p.2.2,p.1*p.2.2])=BNBinomOrdered.logStep p j := by
  have hr : 0<p.1 := hp.1
  have ha : 0<p.2.1 := hp.2.1
  have hb : 0<p.2.2 := hr.trans_le hp.2.2
  unfold step numerator denominator BNBinomOrdered.logStep
  simp
  rw [show (j:ℝ)^2+(p.1+p.2.2)*j+p.1*p.2.2=(p.1+j)*(p.2.2+j) by ring,
    log_mul (by positivity : p.1+(j:ℝ)≠0) (by positivity : p.2.2+(j:ℝ)≠0),
    show p.1+p.2.1+p.2.2+j=p.2.1+p.1+p.2.2+j by ring]
  ring


noncomputable def fromOrdered (p : BNBinomOrdered.Parameter) : E :=
  WithLp.toLp 2 ![p.1+p.2.2,p.1+p.2.1+p.2.2,p.1*p.2.2]

theorem raw_actual {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain) (k : ℕ) :
    raw k (fromOrdered p)=BNBinomOrdered.logDensity k p-BNBinomOrdered.logDensity 0 p := by
  rw [BNBinomOrdered.logDensity_formula hp]
  unfold raw fromOrdered
  simp_rw [actual_step hp]
  ring

noncomputable def reference (m a : ℝ) : BNBinomOrdered.Parameter := (m+a/16,a/2,m+a/16)
theorem reference_mem {m a : ℝ} (hm : 0<m) (ha : 0<a) : reference m a∈BNBinomOrdered.domain :=
  ⟨by unfold reference; positivity,by unfold reference; positivity,le_rfl⟩

def window (ref : BNBinomOrdered.Parameter) (κ : ℝ) : Set E :=
  {q | 2*κ<q 0 ∧ κ<q 1 ∧ κ<q 2 ∧ q 0<(fromOrdered ref) 0 ∧
      (fromOrdered ref) 1<q 1 ∧ q 2<(fromOrdered ref) 2}

theorem window_open (ref : BNBinomOrdered.Parameter) (κ : ℝ) : IsOpen (window ref κ) := by
  exact (isOpen_lt continuous_const (pr 0).continuous).inter
    ((isOpen_lt continuous_const (pr 1).continuous).inter
    ((isOpen_lt continuous_const (pr 2).continuous).inter
    ((isOpen_lt (pr 0).continuous continuous_const).inter
    ((isOpen_lt continuous_const (pr 1).continuous).inter
      (isOpen_lt (pr 2).continuous continuous_const)))))

theorem window_pos {ref : BNBinomOrdered.Parameter} {κ : ℝ} (hκ : 0<κ)
    {q : E} (hq : q∈window ref κ) : q∈positive :=
  ⟨by linarith [hq.1],hκ.trans hq.2.1,hκ.trans hq.2.2.1⟩

noncomputable def rawExp (ref : BNBinomOrdered.Parameter) (q : E) (k : ℕ) :=
  exp (raw k q-BNBinomOrdered.logDensity k ref)
noncomputable def C (ref : BNBinomOrdered.Parameter) := exp (-BNBinomOrdered.logDensity 0 ref)

theorem rawExp_bound {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) {q : E} (hq : q∈window ref κ) (k : ℕ) :
    rawExp ref q k≤C ref := by
  have hq' := window_pos hκ hq
  have hpos : fromOrdered ref∈positive := by
    have hr : 0<ref.1 := href.1
    have ha : 0<ref.2.1 := href.2.1
    have hb : 0<ref.2.2 := hr.trans_le href.2.2
    unfold positive fromOrdered
    simp
    exact ⟨by positivity,by positivity,mul_pos hr hb⟩
  have hs (j : ℕ) : step j q≤step j (fromOrdered ref) := by
    have hN : numerator j q≤numerator j (fromOrdered ref) := by
      unfold numerator
      have H := mul_le_mul_of_nonneg_right hq.2.2.2.1.le (Nat.cast_nonneg (α:=ℝ) j)
      linarith [hq.2.2.2.2.2]
    have hD : denominator j (fromOrdered ref)≤denominator j q := by
      unfold denominator
      linarith [hq.2.2.2.2.1]
    unfold step
    linarith [log_le_log (numerator_pos hq' j) hN,
      log_le_log (denominator_pos hpos j) hD]
  have H : raw k q≤raw k (fromOrdered ref) := Finset.sum_le_sum fun j _ ↦ hs j
  rw [raw_actual href] at H
  unfold rawExp C
  exact exp_le_exp.mpr (by linarith)

noncomputable def Z (ref : BNBinomOrdered.Parameter) (q : E) :=
  ∫ k,rawExp ref q k ∂BNBinomOrdered.law ref
noncomputable def Zscore (ref : BNBinomOrdered.Parameter) (q : E) :=
  ∫ k,rawExp ref q k • rawScore k q ∂BNBinomOrdered.law ref
noncomputable def outer (x : E) : E→L[ℝ]E := (innerSL ℝ x).smulRight x
noncomputable def Zhess (ref : BNBinomOrdered.Parameter) (q : E) :=
  ∫ k,rawExp ref q k • (outer (rawScore k q)+rawHessian k q) ∂BNBinomOrdered.law ref

theorem rawExp_deriv {ref : BNBinomOrdered.Parameter} {q : E} (hq : q∈positive) (k : ℕ) :
    HasFDerivAt (fun q ↦ rawExp ref q k) (rawExp ref q k • innerSL ℝ (rawScore k q)) q :=
  ((raw_deriv hq k).sub_const _).exp

theorem weighted_deriv {ref : BNBinomOrdered.Parameter} {q : E} (hq : q∈positive) (k : ℕ) :
    HasFDerivAt (fun q ↦ rawExp ref q k • rawScore k q)
      (rawExp ref q k • (outer (rawScore k q)+rawHessian k q)) q := by
  apply ((rawExp_deriv hq k (ref:=ref)).smul (rawScore_deriv hq k)).congr_fderiv
  ext v i
  simp [outer]
  ring

theorem rawExp_integrable {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) {q : E} (hq : q∈window ref κ) :
    Integrable (rawExp ref q) (BNBinomOrdered.law ref) := by
  apply (integrable_const (C ref)).mono' Measurable.of_discrete.aestronglyMeasurable
  exact ae_of_all _ fun k ↦ by rw [Real.norm_of_nonneg (show 0≤rawExp ref q k from (exp_pos _).le)]; exact rawExp_bound href hκ hq k

noncomputable def B (κ : ℝ) (k : ℕ) := 2*κ⁻¹*harm k
noncomputable def D (κ : ℝ) (k : ℕ) := 2*κ⁻¹^2*harm k

theorem B_memLp {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain) (κ : ℝ) :
    MemLp (B κ) 2 (BNBinomOrdered.law ref) :=
  (BNBinomOrdered.harm_memLp href).const_mul _
theorem D_integrable {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain) (κ : ℝ) :
    Integrable (D κ) (BNBinomOrdered.law ref) :=
  ((BNBinomOrdered.harm_memLp href).integrable (by norm_num)).const_mul _

theorem raw_window_bounds {ref : BNBinomOrdered.Parameter} {κ : ℝ}
    (hκ : 0<κ) (hκ1 : κ≤1) {q : E} (hq : q∈window ref κ) (k : ℕ) :
    ‖rawScore k q‖≤B κ k ∧ ‖rawHessian k q‖≤D κ k :=
  raw_bounds hκ hκ1 hq.1.le hq.2.1.le hq.2.2.1.le k

theorem weight_bound {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) {q : E} (hq : q∈window ref κ) (k : ℕ) :
    ‖rawExp ref q k • rawScore k q‖≤C ref*B κ k := by
  rw [norm_smul,Real.norm_of_nonneg (show 0≤rawExp ref q k from (exp_pos _).le)]
  exact mul_le_mul (rawExp_bound href hκ hq k) (raw_window_bounds hκ hκ1 hq k).1
    (norm_nonneg _) (show 0≤C ref from (exp_pos _).le)

theorem weighted_bound {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) {q : E} (hq : q∈window ref κ) (k : ℕ) :
    ‖rawExp ref q k • (outer (rawScore k q)+rawHessian k q)‖≤
      C ref*((B κ k)^2+D κ k) := by
  rw [norm_smul,Real.norm_of_nonneg (show 0≤rawExp ref q k from (exp_pos _).le)]
  apply mul_le_mul (rawExp_bound href hκ hq k) _ (norm_nonneg _) (show 0≤C ref from (exp_pos _).le)
  apply (norm_add_le _ _).trans
  apply add_le_add _ (raw_window_bounds hκ hκ1 hq k).2
  unfold outer
  rw [ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,← pow_two]
  exact pow_le_pow_left₀ (norm_nonneg _) (raw_window_bounds hκ hκ1 hq k).1 2

theorem weight_integrable {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) {q : E} (hq : q∈window ref κ) :
    Integrable (fun k ↦ rawExp ref q k • rawScore k q) (BNBinomOrdered.law ref) :=
  (((B_memLp href κ).integrable (by norm_num)).const_mul (C ref)).mono'
    Measurable.of_discrete.aestronglyMeasurable (ae_of_all _ fun k ↦ weight_bound href hκ hκ1 hq k)

theorem weighted_integrable {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) {q : E} (hq : q∈window ref κ) :
    Integrable (fun k ↦ rawExp ref q k • (outer (rawScore k q)+rawHessian k q)) (BNBinomOrdered.law ref) :=
  (((B_memLp href κ).integrable_sq.add (D_integrable href κ)).const_mul (C ref)).mono'
    Measurable.of_discrete.aestronglyMeasurable (ae_of_all _ fun k ↦ weighted_bound href hκ hκ1 hq k)

theorem Z_pos {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) {q : E} (hq : q∈window ref κ) :
    0<Z ref q := by
  unfold Z
  apply integral_pos_iff_support_of_nonneg_ae (ae_of_all _ fun k ↦ (exp_pos _).le)
      (rawExp_integrable href hκ hq) |>.2
  have he : Function.support (rawExp ref q)=Set.univ := by
    ext k
    simp [Function.mem_support,rawExp,(exp_pos _).ne']
  change 0<(BNBinomOrdered.law ref) (Function.support (rawExp ref q))
  rw [he]
  simp

theorem Z_deriv {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) {q : E} (hq : q∈window ref κ) :
    HasFDerivAt (Z ref) (innerSL ℝ (Zscore ref q)) q := by
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ:=BNBinomOrdered.law ref) (F:=fun q k ↦ rawExp ref q k)
    (F':=fun q k ↦ rawExp ref q k • innerSL ℝ (rawScore k q))
    (bound:=fun k ↦ C ref*B κ k) ((window_open ref κ).mem_nhds hq)
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    (rawExp_integrable href hκ hq) Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k z hz ↦ by
      rw [norm_smul,innerSL_apply_norm,← norm_smul]
      exact weight_bound href hκ hκ1 hz k)
    (((B_memLp href κ).integrable (by norm_num)).const_mul _) (ae_of_all _ fun k z hz ↦ rawExp_deriv (window_pos hκ hz) k)
  apply h.congr_fderiv
  unfold Zscore
  rw [← (innerSL ℝ : E→L[ℝ] E→L[ℝ]ℝ).integral_comp_comm (weight_integrable href hκ hκ1 hq)]
  simp_rw [map_smul]

theorem Zscore_deriv {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) {q : E} (hq : q∈window ref κ) :
    HasFDerivAt (Zscore ref) (Zhess ref q) q := by
  exact hasFDerivAt_integral_of_dominated_of_fderiv_le
    (μ:=BNBinomOrdered.law ref) (F:=fun q k ↦ rawExp ref q k • rawScore k q)
    (F':=fun q k ↦ rawExp ref q k • (outer (rawScore k q)+rawHessian k q))
    (bound:=fun k ↦ C ref*((B κ k)^2+D κ k)) ((window_open ref κ).mem_nhds hq)
    (Eventually.of_forall fun _ ↦ Measurable.of_discrete.aestronglyMeasurable)
    (weight_integrable href hκ hκ1 hq) Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k z hz ↦ weighted_bound href hκ hκ1 hz k)
    (((B_memLp href κ).integrable_sq.add (D_integrable href κ)).const_mul _)
    (ae_of_all _ fun k z hz ↦ weighted_deriv (window_pos hκ hz) k)

theorem Zhess_continuousOn {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) :
    ContinuousOn (Zhess ref) (window ref κ) := by
  apply continuousOn_of_dominated (bound:=fun k ↦ C ref*((B κ k)^2+D κ k))
  · intro q hq; exact Measurable.of_discrete.aestronglyMeasurable
  · intro q hq; exact ae_of_all _ fun k ↦ weighted_bound href hκ hκ1 hq k
  · exact ((B_memLp href κ).integrable_sq.add (D_integrable href κ)).const_mul _
  · refine ae_of_all _ fun k ↦ ?_
    have hR : ContinuousOn (fun q ↦ rawExp ref q k) (window ref κ) :=
      fun q hq ↦ (rawExp_deriv (window_pos hκ hq) k).continuousAt.continuousWithinAt
    have hS : ContinuousOn (rawScore k) (window ref κ) :=
      fun q hq ↦ (rawScore_deriv (window_pos hκ hq) k).continuousAt.continuousWithinAt
    have hH := (rawHessian_continuousOn k).mono (t:=window ref κ) (fun q hq ↦ window_pos hκ hq)
    have houter : ContinuousOn (fun q ↦ outer (rawScore k q)) (window ref κ) := by
      unfold outer
      change ContinuousOn (fun q ↦ ContinuousLinearMap.smulRightL ℝ E E (innerSL ℝ (rawScore k q)) (rawScore k q)) _
      exact ((ContinuousLinearMap.smulRightL ℝ E E).continuous.comp_continuousOn
        ((innerSL ℝ : E→L[ℝ] E→L[ℝ]ℝ).continuous.comp_continuousOn hS)).clm_apply hS
    exact hR.smul (houter.add hH)

theorem Z_actual {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain) :
    Z ref (fromOrdered p)=exp (-BNBinomOrdered.logDensity 0 p) := by
  unfold Z rawExp
  simp_rw [raw_actual hp,show ∀ k, BNBinomOrdered.logDensity k p-BNBinomOrdered.logDensity 0 p-
    BNBinomOrdered.logDensity k ref = -BNBinomOrdered.logDensity 0 p+
      (BNBinomOrdered.logDensity k p-BNBinomOrdered.logDensity k ref) by intro k; ring,exp_add]
  rw [integral_const_mul]
  have H : (∫ k, exp (BNBinomOrdered.logDensity k p-BNBinomOrdered.logDensity k ref) ∂BNBinomOrdered.law ref)=1 := by
    rw [BNBinomOrdered.law_eq href]
    have hi : Integrable (fun k ↦ exp (BNBinomOrdered.logDensity k p-BNBinomOrdered.logDensity k ref))
      (Measure.sum (fun k : ℕ ↦ ENNReal.ofReal (BNBinomOrdered.mass ref k) • Measure.dirac k)) := by
      apply integrable_sum_dirac (fun _ ↦ ENNReal.ofReal_ne_top)
      simp_rw [Real.norm_of_nonneg (exp_pos _).le,ENNReal.toReal_ofReal (BNBinomOrdered.mass_pos href _).le,
        exp_sub,BNBinomOrdered.exp_logDensity hp,BNBinomOrdered.exp_logDensity href]
      convert (BNBinomOrdered.mass_normalized hp).summable using 1
      ext k
      field_simp [(BNBinomOrdered.mass_pos href k).ne']
    rw [integral_sum_measure hi]
    simp_rw [integral_smul_measure,integral_dirac,ENNReal.toReal_ofReal (BNBinomOrdered.mass_pos href _).le,
      smul_eq_mul,exp_sub,BNBinomOrdered.exp_logDensity hp,BNBinomOrdered.exp_logDensity href]
    have he (k : ℕ) : BNBinomOrdered.mass ref k*(BNBinomOrdered.mass p k/BNBinomOrdered.mass ref k)=BNBinomOrdered.mass p k := by
      field_simp [(BNBinomOrdered.mass_pos href k).ne']
    simp_rw [he]
    exact (BNBinomOrdered.mass_normalized hp).tsum_eq
  rw [H,mul_one]

noncomputable def logDensity (ref : BNBinomOrdered.Parameter) (k : ℕ) (q : E) :=
  raw k q-log (Z ref q)
noncomputable def score (ref : BNBinomOrdered.Parameter) (k : ℕ) (q : E) :=
  rawScore k q-(Z ref q)⁻¹ • Zscore ref q
noncomputable def hessian (ref : BNBinomOrdered.Parameter) (k : ℕ) (q : E) :=
  rawHessian k q-((Z ref q)⁻¹ • Zhess ref q-(Z ref q)⁻¹^2 • outer (Zscore ref q))

theorem log_actual {ref p : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    (hp : p∈BNBinomOrdered.domain) (k : ℕ) :
    logDensity ref k (fromOrdered p)=BNBinomOrdered.logDensity k p := by
  unfold logDensity
  rw [Z_actual href hp,log_exp,raw_actual hp]
  ring

theorem log_deriv {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) {q : E} (hq : q∈window ref κ) (k : ℕ) :
    HasFDerivAt (logDensity ref k) (innerSL ℝ (score ref k q)) q := by
  apply ((raw_deriv (window_pos hκ hq) k).sub ((Z_deriv href hκ hκ1 hq).log (Z_pos href hκ hq).ne')).congr_fderiv
  rw [score,map_sub,map_smul]

theorem score_deriv {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) {q : E} (hq : q∈window ref κ) (k : ℕ) :
    HasFDerivAt (score ref k) (hessian ref k q) q := by
  have H := (hasDerivAt_inv (Z_pos href hκ hq).ne').comp_hasFDerivAt q (Z_deriv href hκ hκ1 hq)
  apply ((rawScore_deriv (window_pos hκ hq) k).sub
    (H.smul (Zscore_deriv href hκ hκ1 hq))).congr_fderiv
  ext v i
  simp [hessian,outer,div_eq_mul_inv]
  ring

theorem hessian_continuousOn {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (k : ℕ) :
    ContinuousOn (hessian ref k) (window ref κ) := by
  have hZ : ContinuousOn (Z ref) (window ref κ) :=
    fun q hq ↦ (Z_deriv href hκ hκ1 hq).continuousAt.continuousWithinAt
  have hS : ContinuousOn (Zscore ref) (window ref κ) :=
    fun q hq ↦ (Zscore_deriv href hκ hκ1 hq).continuousAt.continuousWithinAt
  have hH := Zhess_continuousOn href hκ hκ1
  have hi := hZ.inv₀ (fun q hq ↦ (Z_pos href hκ hq).ne')
  have hr := (rawHessian_continuousOn k).mono (t:=window ref κ) (fun q hq ↦ window_pos hκ hq)
  have ho : ContinuousOn (fun q ↦ outer (Zscore ref q)) (window ref κ) := by
    unfold outer
    change ContinuousOn (fun q ↦ ContinuousLinearMap.smulRightL ℝ E E (innerSL ℝ (Zscore ref q)) (Zscore ref q)) _
    exact ((ContinuousLinearMap.smulRightL ℝ E E).continuous.comp_continuousOn
      ((innerSL ℝ : E→L[ℝ] E→L[ℝ]ℝ).continuous.comp_continuousOn hS)).clm_apply hS
  exact hr.sub ((hi.smul hH).sub ((hi.pow 2).smul ho))


theorem normalized_law {ref p : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    (hp : p∈BNBinomOrdered.domain) :
    BNBinomOrdered.law p=(BNBinomOrdered.law ref).withDensity
      (fun k ↦ ENNReal.ofReal (exp (BNBinomOrdered.logDensity k p-BNBinomOrdered.logDensity k ref))) := by
  apply Measure.ext_of_singleton
  intro k
  rw [BNBinomOrdered.law_eq hp,BNBinomOrdered.law_eq href,withDensity_apply _ (measurableSet_singleton k),
    lintegral_singleton,Measure.sum_smul_dirac_singleton,Measure.sum_smul_dirac_singleton,
    ← ENNReal.ofReal_mul (exp_pos _).le]
  rw [← BNBinomOrdered.exp_logDensity href,← BNBinomOrdered.exp_logDensity hp,← exp_add]
  congr 2
  ring

theorem integral_rawExp {F : Type*} [NormedAddCommGroup F] [NormedSpace ℝ F]
    [CompleteSpace F] {ref p : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    (hp : p∈BNBinomOrdered.domain) (f : ℕ→F) :
    (∫ k,rawExp ref (fromOrdered p) k • f k ∂BNBinomOrdered.law ref)=
      Z ref (fromOrdered p) • ∫ k,f k ∂BNBinomOrdered.law p := by
  rw [normalized_law href hp,integral_withDensity_eq_integral_toReal_smul Measurable.of_discrete
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),← integral_smul]
  simp_rw [Z_actual href hp,ENNReal.toReal_ofReal (exp_pos _).le,smul_smul,← exp_add,rawExp,raw_actual hp]
  congr 1
  ext k
  congr 1
  ring

theorem rawScore_memLp {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1)
    (hq : fromOrdered p∈window ref κ) :
    MemLp (fun k ↦ rawScore k (fromOrdered p)) 2 (BNBinomOrdered.law p) :=
  (B_memLp hp κ).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ (raw_window_bounds hκ hκ1 hq k).1)

theorem rawHess_integrable {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1)
    (hq : fromOrdered p∈window ref κ) :
    Integrable (fun k ↦ rawHessian k (fromOrdered p)) (BNBinomOrdered.law p) :=
  (D_integrable hp κ).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ (raw_window_bounds hκ hκ1 hq k).2)

noncomputable def meanRaw (p : BNBinomOrdered.Parameter) :=
  ∫ k,rawScore k (fromOrdered p) ∂BNBinomOrdered.law p

theorem score_eq_center {ref p : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    (hp : p∈BNBinomOrdered.domain) (k : ℕ) :
    score ref k (fromOrdered p)=rawScore k (fromOrdered p)-meanRaw p := by
  unfold score Zscore meanRaw
  rw [integral_rawExp href hp,smul_smul,inv_mul_cancel₀ (by rw [Z_actual href hp]; positivity),one_smul]

theorem score_memLp {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered p∈window ref κ) :
    MemLp (fun k ↦ score ref k (fromOrdered p)) 2 (BNBinomOrdered.law p) := by
  simp_rw [score_eq_center href hp]
  exact (rawScore_memLp hp hκ hκ1 hq).sub (memLp_const _)

theorem score_mean_vector {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered p∈window ref κ) :
    (∫ k,score ref k (fromOrdered p) ∂BNBinomOrdered.law p)=0 := by
  simp_rw [score_eq_center href hp]
  rw [integral_sub ((rawScore_memLp hp hκ hκ1 hq).integrable (by norm_num)) (integrable_const _),
    integral_const,probReal_univ,one_smul]
  exact sub_self _

theorem score_mean {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered p∈window ref κ) (v : E) :
    (∫ k,⟪score ref k (fromOrdered p),v⟫_ℝ ∂BNBinomOrdered.law p)=0 := by
  rw [show (fun k ↦ ⟪score ref k (fromOrdered p),v⟫_ℝ)=(innerSL ℝ v) ∘
      (fun k ↦ score ref k (fromOrdered p)) by ext k; simp [real_inner_comm],
    ]
  change (∫ k,(innerSL ℝ v) (score ref k (fromOrdered p)) ∂BNBinomOrdered.law p)=0
  rw [(innerSL ℝ v).integral_comp_comm ((score_memLp hp href hκ hκ1 hq).integrable (by norm_num)),
    score_mean_vector hp href hκ hκ1 hq,map_zero]

theorem hessian_eq_mean {p ref : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    (href : ref∈BNBinomOrdered.domain) (k : ℕ) :
    hessian ref k (fromOrdered p)=rawHessian k (fromOrdered p)-
      (∫ j,(outer (rawScore j (fromOrdered p))+rawHessian j (fromOrdered p)) ∂BNBinomOrdered.law p)
      +outer (meanRaw p) := by
  unfold hessian Zhess Zscore meanRaw
  rw [integral_rawExp href hp,integral_rawExp href hp,smul_smul,inv_mul_cancel₀ (by rw [Z_actual href hp]; positivity),one_smul]
  have hZ : Z ref (fromOrdered p)≠0 := by rw [Z_actual href hp]; positivity
  have he (c : ℝ) (v : E) : outer (c • v)=c^2 • outer v := by
    ext u i
    simp [outer,real_inner_smul_left]
    ring
  rw [he,smul_smul,← mul_pow,inv_mul_cancel₀ hZ,one_pow,one_smul]
  abel

noncomputable def information (ref p : BNBinomOrdered.Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ cov[fun k ↦ score ref k (fromOrdered p) i,fun k ↦ score ref k (fromOrdered p) j;BNBinomOrdered.law p]

theorem score_coord_memLp {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered p∈window ref κ) (i : Fin 3) :
    MemLp (fun k ↦ score ref k (fromOrdered p) i) 2 (BNBinomOrdered.law p) :=
  (pr i).lipschitzWith.comp_memLp ((pr i).map_zero) (score_memLp hp href hκ hκ1 hq)

theorem score_projection_memLp {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered p∈window ref κ) (v : E) :
    MemLp (fun k ↦ ⟪score ref k (fromOrdered p),v⟫_ℝ) 2 (BNBinomOrdered.law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_coord_memLp hp href hκ hκ1 hq i).mul_const (v i)

local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem score_variance {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered p∈window ref κ) (v : E) :
    Var[fun k ↦ ⟪score ref k (fromOrdered p),v⟫_ℝ;BNBinomOrdered.law p]=⟪op (information ref p) v,v⟫_ℝ := by
  have h := score_coord_memLp hp href hκ hκ1 hq
  rw [← covariance_self (score_projection_memLp hp href hκ hκ1 hq v).aemeasurable,
    real_inner_comm v (op (information ref p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem projection_identifies {m a : ℝ} (hm : 0<m) (ha : 0<a)
    (ref : BNBinomOrdered.Parameter) {v : E} {c : ℝ}
    (h : ∀ k : ℕ,⟪score ref k (fromOrdered (m,a,m)),v⟫_ℝ=c) : v=0 := by
  let q := fromOrdered (m,a,m)
  have hstep (j : ℕ) : ⟪stepScore j q,v⟫_ℝ=0 := by
    have H := h (j+1)
    have H' := h j
    unfold score rawScore at H H'
    rw [Finset.sum_range_succ,inner_sub_left,inner_add_left] at H
    rw [inner_sub_left] at H'
    change _ at H
    linarith
  have hP (j : ℕ) :
      ((j:ℝ)*v 0+v 2)*(a+2*m+j)-v 1*((m+j)^2)=0 := by
    have H := hstep j
    simp only [stepScore,inner_sub_left,real_inner_smul_left,numerator_inner,axis_inner,numeratorCLM,
      ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,PiLp.proj_apply,smul_eq_mul] at H
    have hN : numerator j q=(m+j)^2 := by unfold numerator q fromOrdered; simp; ring
    have hD : denominator j q=a+2*m+j := by unfold denominator q fromOrdered; simp; ring
    rw [hN,hD] at H
    field_simp [show m+(j:ℝ)≠0 by positivity,show a+2*m+(j:ℝ)≠0 by positivity] at H
    linear_combination H
  let A := v 0-v 1
  let B := v 0*(a+2*m)+v 2-2*m*v 1
  let C := v 2*(a+2*m)-v 1*m^2
  have hQ (j : ℕ) : A*(j:ℝ)^2+B*j+C=0 := by
    unfold A B C
    linear_combination hP j
  have h0 := hQ 0
  have h1 := hQ 1
  have h2 := hQ 2
  norm_num at h0 h1 h2
  have hA : A=0 := by linarith
  have hB : B=0 := by linarith
  have hv01 : v 0=v 1 := by unfold A at hA; linarith
  have hv2 : v 2= -a*v 1 := by unfold B at hB; rw [hv01] at hB; linarith
  have hv1 : v 1=0 := by
    unfold C at h0
    rw [hv2] at h0
    have H : v 1*(a+m)^2=0 := by linear_combination -h0
    exact (mul_eq_zero.mp H).resolve_right (by positivity)
  ext i
  fin_cases i <;> simp [hv01,hv1,hv2]

theorem information_posDef {m a : ℝ} (hm : 0<m) (ha : 0<a)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered (m,a,m)∈window ref κ) :
    (information ref (m,a,m)).PosDef := by
  have hp : (m,a,m)∈BNBinomOrdered.domain := ⟨hm,ha,le_rfl⟩
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j; simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : E := WithLp.toLp 2 x
  suffices hv : 0<Var[fun k ↦ ⟪score ref k (fromOrdered (m,a,m)),v⟫_ℝ;BNBinomOrdered.law (m,a,m)] by
    rw [score_variance hp href hκ hκ1 hq v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp href hκ hκ1 hq v) hzero
  have he := ae_iff_of_countable.mp hae
  have h (k : ℕ) : ⟪score ref k (fromOrdered (m,a,m)),v⟫_ℝ =
      ∫ x,⟪score ref x (fromOrdered (m,a,m)),v⟫_ℝ ∂BNBinomOrdered.law (m,a,m) := by
    apply he
    intro hz
    have hh := BNBinomOrdered.singleton hp k
    rw [measureReal_def,hz,ENNReal.toReal_zero] at hh
    exact (BNBinomOrdered.mass_pos hp k).ne' hh.symm
  exact hx (congrArg WithLp.ofLp (projection_identifies hm ha ref h))

theorem scoreMoments {m a : ℝ} (hm : 0<m) (ha : 0<a)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered (m,a,m)∈window ref κ) :
    ScoreMoments (BNBinomOrdered.law (m,a,m)) (fun k ↦ score ref k (fromOrdered (m,a,m)))
      (information ref (m,a,m)) := by
  have hp : (m,a,m)∈BNBinomOrdered.domain := ⟨hm,ha,le_rfl⟩
  exact ⟨information_posDef hm ha href hκ hκ1 hq,Measurable.of_discrete,
    score_projection_memLp hp href hκ hκ1 hq,score_mean hp href hκ hκ1 hq,
    score_variance hp href hκ hκ1 hq⟩


theorem outer_integrable {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1)
    (hq : fromOrdered p∈window ref κ) :
    Integrable (fun k ↦ outer (rawScore k (fromOrdered p))) (BNBinomOrdered.law p) := by
  apply ((B_memLp hp κ).integrable_sq).mono' Measurable.of_discrete.aestronglyMeasurable
  refine ae_of_all _ fun k ↦ ?_
  unfold outer
  rw [ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,← pow_two]
  exact pow_le_pow_left₀ (norm_nonneg _) (raw_window_bounds hκ hκ1 hq k).1 2

theorem hessian_mean_raw {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered p∈window ref κ) :
    (∫ k,hessian ref k (fromOrdered p) ∂BNBinomOrdered.law p)=
      outer (meanRaw p)-(∫ k,outer (rawScore k (fromOrdered p)) ∂BNBinomOrdered.law p) := by
  have hH := rawHess_integrable hp hκ hκ1 hq
  have hO := outer_integrable hp hκ hκ1 hq
  simp_rw [hessian_eq_mean hp href]
  have hH' : Integrable (fun k ↦ rawHessian k (fromOrdered p)-
      (∫ j,(outer (rawScore j (fromOrdered p))+rawHessian j (fromOrdered p)) ∂BNBinomOrdered.law p))
      (BNBinomOrdered.law p) := hH.sub (integrable_const _)
  rw [integral_add hH' (integrable_const _),integral_sub hH (integrable_const _),
    integral_const,integral_const,probReal_univ,one_smul,integral_add hO hH]
  abel <;> simp

theorem raw_coord_memLp {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1)
    (hq : fromOrdered p∈window ref κ) (i : Fin 3) :
    MemLp (fun k ↦ rawScore k (fromOrdered p) i) 2 (BNBinomOrdered.law p) :=
  (pr i).lipschitzWith.comp_memLp ((pr i).map_zero) (rawScore_memLp hp hκ hκ1 hq)

theorem meanRaw_coord {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1)
    (hq : fromOrdered p∈window ref κ) (i : Fin 3) :
    meanRaw p i=∫ k,rawScore k (fromOrdered p) i ∂BNBinomOrdered.law p :=
  ((pr i).integral_comp_comm ((rawScore_memLp hp hκ hκ1 hq).integrable (by norm_num))).symm

theorem covariance_raw {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered p∈window ref κ) (i j : Fin 3) :
    information ref p i j=(∫ k,rawScore k (fromOrdered p) i*rawScore k (fromOrdered p) j ∂BNBinomOrdered.law p)-
      meanRaw p i*meanRaw p j := by
  have hi := raw_coord_memLp hp hκ hκ1 hq i
  have hj := raw_coord_memLp hp hκ hκ1 hq j
  unfold information
  simp_rw [score_eq_center href hp,PiLp.sub_apply]
  rw [covariance_sub_const_left,covariance_sub_const_right,covariance_eq_sub hi hj,
    meanRaw_coord hp hκ hκ1 hq i,meanRaw_coord hp hκ hκ1 hq j]
  · rfl
  · exact hj.integrable (by norm_num)
  · exact hi.integrable (by norm_num)

theorem mean_hessian {p : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    {ref : BNBinomOrdered.Parameter} (href : ref∈BNBinomOrdered.domain)
    {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1) (hq : fromOrdered p∈window ref κ) :
    (∫ k,hessian ref k (fromOrdered p) ∂BNBinomOrdered.law p)= -op (information ref p) := by
  rw [hessian_mean_raw hp href hκ hκ1 hq]
  apply ContinuousLinearMap.ext
  intro v
  conv_lhs => rw [BNBinomLocal.axis_expansion v]
  conv_rhs => rw [BNBinomLocal.axis_expansion v]
  simp only [map_sum,map_smul]
  congr 1
  funext j
  congr 1
  ext i
  let ev : (E→L[ℝ]E)→L[ℝ]ℝ := (pr i).comp (ContinuousLinearMap.apply ℝ E (axis j))
  change ev (outer (meanRaw p)-(∫ k,outer (rawScore k (fromOrdered p)) ∂BNBinomOrdered.law p))=_
  rw [map_sub,← ev.integral_comp_comm (outer_integrable hp hκ hκ1 hq)]
  have he (x : E) : ev (outer x)=x i*x j := by
    unfold ev outer
    simp [inner_axis,mul_comm]
  simp_rw [he]
  rw [show ((-op (information ref p)) (axis j)) i = -((op (information ref p)) (axis j)) i from rfl,
    show ((op (information ref p)) (axis j)) i = ((information ref p)*ᵥ(WithLp.ofLp (axis j))) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec,dotProduct,axis,covariance_raw hp href hκ hκ1 hq]

theorem truth_window {m a : ℝ} (hm : 0<m) (ha : 0<a) :
    ∃ κ : ℝ,0<κ ∧ κ≤1 ∧ fromOrdered (m,a,m)∈window (reference m a) κ := by
  let κ := min 1 (min (m/2) (m^2/2))
  have hκ : 0<κ := lt_min zero_lt_one (lt_min (by positivity) (by positivity))
  refine ⟨κ,hκ,min_le_left _ _,?_⟩
  have hmκ : κ≤m/2 := (min_le_right _ _).trans (min_le_left _ _)
  have hD : κ≤m^2/2 := (min_le_right _ _).trans (min_le_right _ _)
  unfold window fromOrdered reference
  simp
  refine ⟨by linarith,by linarith,by nlinarith,by linarith,by linarith,?_⟩
  nlinarith [mul_pos ha hm,sq_nonneg a]

theorem localLikelihood_exists {p ref : BNBinomOrdered.Parameter} (hp : p∈BNBinomOrdered.domain)
    (href : ref∈BNBinomOrdered.domain) {κ : ℝ} (hκ : 0<κ) (hκ1 : κ≤1)
    (hq : fromOrdered p∈window ref κ) :
    Nonempty (LocalLikelihood (ν:=BNBinomOrdered.law p)
      (⟨window ref κ,window_open ref κ,fromOrdered p,hq⟩ : InteriorPoint E)
      (logDensity ref) (score ref) (hessian ref)) := by
  obtain ⟨R,hR,hRsub⟩ := Metric.nhds_basis_closedBall.mem_iff.mp ((window_open ref κ).mem_nhds hq)
  let K := Metric.closedBall (fromOrdered p) R
  let N (q : E) := (Z ref q)⁻¹ • Zhess ref q-(Z ref q)⁻¹^2 • outer (Zscore ref q)
  have hN (q : E) : N q= -hessian ref 0 q := by
    simp [N,hessian,rawHessian]
  have hNc : ContinuousOn N K := by
    have H := (hessian_continuousOn href hκ hκ1 0).mono hRsub
    exact (H.neg).congr (fun q _ ↦ hN q)
  obtain ⟨C₀,hC⟩ := (isCompact_closedBall (fromOrdered p) R).exists_bound_of_continuousOn hNc
  let env (k : ℕ) := D κ k+C₀
  refine ⟨⟨R,hR,hRsub,fun k q hq' ↦ log_deriv href hκ hκ1 (hRsub hq') k,
    fun k q hq' ↦ score_deriv href hκ hκ1 (hRsub hq') k,
    fun k ↦ (hessian_continuousOn href hκ hκ1 k).mono hRsub,fun _ _ ↦ Measurable.of_discrete,
    env,(D_integrable hp κ).add (integrable_const _),?_⟩⟩
  intro k q hq'
  change ‖rawHessian k q-N q‖≤_
  exact (norm_sub_le _ _).trans (add_le_add (raw_window_bounds hκ hκ1 (hRsub hq') k).2 (hC q hq'))

#print axioms scoreMoments
#print axioms mean_hessian
#print axioms localLikelihood_exists
end Asymptotics.Disc2BNBinomAffine
end
