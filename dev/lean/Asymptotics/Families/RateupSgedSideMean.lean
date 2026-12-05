module

public import Asymptotics.Families.SgedFixedShapeMean
public import Asymptotics.Families.SgedSubcriticalRate
public import Asymptotics.Families.CuspCriticalFamilies
import all Asymptotics.Families.CuspCriticalRateTools
import all Asymptotics.Families.CuspCriticalFamilies
import all Asymptotics.Families.SgedHalfPath
import all Asymptotics.Families.SgedHalfPowerMoments
import Mathlib.MeasureTheory.Integral.Prod

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal Matrix

namespace Asymptotics.RateupSgedSideMean
open SgedSubunit
open SgedKernel (Parameter law)

private theorem path_integral_abs_le {T X : Type*} [MeasurableSpace T] [MeasurableSpace X]
    {μ : Measure T} {ν : Measure X} [IsProbabilityMeasure μ] [IsProbabilityMeasure ν]
    (g : T → X → ℝ) (hm : Measurable (Function.uncurry g)) {C : ℝ} (hC : 0≤C)
    (hI : ∀ᵐ t ∂μ, Integrable (g t) ν)
    (hbound : ∀ᵐ t ∂μ, (∫ x,|g t x| ∂ν)≤C) :
    (∫ x,|∫ t,g t x ∂μ| ∂ν)≤C := by
  let G : T × X → ℝ := fun z ↦ |g z.1 z.2|
  have hG : Measurable G := continuous_abs.measurable.comp hm
  have hi : Integrable G (μ.prod ν) := by
    apply (integrable_prod_iff hG.aestronglyMeasurable).mpr
    refine ⟨hI.mono fun t ht ↦ ht.abs,?_⟩
    apply (integrable_const C).mono' (hG.norm.aestronglyMeasurable.integral_prod_right')
    filter_upwards [hbound] with t ht
    simp only [G,Real.norm_eq_abs,abs_abs,abs_of_nonneg (integral_nonneg fun x ↦ abs_nonneg _)]
    exact ht
  have hJ : ∀ᵐ x ∂ν, |∫ t,g t x ∂μ|≤∫ t,G (t,x) ∂μ :=
    ae_of_all _ fun x ↦ abs_integral_le_integral_abs
  have hm' : AEStronglyMeasurable (fun x ↦ |∫ t,g t x ∂μ|) ν :=
    continuous_abs.comp_aestronglyMeasurable ((hm.aestronglyMeasurable (μ:=μ.prod ν)).prod_swap.integral_prod_right')
  have hi' : Integrable (fun x ↦ |∫ t,g t x ∂μ|) ν := by
    apply hi.integral_prod_right.mono' hm'
    filter_upwards [hJ] with x hx
    simpa [Real.norm_eq_abs,abs_abs] using hx
  calc
    _ ≤ ∫ x,∫ t,G (t,x) ∂μ ∂ν := integral_mono_ae hi' hi.integral_prod_right hJ
    _ = ∫ t,∫ x,G (t,x) ∂ν ∂μ := (integral_integral_swap hi).symm
    _ ≤ ∫ _ : T,C ∂μ := integral_mono_ae hi.integral_prod_left (integrable_const _) hbound
    _ = C := by simp

/-- The side derivative has finite first moment for every positive
shape, even when its second moment diverges. -/
theorem sideScore_integrable {p : Parameter} (hp : p∈domain) (left : Bool) :
    Integrable (sideScore p left) (law p) :=
  (halfPower_integrable hp left (by linarith [hp.1] : -1<p.1-1)).const_mul _

theorem sideScore_abs_mean {p : Parameter} (hp : p∈domain) (left : Bool) :
    (∫ x,|sideScore p left x| ∂law p)=p.1/(SgedKernel.width p*Gamma (1/p.1)) := by
  have hnon (x : ℝ) : 0≤halfPower p left (p.1-1) x := by
    exact halfPower_nonneg p hp left _ x
  cases left
  · have he (x : ℝ) : |sideScore p false x|=sideScore p false x := by
      apply abs_of_nonneg
      unfold sideScore
      simp only [Bool.false_eq_true,ite_false]
      exact mul_nonneg (div_nonneg hp.1.le hp.2.2.le) (hnon x)
    simp_rw [he]
    simpa using sideScore_mean hp false
  · have he (x : ℝ) : |sideScore p true x|= -sideScore p true x := by
      apply abs_of_nonpos
      unfold sideScore
      simp only [ite_true]
      exact mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (div_nonneg hp.1.le hp.2.1.le)) (hnon x)
    simp_rw [he,integral_neg,sideScore_mean hp true]
    simp [neg_div]

/-- Uniform L1 control of the expected side shift. This is the cross
term between the fast join and the ordinary side widths. -/
theorem halfDelta_mean_lipschitz {p : Parameter} (hp : p∈domain) (hv : p.1≤1) (left : Bool) :
    ∃ R>0, ∃ C>0, ∀ h : ℝ, |h|≤R →
      |∫ x,halfDelta p left h x ∂law p|≤C*|h| := by
  let := probability hp
  let A := p.1/(SgedKernel.width p*Gamma (1/p.1))
  have hA : 0<A := div_pos hp.1 (mul_pos (width_pos hp) (Gamma_pos_of_pos (one_div_pos.mpr hp.1)))
  obtain ⟨d,hd,hh⟩ := Metric.mem_nhds_iff.mp ((shiftBound_continuousAt hp).eventually
    (Iio_mem_nhds one_pos))
  refine ⟨d/2,half_pos hd,exp 1*A,mul_pos (exp_pos _) hA,?_⟩
  intro h hh'
  by_cases h0 : h=0
  · subst h
    simp [halfDelta]
  let g (t x : ℝ) := sideScore (shift p (p.2.1+t*h)) left x
  have hm : Measurable (Function.uncurry g) := by
    have H : Measurable (fun z : ℝ × ℝ ↦ (p.2.1+z.1*h,z.2)) := by fun_prop
    exact (sideScore_joint_measurable p left).comp H
  have hi (t : ℝ) : Integrable (g t) (law p) := by
    let q := shift p (p.2.1+t*h)
    have H := sideScore_integrable (shift_mem hp (p.2.1+t*h)) left
    have H' : Integrable (g t) (ENNReal.ofReal (exp (shiftBound p (p.2.1+t*h))) • law q) :=
      (integrable_smul_measure (by simp [exp_pos]) ENNReal.ofReal_ne_top).mpr H
    exact H'.mono_measure (law_shift_le hp hv _)
  have hbound (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : (∫ x,|g t x| ∂law p)≤exp 1*A := by
    let q := shift p (p.2.1+t*h)
    let B := exp (shiftBound p (p.2.1+t*h))
    have hB : 0<B := exp_pos _
    have hI : Integrable (fun x ↦ |g t x|) (ENNReal.ofReal B • law q) :=
      (integrable_smul_measure (by simp [hB]) ENNReal.ofReal_ne_top).mpr
        (sideScore_integrable (shift_mem hp _) left).abs
    have H := integral_mono_measure (law_shift_le hp hv _) (ae_of_all _ fun x ↦ abs_nonneg (g t x)) hI
    have hnorm : (∫ x,|g t x| ∂law q)=A := sideScore_abs_mean (shift_mem hp _) left
    rw [integral_smul_measure,ENNReal.toReal_ofReal hB.le,smul_eq_mul,hnorm] at H
    have hdist : p.2.1+t*h∈Metric.ball p.2.1 d := by
      rw [Metric.mem_ball,Real.dist_eq,add_sub_cancel_left,abs_mul,abs_of_nonneg ht.1]
      exact (mul_le_of_le_one_left (abs_nonneg h) ht.2).trans_lt (hh'.trans_lt (by linarith))
    exact H.trans (mul_le_mul_of_nonneg_right (exp_le_exp.mpr (hh hdist).le) hA.le)
  have H := path_integral_abs_le (μ:=Chaining.unitPath) g hm (by positivity : 0≤exp 1*A)
    (ae_of_all _ hi) ((ae_restrict_mem measurableSet_Icc).mono hbound)
  have he (x : ℝ) : (∫ t,g t x ∂Chaining.unitPath)=halfDelta p left h x/h := by
    have H := half_path hp left x p.2.1 h h0
    rw [integral_sub] at H
    · simp only [integral_const,probReal_univ,one_smul] at H
      change (∫ t,g t x ∂Chaining.unitPath)-sideScore p left x=halfDelta p left h x/h-sideScore p left x at H
      linarith
    · unfold Chaining.unitPath
      change IntegrableOn (fun u ↦ sideScore (shift p (p.2.1+u*h)) left x) (Icc (0:ℝ) 1) volume
      rw [← intervalIntegrable_iff_integrableOn_Icc_of_le (by norm_num : (0:ℝ)≤1) (by finiteness)]
      have h' := (sideScore_intervalIntegrable hp left x p.2.1 (p.2.1+h)).comp_add_left p.2.1
      simp only [sub_self,add_sub_cancel_left] at h'
      have h'' := h'.comp_mul_left (c := h) (by finiteness) (by finiteness)
      simpa [mul_comm,div_self h0] using h''
    · exact integrable_const _
  simp_rw [he,abs_div,integral_div] at H
  have H' := (div_le_iff₀ (abs_pos.mpr h0)).mp H
  exact abs_integral_le_integral_abs.trans H'

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ) (n:=Fin 3)

/-- Strict curvature in the two side-power coordinates, uniformly
separate from the fast join coordinate. -/
theorem normalizer_width_curvature {p : Parameter} (hp : p∈domain) (h : V) :
    ⟪op (normHessian p) h,h⟫ ≤
      -(min (leftFraction p) (rightFraction p)/p.1)*(h 1^2+h 2^2) := by
  let a := leftFraction p
  let b := rightFraction p
  let v := p.1
  have ha : 0<a := div_pos hp.2.1 (width_pos hp)
  have hb : 0<b := div_pos hp.2.2 (width_pos hp)
  have hv : 0<v := hp.1
  have hab : a+b=1 := by
    unfold a b leftFraction rightFraction SgedKernel.width
    field_simp [show p.2.2.1+p.2.2.2≠0 from (add_pos hp.2.1 hp.2.2).ne']
  have hsq : (a*h 1+b*h 2)^2≤a*(h 1)^2+b*(h 2)^2 := by
    have H : a*(h 1)^2+b*(h 2)^2-(a*h 1+b*h 2)^2=a*b*(h 1-h 2)^2 := by
      have he : a*(h 1)^2+b*(h 2)^2-(a*h 1+b*h 2)^2-
          a*b*(h 1-h 2)^2=(1-(a+b))*(a*h 1^2+b*h 2^2) := by ring
      rw [hab,sub_self,zero_mul] at he
      linarith
    linarith [mul_nonneg (mul_nonneg ha.le hb.le) (sq_nonneg (h 1-h 2))]
  have H : ⟪op (normHessian p) h,h⟫ =
      (a*h 1+b*h 2)^2/v^2-(1/v+1)/v*(a*h 1^2+b*h 2^2) := by
    simp [Matrix.inner_toEuclideanCLM,real_inner_comm,Matrix.ofLp_toEuclideanCLM,
      Matrix.mulVec,dotProduct,normHessian,Fin.sum_univ_three,a,b,v]
    ring
  rw [H]
  have hc : min a b*(h 1^2+h 2^2)≤a*h 1^2+b*h 2^2 := by
    nlinarith only [mul_le_mul_of_nonneg_right (min_le_left a b) (sq_nonneg (h 1)),
      mul_le_mul_of_nonneg_right (min_le_right a b) (sq_nonneg (h 2))]
  calc
    _ ≤ (a*h 1^2+b*h 2^2)/v^2-(1/v+1)/v*(a*h 1^2+b*h 2^2) :=
      sub_le_sub_right (div_le_div_of_nonneg_right hsq (sq_nonneg _)) _
    _ = -(a*h 1^2+b*h 2^2)/v := by field_simp [hv.ne']; ring
    _ ≤ _ := by
      have hh := div_le_div_of_nonneg_right hc hv.le
      change -(a*h 1^2+b*h 2^2)/v ≤ -(min a b/v)*(h 1^2+h 2^2)
      rw [neg_div]
      rw [show -(min a b/v)*(h 1^2+h 2^2)= -(min a b*(h 1^2+h 2^2)/v) by ring]
      exact neg_le_neg hh

/-- Width-only Taylor bound, with the nuisance quadratic expressed
in the actual side-power errors and no contribution from the join. -/
theorem normalizer_width_drift {p : Parameter} (hp : p∈domain) :
    ∃ c>0, ∃ δ>0, ∀ h : V, sqrt (h 1^2+h 2^2)<δ →
      normalizerResidual p h ≤ -c*(h 1^2+h 2^2) := by
  let c := min (leftFraction p) (rightFraction p)/(4*p.1)
  have hc : 0<c := div_pos (lt_min (div_pos hp.2.1 (width_pos hp)) (div_pos hp.2.2 (width_pos hp)))
    (mul_pos (by norm_num) hp.1)
  obtain ⟨δ,hδ,hq⟩ := fixedNormalizer_quadratic hp c hc
  refine ⟨c,hc,δ,hδ,fun h hh ↦ ?_⟩
  let u : V := WithLp.toLp 2 ![0,h 1,h 2]
  have hu : ‖u‖ = sqrt (h 1^2+h 2^2) := by
    rw [EuclideanSpace.norm_eq]
    simp [u,Fin.sum_univ_three,Real.norm_eq_abs,sq_abs]
  have hR : normalizerResidual p h=normalizerResidual p u := by
    unfold normalizerResidual fixedNormalizer fixedWidth
    rw [normalizerGradient_inner,normalizerGradient_inner]
    simp [u]
  have H := hq u (by rwa [hu])
  have H' := normalizer_width_curvature hp u
  have hsq : ‖u‖^2=h 1^2+h 2^2 := by rw [hu,sq_sqrt (by positivity)]
  change |normalizerResidual p u-⟪op (normHessian p) u,u⟫/2|≤c*‖u‖^2 at H
  rw [hsq] at H
  change ⟪op (normHessian p) u,u⟫ ≤
    -(min (leftFraction p) (rightFraction p)/p.1)*(h 1^2+h 2^2) at H'
  have he : min (leftFraction p) (rightFraction p)/p.1=4*c := by unfold c; ring
  rw [he] at H'
  rw [hR]
  linarith [(abs_le.mp H).2,H']

/-- Exact decomposition of the full fixed-shape log contrast.
Unlike the regular score decomposition this uses no L² join score. -/
theorem fixed_cusp_contrast_eq (p : Parameter) (h : V) (x : ℝ) :
    fixedCriterion p x (fixedTruth p+h)-fixedCriterion p x (fixedTruth p) =
      normalizerResidual p h+halfDelta p true (h 0) x+halfDelta p false (h 0) x+
      h 1*halfRateScore p true x+h 2*halfRateScore p false x+
      h 1*halfDelta p true (h 0) x+h 2*halfDelta p false (h 0) x := by
  unfold fixedCriterion normalizerResidual halfDelta
  rw [normalizerGradient_inner]
  simp only [PiLp.add_apply,show fixedTruth p 0=p.2.1 from rfl,
    show fixedTruth p 1=(1:ℝ) from rfl,show fixedTruth p 2=(1:ℝ) from rfl,one_mul]
  unfold halfRateScore halfCriterion
  simp only [ite_true,Bool.false_eq_true,ite_false,shift_self]
  ring

theorem fixed_cusp_mean_eq {p : Parameter} (hp : p∈domain) (hv : p.1≤1) (h : V) :
    (∫ x,fixedCriterion p x (fixedTruth p+h)-fixedCriterion p x (fixedTruth p) ∂law p)=
      normalizerResidual p h+
      (∫ x,SgedKernel.logDensity x (shift p (p.2.1+h 0))-SgedKernel.logDensity x p ∂law p)+
      h 1*(∫ x,halfDelta p true (h 0) x ∂law p)+
      h 2*(∫ x,halfDelta p false (h 0) x ∂law p) := by
  let := probability hp
  let A := halfDelta p true (h 0)
  let B := halfDelta p false (h 0)
  let S := halfRateScore p true
  let T := halfRateScore p false
  have hA := halfDelta_integrable hp hv true (h 0)
  have hB := halfDelta_integrable hp hv false (h 0)
  have hS := (halfRateScore_memLp hp true).integrable (by norm_num)
  have hT := (halfRateScore_memLp hp false).integrable (by norm_num)
  simp_rw [fixed_cusp_contrast_eq]
  have he : (fun x ↦ normalizerResidual p h+A x+B x+h 1*S x+h 2*T x+h 1*A x+h 2*B x) =
      (fun x ↦ normalizerResidual p h)+(A+B)+(fun x ↦ h 1*S x)+(fun x ↦ h 2*T x)+
      (fun x ↦ h 1*A x)+(fun x ↦ h 2*B x) := by funext x; simp; ring
  change (∫ x,normalizerResidual p h+A x+B x+h 1*S x+h 2*T x+h 1*A x+h 2*B x ∂law p)=_
  rw [he]
  rw [integral_add' (((((integrable_const _).add (hA.add hB)).add (hS.const_mul _)).add (hT.const_mul _)).add (hA.const_mul _))
    (hB.const_mul _),
    integral_add' ((((integrable_const _).add (hA.add hB)).add (hS.const_mul _)).add (hT.const_mul _)) (hA.const_mul _),
    integral_add' (((integrable_const _).add (hA.add hB)).add (hS.const_mul _)) (hT.const_mul _),
    integral_add' ((integrable_const _).add (hA.add hB)) (hS.const_mul _),
    integral_add' (integrable_const _) (hA.add hB)]
  simp only [integral_const_mul,integral_const,probReal_univ,one_smul,S,T,halfRateScore_mean hp,
    mul_zero,add_zero,A,B]
  congr 3
  apply integral_congr_ae
  exact ae_of_all _ fun x ↦ delta_sum hp (h 0) x

/-- An anisotropic population margin combines the scalar cusp drift
with the strongly concave width normalizer. The cross terms are only
L1 in the translation, hence are absorbed by the faster cusp gauge. -/
theorem fixed_cusp_drift_of_gauge {p : Parameter} (hp : p∈domain) (hv : p.1≤1)
    (g : ℝ→ℝ) (hg : ∀ t, 0≤t → t≤1 → 0≤g t)
    (hfast : ∀ ε>0, ∃ r>0, ∀ t : ℝ, 0≤t → t≤r → t^2≤ε*g t)
    (hjoin : ∃ c>0, ∃ r>0, ∀ h : ℝ, |h|≤r →
      (∫ x,SgedKernel.logDensity x (shift p (p.2.1+h))-SgedKernel.logDensity x p ∂law p)≤-c*g |h|) :
    ∃ c>0, ∃ r>0, ∀ h : V, ‖h‖≤r →
      (∫ x,fixedCriterion p x (fixedTruth p+h)-fixedCriterion p x (fixedTruth p) ∂law p)≤
        -c*(g |h 0|+h 1^2+h 2^2) := by
  obtain ⟨a,ha,r1,hr1,hJ⟩ := hjoin
  obtain ⟨b,hb,r2,hr2,hN⟩ := normalizer_width_drift hp
  obtain ⟨r3,hr3,K1,hK1,hL⟩ := halfDelta_mean_lipschitz hp hv true
  obtain ⟨r4,hr4,K2,hK2,hR⟩ := halfDelta_mean_lipschitz hp hv false
  let K := K1+K2
  have hK : 0<K := add_pos hK1 hK2
  obtain ⟨r5,hr5,hF⟩ := hfast (a*b/(4*K^2)) (by positivity)
  let r := min 1 (min r1 (min (r2/2) (min r3 (min r4 r5))))
  have hr : 0<r := lt_min one_pos (lt_min hr1 (lt_min (half_pos hr2) (lt_min hr3 (lt_min hr4 hr5))))
  refine ⟨min (a/2) (b/2),lt_min (half_pos ha) (half_pos hb),r,hr,fun h hh ↦ ?_⟩
  have h0 : |h 0|≤r := (by simpa [Real.norm_eq_abs] using PiLp.norm_apply_le h 0 : |h 0|≤‖h‖).trans hh
  have h1 : |h 1|≤r := (by simpa [Real.norm_eq_abs] using PiLp.norm_apply_le h 1 : |h 1|≤‖h‖).trans hh
  have h2 : |h 2|≤r := (by simpa [Real.norm_eq_abs] using PiLp.norm_apply_le h 2 : |h 2|≤‖h‖).trans hh
  have hr1' : r≤r1 := (min_le_right _ _).trans (min_le_left _ _)
  have hr2' : r≤r2/2 := (min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))
  have hr3' : r≤r3 := (min_le_right _ _).trans ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _)))
  have hr4' : r≤r4 := (min_le_right _ _).trans ((min_le_right _ _).trans ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_left _ _))))
  have hr5' : r≤r5 := (min_le_right _ _).trans ((min_le_right _ _).trans ((min_le_right _ _).trans ((min_le_right _ _).trans (min_le_right _ _))))
  have hW : sqrt (h 1^2+h 2^2)<r2 := by
    have H1 := pow_le_pow_left₀ (abs_nonneg _) (h1.trans hr2') 2
    have H2 := pow_le_pow_left₀ (abs_nonneg _) (h2.trans hr2') 2
    rw [sq_abs] at H1 H2
    apply (sqrt_lt' hr2).mpr
    nlinarith only [H1,H2,sq_pos_of_pos hr2]
  have hN' := hN h hW
  have hJ' := hJ (h 0) (h0.trans hr1')
  have hL' := hL (h 0) (h0.trans hr3')
  have hR' := hR (h 0) (h0.trans hr4')
  have hC1 : h 1*(∫ x,halfDelta p true (h 0) x ∂law p)≤K*|h 0| * |h 1| := by
    apply le_trans (le_abs_self _)
    rw [abs_mul]
    have H := mul_le_mul_of_nonneg_left hL' (abs_nonneg (h 1))
    have H' := mul_le_mul_of_nonneg_right (show K1≤K by dsimp [K];linarith) (abs_nonneg (h 0))
    exact H.trans (by nlinarith only [mul_le_mul_of_nonneg_left H' (abs_nonneg (h 1))])
  have hC2 : h 2*(∫ x,halfDelta p false (h 0) x ∂law p)≤K*|h 0| * |h 2| := by
    apply le_trans (le_abs_self _)
    rw [abs_mul]
    have H := mul_le_mul_of_nonneg_left hR' (abs_nonneg (h 2))
    have H' := mul_le_mul_of_nonneg_right (show K2≤K by dsimp [K];linarith) (abs_nonneg (h 0))
    exact H.trans (by nlinarith only [mul_le_mul_of_nonneg_left H' (abs_nonneg (h 2))])
  have hslow := hF |h 0| (abs_nonneg _) (h0.trans hr5')
  have hY (z : ℝ) : K*|h 0| * |z|≤b/2*z^2+K^2/(2*b)*(h 0)^2 := by
    have H := sq_nonneg (b*|z|-K*|h 0|)
    have H' : 0≤(b*|z|-K*|h 0|)^2 := sq_nonneg _
    apply (le_of_mul_le_mul_right ?_ hb)
    rw [show (b/2*z^2+K^2/(2*b)*h 0^2)*b=b^2*z^2/2+K^2*h 0^2/2 by field_simp [hb.ne']]
    nlinarith only [H',sq_abs z,sq_abs (h 0)]
  have hcross : K^2/b*(h 0)^2≤a/2*g |h 0| := by
    rw [sq_abs] at hslow
    have H := mul_le_mul_of_nonneg_left hslow (by positivity : 0≤K^2/b)
    have he : K^2/b*(a*b/(4*K^2)*g |h 0|)=a/4*g |h 0| := by field_simp [hb.ne',hK.ne']
    rw [he] at H
    have hg0 := hg |h 0| (abs_nonneg _) (h0.trans (min_le_left _ _))
    nlinarith only [H,mul_nonneg ha.le hg0]
  rw [fixed_cusp_mean_eq hp hv]
  have H1 := hY (h 1)
  have H2 := hY (h 2)
  have H3 := mul_le_mul_of_nonneg_right (min_le_left (a/2) (b/2))
    (hg |h 0| (abs_nonneg _) (h0.trans (min_le_left _ _)))
  have H4 := mul_le_mul_of_nonneg_right (min_le_right (a/2) (b/2)) (show 0≤h 1^2+h 2^2 by positivity)
  have he : K^2/b*(h 0)^2=2*(K^2/(2*b)*(h 0)^2) := by field_simp [hb.ne']
  nlinarith only [hN',hJ',hC1,hC2,H1,H2,hcross,H3,H4,he]

theorem fixed_subcritical_drift {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) :
    ∃ c>0, ∃ r>0, ∀ h : V, ‖h‖≤r →
      (∫ x,fixedCriterion p x (fixedTruth p+h)-fixedCriterion p x (fixedTruth p) ∂law p)≤
        -c*(|h 0|^(2*p.1+1)+h 1^2+h 2^2) := by
  apply fixed_cusp_drift_of_gauge hp (by linarith) (fun t ↦ t^(2*p.1+1))
    (fun t h _ ↦ rpow_nonneg h _) ?_ ?_
  · intro ε hε
    let q := 1-2*p.1
    have hq : 0<q := by dsimp [q]; linarith
    refine ⟨ε^q⁻¹,rpow_pos_of_pos hε _,fun t ht htle ↦ ?_⟩
    by_cases ht0 : t=0
    · subst t
      simp [zero_rpow (by linarith [hp.1] : 2*p.1+1≠0)]
    have hT := rpow_le_rpow ht htle hq.le
    rw [rpow_inv_rpow hε.le hq.ne'] at hT
    calc
      t^2 = t^q*t^(2*p.1+1) := by rw [← rpow_add (lt_of_le_of_ne ht (Ne.symm ht0)),
        show q+(2*p.1+1)=2 by unfold q;ring]; norm_num
      _ ≤ _ := mul_le_mul_of_nonneg_right hT (rpow_nonneg ht _)
  · obtain ⟨c,hc,r,hr,H⟩ := join_cusp_drift hp
    exact ⟨c,hc,r,hr,fun h hh ↦ by simpa [shift,add_sub_cancel_left] using H (p.2.1+h) (by simpa using hh)⟩

theorem critical_join_population_drift {p : Parameter} (hp : p∈domain) (hv : p.1=1/2) :
    ∃ c>0, ∃ r>0, ∀ h : ℝ, |h|≤r →
      (∫ x,SgedKernel.logDensity x (shift p (p.2.1+h))-SgedKernel.logDensity x p ∂law p)≤
        -c*Cusp.criticalGauge |h| := by
  let := probability hp
  obtain ⟨d₁,hd₁,h₁⟩ := critical_join_lower hp hv
  obtain ⟨d₂,hd₂,h₂⟩ := critical_join_lower_right hp hv
  let c₁ := SgedKernel.density p p.2.1/(18*p.2.2.2)
  let c₂ := SgedKernel.density p p.2.1/(18*p.2.2.1)
  have hc₁ : 0<c₁ := div_pos (SgedKernel.density_pos p _) (mul_pos (by norm_num) hp.2.2)
  have hc₂ : 0<c₂ := div_pos (SgedKernel.density_pos p _) (mul_pos (by norm_num) hp.2.1)
  let c := min c₁ c₂
  have hc : 0<c := lt_min hc₁ hc₂
  let ℓ (x t : ℝ) := SgedKernel.logDensity x (shift p t)
  have hlo := Cusp.both_log_windows hd₁ hd₂ hc₁ hc₂
    (fun t ↦ ∫ x,(ℓ x t-SgedKernel.logDensity x p)^2 ∂law p) h₁ h₂
  obtain ⟨d,hd,hdd,hwin⟩ := Cusp.log_window_dominates_gauge (lt_min hd₁ hd₂)
  obtain ⟨e,he,hsmall⟩ := Cusp.small_contrast_mean (ν:=law p)
  have hC := shiftBound_continuousAt hp
  obtain ⟨r,hr,hR⟩ := Metric.mem_nhds_iff.mp (hC.eventually (Iio_mem_nhds he))
  let R := min d (r/2)
  refine ⟨c/8,by positivity,R,lt_min hd (half_pos hr),fun h hh ↦ ?_⟩
  by_cases h0 : h=0
  · subst h
    simp [shift_self,Cusp.criticalGauge_zero]
  have hB : shiftBound p (p.2.1+h)<e := hR (by
    rw [Metric.mem_ball,Real.dist_eq,add_sub_cancel_left]
    exact (hh.trans (min_le_right _ _)).trans_lt (by linarith))
  let D := fun x ↦ ℓ x (p.2.1+h)-SgedKernel.logDensity x p
  have h2 : MemLp D 2 (law p) := MemLp.of_bound
    ((SgedKernel.logDensity_measurable _).sub (SgedKernel.logDensity_measurable _)).aestronglyMeasurable
    (shiftBound p (p.2.1+h)) (ae_of_all _ fun x ↦ by
      simpa [D,ℓ,Real.norm_eq_abs] using contrast_bound hp (by linarith) (p.2.1+h) x)
  have H := hsmall D h2 (fun x ↦ (contrast_bound hp (by linarith) (p.2.1+h) x).trans_lt hB)
    (Cusp.exp_contrast_normalized (SgedKernel.logDensity_measurable p) (integral_density (shift_mem hp (p.2.1+h))))
  have hL := hlo (p.2.1+h) (by simpa using abs_pos.mpr h0)
    (by simpa using hh.trans ((min_le_left _ _).trans (hdd.trans (min_le_left _ _))))
  have hW := hwin |h| (abs_pos.mpr h0) (hh.trans (min_le_left _ _))
  simp only [add_sub_cancel_left] at hL
  have hCL := mul_le_mul_of_nonneg_left hW hc.le
  change (∫ x,D x ∂law p)≤-(c/8)*Cusp.criticalGauge |h|
  nlinarith only [H,hL,hCL]

theorem fixed_critical_drift {p : Parameter} (hp : p∈domain) (hv : p.1=1/2) :
    ∃ c>0, ∃ r>0, ∀ h : V, ‖h‖≤r →
      (∫ x,fixedCriterion p x (fixedTruth p+h)-fixedCriterion p x (fixedTruth p) ∂law p)≤
        -c*(Cusp.criticalGauge |h 0|+h 1^2+h 2^2) := by
  apply fixed_cusp_drift_of_gauge hp (by linarith) Cusp.criticalGauge ?_ ?_
    (critical_join_population_drift hp hv)
  · intro t ht ht1
    by_cases h : t=0
    · simp [h,Cusp.criticalGauge_zero]
    · exact (Cusp.criticalGauge_pos (lt_of_le_of_ne ht (Ne.symm h)) ht1).le
  · intro ε hε
    refine ⟨exp (1-ε⁻¹),exp_pos _,fun t ht htle ↦ ?_⟩
    by_cases ht0 : t=0
    · simp [ht0,Cusp.criticalGauge_zero]
    have hlog := log_le_log (lt_of_le_of_ne ht (Ne.symm ht0)) htle
    rw [log_exp] at hlog
    have hB : 1≤ε*(1-log t) := by
      have H := mul_le_mul_of_nonneg_left hlog hε.le
      rw [mul_sub,mul_inv_cancel₀ hε.ne'] at H
      linarith
    unfold Cusp.criticalGauge
    nlinarith only [mul_le_mul_of_nonneg_right hB (sq_nonneg t)]

end Asymptotics.RateupSgedSideMean
end
