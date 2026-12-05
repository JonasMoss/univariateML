module

public import Asymptotics.Families.TwoPieceStudentMoments
import Mathlib.Analysis.Calculus.FDeriv.Measurable
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.Calculus

set_option linter.style.header false

/-! # Information identity with an almost-everywhere Hessian -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.TwoPieceStudentRegular

open StudentSmallDf (weight weighted_kernel_integrable weight_continuous weight_one)
noncomputable def safe (p q : V) : V :=
  WithLp.toLp 2 ![q 0,max (q 1) (p 1/2),max (q 2) (p 2/2),max (q 3) ((p 3+2)/2)]

theorem safe_continuous (p : V) : Continuous (safe p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact PiLp.continuous_apply 2 _ 0
  · exact (PiLp.continuous_apply 2 _ 1).max continuous_const
  · exact (PiLp.continuous_apply 2 _ 2).max continuous_const
  · exact (PiLp.continuous_apply 2 _ 3).max continuous_const

theorem safe_mem {p : V} (hp : p∈domain) (q : V) : safe p q∈domain :=
  ⟨(_root_.half_pos hp.1).trans_le (le_max_right _ _), (_root_.half_pos hp.2.1).trans_le (le_max_right _ _),
    (show 2<(p 3+2)/2 by linarith [hp.2.2]).trans_le (le_max_right _ _)⟩

theorem safe_eventually {p : V} (hp : p∈domain) : safe p =ᶠ[𝓝 p] id := by
  have h1 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 1).continuousAt.eventually
    (Ioi_mem_nhds (show p 1/2<p 1 by linarith [hp.1]))
  have h2 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 2).continuousAt.eventually
    (Ioi_mem_nhds (show p 2/2<p 2 by linarith [hp.2.1]))
  have h3 := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3).continuousAt.eventually
    (Ioi_mem_nhds (show (p 3+2)/2<p 3 by linarith [hp.2.2]))
  filter_upwards [h1,h2,h3] with q hq1 hq2 hq3
  ext i; fin_cases i
  · rfl
  · exact max_eq_left (le_of_lt hq1)
  · exact max_eq_left (le_of_lt hq2)
  · exact max_eq_left (le_of_lt hq3)

theorem hessian_measurable {p : V} (hp : p∈domain) : Measurable (fun x ↦ hessian x p) := by
  have hc : Continuous (Function.uncurry (fun x q ↦ gradient x (safe p q))) := by
    rw [← continuousOn_univ]
    have hmap : Continuous (fun q : ℝ×V ↦ (q.1,safe p q.2)) :=
      continuous_fst.prodMk ((safe_continuous p).comp continuous_snd)
    have hm : MapsTo (fun q : ℝ×V ↦ (q.1,safe p q.2)) univ (univ ×ˢ domain) :=
      fun q _ ↦ ⟨mem_univ _,safe_mem hp _⟩
    have hh : ContinuousOn ((fun q : ℝ×V ↦ gradient q.1 q.2) ∘
        (fun q : ℝ×V ↦ (q.1,safe p q.2))) univ :=
      ContinuousOn.comp gradient_joint hmap.continuousOn hm
    exact hh
  have hm : Measurable (fun x : ℝ ↦ fderiv ℝ (fun q : V ↦ gradient x (safe p q)) p) :=
    (measurable_fderiv_with_param ℝ hc).comp (measurable_id.prodMk (measurable_const (a:=p)))
  have heq : (fun x : ℝ ↦ hessian x p) = (fun x : ℝ ↦ fderiv ℝ (fun q : V ↦ gradient x (safe p q)) p) := by
    funext x
    have he := safe_eventually hp
    have he' : (fun q ↦ gradient x (safe p q)) =ᶠ[𝓝 p] gradient x := by
      filter_upwards [he] with q hq
      rw [hq]; rfl
    exact (he'.fderiv_eq).symm
  rw [heq]; exact hm

theorem ae_off_join {p : V} (hp : p∈domain) {μ : Measure ℝ}
    (hn : ∀ x : ℝ, μ {x}=0) :
    ∀ᵐ x ∂μ, x≠chart p 0 := by
  rw [ae_iff]
  simpa using hn (chart p 0)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 4)

noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (gradient x p)).smulRight (gradient x p)

private theorem rankOne_measurable {p : V} (hp : p∈domain) : Measurable (fun x ↦ rankOne x p) := by
  have hc := gradient_continuous hp
  apply Continuous.measurable
  exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
    ((innerSL ℝ).continuous.comp hc)).clm_apply hc

private theorem norm_rankOne (x : ℝ) (p : V) :
    ‖rankOne x p‖ = ‖gradient x p‖^2 := by
  rw [rankOne,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,pow_two]

theorem rankOne_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ rankOne x p) (law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  apply ((weight_integrable hp hC (b:=2*b) hab (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul (B^2)).mono'
    (rankOne_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  rw [norm_rankOne]
  have h := pow_le_pow_left₀ (norm_nonneg _) (hE x p (Metric.mem_closedBall_self hr.le)) 2
  convert h using 1
  rw [mul_pow,weight_sq]

theorem hessian_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ hessian x p) (law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  apply ((weight_integrable hp hC (b:=b) (by linarith) (fun x ↦ hD x p (Metric.mem_closedBall_self hr.le))).const_mul B).mono'
    (hessian_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  apply norm_fderiv_le_of_lip' ℝ (by positivity [show 0≤weight b x from Real.rpow_nonneg (by positivity) _] : 0≤B*weight b x)
  filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
  exact hL x q p hq (Metric.mem_closedBall_self hr.le)

theorem integral_rankOne_eq {p : V} (hp : p ∈ domain) :
    (∫ x, rankOne x p ∂law p) = op (information p) := by
  ext v i
  rw [ContinuousLinearMap.integral_apply (rankOne_integrable hp) v]
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i
  have hi := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
  have he := pr.integral_comp_comm hi
  change (∫ x, rankOne x p v i ∂law p) = (∫ x, rankOne x p v ∂law p) i at he
  rw [← he]
  have hright : (op (information p) v) i = ∑ j : Fin 4, information p i j*v j := by
    rw [show (op (information p) v) i = ((information p)*ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    rfl
  rw [hright]
  have hleft (x : ℝ) : rankOne x p v i =
      ∑ j : Fin 4, (scoreCoord x p i*scoreCoord x p j)*v j := by
    simp [rankOne,ContinuousLinearMap.smulRight_apply,PiLp.inner_apply,
      Real.inner_apply,scoreCoord,smul_eq_mul,Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [hleft,information_entry hp]
  rw [integral_finsetSum]
  · exact Finset.sum_congr rfl fun j _ ↦ integral_mul_const _ _
  · intro j _
    exact ((scoreCoord_memLp hp i).integrable_mul (scoreCoord_memLp hp j)).mul_const _


theorem density_lip {p : V} {r C B a b : ℝ} (hr : 0<r)
    (hball : Metric.closedBall p r ⊆ domain) (hC : 0<C) (hB : 0<B)
    (hD : ∀ x q, q∈Metric.closedBall p r → density x q≤C*(1+x^2)^(-a))
    (hE : ∀ x q, q∈Metric.closedBall p r → ‖gradient x q‖≤B*weight b x)
    (x : ℝ) (q : V) (hq : q∈Metric.closedBall p r) :
    |density x q-density x p|≤C*B*(weight b x*(1+x^2)^(-a))*‖q-p‖ := by
  have hbound (t : V) (ht : t∈Metric.closedBall p r) :
      ‖density x t • innerSL ℝ (gradient x t)‖ ≤ C*B*(weight b x*(1+x^2)^(-a)) := by
    rw [norm_smul,Real.norm_of_nonneg (density_pos x t).le,innerSL_apply_norm]
    calc
      _ ≤ (C*(1+x^2)^(-a))*(B*weight b x) :=
        mul_le_mul (hD x t ht) (hE x t ht) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have h := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (fun t ht ↦ (density_deriv x (hball ht)).hasFDerivWithinAt)
    hbound (convex_closedBall p r) (Metric.mem_closedBall_self hr.le) hq
  simpa [Real.norm_eq_abs] using h

noncomputable def weightedScore (q : V) (x : ℝ) := density x q • gradient x q
noncomputable def weightedDeriv (q : V) (x : ℝ) :=
  density x q • (hessian x q + rankOne x q)

theorem weightedScore_measurable {q : V} (hq : q∈domain) : Measurable (weightedScore q) :=
  (density_continuous hq).measurable.smul (gradient_measurable hq)

theorem weightedDeriv_measurable {q : V} (hq : q∈domain) : Measurable (weightedDeriv q) :=
  (density_continuous hq).measurable.smul ((hessian_measurable hq).add (rankOne_measurable hq))

theorem weightedScore_deriv (x : ℝ) {p : V} (hp : p∈domain)
    (hx : x≠chart p 0) :
    HasFDerivAt (fun q ↦ weightedScore q x) (weightedDeriv p x) p := by
  have h := (density_deriv x hp).smul (gradient_deriv x hp hx)
  refine h.congr_fderiv ?_
  ext v
  simp [weightedDeriv,rankOne,ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,
    ContinuousLinearMap.smulRight_apply,smul_add,smul_smul]

theorem weightedScore_centered {p : V} (hp : p∈domain) : (∫ x,weightedScore p x)=0 := by
  have h := centered_score hp
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
  simpa [weightedScore,ENNReal.toReal_ofReal (density_pos _ p).le] using h

theorem weightedScore_integrable {p : V} (hp : p∈domain) : Integrable (weightedScore p) := by
  have hh := gradient_integrable hp
  rw [law,integrable_withDensity_iff_integrable_smul' (density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
  change Integrable (fun x ↦ density x p • gradient x p)
  simpa only [ENNReal.toReal_ofReal (density_pos _ p).le] using hh

theorem mean_hessian_rankOne {p : V} (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) := by
  obtain ⟨r,hr,hball,a,b,C,B,hC,hB,hb,hab,hD,hE,hL⟩ := joint_envelopes hp
  let K := Metric.closedBall p r
  have hpK : p∈K := Metric.mem_closedBall_self hr.le
  let E (x : ℝ) := C*(B+B^2)*(weight (2*b) x*(1+x^2)^(-a))
  have hEi : Integrable E := (weighted_kernel_integrable hab).const_mul _
  have hbound (x : ℝ) (q : V) (hq : q∈K) :
      ‖weightedScore q x-weightedScore p x‖≤E x*‖q-p‖ := by
    have he : weightedScore q x-weightedScore p x=
        (density x q-density x p) • gradient x q+
        density x p • (gradient x q-gradient x p) := by
      unfold weightedScore
      rw [sub_smul,smul_sub]; abel
    rw [he]
    refine (norm_add_le _ _).trans ?_
    rw [norm_smul,norm_smul,Real.norm_eq_abs,Real.norm_of_nonneg (density_pos x p).le]
    have h1 := mul_le_mul (density_lip hr hball hC hB hD hE x q hq)
      (hE x q hq) (norm_nonneg _) (by positivity [show 0≤weight b x from Real.rpow_nonneg (by positivity) _])
    have h2 := mul_le_mul (hD x p hpK) (hL x q p hq hpK) (norm_nonneg _) (by positivity)
    have hw : weight b x≤weight (2*b) x :=
      Real.rpow_le_rpow_of_exponent_le (by nlinarith [sq_nonneg x]) (by linarith)
    have h3 := mul_le_mul_of_nonneg_left hw
      (show 0≤C*B*(1+x^2)^(-a)*‖q-p‖ by positivity)
    have hh := weight_sq b x
    dsimp [E]
    calc
      _ ≤ C*B*((weight b x)*(1+x^2)^(-a))*‖q-p‖*(B*weight b x)+
          (C*(1+x^2)^(-a))*(B*weight b x*‖q-p‖) := add_le_add h1 h2
      _ = C*B^2*(weight (2*b) x*(1+x^2)^(-a))*‖q-p‖+
          C*B*(1+x^2)^(-a)*‖q-p‖*weight b x := by rw [← hh]; ring
      _ ≤ _ := by nlinarith only [h3]
  have hae := ae_off_join hp (μ := volume) (fun x ↦ measure_singleton x)
  obtain ⟨hi,hder⟩ := hasFDerivAt_integral_of_dominated_loc_of_lip'
    (F := weightedScore) (F' := weightedDeriv p) (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (fun q hq ↦ (weightedScore_measurable (hball hq)).aestronglyMeasurable)
    (weightedScore_integrable hp) (weightedDeriv_measurable hp).aestronglyMeasurable
    (ae_of_all _ hbound) hEi (hae.mono fun x hx ↦ weightedScore_deriv x hp hx)
  have hEq : (fun q ↦ ∫ x,weightedScore q x) =ᶠ[𝓝 p] fun _ ↦ (0:V) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact weightedScore_centered (hball hq)
  have hz := (hder.congr_of_eventuallyEq hEq.symm).unique (hasFDerivAt_const 0 p)
  have hh : (∫ x,hessian x p+rankOne x p ∂law p)=0 := by
    rw [law,integral_withDensity_eq_integral_toReal_smul (density_continuous hp).measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa [weightedDeriv,ENNReal.toReal_ofReal (density_pos _ p).le] using hz
  rw [integral_add (hessian_integrable hp) (rankOne_integrable hp)] at hh
  exact eq_neg_of_add_eq_zero_left hh

theorem mean_hessian {p : V} (hp : p∈domain) :
    (∫ x,hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]

theorem information_symmetric {p : V} (hp : p∈domain) (v w : V) :
    ⟪op (information p) v,w⟫_ℝ=⟪op (information p) w,v⟫_ℝ := by
  rw [← integral_rankOne_eq hp,ContinuousLinearMap.integral_apply (rankOne_integrable hp) v,
    ContinuousLinearMap.integral_apply (rankOne_integrable hp) w]
  have hv := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
  have hw := (ContinuousLinearMap.apply ℝ V w).integrable_comp (rankOne_integrable hp)
  change Integrable (fun x ↦ rankOne x p v) (law p) at hv
  change Integrable (fun x ↦ rankOne x p w) (law p) at hw
  rw [real_inner_comm w (∫ x,rankOne x p v ∂law p),real_inner_comm v (∫ x,rankOne x p w ∂law p)]
  change (innerSL ℝ w) (∫ x,rankOne x p v ∂law p) =
    (innerSL ℝ v) (∫ x,rankOne x p w ∂law p)
  rw [← (innerSL ℝ w).integral_comp_comm hv,← (innerSL ℝ v).integral_comp_comm hw]
  apply integral_congr_ae
  filter_upwards [] with x
  simp [rankOne,ContinuousLinearMap.smulRight_apply,real_inner_smul_right,real_inner_comm w,
    real_inner_comm v, mul_comm]

theorem information_positive {p : V} (hp : p∈domain) (v : V) (hv : v≠0) :
    0<⟪op (information p) v,v⟫_ℝ := by
  rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
  exact (Matrix.posDef_iff_dotProduct_mulVec.mp (information_posDef hp)).2 (x := v.ofLp)
    (fun h ↦ hv (WithLp.ofLp_injective 2 h))

end Asymptotics.TwoPieceStudentRegular
