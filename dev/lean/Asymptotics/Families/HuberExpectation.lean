module

public import Asymptotics.Families.HuberLocal
import Mathlib.Analysis.Calculus.FDeriv.Measurable
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.Calculus
import all UnivariateML.Family.LocScaleHuber
import all UnivariateML.Family.Huber

set_option linter.style.header false

/-! # Huber expectation derivatives across the two moving joins -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.HuberRegular

theorem gradient_joint : ContinuousOn (fun q : ℝ×V ↦ gradient q.1 q.2)
    (univ ×ˢ domain) := by
  let S : Set (ℝ×V) := univ ×ˢ domain
  have hc (i : Fin 3) : Continuous (fun q : ℝ×V ↦ q.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_snd
  have hd (q : ℝ×V) (hq : q∈S) : q.2∈domain := hq.2
  have hz : ContinuousOn (fun q : ℝ×V ↦ z q.1 q.2) S :=
    (continuous_fst.sub (hc 0)).continuousOn.div (hc 1).continuousOn
      (fun q hq ↦ (hd q hq).1.ne')
  have hP : ContinuousOn (fun q : ℝ×V ↦ Ppart q.1 q.2) S :=
    fun q hq ↦ ((hz q hq).sub ((hc 2).continuousWithinAt)).max continuousWithinAt_const
  have hM : ContinuousOn (fun q : ℝ×V ↦ Mpart q.1 q.2) S :=
    fun q hq ↦ (((hz q hq).neg).sub ((hc 2).continuousWithinAt)).max continuousWithinAt_const
  have hG : ContinuousOn (fun q : ℝ×V ↦ G q.1 q.2) S := (hz.sub hP).add hM
  have hN : ContinuousOn (fun q : ℝ×V ↦ Nscore (q.2 2)) S :=
    Nscore_smooth.continuousOn.comp (hc 2).continuousOn (fun q hq ↦ (hd q hq).2)
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  fin_cases i
  · exact hG.div (hc 1).continuousOn (fun q hq ↦ (hd q hq).1.ne')
  · exact (continuousOn_const.add (hz.mul hG)).div (hc 1).continuousOn (fun q hq ↦ (hd q hq).1.ne')
  · exact (hN.sub hP).sub hM

noncomputable def safe (p q : V) : V :=
  WithLp.toLp 2 ![q 0,max (q 1) (p 1/2),max (q 2) (p 2/2)]

theorem safe_continuous (p : V) : Continuous (safe p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact PiLp.continuous_apply 2 _ 0
  · exact (PiLp.continuous_apply 2 _ 1).max continuous_const
  · exact (PiLp.continuous_apply 2 _ 2).max continuous_const

theorem safe_mem {p : V} (hp : p∈domain) (q : V) : safe p q∈domain :=
  ⟨(half_pos hp.1).trans_le (le_max_right _ _), (half_pos hp.2).trans_le (le_max_right _ _)⟩

theorem safe_eventually {p : V} (hp : p∈domain) : safe p =ᶠ[𝓝 p] id := by
  have h1 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousAt.eventually
    (Ioi_mem_nhds (show p 1/2<p 1 by linarith [hp.1]))
  have h2 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousAt.eventually
    (Ioi_mem_nhds (show p 2/2<p 2 by linarith [hp.2]))
  filter_upwards [h1,h2] with q hq1 hq2
  ext i; fin_cases i
  · rfl
  · exact max_eq_left (le_of_lt hq1)
  · exact max_eq_left (le_of_lt hq2)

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
    ∀ᵐ x ∂μ, z x p-p 2≠0 ∧ -z x p-p 2≠0 := by
  rw [ae_iff]
  apply measure_mono_null (t := {p 0+p 1*p 2} ∪ {p 0-p 1*p 2})
  · intro x hx
    simp only [mem_setOf_eq,not_and,not_ne_iff] at hx
    by_cases h : z x p-p 2=0
    · left
      have hh : z x p=p 2 := sub_eq_zero.mp h
      unfold z at hh
      have hh' := (div_eq_iff hp.1.ne').mp hh
      simp only [mem_singleton_iff]
      linarith only [hh',show p 2*p 1=p 1*p 2 by ring]
    · right
      have hh := hx h
      unfold z at hh
      have hh' : (x-p 0)/p 1= -p 2 := by linarith
      have hh'' := (div_eq_iff hp.1.ne').mp hh'
      simp only [mem_singleton_iff]
      linarith only [hh'',show -p 2*p 1= -(p 1*p 2) by ring]
  · exact measure_union_null (hn _) (hn _)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

noncomputable def rankOne (x : ℝ) (p : V) : V →L[ℝ] V :=
  (innerSL ℝ (gradient x p)).smulRight (gradient x p)

private theorem rankOne_measurable (p : V) : Measurable (fun x ↦ rankOne x p) := by
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous p i)
  apply Continuous.measurable
  exact ((ContinuousLinearMap.smulRightL ℝ V V).continuous.comp
    ((innerSL ℝ).continuous.comp hc)).clm_apply hc

private theorem norm_rankOne (x : ℝ) (p : V) :
    ‖rankOne x p‖ = ‖gradient x p‖^2 := by
  rw [rankOne,ContinuousLinearMap.norm_smulRight_apply,innerSL_apply_norm,pow_two]

theorem rankOne_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ rankOne x p) (law p) := by
  obtain ⟨r,hr,hball,B,hB,hE,hL⟩ := local_score_envelopes hp
  apply ((weight_integrable hp 4).const_mul (B^2)).mono'
    (rankOne_measurable p).aestronglyMeasurable
  filter_upwards [] with x
  rw [norm_rankOne]
  have h := pow_le_pow_left₀ (norm_nonneg _) (hE x p (Metric.mem_closedBall_self hr.le)) 2
  convert h using 1 <;> ring

theorem hessian_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ hessian x p) (law p) := by
  obtain ⟨r,hr,hball,B,hB,hE,hL⟩ := local_score_envelopes hp
  apply ((weight_integrable hp 2).const_mul B).mono'
    (hessian_measurable hp).aestronglyMeasurable
  filter_upwards [] with x
  apply norm_fderiv_le_of_lip' ℝ (by positivity : 0≤B*(1+|x|)^2)
  filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
  exact hL x q p hq (Metric.mem_closedBall_self hr.le)

theorem integral_rankOne_eq {p : V} (hp : p ∈ domain) :
    (∫ x, rankOne x p ∂law p) = op (information p) := by
  ext v i
  rw [ContinuousLinearMap.integral_apply (rankOne_integrable hp) v]
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i
  have hi := (ContinuousLinearMap.apply ℝ V v).integrable_comp (rankOne_integrable hp)
  have he := pr.integral_comp_comm hi
  change (∫ x, rankOne x p v i ∂law p) = (∫ x, rankOne x p v ∂law p) i at he
  rw [← he]
  have hright : (op (information p) v) i = ∑ j : Fin 3, information p i j*v j := by
    rw [show (op (information p) v) i = ((information p)*ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
    rfl
  rw [hright]
  have hleft (x : ℝ) : rankOne x p v i =
      ∑ j : Fin 3, (scoreCoord x p i*scoreCoord x p j)*v j := by
    simp [rankOne,ContinuousLinearMap.smulRight_apply,PiLp.inner_apply,
      Real.inner_apply,gradient,smul_eq_mul,Finset.sum_mul]
    exact Finset.sum_congr rfl fun j _ ↦ by ring
  simp_rw [hleft,information_entry hp]
  rw [integral_finsetSum]
  · exact Finset.sum_congr rfl fun j _ ↦ integral_mul_const _ _
  · intro j _
    exact ((scoreCoord_memLp hp i).integrable_mul (scoreCoord_memLp hp j)).mul_const _


theorem density_lip {p : V} {r C B a : ℝ} (hr : 0<r)
    (hball : Metric.closedBall p r ⊆ domain) (hC : 0<C) (hB : 0<B)
    (hD : ∀ x q, q∈Metric.closedBall p r → density x q≤C*exp (-a*|x|))
    (hE : ∀ x q, q∈Metric.closedBall p r → ‖gradient x q‖≤B*(1+|x|)^2)
    (x : ℝ) (q : V) (hq : q∈Metric.closedBall p r) :
    |density x q-density x p|≤C*B*((1+|x|)^2*exp (-a*|x|))*‖q-p‖ := by
  have hbound (t : V) (ht : t∈Metric.closedBall p r) :
      ‖density x t • innerSL ℝ (gradient x t)‖ ≤ C*B*((1+|x|)^2*exp (-a*|x|)) := by
    rw [norm_smul,Real.norm_of_nonneg (density_pos x t).le,innerSL_apply_norm]
    calc
      _ ≤ (C*exp (-a*|x|))*(B*(1+|x|)^2) :=
        mul_le_mul (hD x t ht) (hE x t ht) (norm_nonneg _) (by positivity)
      _ = _ := by ring
  have h := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (fun t ht ↦ (density_deriv x (hball ht)).hasFDerivWithinAt)
    hbound (convex_closedBall p r) (Metric.mem_closedBall_self hr.le) hq
  simpa [Real.norm_eq_abs] using h

noncomputable def weightedScore (q : V) (x : ℝ) := density x q • gradient x q
noncomputable def weightedDeriv (q : V) (x : ℝ) :=
  density x q • (hessian x q + rankOne x q)

theorem weightedScore_measurable (q : V) : Measurable (weightedScore q) :=
  (density_continuous q).measurable.smul (gradient_measurable q)

theorem weightedDeriv_measurable {q : V} (hq : q∈domain) : Measurable (weightedDeriv q) :=
  (density_continuous q).measurable.smul ((hessian_measurable hq).add (rankOne_measurable q))

theorem weightedScore_deriv (x : ℝ) {p : V} (hp : p∈domain)
    (hP : z x p-p 2≠0) (hM : -z x p-p 2≠0) :
    HasFDerivAt (fun q ↦ weightedScore q x) (weightedDeriv p x) p := by
  have h := (density_deriv x hp).smul (gradient_deriv x hp hP hM)
  refine h.congr_fderiv ?_
  ext v
  simp [weightedDeriv,rankOne,ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,
    ContinuousLinearMap.smulRight_apply,smul_add,smul_smul]

theorem weightedScore_centered {p : V} (hp : p∈domain) : (∫ x,weightedScore p x)=0 := by
  have h := centered_score hp
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_continuous p).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
  simpa [weightedScore,ENNReal.toReal_ofReal (density_pos _ p).le] using h

theorem weightedScore_integrable {p : V} (hp : p∈domain) : Integrable (weightedScore p) := by
  have hh := gradient_integrable hp
  rw [law,integrable_withDensity_iff_integrable_smul' (density_continuous p).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hh
  change Integrable (fun x ↦ density x p • gradient x p)
  simpa only [ENNReal.toReal_ofReal (density_pos _ p).le] using hh

theorem mean_hessian_rankOne {p : V} (hp : p ∈ domain) :
    (∫ x, hessian x p ∂law p) = -(∫ x, rankOne x p ∂law p) := by
  obtain ⟨r,hr,hball,B,hB,hE,hL⟩ := local_score_envelopes hp
  obtain ⟨C,a,hC,ha,hD⟩ := compact_density_envelope (isCompact_closedBall p r) hball
  let K := Metric.closedBall p r
  have hpK : p∈K := Metric.mem_closedBall_self hr.le
  let E (x : ℝ) := C*(B+B^2)*((1+|x|)^4*exp (-a*|x|))
  have hEi : Integrable E := (Asymptotics.Burr.integrable_tail_pow 4 ha).const_mul _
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
      (hE x q hq) (norm_nonneg _) (by positivity)
    have h2 := mul_le_mul (hD x p hpK) (hL x q p hq hpK) (norm_nonneg _) (by positivity)
    have hw : (1+|x|)^2≤(1+|x|)^4 := by
      nlinarith only [sq_nonneg ((1+|x|)^2-1),show 1≤(1+|x|)^2 by nlinarith [abs_nonneg x]]
    have h3 := mul_le_mul_of_nonneg_left hw
      (show 0≤C*B*exp (-a*|x|)*‖q-p‖ by positivity)
    dsimp [E]
    nlinarith only [h1,h2,h3]
  have hae := ae_off_join hp (μ := volume) (fun x ↦ measure_singleton x)
  obtain ⟨hi,hder⟩ := hasFDerivAt_integral_of_dominated_loc_of_lip'
    (F := weightedScore) (F' := weightedDeriv p) (μ := volume) (x₀ := p) (s := K)
    (Metric.closedBall_mem_nhds p hr)
    (fun q _ ↦ (weightedScore_measurable q).aestronglyMeasurable)
    (weightedScore_integrable hp) (weightedDeriv_measurable hp).aestronglyMeasurable
    (ae_of_all _ hbound) hEi (hae.mono fun x hx ↦ weightedScore_deriv x hp hx.1 hx.2)
  have hEq : (fun q ↦ ∫ x,weightedScore q x) =ᶠ[𝓝 p] fun _ ↦ (0:V) := by
    filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
    exact weightedScore_centered (hball hq)
  have hz := (hder.congr_of_eventuallyEq hEq.symm).unique (hasFDerivAt_const 0 p)
  have hh : (∫ x,hessian x p+rankOne x p ∂law p)=0 := by
    rw [law,integral_withDensity_eq_integral_toReal_smul (density_continuous p).measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simpa [weightedDeriv,ENNReal.toReal_ofReal (density_pos _ p).le] using hz
  rw [integral_add (hessian_integrable hp) (rankOne_integrable hp)] at hh
  exact eq_neg_of_add_eq_zero_left hh

theorem mean_hessian {p : V} (hp : p∈domain) :
    (∫ x,hessian x p ∂law p) = -op (information p) := by
  rw [mean_hessian_rankOne hp,integral_rankOne_eq hp]

open UnivariateML.Huber (rho)
open UnivariateML.LocScaleHuber (normalizer rho_laplace_bounds)

theorem cross_log_integrable {p q : V} (hp : p∈domain) (hq : q∈domain) :
    Integrable (fun x ↦ logDensity x q) (law p) := by
  letI := probability hp
  have hi : Integrable (fun x : ℝ ↦ |x|) (law p) := by simpa using power_integrable hp 1
  have hZ : Integrable (fun x ↦ |z x q|) (law p) := by
    unfold z
    apply ((hi.add (integrable_const |q 0|)).div_const (q 1)).mono'
      (((continuous_id.sub continuous_const).div_const _).abs).aestronglyMeasurable
    filter_upwards [] with x
    rw [Real.norm_of_nonneg (abs_nonneg _),abs_div,abs_of_pos hq.1]
    exact div_le_div_of_nonneg_right (abs_sub _ _) hq.1.le
  apply ((integrable_const |log (q 1*normalizer (q 2))|).add (hZ.const_mul (q 2))).mono'
    (logDensity_continuous q).aestronglyMeasurable
  filter_upwards [] with x
  rw [Real.norm_eq_abs]
  unfold logDensity
  have hn : 0≤rho (q 2) (z x q) := UnivariateML.LocScaleHuber.rho_nonneg hq.2.le
  exact (abs_sub _ _).trans (by rw [abs_neg,abs_of_nonneg hn]; exact add_le_add le_rfl (rho_laplace_bounds hq.2.le).2)

noncomputable def expectedLog (p q : V) := ∫ x,logDensity x q ∂law p
noncomputable def expectedScore (p q : V) : V := ∫ x,gradient x q ∂law p

theorem cross_gradient_integrable {p q : V} (hp : p∈domain) (hq : q∈domain) :
    Integrable (fun x ↦ gradient x q) (law p) := by
  obtain ⟨r,hr,hball,B,hB,hE,hL⟩ := local_score_envelopes hq
  exact ((weight_integrable hp 2).const_mul B).mono' (gradient_continuous q).aestronglyMeasurable
    (ae_of_all _ fun x ↦ hE x q (Metric.mem_closedBall_self hr.le))

theorem expectedLog_deriv {p q : V} (hp : p∈domain) (hq : q∈domain) :
    HasFDerivAt (expectedLog p) (innerSL ℝ (expectedScore p q)) q := by
  obtain ⟨r,hr,hball,B,hB,hE,hL⟩ := local_score_envelopes hq
  let K := Metric.closedBall q r
  let F' (t : V) (x : ℝ) := innerSL ℝ (gradient x t)
  have hm (t : V) : AEStronglyMeasurable (F' t) (law p) :=
    ((innerSL ℝ).continuous.comp (gradient_continuous t)).aestronglyMeasurable
  have hi := (weight_integrable hp 2).const_mul B
  have hbound (x : ℝ) (t : V) (ht : t∈K) : ‖F' t x‖≤B*(1+|x|)^2 := by
    change ‖innerSL ℝ (gradient x t)‖≤_
    rw [innerSL_apply_norm]
    exact hE x t ht
  have h := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := fun t x ↦ logDensity x t) (F' := F') (μ := law p) (x₀ := q) (s := K)
    (Metric.closedBall_mem_nhds q hr)
    (Eventually.of_forall fun t ↦ (logDensity_continuous t).aestronglyMeasurable)
    (cross_log_integrable hp hq) (hm q) (ae_of_all _ hbound) hi
    (ae_of_all _ fun x t ht ↦ log_deriv x (hball ht))
  have he := (innerSL ℝ).integral_comp_comm (cross_gradient_integrable hp hq)
  exact h.congr_fderiv he

theorem expectedScore_deriv {p : V} (hp : p∈domain) :
    HasFDerivAt (expectedScore p) (-op (information p)) p := by
  obtain ⟨r,hr,hball,B,hB,hE,hL⟩ := local_score_envelopes hp
  let K := Metric.closedBall p r
  have hpK : p∈K := Metric.mem_closedBall_self hr.le
  have hae := ae_off_join hp (μ := law p) (fun x ↦ (law_null_iff p _).2 (measure_singleton x))
  obtain ⟨hi,h⟩ := hasFDerivAt_integral_of_dominated_loc_of_lip'
    (F := fun q x ↦ gradient x q) (F' := fun x ↦ hessian x p) (μ := law p)
    (x₀ := p) (s := K) (Metric.closedBall_mem_nhds p hr)
    (fun q _ ↦ (gradient_continuous q).aestronglyMeasurable) (gradient_integrable hp)
    (hessian_measurable hp).aestronglyMeasurable
    (ae_of_all _ fun x q hq ↦ hL x q p hq hpK) ((weight_integrable hp 2).const_mul B)
    (hae.mono fun x hx ↦ gradient_deriv x hp hx.1 hx.2)
  rw [mean_hessian hp] at h
  exact h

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

theorem quadratic_deriv (J : V →L[ℝ] V) (hsym : ∀ u v, ⟪J u,v⟫_ℝ=⟪J v,u⟫_ℝ)
    (p q : V) :
    HasFDerivAt (fun t ↦ ⟪J (t-p),t-p⟫_ℝ/2) (innerSL ℝ (J (q-p))) q := by
  have h := (hasFDerivAt_id (𝕜 := ℝ) q).sub_const p
  have hJ := J.hasFDerivAt.comp q h
  have hh := (hJ.inner ℝ h).const_mul (1/2:ℝ)
  have hh' := hh.congr_fderiv (g' := innerSL ℝ (J (q-p))) ?_
  · convert hh' using 1
    funext t
    simp [Function.comp_apply,id]
    ring
  ·
    ext v
    change (1/2:ℝ)*(⟪J (q-p),v⟫_ℝ+⟪J v,q-p⟫_ℝ)=⟪J (q-p),v⟫_ℝ
    rw [hsym v (q-p)]
    ring

theorem population_quadratic {p : V} (hp : p∈domain) (ε : ℝ) (hε : 0<ε) :
    ∃ δ>0, ∀ q, dist q p<δ →
      |expectedLog p q-expectedLog p p+
        ⟪op (information p) (q-p),q-p⟫_ℝ/2|≤ε*‖q-p‖^2 := by
  let J := op (information p)
  let F (q : V) := expectedLog p q + ⟪J (q-p),q-p⟫_ℝ/2
  let D (q : V) := innerSL ℝ (expectedScore p q+J (q-p))
  have hd (q : V) (hq : q∈domain) : HasFDerivAt F (D q) q := by
    have h := (expectedLog_deriv hp hq).add (quadratic_deriv J (information_symmetric hp) p q)
    change HasFDerivAt (expectedLog p + (fun t ↦ ⟪J (t-p),t-p⟫_ℝ/2)) (D q) q
    simpa only [D,map_add] using h
  have hzero : expectedScore p p=0 := centered_score hp
  have hD : D p=0 := by simp [D,hzero]
  have he := Asymptotics.isLittleO_iff.mp (expectedScore_deriv hp).isLittleO hε
  have hnear : ∀ᶠ q in 𝓝 p, q∈domain ∧ ‖D q-D p‖≤ε*‖q-p‖ := by
    filter_upwards [he,domain_open.mem_nhds hp] with q hq hqD
    refine ⟨hqD,?_⟩
    rw [hD,sub_zero]
    change ‖innerSL ℝ (expectedScore p q+J (q-p))‖≤_
    rw [innerSL_apply_norm]
    change ‖expectedScore p q-expectedScore p p-(-J) (q-p)‖≤_ at hq
    simpa only [hzero,sub_zero,ContinuousLinearMap.neg_apply,sub_neg_eq_add] using hq
  obtain ⟨r,hr,hrK⟩ := Metric.mem_nhds_iff.mp hnear
  have hsub : Metric.closedBall p (r/2) ⊆ Metric.ball p r :=
    Metric.closedBall_subset_ball (by linarith)
  refine ⟨r/2,half_pos hr,fun q hq ↦ ?_⟩
  have hqK : q∈Metric.closedBall p (r/2) := Metric.mem_closedBall.mpr hq.le
  have h := C1RemainderCommon.remainder_bound (p:=p) (D:=D) (r:=r/2) hε.le
    (half_pos hr).le (fun t ht ↦ hd t (hrK (hsub ht)).1)
    (fun t ht ↦ (hrK (hsub ht)).2) hqK
  simp only [C1RemainderCommon.err,F,hD,ContinuousLinearMap.zero_apply,sub_zero,sub_self,map_zero,inner_zero_left,zero_div,add_zero] at h
  convert h using 1
  dsimp [J]
  congr 1
  ring

theorem mean_remainder_eq {p q : V} (hp : p∈domain) (hq : q∈domain)
    (hi : Integrable (rem p q) (law p)) :
    ‖q-p‖*(∫ x,rem p q x ∂law p)=expectedLog p q-expectedLog p p := by
  letI := probability hp
  have hproj := (score_projection_memLp hp (q-p)).integrable (by norm_num)
  have h := integral_congr_ae (μ := law p) (ae_of_all _ fun x ↦
    C1RemainderCommon.expansion (logDensity x) p (innerSL ℝ (gradient x p)) q)
  change (∫ x,logDensity x q-logDensity x p ∂law p) =
    ∫ x,⟪gradient x p,q-p⟫_ℝ+‖q-p‖*rem p q x ∂law p at h
  rw [integral_sub (cross_log_integrable hp hq) (truth_log_integrable hp),
    integral_add hproj (hi.const_mul _),integral_const_mul,score_projection_mean hp,zero_add] at h
  exact h.symm

end Asymptotics.HuberRegular
