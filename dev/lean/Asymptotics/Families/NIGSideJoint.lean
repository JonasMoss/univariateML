module

public import Asymptotics.Families.NIGSideMass
public import Asymptotics.Families.NIGLevyJoint
import all UnivariateML.Family.NIGFaces
import Mathlib.MeasureTheory.Measure.Portmanteau
import Asymptotics.Families.NIGContinuousTrace
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint Lévy and Gaussian limits at skew-Cauchy truth

The sum divided by n² is exactly skew-Cauchy with rescaled parameters.
Its density converges to the Lévy density by comparison with a fixed
positive-rate tilt. A one-sided exponential moment controls the
negative half-line in the characteristic-factor estimate for scores.

## Deviations

The data are oriented and centered at the true location. The score
can be any centered vector score with the indicated second moments.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
open UnivariateML.NIGFaces UnivariateML.NIGCollapse UnivariateML.NIGExponent
namespace Asymptotics.NIGSide
open HalfFaceJointLaw

variable {p : V} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def H (p : V) : ℝ := p 0 * (p 1)^2

theorem H_pos (hp : p ∈ domain) : 0 < H p := mul_pos hp.1 (sq_pos_of_pos hp.2)

noncomputable def total (s : IIDSample P (law p)) (n : ℕ) (ω : Ω) :=
  ((n:ℝ)^2)⁻¹ * ∑ i ∈ Finset.range n, s.obs i ω

noncomputable def rescale (p : V) (n : ℕ) : V :=
  WithLp.toLp 2 ![p 0 * (n:ℝ)^2,p 1 / n,0]

theorem rescale_mem (hp : p ∈ domain) {n : ℕ} (hn : 0 < n) : rescale p n ∈ domain := by
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  exact ⟨mul_pos hp.1 (sq_pos_of_pos hn'),div_pos hp.2 hn'⟩

private theorem trace_limit (hp : p ∈ domain) (x : ℝ) :
    Tendsto (fun n : ℕ ↦ density (p 0 * (n:ℝ)^2) (p 0 * (n:ℝ)^2) (p 1 / n) x)
      atTop (𝓝 (igDensity (H p) 0 x)) := by
  let a (n : ℕ) := p 0 * (n:ℝ)^2
  let d (n : ℕ) := p 1 / (n:ℝ)
  have ha : Tendsto a atTop atTop :=
    ((tendsto_pow_atTop (by decide : 2 ≠ 0)).comp tendsto_natCast_atTop_atTop).const_mul_atTop hp.1
  have hd : Tendsto d atTop (𝓝 0) := tendsto_natCast_atTop_atTop.const_div_atTop _
  have hh : Tendsto (fun n ↦ a n * (d n)^2) atTop (𝓝 (H p)) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
    dsimp [a,d,H]
    field_simp
  have hfeas : ∀ᶠ n in atTop, 0 < d n ∧ |a n - 1| < a n := by
    filter_upwards [ha.eventually (eventually_gt_atTop 1),eventually_gt_atTop 0] with n h hn
    exact ⟨div_pos hp.2 (by exact_mod_cast hn), by
      rw [abs_of_pos (sub_pos.mpr h)]
      exact sub_lt_self _ one_pos⟩
  have h₁ := regular_ig_face (H_pos hp) ha hd tendsto_const_nhds hh
    (tendsto_const_nhds (x := x)) hfeas
  have h₂ := gamma_limit (t := fun _ ↦ 1) hd tendsto_const_nhds hh (hfeas.mono fun _ hn ↦ hn.1)
  have he := h₁.mul ((tendsto_const_nhds (x := x)).sub h₂).rexp
  have hlim : igDensity (H p) 1 x * exp (x - √(2*H p*1)) = igDensity (H p) 0 x := by
    unfold igDensity
    split
    · rw [mul_assoc, ← exp_add]
      simp only [mul_zero,sqrt_zero]
      ring_nf
    · exact zero_mul _
  rw [hlim] at he
  apply he.congr'
  refine Eventually.of_forall fun n ↦ ?_
  change density (a n) (a n - 1) (d n) x * exp (x - d n * √((a n)^2 - (a n - 1)^2)) =
    density (a n) (a n) (d n) x
  unfold density exponent
  rw [mul_assoc,← exp_add,sub_self,sqrt_zero]
  ring_nf

private theorem signed_factor {c t : ℝ} (hc : 0 < c) (ht : c ≤ t) (a x : ℝ) :
    ‖Complex.exp ((↑(a*(c*x)):ℂ)*Complex.I) - 1‖ ≤
      (2+|a|) * ((1-exp (-c*x)) + (2*(c/t))*exp (-t*x)) := by
  have ht' := hc.trans_le ht
  have hr := div_pos hc ht'
  rcases le_total 0 x with hx|hx
  · have hb := ScoreTailJoint.laplace_bound a (mul_nonneg hc.le hx)
    rw [neg_mul]
    exact hb.trans (mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (by positivity))
      (by positivity))
  have hr' := sub_nonneg.mpr ((div_le_one ht').mpr ht)
  have he := convexOn_exp.2 (mem_univ (-t*x)) (mem_univ 0) hr.le hr' (by ring)
  rw [smul_eq_mul,smul_eq_mul,smul_eq_mul,smul_eq_mul,mul_zero,add_zero,exp_zero,
    show c/t*(-t*x) = -c*x by field_simp] at he
  have hb : -(c*x) ≤ c/t * exp (-t*x) := by
    rw [show -(c*x) = c/t * (-t*x) by field_simp]
    exact mul_le_mul_of_nonneg_left (by linarith [add_one_le_exp (-t*x)]) hr.le
  rw [mul_comm _ Complex.I]
  apply Real.norm_exp_I_mul_ofReal_sub_one_le.trans
  rw [Real.norm_eq_abs,abs_mul,abs_of_nonpos (mul_nonpos_of_nonneg_of_nonpos hc.le hx)]
  exact mul_le_mul (by linarith) (by linarith only [hr,he,hb]) (by
    exact neg_nonneg.mpr (mul_nonpos_of_nonneg_of_nonpos hc.le hx)) (by positivity)

omit [IsProbabilityMeasure P] in
private theorem total_measurable (s : IIDSample P (law p)) (n : ℕ) :
    AEMeasurable (total s n) P :=
  ((Finset.range n).aemeasurable_fun_sum
    (f := s.obs) (fun i _ ↦ (s.law i).aemeasurable)).const_mul _

omit [IsProbabilityMeasure P] in
private theorem total_mgf (hp : p ∈ domain) (hm : p 2 = 0) (s : IIDSample P (law p))
    {n : ℕ} (hn : 0 < n) {t : ℝ} (ht : 0 < t) (ht' : t < 2 * (p 0 * (n : ℝ) ^ 2)) :
    mgf (total s n) P (-t) = mgf id (law (rescale p n)) (-t) := by
  have hnR : 0 < (n:ℝ) := by exact_mod_cast hn
  have hn2 : 0 < (n:ℝ)^2 := by positivity
  have ht₁ : 0 < t/(n:ℝ)^2 := div_pos ht hn2
  have ht₂ : t/(n:ℝ)^2 < 2*p 0 := (div_lt_iff₀ hn2).mpr (by rwa [mul_assoc])
  rw [laplace (rescale_mem hp hn) ht ht']
  unfold total
  rw [mgf_const_mul]
  rw [show (fun ω ↦ ∑ i∈Finset.range n,s.obs i ω) = ∑ i∈Finset.range n,s.obs i from by
    funext ω; simp]
  rw [s.independent.mgf_sum₀ (fun i ↦ (s.law i).aemeasurable)]
  have hi (i : ℕ) : mgf (s.obs i) P (((n:ℝ)^2)⁻¹*(-t)) =
      exp (-(t/(n:ℝ)^2)*p 2 - p 1 * sqrt (t/(n:ℝ)^2*(2*p 0-t/(n:ℝ)^2))) := by
    rw [← mgf_id_map (s.law i).aemeasurable,(s.law i).map_eq,mul_neg,← div_eq_inv_mul]
    exact laplace hp ht₁ ht₂
  simp_rw [hi,Finset.prod_const,Finset.card_range,←Real.exp_nat_mul]
  change _ = exp (-t*0-p 1/n * √(t*(2*(p 0*(n:ℝ)^2)-t)))
  congr 1
  have he : t/(n:ℝ)^2*(2*p 0-t/(n:ℝ)^2) = t*(2*(p 0*(n:ℝ)^2)-t)/((n:ℝ)^2)^2 := by
    field_simp
  rw [hm,he,sqrt_div (mul_nonneg ht.le (sub_nonneg.mpr ht'.le)),sqrt_sq hn2.le]
  field_simp
  simp

omit [IsProbabilityMeasure P] in
/-- Exact convolution closure in the skew-Cauchy family. -/
theorem total_law (hp : p ∈ domain) (hm : p 2 = 0) (s : IIDSample P (law p))
    {n : ℕ} (hn : 0 < n) : HasLaw (total s n) (law (rescale p n)) P := by
  have ha := (rescale_mem hp hn).1
  let a := rescale p n 0
  have ha' : 0 < a := ha
  have hm' := total_measurable s n
  refine ⟨hm', LaplaceDetermination.ext_of_mgf (t := -a) ?_ ?_⟩
  · rw [mgf_id_map hm']
    filter_upwards [gt_mem_nhds (neg_neg_of_pos ha'),lt_mem_nhds (show -(2*a) < -a by linarith)]
      with u hu h
    simpa only [neg_neg] using total_mgf hp hm s hn (neg_pos.mpr hu) (show -u < 2*a by linarith)
  · rw [mgf_id_map hm']
    filter_upwards [gt_mem_nhds (neg_neg_of_pos ha'),lt_mem_nhds (show -(2*a) < -a by linarith)]
      with u hu h
    have ht : -u < 2*a := by linarith
    have he := (total_mgf hp hm s hn (neg_pos.mpr hu) ht).trans
      (laplace (rescale_mem hp hn) (neg_pos.mpr hu) ht)
    simpa only [neg_neg] using he.trans_ne (exp_pos _).ne'

theorem sum_limit (hp : p ∈ domain) (hm : p 2 = 0) (s : IIDSample P (law p)) :
    letI := NIGLevyLaw.probability (H_pos hp)
    TendstoInDistribution (total s) atTop id (fun _ ↦ P) (NIGContinuationIGLaw.law (H p) 0) := by
  let _ := NIGLevyLaw.probability (H_pos hp)
  refine ⟨total_measurable s,measurable_id.aemeasurable,?_⟩
  apply tendsto_of_forall_isOpen_le_liminf'
  intro G hG
  change (Measure.map id (NIGContinuationIGLaw.law (H p) 0)) G ≤
    liminf (fun n ↦ (Measure.map (total s n) P) G) atTop
  rw [Measure.map_id,NIGContinuationIGLaw.law,withDensity_apply _ hG.measurableSet]
  let f (n : ℕ) (x : ℝ) := if n = 0 then (0 : ℝ≥0∞) else
    ENNReal.ofReal (density (p 0 * (n:ℝ)^2) (p 0 * (n:ℝ)^2) (p 1 / n) x)
  have hf (n : ℕ) : Measurable (f n) := by
    by_cases hn : n = 0
    · simp [f,hn]
    simp only [f,ite_eq_right hn]
    have h := rescale_mem hp (Nat.pos_of_ne_zero hn)
    exact (NIGDistinctEscape.closedCone_density_continuous h.1.le h.2).measurable.ennreal_ofReal
  have hlim (x : ℝ) : liminf (fun n ↦ f n x) atTop = ENNReal.ofReal (igDensity (H p) 0 x) := by
    apply Tendsto.liminf_eq
    apply (ENNReal.tendsto_ofReal (trace_limit hp x)).congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    simp [f,hn.ne']
  have hi := lintegral_liminf_le (μ := volume.restrict G) (u := atTop) hf
  simp_rw [hlim] at hi
  apply hi.trans_eq
  apply liminf_congr
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [(total_law hp hm s hn).map_eq, law_eq (rescale_mem hp hn),NIGDistinctEscape.observationLaw,
    withDensity_apply _ hG.measurableSet]
  simp [f,hn.ne',point,NIGDistinctEscape.observationDensity,rescale]

private theorem defect (hp : p ∈ domain) (hm : p 2 = 0) {t : ℝ}
    (ht : 0 < t) (ht' : t < 2 * p 0) :
    1 - (∫ x, exp (-t*x) ∂law p) ≤ p 1 * √t * √(2*p 0) := by
  change 1 - mgf id (law p) (-t) ≤ _
  rw [laplace hp ht ht',hm,mul_zero,zero_sub,mul_assoc,← sqrt_mul ht.le]
  refine le_trans (b := p 1 * √(t*(2*p 0-t))) ?_ ?_
  · linarith only [add_one_le_exp (-(p 1 * √(t*(2*p 0-t))))]
  · exact mul_le_mul_of_nonneg_left (sqrt_le_sqrt (mul_le_mul_of_nonneg_left
      (sub_le_self _ ht.le) ht.le)) hp.2.le

private theorem factor_bound (hp : p ∈ domain) (hm : p 2 = 0) (a : ℝ) :
    ∃ C : ℝ, ∀ᶠ n : ℕ in atTop,
      n * (∫ x, ‖Complex.exp ((↑(a*NIGLevyJoint.mark n x):ℂ)*Complex.I) - 1‖ ∂law p) ≤ C := by
  let _ := probability hp
  have ha : 0 < p 0 := hp.1
  have ha' : p 0 < 2*p 0 := by linarith
  let M := ∫ x, exp (-(p 0)*x) ∂law p
  have hM : 0 ≤ M := integral_nonneg fun _ ↦ (exp_pos _).le
  have hlim : Tendsto (fun n : ℕ ↦ ((n:ℝ)^2)⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp ((tendsto_pow_atTop (by decide : 2 ≠ 0)).comp
      tendsto_natCast_atTop_atTop)
  refine ⟨(2+|a|) * (p 1 * √(2*p 0) + (2/p 0)*M),?_⟩
  filter_upwards [eventually_gt_atTop 0,hlim.eventually (gt_mem_nhds ha)] with n hn h
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  let c := ((n:ℝ)^2)⁻¹
  have hc : 0 < c := by unfold c; positivity
  have hc' : c < 2*p 0 := lt_trans h ha'
  have hi := laplace_integrable hp hc hc'
  have hj := (laplace_integrable hp ha ha').const_mul (2*(c/p 0))
  have hu := integral_mono_of_nonneg (μ := law p)
    (f := fun x ↦ ‖Complex.exp ((↑(a*NIGLevyJoint.mark n x):ℂ)*Complex.I) - 1‖)
    (ae_of_all _ fun _ ↦ norm_nonneg _) ((((integrable_const (1:ℝ)).sub hi).add hj).const_mul
      (2+|a|)) (ae_of_all _ (signed_factor hc (le_of_lt h) a))
  simp only [Pi.sub_apply,Pi.add_apply] at hu
  rw [integral_const_mul,
    integral_add (f := fun x ↦ 1-exp (-c*x)) ((integrable_const (1:ℝ)).sub hi) hj,
    integral_sub (integrable_const _) hi,integral_const_mul,integral_const,
    probReal_univ,one_smul] at hu
  refine (mul_le_mul_of_nonneg_left hu hn'.le).trans ?_
  rw [mul_left_comm,mul_add]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  apply add_le_add
  · refine (mul_le_mul_of_nonneg_left (defect hp hm hc hc') hn'.le).trans_eq ?_
    rw [show √c = (n:ℝ)⁻¹ by unfold c; rw [sqrt_inv,sqrt_sq hn'.le]]
    field_simp
  · change (n:ℝ) * (2*(c/p 0)*M) ≤ _
    rw [show (n:ℝ) * (2*(c/p 0)*M) = ((2/p 0)*M)/n by unfold c; field_simp]
    exact div_le_self (by positivity) (by exact_mod_cast hn)

/-- The signed sum and any ordinary score have independent weak limits. -/
theorem joint (hp : p ∈ domain) (hm : p 2 = 0) (s : IIDSample P (law p))
    {d : ℕ} {S : ℝ → EuclideanSpace ℝ (Fin d)} {J : Matrix (Fin d) (Fin d) ℝ}
    (mom : ScoreMoments (law p) S J) :
    letI := NIGLevyLaw.probability (H_pos hp)
    TendstoInDistribution (fun n ω ↦ (total s n ω,normalizedScore s S n ω)) atTop
      id (fun _ ↦ P) ((NIGContinuationIGLaw.law (H p) 0).prod (multivariateGaussian 0 J)) := by
  let _ := probability hp
  let _ := NIGLevyLaw.probability (H_pos hp)
  have ht : total s = markedSum s NIGLevyJoint.mark := by
    funext n ω
    rw [total,markedSum,← Fin.sum_univ_eq_sum_range,Finset.mul_sum]
    rfl
  rw [ht]
  refine ScoreTailJoint.joint s NIGLevyJoint.mark (fun n ↦ by unfold NIGLevyJoint.mark; fun_prop)
    (factor_bound hp hm) mom.measurable_score mom.square_integrable ?_ (mom.clt s)
  rw [← ht]
  exact sum_limit hp hm s

end Asymptotics.NIGSide
