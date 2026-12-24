import Asymptotics.Families.StudentSmallDf
import Mathlib.Analysis.Calculus.Deriv.Abs
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.Complex.Exponential

/-! # Pointwise log increments and the population quadratic expansion

## Deviations

This concerns the population contrast on a common carrier. It supplies
neither empirical equicontinuity nor consistency of the estimator.
-/
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped InnerProductSpace
namespace Asymptotics.Contrast
variable {V : Type*} [NormedAddCommGroup V] [NormedSpace ℝ V]

private theorem cubic {t : ℝ} (ht : |t| ≤ 1) :
    |exp t - 1 - t - t^2/2| ≤ |t| * t^2 := by
  have h := Real.exp_bound ht (n:=3) (by decide)
  norm_num [Finset.sum_range_succ,Nat.factorial] at h
  rw [show exp t - 1 - t - t^2/2 = exp t - (1+t+t^2/2) by ring]
  refine h.trans ?_
  rw [← sq_abs t]
  nlinarith [pow_nonneg (abs_nonneg t) 3]

private theorem local_error {u v S r : ℝ} (hu : |u| ≤ 1)
    (hu' : |u| ≤ S*r) (hv : |v| ≤ S*r) (hr : 0 ≤ r) :
    |(exp u - 1 - u - v^2/2)/r^2| ≤ |u| *S^2 + (r⁻¹*|u-v|)*S := by
  rcases hr.eq_or_lt with h|hr
  · subst r
    simp [show u = 0 by simpa using hu']
  rw [abs_div,abs_of_pos (by positivity : 0 < r^2)]
  apply (div_le_iff₀ (by positivity : 0 < r^2)).mpr
  calc
    _ = |(exp u - 1 - u - u^2/2) + (u-v)*(u+v)/2| := by congr 1; ring
    _ ≤ |u| *u^2 + |u-v| *|u+v|/2 := by
      apply (abs_add_le _ _).trans
      rw [abs_div,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2)]
      exact add_le_add (cubic hu) le_rfl
    _ ≤ |u| *(S*r)^2 + |u-v| *(S*r+S*r)/2 := by
      apply add_le_add
      · exact mul_le_mul_of_nonneg_left (by rw [← sq_abs u]; gcongr) (abs_nonneg _)
      · have h := (abs_add_le u v).trans (add_le_add hu' hv)
        gcongr
    _ = _ := by field_simp; ring

set_option maxHeartbeats 600000 in
private theorem at_truth {p : V} {l : V → ℝ} {A : V →L[ℝ] ℝ}
    (hd : HasFDerivAt l A p) :
    Tendsto (fun q ↦ (exp (l q-l p)-1-(l q-l p)-(A (q-p))^2/2)/‖q-p‖^2)
      (𝓝 p) (𝓝 0) := by
  let S := 1+‖A‖
  have he := hasFDerivAt_iff_tendsto.mp hd
  simp only [Real.norm_eq_abs] at he
  have hu : Tendsto (fun q ↦ |l q-l p|) (𝓝 p) (𝓝 0) := by
    simpa using (hd.continuousAt.tendsto.sub (tendsto_const_nhds (x:=l p))).abs
  have hb := (hu.mul_const (S^2)).add (he.mul_const S)
  simp only [zero_mul,zero_add] at hb
  apply squeeze_zero_norm' _ hb
  filter_upwards [hu.eventually (gt_mem_nhds zero_lt_one),
    Asymptotics.isLittleO_iff.mp hd.isLittleO zero_lt_one] with q hq h
  have ha := A.le_opNorm (q-p)
  rw [Real.norm_eq_abs] at h ha
  rw [Real.norm_eq_abs]
  apply local_error hq.le _ _ (norm_nonneg _)
  · unfold S
    rw [add_mul]
    linarith [abs_sub_abs_le_abs_sub (l q-l p) (A (q-p))]
  · unfold S
    rw [add_mul]
    linarith [norm_nonneg (q-p)]

private theorem gap {u : ℝ} :
    |exp u - 1 - u| ≤ max (exp u) 1 * u^2 := by
  have he := Real.add_one_le_exp u
  have hn := mul_le_mul_of_nonneg_right (Real.add_one_le_exp (-u)) (exp_pos u).le
  rw [← Real.exp_add,neg_add_cancel,Real.exp_zero] at hn
  rw [abs_of_nonneg (by linarith : 0 ≤ exp u - 1 - u)]
  have h : exp u - 1 - u ≤ (exp u - 1)*u := by nlinarith
  apply h.trans
  rcases le_total 0 u with hu|hu
  · rw [max_eq_left (by linarith : 1 ≤ exp u),sq,← mul_assoc]
    exact mul_le_mul_of_nonneg_right (by linarith) hu
  · rw [max_eq_right (Real.exp_le_one_iff.mpr hu),one_mul,sq]
    exact mul_le_mul_of_nonpos_right (by linarith) hu

variable {X : Type*} [MeasurableSpace X] {μ : Measure X}

/-- On a conditional probability space the gap contracts under averaging
of likelihood ratios. The tangent line is taken in the ratio variable. -/
theorem marginal_gap [IsProbabilityMeasure μ] {u : X → ℝ} {v : ℝ}
    (hi : Integrable (fun x ↦ exp (u x)) μ)
    (hg : Integrable (fun x ↦ exp (u x) - 1 - u x) μ)
    (hv : (∫ x, exp (u x) ∂μ) = exp v) :
    exp v - 1 - v ≤ ∫ x, exp (u x) - 1 - u x ∂μ := by
  let c := 1 - exp (-v)
  have hs (x : X) : exp v - 1 - v + c * (exp (u x) - exp v) ≤ exp (u x) - 1 - u x := by
    have h := add_one_le_exp (u x - v)
    rw [sub_eq_add_neg,exp_add] at h
    have he : exp v * exp (-v) = 1 := by rw [← exp_add,add_neg_cancel,exp_zero]
    unfold c
    linarith
  have hj : Integrable (fun x ↦ exp (u x) - exp v) μ := hi.sub (integrable_const _)
  have h := integral_mono (integrable_const (exp v - 1 - v) |>.add (hj.const_mul c)) hg hs
  simp only [Pi.add_apply] at h
  rw [integral_add (integrable_const _) (hj.const_mul c),integral_const_mul,
    integral_sub hi (integrable_const _),hv] at h
  simpa using h

/-- Both the observation space and its reference measure are arbitrary.
The common bound controls the exponential gap and squared linear terms. -/
theorem quadratic_of_gap (l : X → V → ℝ) (A : X → V →L[ℝ] ℝ) (p : V)
    (hm : ∀ᶠ q in 𝓝 p, Measurable fun x ↦ l x q)
    (hn : ∀ᶠ q in 𝓝 p, (∫ x, exp (l x q) ∂μ) = 1)
    (ha : ∀ h, Measurable fun x ↦ A x h)
    (hd : ∀ᵐ x ∂μ, HasFDerivAt (l x) (A x) p)
    (W : X → ℝ) (hw : Integrable W μ)
    (hb : ∀ᶠ q in 𝓝 p, ∀ᵐ x ∂μ,
      exp (l x p) * |exp (l x q - l x p) - 1 - (l x q - l x p)| ≤ W x * ‖q-p‖^2 ∧
      exp (l x p) * (A x (q-p))^2 ≤ W x * ‖q-p‖^2) :
    Tendsto (fun q ↦ ((∫ x, exp (l x p) * (l x q-l x p) ∂μ) +
      (∫ x, exp (l x p) * (A x (q-p))^2 ∂μ)/2)/‖q-p‖^2) (𝓝 p) (𝓝 0) := by
  let f (q : V) (x : X) := exp (l x q)
  let U (q : V) (x : X) := l x q-l x p
  let L (q : V) (x : X) := A x (q-p)
  let G (q : V) (x : X) := f p x * (exp (U q x)-1-U q x-(L q x)^2/2)
  have hp := hm.self_of_nhds
  have hg : ∀ᶠ q in 𝓝 p, Measurable (G q) := by
    filter_upwards [hm] with q hq
    exact hp.exp.mul ((((hq.sub hp).exp.sub measurable_const).sub (hq.sub hp)).sub
      (((ha (q-p)).pow_const 2).div_const 2))
  have hbound : ∀ᶠ q in 𝓝 p, ∀ᵐ x ∂μ, ‖G q x‖ ≤ (2*W x)*‖q-p‖^2 := by
    filter_upwards [hb] with q hq
    filter_upwards [hq] with x hx
    have hf : 0 < f p x := exp_pos _
    have h1 : f p x * |exp (U q x)-1-U q x| ≤ W x*‖q-p‖^2 := hx.1
    have h2 : f p x * (L q x)^2 ≤ W x*‖q-p‖^2 := hx.2
    unfold G
    rw [Real.norm_eq_abs,abs_mul,abs_of_pos hf]
    apply (mul_le_mul_of_nonneg_left (abs_sub _ _) hf.le).trans
    rw [abs_of_nonneg (by positivity : 0 ≤ (L q x)^2/2)]
    linarith [mul_nonneg hf.le (sq_nonneg (L q x))]
  have ht : Tendsto (fun q ↦ ∫ x, G q x/‖q-p‖^2 ∂μ) (𝓝 p) (𝓝 0) := by
    rw [← integral_zero X ℝ (μ:=μ)]
    apply tendsto_integral_filter_of_dominated_convergence _ _ _ ((hw.const_mul 2).abs)
    · filter_upwards [hd] with x hx
      simpa [G,U,L,mul_div_assoc] using (at_truth hx).const_mul (f p x)
    · filter_upwards [hg] with q hq
      exact (hq.div_const _).aestronglyMeasurable
    · filter_upwards [hbound,hb] with q hq hq'
      filter_upwards [hq,hq'] with x hx hx'
      rw [norm_div,Real.norm_of_nonneg (sq_nonneg _)]
      by_cases h : q=p
      · subst q
        simp [abs_nonneg]
      · exact ((div_le_iff₀ (pow_pos (norm_pos_iff.mpr (sub_ne_zero.mpr h)) 2)).mpr hx).trans (le_abs_self _)
  have ht' := ht.neg
  rw [neg_zero] at ht'
  apply ht'.congr'
  filter_upwards [hg,hbound,hb,hn] with q hq he hbq hnq
  have hgi : Integrable (G q) μ :=
    ((hw.const_mul 2).mul_const _).mono' hq.aestronglyMeasurable he
  have hli : Integrable (fun x ↦ f p x*(L q x)^2) μ := by
    apply (hw.mul_const (‖q-p‖^2)).mono' (hp.exp.mul ((ha (q-p)).pow_const 2)).aestronglyMeasurable
    filter_upwards [hbq] with x hx
    change ‖exp (l x p) * (A x (q-p))^2‖ ≤ _
    rw [Real.norm_of_nonneg (mul_nonneg (exp_pos _).le (sq_nonneg _))]
    exact hx.2
  have hfi : Integrable (f q) μ := Integrable.of_integral_ne_zero (hnq.trans_ne one_ne_zero)
  have hpi : Integrable (f p) μ := Integrable.of_integral_ne_zero (hn.self_of_nhds.trans_ne one_ne_zero)
  have hid : (fun x ↦ f p x * U q x) =
      fun x ↦ (f q x-f p x)-G q x-f p x*(L q x)^2/2 := by
    funext x
    have he' : f p x * exp (U q x) = f q x := by
      unfold f U
      rw [← exp_add,show l x p + (l x q - l x p) = l x q by ring]
    unfold G
    rw [← he']
    ring
  change -(∫ x, G q x/‖q-p‖^2 ∂μ) =
    ((∫ x, f p x * U q x ∂μ) + (∫ x, f p x*(L q x)^2 ∂μ)/2)/‖q-p‖^2
  have hi₁ : Integrable (fun x ↦ f q x - f p x) μ := hfi.sub hpi
  have hi₂ : Integrable (fun x ↦ f q x - f p x - G q x) μ := hi₁.sub hgi
  rw [hid,integral_sub hi₂ (hli.div_const 2),
    integral_sub hi₁ hgi,integral_sub hfi hpi,integral_div,integral_div,
    show (∫ x, f q x ∂μ) = 1 from hnq,show (∫ x, f p x ∂μ) = 1 from hn.self_of_nhds]
  ring

/-- Both the observation space and its reference measure are arbitrary.
The common bound controls squared increments and squared linear terms. -/
theorem quadratic (l : X → V → ℝ) (A : X → V →L[ℝ] ℝ) (p : V)
    (hm : ∀ᶠ q in 𝓝 p, Measurable fun x ↦ l x q)
    (hn : ∀ᶠ q in 𝓝 p, (∫ x, exp (l x q) ∂μ) = 1)
    (ha : ∀ h, Measurable fun x ↦ A x h)
    (hd : ∀ᵐ x ∂μ, HasFDerivAt (l x) (A x) p)
    (W : X → ℝ) (hw : Integrable W μ)
    (hb : ∀ᶠ q in 𝓝 p, ∀ᵐ x ∂μ,
      max (exp (l x q)) (exp (l x p)) * (l x q - l x p)^2 ≤ W x * ‖q-p‖^2 ∧
      exp (l x p) * (A x (q-p))^2 ≤ W x * ‖q-p‖^2) :
    Tendsto (fun q ↦ ((∫ x, exp (l x p) * (l x q-l x p) ∂μ) +
      (∫ x, exp (l x p) * (A x (q-p))^2 ∂μ)/2)/‖q-p‖^2) (𝓝 p) (𝓝 0) := by
  apply quadratic_of_gap l A p hm hn ha hd W hw
  filter_upwards [hb] with q hq
  filter_upwards [hq] with x hx
  refine ⟨?_,hx.2⟩
  have he : exp (l x p) * exp (l x q-l x p) = exp (l x q) := by
    rw [← exp_add,show l x p + (l x q - l x p) = l x q by ring]
  have h := mul_le_mul_of_nonneg_left (gap (u:=l x q-l x p)) (exp_pos (l x p)).le
  rw [← mul_assoc,mul_max_of_nonneg _ _ (exp_pos _).le,he,mul_one] at h
  exact h.trans hx.1

/-- A familiar sufficient condition for the two increment inequalities. -/
theorem secants {l : V → ℝ} {p q : V} {r D B : ℝ} (hr : 0 < r)
    (hq : q ∈ Metric.closedBall p r) (s : V → V →L[ℝ] ℝ)
    (hd : ∀ t ∈ Metric.closedBall p r, HasFDerivAt l (s t) t)
    (hf : ∀ t ∈ Metric.closedBall p r, exp (l t) ≤ D)
    (hs : ∀ t ∈ Metric.closedBall p r, ‖s t‖^2 ≤ B) :
    max (exp (l q)) (exp (l p)) * (l q-l p)^2 ≤ D*B*‖q-p‖^2 ∧
    exp (l p) * (s p (q-p))^2 ≤ D*B*‖q-p‖^2 := by
  have hp := Metric.mem_closedBall_self (x:=p) hr.le
  have hB := (sq_nonneg _).trans (hs p hp)
  have hD := (exp_pos _).le.trans (hf p hp)
  have h (t : V) (ht : t ∈ Metric.closedBall p r) : ‖s t‖ ≤ √B :=
    Real.le_sqrt_of_sq_le (hs t ht)
  have bound (a b : ℝ) (ha : a ≤ D) (hb : ‖b‖ ≤ √B * ‖q-p‖) :
      a*b^2 ≤ D*B*‖q-p‖^2 := by
    have hh := pow_le_pow_left₀ (norm_nonneg _) hb 2
    rw [Real.norm_eq_abs,sq_abs,mul_pow,Real.sq_sqrt hB] at hh
    rw [mul_assoc D]
    exact mul_le_mul ha hh (sq_nonneg _) hD
  refine ⟨bound _ _ (max_le (hf q hq) (hf p hp)) ?_,bound _ _ (hf p hp) ?_⟩
  · exact (convex_closedBall p r).norm_image_sub_le_of_norm_hasFDerivWithin_le
      (fun t ht ↦ (hd t ht).hasFDerivWithinAt) h hp hq
  · exact ((s p).le_opNorm _).trans (mul_le_mul_of_nonneg_right (h p hp) (norm_nonneg _))

#print axioms marginal_gap
#print axioms quadratic_of_gap
#print axioms quadratic
#print axioms secants
end Asymptotics.Contrast

namespace Asymptotics.StudentSmallDf
open Asymptotics.StudentCommon
open Asymptotics.Face.StudentT (logDensity)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

private theorem proj_meas {p : V} (hp : p ∈ posDomain) (v : V) :
    Measurable fun x ↦ innerSL ℝ (gradient x p) v := by
  have hc : Continuous (fun x ↦ gradient x p) :=
    (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
      (continuous_pi fun i ↦ scoreCoord_continuous p hp i)
  exact (hc.inner continuous_const).measurable

private theorem normed {p : V} (hp : p ∈ posDomain) :
    ∀ᶠ q in 𝓝 p, (∫ x, exp (logDensity x q)) = 1 := by
  filter_upwards [posDomain_open.mem_nhds hp] with q hq
  exact density_integral (le_of_lt (show 0 < q 2 from hq))

private theorem bounds {p : V} (hp : p ∈ posDomain) :
    ∃ W : ℝ → ℝ, Integrable W ∧ ∀ᶠ q in 𝓝 p, ∀ᵐ x : ℝ,
      max (density q x) (density p x) * (logDensity x q-logDensity x p)^2 ≤ W x * ‖q-p‖^2 ∧
      density p x * (innerSL ℝ (gradient x p) (q-p))^2 ≤ W x * ‖q-p‖^2 := by
  obtain ⟨r,hr,hball,a,b,C,B,hb,hab,hC,hB,hD,hE⟩ := local_envelopes hp
  let W (x : ℝ) := (C*(1+x^2)^(-a))*(B*weight b x)
  refine ⟨W,?_,?_⟩
  · apply ((weighted_kernel_integrable hab).const_mul (C*B)).congr
    filter_upwards [] with x
    unfold W
    ring
  filter_upwards [Metric.closedBall_mem_nhds p hr] with q hq
  filter_upwards [] with x
  have hs (t : V) (ht : t ∈ Metric.closedBall p r) :
      ‖innerSL ℝ (gradient x t)‖^2 ≤ B*weight b x := by
    rw [innerSL_apply_norm]
    exact (hE x t ht).2
  exact Contrast.secants (l:=logDensity x) (D:=C*(1+x^2)^(-a)) (B:=B*weight b x)
    hr hq (fun t ↦ innerSL ℝ (gradient x t))
    (fun t ht ↦ hasFDerivAt_logDensity x (hball ht)) (hD x) hs

private theorem raw_expansion {p : V} (hp : p ∈ posDomain) :
    Tendsto (fun q ↦ ((∫ x, density p x * (logDensity x q-logDensity x p)) +
      (∫ x, density p x * (innerSL ℝ (gradient x p) (q-p))^2)/2)/‖q-p‖^2)
        (𝓝 p) (𝓝 0) := by
  obtain ⟨W,hw,hW⟩ := bounds hp
  exact Contrast.quadratic logDensity (fun x ↦ innerSL ℝ (gradient x p)) p
    (Eventually.of_forall measurable_logDensity) (normed hp) (proj_meas hp)
    (ae_of_all _ fun x ↦ hasFDerivAt_logDensity x hp) W hw hW

private theorem moment {p : V} (hp : p ∈ posDomain) (v : V) :
    (∫ x, density p x * (innerSL ℝ (gradient x p) v)^2) = ⟪op (information p) v,v⟫_ℝ := by
  have hv := score_variance hp v
  rw [variance_eq_integral (score_projection_memLp hp v).aemeasurable,
    score_projection_mean hp] at hv
  simp only [sub_zero] at hv
  rw [integral_law] at hv
  exact hv

/-- No lower bound on positive degrees of freedom is needed. -/
theorem contrast_expansion {p : V} (hp : p ∈ posDomain) :
    Tendsto (fun q ↦ ((∫ x, logDensity x q - logDensity x p ∂law p) +
      ⟪op (information p) (q-p),q-p⟫_ℝ/2)/‖q-p‖^2) (𝓝 p) (𝓝 0) := by
  apply (raw_expansion hp).congr'
  filter_upwards [] with q
  rw [moment hp,integral_law]
#print axioms contrast_expansion
end Asymptotics.StudentSmallDf

namespace Asymptotics.Contrast.Laplace
noncomputable def logf (x q : ℝ) := -|x-q| - log 2

theorem normalized (q : ℝ) : (∫ x, exp (logf x q)) = 1 := by
  unfold logf
  rw [integral_sub_right_eq_self (fun x : ℝ ↦ exp (-|x| - log 2)) q]
  simp_rw [Real.exp_sub,Real.exp_log (by norm_num : (0:ℝ)<2)]
  rw [integral_div, show (∫ z : ℝ, Real.exp (-|z|)) = 2 * ∫ z in Ioi (0 : ℝ), Real.exp (-z)
    from integral_comp_abs (f := fun z : ℝ ↦ Real.exp (-z)), integral_exp_neg_Ioi_zero]
  norm_num

/-- A discontinuous score at a moving join. Unit scale, arbitrary location. -/
theorem expansion (p : ℝ) :
    Tendsto (fun q ↦ ((∫ x, exp (logf x p) * (logf x q-logf x p)) +
      (q-p)^2/2)/‖q-p‖^2) (𝓝 p) (𝓝 0) := by
  let A (x : ℝ) : ℝ →L[ℝ] ℝ :=
    if p < x then ContinuousLinearMap.id ℝ ℝ else -(ContinuousLinearMap.id ℝ ℝ)
  have hs (x v : ℝ) : (A x v)^2 = v^2 := by unfold A; split <;> simp
  have hm (v : ℝ) : Measurable fun x ↦ A x v := by
    have h : Measurable (fun x : ℝ ↦ if p < x then v else -v) :=
      Measurable.ite (measurableSet_Ioi (a:=p)) measurable_const measurable_const
    convert h using 1
    funext x
    unfold A
    split <;> simp
  have hd : ∀ᵐ x : ℝ, HasFDerivAt (logf x) (A x) p := by
    filter_upwards [volume.ae_ne p] with x hx
    have h := (hasFDerivAt_id (𝕜:=ℝ) p).const_sub x
    rcases lt_or_gt_of_ne hx with h₁|h₁
    · simpa only [A,ite_eq_right (not_lt.mpr h₁.le),neg_neg] using!
        ((h.abs_of_neg (sub_neg.mpr h₁)).neg.sub_const (log 2))
    · simpa only [A,ite_eq_left h₁,neg_neg] using!
        ((h.abs_of_pos (sub_pos.mpr h₁)).neg.sub_const (log 2))
  have hi : Integrable (fun x ↦ exp (logf x p)) :=
    Integrable.of_integral_ne_zero ((normalized p).trans_ne one_ne_zero)
  have ht := quadratic logf A p (Eventually.of_forall fun q ↦ by unfold logf; fun_prop)
    (Eventually.of_forall normalized) hm hd _ (hi.mul_const (exp 1)) (by
      filter_upwards [Metric.ball_mem_nhds p zero_lt_one] with q hq
      rw [Metric.mem_ball,Real.dist_eq] at hq
      filter_upwards [] with x
      have hu : |logf x q-logf x p| ≤ |q-p| := by
        unfold logf
        rw [sub_sub_sub_cancel_right,neg_sub_neg]
        simpa [show x-p-(x-q) = q-p by ring] using abs_abs_sub_abs_le (x-p) (x-q)
      have hp : exp (logf x p) ≤ exp (logf x p)*exp 1 :=
        le_mul_of_one_le_right (exp_pos _).le (one_le_exp (by norm_num))
      have hD : exp (logf x q) ≤ exp (logf x p)*exp 1 := by
        rw [← exp_add,exp_le_exp]
        linarith [(le_abs_self _).trans hu]
      rw [hs,Real.norm_eq_abs,sq_abs]
      refine ⟨mul_le_mul (max_le hD hp) ?_ (sq_nonneg _) (by positivity),
        mul_le_mul_of_nonneg_right hp (sq_nonneg _)⟩
      simpa only [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) hu 2)
  simpa only [hs,integral_mul_const,normalized,one_mul] using ht
#print axioms expansion
end Asymptotics.Contrast.Laplace
