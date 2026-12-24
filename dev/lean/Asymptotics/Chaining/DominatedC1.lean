module

public import Asymptotics.Chaining.NormalizedShellMean
public import Asymptotics.Chaining.Local
public import Asymptotics.Local.C1Remainder

set_option linter.style.header false

/-! # Local likelihood from density and score envelopes

## Deviations

This constructor uses a finite log density on a common carrier. It needs
an L⁴ score envelope under the truth and a density envelope integrable
against its square. The score increment bound is radial at the truth.
No derivative of the score is used.
-/

public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal
namespace Asymptotics.Chaining
variable {d : ℕ} {X : Type*} [MeasurableSpace X] {μ ν : Measure X} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- Convert a bound on densities under the reference measure to a bound
on likelihood ratios under the truth, then use normalization for the mean. -/
theorem dominatedC1 (p : InteriorPoint V) (ℓ : X → V → ℝ) (S : X → V → V)
    {I : Matrix (Fin d) (Fin d) ℝ} (mom : ScoreMoments ν (fun x ↦ S x p.truth) I)
    (J : V ≃L[ℝ] V) (hJ : (J : V →L[ℝ] V) = op I)
    (hlaw : ν = μ.withDensity (fun x ↦ ENNReal.ofReal (exp (ℓ x p.truth))))
    {r : ℝ} (hr : 0 < r) (hball : Metric.closedBall p.truth r ⊆ p.domain)
    (hm : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hn : ∀ q ∈ p.domain, (∫ x, exp (ℓ x q) ∂μ) = 1)
    (hd : ∀ x q, q ∈ p.domain → HasFDerivAt (ℓ x) (innerSL ℝ (S x q)) q)
    (L M : X → ℝ) (hL : ∀ x, 0 ≤ L x) (hlp : MemLp L 4 ν)
    (hi : Integrable (fun x ↦ M x * L x ^ 2) μ)
    (hf : ∀ x q, q ∈ Metric.closedBall p.truth r → exp (ℓ x q) ≤ M x)
    (hs : ∀ x q, q ∈ Metric.closedBall p.truth r → ‖S x q‖ ≤ L x)
    (hc : ∀ x q, q ∈ Metric.closedBall p.truth r →
      ‖S x q - S x p.truth‖ ≤ L x * ‖q - p.truth‖) :
    Nonempty (C1LocalLikelihood ν p ℓ (fun x ↦ S x p.truth) J) := by
  let f x := exp (ℓ x p.truth)
  let D x := 2 * (M x * L x ^ 2) / f x
  have hp (x) : 0 < f x := exp_pos _
  have hD : Integrable D ν := by
    rw [hlaw,integrable_withDensity_iff_integrable_smul' (hm _).exp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    convert hi.const_mul 2 using 1
    funext x
    rw [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul]
    exact mul_div_cancel₀ _ (hp x).ne'
  have hb (h : V) (hh : ‖h‖ ≤ r) : p.truth+h ∈ Metric.closedBall p.truth r := by
    rwa [Metric.mem_closedBall,dist_eq_norm,add_sub_cancel_left]
  have hnorm (h : V) (hh : ‖h‖ ≤ r) :
      (∫ x, exp (ℓ x (p.truth+h)-ℓ x p.truth) ∂ν) = 1 := by
    rw [hlaw,integral_withDensity_eq_integral_toReal_smul (hm _).exp.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),← hn _ (hball (hb h hh))]
    apply integral_congr_ae
    filter_upwards [] with x
    rw [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul,exp_sub,mul_div_cancel₀ _ (exp_pos _).ne']
  have h4 : Integrable (fun x ↦ (2*L x)^4) ν := by
    have h := (integrable_norm_rpow_iff hlp.aestronglyMeasurable
      (by norm_num : (4:ℝ≥0∞)≠0) (by norm_num : (4:ℝ≥0∞)≠∞)).mpr hlp
    simpa [mul_pow,Real.norm_of_nonneg (hL _),Real.rpow_natCast] using h.const_mul ((2:ℝ)^4)
  obtain ⟨ha,hm',hl,K,hk⟩ := C1RemainderCommon.remainder_class hr ℓ
    (fun x q ↦ innerSL ℝ (S x q)) L hL hlp h4 (fun q _ ↦ hm q)
    (fun v ↦ mom.measurable_score.inner measurable_const) (fun x q hq ↦ hd x q (hball hq))
    (fun x q hq ↦ by rw [← map_sub,innerSL_apply_norm]; exact hc x q hq)
  refine ⟨⟨r,hr,hball,
    fun q x ↦ C1RemainderCommon.remainder (ℓ x) p.truth (innerSL ℝ (S x p.truth)) q,
    fun q x ↦ C1RemainderCommon.expansion (ℓ x) p.truth
    (innerSL ℝ (S x p.truth)) q,fun x ↦ C1RemainderCommon.remainder_truth _ _ _,
    ha,hm',hl,K,hk,?_,?_,?_⟩⟩
  · have hbound (h : V) (hh : ‖h‖ ≤ r) (x : X) :
        (1+exp (ℓ x (p.truth+h)-ℓ x p.truth))/2*L x^2+L x^2/2 ≤ D x := by
      unfold D
      rw [exp_sub,le_div_iff₀ (hp x)]
      unfold f
      field_simp
      nlinarith only [mul_le_mul_of_nonneg_right (hf x _ (hb h hh)) (sq_nonneg (L x)),
        mul_le_mul_of_nonneg_right (hf x _ (Metric.mem_closedBall_self hr.le)) (sq_nonneg (L x)),
        mul_nonneg (exp_pos (ℓ x p.truth)).le (sq_nonneg (L x))]
    have hsecond (v : V) : (∫ x, ⟪S x p.truth,v⟫^2 ∂ν) = ⟪J v,v⟫ := by
      have hv := mom.variance v
      rw [variance_eq_sub (mom.square_integrable v),mom.centered v,
        zero_pow (by decide : 2 ≠ 0),sub_zero] at hv
      change _ = ⟪(J : V →L[ℝ] V) v,v⟫
      rw [hJ]
      exact hv
    intro ε he
    obtain ⟨δ,hδ,hq⟩ := normalized_mean_expansion p.truth ℓ S J hr hm
      (fun x q hq ↦ hd x q (hball hq)) mom.measurable_score L D hL
      (hlp.integrable (by norm_num)) hs hD hbound hnorm mom.square_integrable mom.centered hsecond ε he
    refine ⟨δ,hδ,fun q hqn ↦ ?_⟩
    rw [← integral_const_mul]
    have ht := hq (q.val-p.truth) (by simpa only [Metric.mem_closedBall,dist_eq_norm] using q.prop)
      (by rwa [dist_eq_norm] at hqn)
    have he (x : X) : shellResidual ℓ (fun t ↦ S t p.truth) p.truth (q.val-p.truth) x =
        ‖q.val-p.truth‖ * C1RemainderCommon.remainder (ℓ x) p.truth (innerSL ℝ (S x p.truth)) q.val := by
      rw [shellResidual,add_sub_cancel,C1RemainderCommon.expansion (ℓ x) p.truth
        (innerSL ℝ (S x p.truth)) q.val,innerSL_apply_apply,add_sub_cancel_left]
    simp_rw [he] at ht
    exact ht
  · intro x y
    change ⟪(J : V →L[ℝ] V) x,y⟫ = ⟪(J : V →L[ℝ] V) y,x⟫
    rw [hJ]
    exact (information_inner_comm mom.posDef.isHermitian x y).trans (real_inner_comm _ _)
  · intro x hx
    change 0 < ⟪(J : V →L[ℝ] V) x,x⟫
    rw [hJ,real_inner_comm,Matrix.inner_toEuclideanCLM]
    exact mom.posDef.dotProduct_mulVec_pos (fun h ↦ hx (WithLp.ofLp_injective 2 h))

/-- Quadratic scores under an exponential density envelope. -/
theorem quadraticScoreEnvelope {ν : Measure ℝ} {B a : ℝ} (hB : 0 < B) (C : ℝ)
    (h8 : Integrable (fun x : ℝ ↦ (1+|x|)^8) ν)
    (htail : Integrable (fun x : ℝ ↦ (1+|x|)^4*exp (-a*|x|))) :
    MemLp (fun x : ℝ ↦ B*(1+|x|)^2) 4 ν ∧
      Integrable (fun x : ℝ ↦ C*exp (-a*|x|)*(B*(1+|x|)^2)^2) := by
  let L (x : ℝ) := B*(1+|x|)^2
  have hn (x : ℝ) : 0≤L x := by unfold L; positivity
  have hm : AEStronglyMeasurable L ν := by unfold L; fun_prop
  have h4 : Integrable (fun x ↦ (L x)^4) ν := by
    convert h8.const_mul (B^4) using 1
    funext x
    unfold L
    ring
  have hLp : MemLp L 4 ν := by
    apply (integrable_norm_rpow_iff hm (by norm_num : (4:ℝ≥0∞)≠0) (by norm_num : (4:ℝ≥0∞)≠∞)).mp
    simpa [Real.norm_of_nonneg (hn _),Real.rpow_natCast] using h4
  refine ⟨hLp,?_⟩
  convert htail.const_mul (C*B^2) using 1
  funext x
  ring

end Asymptotics.Chaining
end
