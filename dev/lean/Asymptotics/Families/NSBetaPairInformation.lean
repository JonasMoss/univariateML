module

public import Asymptotics.Families.NSBetaMixedScores
import all Asymptotics.Edge.General

set_option linter.style.header false

/-!
# A regular beta endpoint with the other endpoint held at truth

The score variance and the negative expected second derivative agree.
The normalizing width contributes to both calculations.

## Deviations

The left shape is above two. The right shape can be any positive value.
Only the one-sided oracle is studied here, on the standardized interval.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.NSBetaPairRegular
open NSBetaEdge Endpoint
variable {a b : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def info (a b : ℝ) := b * (a + b - 1) / (a - 2)
noncomputable def score (a b x : ℝ) := (a - 1) * x⁻¹ - (a + b - 1)
noncomputable def influence (a b x : ℝ) := score a b x / info a b
noncomputable def normal (a b : ℝ) := gaussianReal 0 (info a b)⁻¹.toNNReal
instance (a b : ℝ) : IsProbabilityMeasure (normal a b) := by unfold normal; infer_instance

theorem info_pos (ha : 2 < a) (hb : 0 < b) : 0 < info a b :=
  div_pos (mul_pos hb (by linarith)) (sub_pos.mpr ha)

theorem inverse_square (ha : 2 < a) (hb : 0 < b) :
    (a - 1) * (∫ x, x⁻¹^2 ∂betaMeasure a b) = (a + b - 1) + info a b := by
  have ha1 : 1 < a := by linarith
  have h1 : 1 < a - 1 := by linarith
  have hm := inverse_mean h1 hb
  have hpdf (q : ℝ) (hq : 0 < q) (x : ℝ) : 0 ≤ betaPDFReal q b x := by
    by_cases hx : 0 < x ∧ x < 1
    · exact (betaPDFReal_pos hx.1 hx.2 hq hb).le
    · simp [betaPDFReal,hx]
  have H : (∫ x, x⁻¹^2 ∂betaMeasure a b) =
      (a + b - 1)/(a - 1) * ∫ x, x⁻¹ ∂betaMeasure (a-1) b := by
    unfold betaMeasure betaPDF
    rw [integral_withDensity_eq_integral_toReal_smul (measurable_betaPDFReal _ _).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),
      integral_withDensity_eq_integral_toReal_smul (measurable_betaPDFReal _ _).ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),← integral_const_mul]
    apply integral_congr_ae
    filter_upwards with x
    rw [ENNReal.toReal_ofReal (hpdf a (by linarith) _),
      ENNReal.toReal_ofReal (hpdf (a-1) (by linarith) _),smul_eq_mul,smul_eq_mul,
      sq,← mul_assoc,NSBetaMixedScores.inverse_pdf ha1 hb,mul_assoc]
  rw [H,← mul_assoc,mul_div_cancel₀ _ (sub_pos.mpr ha1).ne']
  unfold info
  rw [show a-1-1 = a-2 by ring] at hm
  field_simp
  simp only [one_div]
  linear_combination (a+b-1) * hm

theorem inverse_memLp (ha : 2 < a) (hb : 0 < b) :
    MemLp (fun x : ℝ ↦ x⁻¹) 2 (betaMeasure a b) := by
  have ha0 : 0 < a := by linarith
  let := isProbabilityMeasureBeta ha0 hb
  have he := edge ha0 hb
  exact (memLp_two_iff_integrable_sq (by fun_prop)).2
    (Edge.inverse_moment_integrable he.1 he.2 2 (by simpa using ha))

theorem influence_memLp (ha : 2 < a) (hb : 0 < b) :
    MemLp (influence a b) 2 (betaMeasure a b) := by
  let := isProbabilityMeasureBeta (show 0 < a by linarith) hb
  unfold influence
  simp only [div_eq_mul_inv]
  exact (((inverse_memLp ha hb).const_mul (a-1)).sub (memLp_const (a+b-1))).mul_const _

theorem variance (ha : 2 < a) (hb : 0 < b) :
    Var[fun x ↦ (a-1)*x⁻¹; betaMeasure a b] = info a b := by
  let := isProbabilityMeasureBeta (show 0 < a by linarith) hb
  rw [variance_eq_sub ((inverse_memLp ha hb).const_mul (a-1))]
  change (∫ x, ((a-1)*x⁻¹)^2 ∂betaMeasure a b) -
    (∫ x, (a-1)*x⁻¹ ∂betaMeasure a b)^2 = _
  simp_rw [mul_pow,integral_const_mul,inverse_mean (show 1 < a by linarith) hb]
  rw [sq (a-1),mul_assoc,inverse_square ha hb]
  unfold info
  field_simp
  ring

theorem score_limit (ha : 2 < a) (hb : 0 < b) (s : IIDSample P (betaMeasure a b)) :
    TendstoInDistribution (normalizedScore s (score a b)) atTop id
      (fun _ ↦ P) (gaussianReal 0 (info a b).toNNReal) := by
  have ha0 : 0 < a := by linarith
  let := isProbabilityMeasureBeta ha0 hb
  have he := edge ha0 hb
  have H := Edge.Gaussian.regular_truth_clt he.1 he.2 ha s
  rw [variance ha hb] at H
  apply H.congr _ EventuallyEq.rfl
  intro n
  filter_upwards with w
  unfold Edge.score normalizedScore score
  simp only [smul_eq_mul,add_zero,mul_inv,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
  have hm := inverse_mean (show 1 < a by linarith) hb
  linear_combination - (n:ℝ) / √(n:ℝ) * hm

omit [IsProbabilityMeasure P] in
theorem influence_eq (s : IIDSample P (betaMeasure a b)) (n : ℕ) (w : Ω) :
    normalizedScore s (influence a b) n w = normalizedScore s (score a b) n w / info a b := by
  unfold normalizedScore influence
  rw [← Finset.sum_div,smul_eq_mul,smul_eq_mul,mul_div_assoc]

theorem oracle_limit (ha : 2 < a) (hb : 0 < b) (s : IIDSample P (betaMeasure a b)) :
    TendstoInDistribution (normalizedScore s (influence a b)) atTop id
      (fun _ ↦ P) (normal a b) := by
  let T (x : ℝ) := x / info a b
  let Q := gaussianReal 0 (info a b).toNNReal
  have H := (score_limit ha hb s).continuous_comp (show Continuous T by unfold T; fun_prop)
  have hJ := info_pos ha hb
  have he : (⟨Q.map (T ∘ id),inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨(normal a b).map id,inferInstance⟩ := by
    apply Subtype.ext
    change Q.map (T ∘ id) = (normal a b).map id
    unfold T Q normal
    rw [Function.comp_id,gaussianReal_map_div_const,zero_div,Measure.map_id]
    congr 2
    apply NNReal.eq
    simp only [NNReal.coe_div,Real.coe_toNNReal _ hJ.le,NNReal.coe_mk,
      Real.coe_toNNReal _ (inv_nonneg.mpr hJ.le)]
    field_simp
  have h : TendstoInDistribution (fun n ↦ T ∘ normalizedScore s (score a b) n) atTop id
      (fun _ ↦ P) (normal a b) :=
    ⟨H.forall_aemeasurable,aemeasurable_id,he ▸ H.tendsto⟩
  exact h.congr (fun n ↦ ae_of_all _ fun w ↦ (influence_eq s n w).symm) EventuallyEq.rfl

end Asymptotics.NSBetaPairRegular
end
