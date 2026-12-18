module

public import Asymptotics.Families.TukeyContactTies
public import Mathlib.MeasureTheory.Integral.Pi
import all Asymptotics.Families.TukeyHeldScaleSmoothContact
import all Asymptotics.Families.TukeyHeldScaleSelection
import all Asymptotics.Families.TukeyHeldJumpConfinement
import all Asymptotics.Families.TukeyHeldJumpEndpoints
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false

/-!
# A one-sided density bound for reflected samples

## Deviations

The comparison is on the open sampling support. It only uses first
order convexity in the location displacement.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.TukeyLambdaRegular.Contact
open UnivariateML.LocScaleTukeyLambda
open UnivariateML.Endpoint
variable {n : ℕ} {l : ℝ}

def Q (n : ℕ) (l : ℝ) := Measure.pi fun _ : Fin n ↦ boundedQuantileLaw 0 1 l

theorem prob (n : ℕ) (h : 0 < l) : IsProbabilityMeasure (Q n l) := by
  let := boundedQuantileLaw_probability 0 1 h
  unfold Q
  infer_instance

def base (h : 0 < l) := (Ioo (-1 / l) (1 / l)).indicator (clampedDensity h 0 1)

def rho (h : 0 < l) (x : Fin n → ℝ) := ∏ i, base h (x i)

theorem base_nonneg (hl : 1 < l) (z : ℝ) : 0 ≤ base (zero_lt_one.trans hl : 0 < l) z :=
  indicator_nonneg (fun _ _ ↦ (clampedDensity_pos hl one_pos 0 _).le) _

theorem base_integrable (h : 0 < l) : Integrable (base h) := by
  apply (integrable_indicator_iff measurableSet_Ioo).mpr
  have hc : Continuous (clampedDensity h 0 1) := by
    unfold clampedDensity
    simp only [sub_zero, div_one]
    exact (weight_continuousOn l).comp_continuous (clampedCDF_continuous h) (clampedCDF_mem h)
  exact (hc.integrableOn_Icc).mono_set Ioo_subset_Icc_self

theorem density (n : ℕ) (hl : 1 < l) :
    Q n l = volume.withDensity (fun x ↦ ENNReal.ofReal (rho (zero_lt_one.trans hl : 0 < l) x)) := by
  let h : 0 < l := zero_lt_one.trans hl
  let := boundedQuantileLaw_probability 0 1 h
  have he : boundedQuantileLaw 0 1 l = volume.withDensity (fun x ↦ ENNReal.ofReal (base h x)) := by
    rw [boundedQuantileLaw_density one_pos hl]
    congr 1
    funext x
    simp only [leftEdge, rightEdge, zero_sub, zero_add, neg_div, base]
    simp [indicator, apply_ite ENNReal.ofReal]
  apply Measure.pi_eq
  intro s hs
  let μ (i : Fin n) : Measure ℝ := volume.restrict (s i)
  have hi (i : Fin n) : Integrable (base h) (μ i) := (base_integrable h).restrict
  have hn (i : Fin n) : 0 ≤ᵐ[μ i] base h := Eventually.of_forall (base_nonneg hl)
  have hp : Integrable (rho h) (Measure.pi μ) :=
    Integrable.fintype_prod (f := fun _ ↦ base h) hi
  have hnn : 0 ≤ᵐ[Measure.pi μ] rho h :=
    Eventually.of_forall fun x ↦ Finset.prod_nonneg fun i _ ↦ base_nonneg hl (x i)
  rw [withDensity_apply _ (MeasurableSet.pi Set.countable_univ fun i _ ↦ hs i),
    show (volume : Measure (Fin n → ℝ)) = Measure.pi (fun _ ↦ volume) from rfl,
    Measure.restrict_pi_pi, ← ofReal_integral_eq_lintegral_ofReal hp hnn]
  unfold rho
  rw [integral_fintype_prod_eq_prod (fun _ : Fin n ↦ base h),
    ENNReal.ofReal_prod_of_nonneg (fun i _ ↦ integral_nonneg_of_ae (hn i))]
  exact Finset.prod_congr rfl fun i _ ↦ by
    rw [he, withDensity_apply _ (hs i), ofReal_integral_eq_lintegral_ofReal (hi i) (hn i)]

theorem rho_exp (hl : 1 < l) {x : Fin n → ℝ} (hx : inside l x) :
    let h : 0 < l := zero_lt_one.trans hl
    rho h x = exp (∑ i, ell h (x i)) := by
  intro h
  rw [Real.exp_sum]
  refine Finset.prod_congr rfl fun i _ ↦ ?_
  rw [base, indicator_of_mem (hx i), ell, Real.exp_log
    ((weight_pos (clampedCDF_mem h _)).mpr (Or.inl (not_lt.mpr hl.le)))]
  simp [clampedDensity]

def cost (hn : 0 < n) (h : 0 < l) (x : Fin n → ℝ) :=
  (sampleMin hn x + sampleMax hn x) * ∑ i, jumpLocationScore h (x i)

theorem tangent (hl : 1 < l) (h2 : l < 2) {x y : ℝ}
    (hx : x ∈ Ioo (-1 / l) (1 / l)) (hy : y ∈ Icc (-1 / l) (1 / l)) :
    let h : 0 < l := zero_lt_one.trans hl
    (x-y) * jumpLocationScore h x ≤ ell h y - ell h x := by
  intro h
  have hc : ConvexOn ℝ (Icc (-1 / l) (1 / l)) (ell h) := (jump_log_strictConvex hl h2).convexOn
  have hd : HasDerivAt (ell h) (-jumpLocationScore h x) x := by
    rw [jumpLocationScore, neg_neg]
    exact jump_log_deriv hl hx
  rcases lt_trichotomy x y with hxy | rfl | hxy
  · have hs := hc.le_slope_of_hasDerivAt (Ioo_subset_Icc_self hx) hy hxy hd
    rw [slope_def_field] at hs
    nlinarith only [(le_div_iff₀ (sub_pos.mpr hxy)).mp hs]
  · simp
  · have hs := hc.slope_le_of_hasDerivAt hy (Ioo_subset_Icc_self hx) hxy hd
    rw [slope_def_field] at hs
    nlinarith only [(div_le_iff₀ (sub_pos.mpr hxy)).mp hs]

theorem reflected_bound (hn : 0 < n) (hl : 1 < l) (h2 : l < 2)
    {x : Fin n → ℝ} (hx : inside l x) :
    let h : 0 < l := zero_lt_one.trans hl
    exp (cost hn h x) * rho h x ≤ rho h (flip hn x) := by
  intro h
  rw [rho_exp hl hx, rho_exp hl (flip_inside hn hx), ← exp_add, exp_le_exp, ← le_sub_iff_add_le,
    ← Finset.sum_sub_distrib, cost, Finset.mul_sum]
  apply Finset.sum_le_sum
  intro i _
  have hr := flip_inside hn hx i
  have hy : -flip hn x i ∈ Icc (-1 / l) (1 / l) := by
    constructor <;> linarith [hr.1, hr.2, show -1 / l = -(1 / l) by ring]
  have ht := tangent hl h2 (hx i) hy
  dsimp only at ht
  rw [ell_neg h (Ioo_subset_Icc_self hr), show x i - -flip hn x i =
    sampleMin hn x + sampleMax hn x by unfold flip; ring] at ht
  exact ht


theorem score_meas (h : 0 < l) : Measurable (jumpLocationScore h) := by
  have hc := (clampedCDF_continuous h).measurable
  unfold jumpLocationScore jumpClampedSlope jumpLogSlope jumpWeightSlope jumpWeightDenom
  fun_prop

theorem cost_meas (hn : 0 < n) (h : 0 < l) : Measurable (cost hn h) :=
  ((lo_meas hn).add (hi_meas hn)).mul (Finset.measurable_fun_sum _ fun i _ ↦
    (score_meas h).comp (measurable_pi_apply i))

theorem flip_compare (hn : 0 < n) (hl : 1 < l) (h2 : l < 2)
    {F : Set (Fin n → ℝ)} (hF : MeasurableSet F) (hs : ∀ x ∈ F, inside l x)
    {ε : ℝ} (hε : 0 < ε) :
    (Q n l).real F ≤ (Q n l).real (flip hn ⁻¹' F) + ε +
      (Q n l).real {x | ε ≤ |cost hn (zero_lt_one.trans hl) x|} := by
  let h := zero_lt_one.trans hl
  let := prob n h
  let B := {x | ε ≤ |cost hn h x|}
  let G := F \ B
  have hg : MeasurableSet G := hF.diff (measurableSet_le measurable_const (cost_meas hn h).norm)
  let e : (Fin n → ℝ) ≃ᵐ (Fin n → ℝ) :=
    ⟨⟨flip hn, flip hn, flip_flip hn, flip_flip hn⟩, flip_meas hn, flip_meas hn⟩
  have he : MeasurableEmbedding (flip hn) := e.measurableEmbedding
  let d (x : Fin n → ℝ) := ENNReal.ofReal (rho h x)
  have hle : ENNReal.ofReal (exp (-ε)) * Q n l G ≤ Q n l (flip hn ⁻¹' F) := by
    apply le_trans _ (measure_mono (show flip hn '' G ⊆ flip hn ⁻¹' F by
      rintro _ ⟨x, hx, rfl⟩
      simpa only [mem_preimage, flip_flip hn x] using hx.1))
    rw [density n hl, withDensity_apply _ hg, withDensity_apply _ (he.measurableSet_image' hg),
      ← (flip_preserving hn).setLIntegral_comp_emb he d G,
      ← lintegral_const_mul' _ _ ENNReal.ofReal_ne_top]
    apply setLIntegral_mono' hg
    intro x hx
    rw [← ENNReal.ofReal_mul (exp_pos _).le]
    apply ENNReal.ofReal_le_ofReal
    refine le_trans ?_ (reflected_bound hn hl h2 (hs x hx.1))
    apply mul_le_mul_of_nonneg_right _ (Finset.prod_nonneg fun i _ ↦ base_nonneg hl (x i))
    exact exp_le_exp.mpr (abs_lt.mp (lt_of_not_ge (show ¬ ε ≤ |cost hn h x| from hx.2))).1.le
  have hr := ENNReal.toReal_mono (measure_ne_top _ _) hle
  rw [ENNReal.toReal_mul, ENNReal.toReal_ofReal (exp_pos _).le] at hr
  change exp (-ε) * (Q n l).real G ≤ (Q n l).real (flip hn ⁻¹' F) at hr
  have hu := (measureReal_mono (μ := Q n l) (show F ⊆ G ∪ B by unfold G; grind)).trans
    (measureReal_union_le _ _)
  have hh := mul_le_mul_of_nonneg_right (Real.add_one_le_exp (-ε))
    (measureReal_nonneg (μ := Q n l) (s := G))
  change (Q n l).real F ≤ _ + (Q n l).real B
  nlinarith only [hu, hh, hr, mul_le_mul_of_nonneg_left
    (measureReal_le_one (μ := Q n l) (s := G)) hε.le]

end Asymptotics.TukeyLambdaRegular.Contact
end
end
