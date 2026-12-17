module

public import Asymptotics.Families.NIGNormalBase
public import Asymptotics.Families.NIGContinuationSampleWindow
public import Asymptotics.Local.Uniform
import Mathlib.Tactic

set_option linter.style.header false

/-! # Sample bounds for the NIG likelihood at Gaussian truth

Apply the uniform strong law on the unit ball to the second-order
coefficient. Homogeneity then controls arbitrary perturbations with
an error proportional to their squared norm. One eighth moment also
controls the sample envelope and the moving denominator window.

## Deviations

All statements use standardized Gaussian observations. They do not
require the perturbations to satisfy a particular hold constraint.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGNormalDecision NIGContinuationNormalQuadratic
open NIGContinuationSampleWindow Face.StudentT

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P (gaussianReal 0 1))

theorem weight_integrable : Integrable weight (gaussianReal 0 1) := by
  unfold weight
  simp_rw [add_pow]
  refine integrable_finsetSum _ fun i _ ↦ ?_
  simpa only [one_pow,one_mul,abs_pow] using
    (gaussian_power_integrable (8 - i)).abs.mul_const ((Nat.choose 8 i : ℕ) : ℝ)

theorem weight_lln :
    ∃ C > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      (∑ i ∈ Finset.range n, weight (s.obs i ω)) ≤ C * n := by
  let C := 1 + |∫ x, weight x ∂gaussianReal 0 1|
  refine ⟨C,by unfold C; positivity,?_⟩
  have hm : Measurable weight := by unfold weight; fun_prop
  filter_upwards [s.empiricalMean_tendsto_ae hm weight_integrable] with ω hw
  have hC : (∫ x, weight x ∂gaussianReal 0 1) < C :=
    (le_abs_self _).trans_lt (lt_one_add _)
  filter_upwards [hw.eventually_lt_const hC,eventually_gt_atTop 0] with n hn hp
  rw [empiricalMean,smul_eq_mul,← div_eq_inv_mul,div_lt_iff₀ (by positivity)] at hn
  exact hn.le

theorem sample_window {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ i < n,
      R * (√(n : ℝ))⁻¹ * (1 + |s.obs i ω|)^2 < ε := by
  have hm : Measurable (fun x : ℝ ↦ (1 + |x|)^2) := by fun_prop
  have hi : Integrable (fun x : ℝ ↦ ((1 + |x|)^2)^4) (gaussianReal 0 1) := by
    simp only [← pow_mul]
    exact weight_integrable
  filter_upwards [maximum_rootN_small s hm hi (show 0 < ε / 2 / R by positivity)] with ω hw
  filter_upwards [hw,eventually_gt_atTop 0] with n hn hp i hi
  refine lt_of_le_of_lt ?_ (half_lt_self he)
  calc
    _ ≤ R * (√(n : ℝ))⁻¹ * (ε / 2 / R * √(n : ℝ)) :=
      mul_le_mul_of_nonneg_left ((le_abs_self _).trans (hn i hi)) (by positivity)
    _ = ε / 2 := by field_simp

private noncomputable def coeff (u : V) : Fin 7 → ℝ :=
  let m := u 0
  let v := u 1
  let a := u 2
  let b := u 3
  ![-m^2/2+v^2/4+3*m*a/2-3*b^2/16, -m*v+3*v*a/4+3*m*b/2-3*a*b/8,
    -v^2/2-3*m*a/2+3*v*b/4+3*a^2/4-3*b^2/16, -3*v*a/4-m*b/2+3*a*b/2,
    -v*b/4-a^2/2+3*b^2/8, -3*a*b/8, -b^2/16]

private theorem quad_poly (u : V) (x : ℝ) :
    quad u x = ∑ i : Fin 7, coeff u i * x^i.val := by
  simp [quad,quadratic,coeff,Fin.sum_univ_succ]
  ring

private theorem envelope {K : Set V} (hk : IsCompact K) :
    ∃ F : ℝ → ℝ, Integrable F (gaussianReal 0 1) ∧ ∀ x u, u ∈ K → ‖quad u x‖ ≤ F x := by
  have hc (i : Fin 7) : Continuous (fun u ↦ coeff u i) := by
    fin_cases i <;> simp only [coeff] <;> fun_prop
  choose C hC using fun i ↦ hk.exists_bound_of_continuousOn (hc i).continuousOn
  refine ⟨fun x ↦ ∑ i : Fin 7, C i * ‖x^i.val‖,
    integrable_finsetSum _ (fun i _ ↦ (gaussian_power_integrable i.val).norm.const_mul _),?_⟩
  intro x u hu
  rw [quad_poly]
  refine (norm_sum_le _ _).trans (Finset.sum_le_sum fun i _ ↦ ?_)
  rw [norm_mul]
  exact mul_le_mul_of_nonneg_right (hC i u hu) (norm_nonneg _)

private theorem ball_lln :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ u : V, ‖u‖ ≤ 1 →
      |(∑ i ∈ Finset.range n, quad u (s.obs i ω)) + (n : ℝ) * bil u u / 2| ≤ ε * n := by
  let K := Metric.closedBall (0 : V) 1
  have hk : IsCompact K := isCompact_closedBall _ _
  let _ : CompactSpace K := isCompact_iff_compactSpace.mp hk
  let _ : Nonempty K := ⟨⟨0,Metric.mem_closedBall_self zero_le_one⟩⟩
  obtain ⟨F,hi,hF⟩ := envelope hk
  have hc (x : ℝ) : Continuous (fun u : K ↦ quad u.val x) := by
    unfold quad quadratic
    fun_prop
  have hm (u : K) : Measurable (fun x ↦ quad u.val x) := by
    unfold quad quadratic
    fun_prop
  have hu := s.uniform_strong_law hc hm hi (fun x u ↦ hF x _ u.property)
  filter_upwards [hu] with ω hw ε he
  filter_upwards [hw ε he,eventually_gt_atTop 0] with n hn hp u h
  have hu : u ∈ K := by simpa only [K,Metric.mem_closedBall,dist_zero_right]
  have hmean : (∫ x, quad u x ∂gaussianReal 0 1) = -(bil u u / 2) := by
    unfold quad
    rw [quadratic_mean]
    unfold bil
    ring
  have hbound := hn ⟨u,hu⟩
  simp only [empiricalMean,smul_eq_mul,Real.norm_eq_abs,hmean,sub_neg_eq_add] at hbound
  calc
    _ = |(n : ℝ)⁻¹ * (∑ i ∈ Finset.range n, quad u (s.obs i ω)) + bil u u / 2| * n := by
      conv_rhs => rhs; rw [← abs_of_nonneg (Nat.cast_nonneg n : 0 ≤ (n : ℝ))]
      rw [← abs_mul]
      congr 1
      field_simp
    _ ≤ ε * n := mul_le_mul_of_nonneg_right hbound.le (by positivity)

theorem quadratic_lln :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ u : V,
      |(∑ i ∈ Finset.range n, quad u (s.obs i ω)) + (n : ℝ) * bil u u / 2| ≤
        ε * n * ‖u‖^2 := by
  filter_upwards [ball_lln s] with ω hw ε he
  filter_upwards [hw ε he] with n hn u
  let v := ‖u‖⁻¹ • u
  have hv : ‖v‖ ≤ 1 := by
    by_cases hz : u = 0
    · simp [v,hz]
    unfold v
    rw [norm_smul,norm_inv,norm_norm,inv_mul_cancel₀ (norm_ne_zero_iff.mpr hz)]
  have heq : ‖u‖ • v = u := by
    by_cases hz : u = 0
    · simp [v,hz]
    exact smul_inv_smul₀ (norm_ne_zero_iff.mpr hz) u
  have hq (x : ℝ) : quad u x = quad v x * ‖u‖^2 := by
    conv_lhs => rw [← heq]
    simp only [quad,quadratic,PiLp.smul_apply,smul_eq_mul]
    ring
  have hb : bil u u = bil v v * ‖u‖^2 := by
    conv_lhs => rw [← heq]
    simp only [bil,PiLp.smul_apply,smul_eq_mul]
    ring
  simp_rw [hq,hb,← Finset.sum_mul]
  refine le_trans (le_of_eq ?_) (mul_le_mul_of_nonneg_right (hn v hv) (sq_nonneg ‖u‖))
  rw [← abs_of_nonneg (sq_nonneg ‖u‖),← abs_mul]
  simp only [abs_of_nonneg (sq_nonneg ‖u‖)]
  congr 1
  ring

end Asymptotics.NIGNormalFit
