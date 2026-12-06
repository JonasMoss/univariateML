module
public import Asymptotics.Families.LeftGB2MomentGeometry
public import Asymptotics.Families.NIGBoundaryNormalInformation

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2LeadingRates
open LeftGB2MomentGeometry

theorem inverse_sum (u v : ℝ) :
    u+v=2*excess u v-3*skew u v^2 := by unfold excess; ring

theorem inverse_diff {u v : ℝ} (hu : 0<u) (hv : 0<v) :
    v-u=skew u v*sqrt (2*excess u v-3*skew u v^2) := by
  rw [← inverse_sum,skew,div_mul_cancel₀ _ (sqrt_pos.mpr (by positivity)).ne']

/-- Rates in the leading inverse-shape chart, without identifying the
leading chart with the exact cumulants or asserting MLE localization. -/
theorem inverse_rates (u v N : ℕ→ℝ) (hN : ∀ n,0<N n) (hNt : Tendsto N atTop atTop)
    (hu : ∀ n,0<u n) (hv : ∀ n,0<v n) {s k : ℝ}
    (hs : Tendsto (fun n ↦ N n*skew (u n) (v n)) atTop (𝓝 s))
    (hk : Tendsto (fun n ↦ N n*excess (u n) (v n)) atTop (𝓝 k)) :
    Tendsto (fun n ↦ N n*(u n+v n)) atTop (𝓝 (2*k)) ∧
    Tendsto (fun n ↦ N n*sqrt (N n)*(v n-u n)) atTop (𝓝 (s*sqrt (2*k))) := by
  have hSq : Tendsto (fun n ↦ N n*skew (u n) (v n)^2) atTop (𝓝 0) := by
    have h := (hs.pow 2).mul (tendsto_inv_atTop_zero.comp hNt)
    rw [mul_zero] at h
    apply h.congr
    intro n
    simp only [Function.comp_apply]
    field_simp [(hN n).ne']
  have hsum : Tendsto (fun n ↦ N n*(u n+v n)) atTop (𝓝 (2*k)) := by
    have h := (hk.const_mul 2).sub (hSq.const_mul 3)
    rw [mul_zero,sub_zero] at h
    apply h.congr
    intro n
    rw [inverse_sum]
    ring
  refine ⟨hsum,?_⟩
  have h := hs.mul (continuous_sqrt.continuousAt.tendsto.comp hsum)
  apply h.congr
  intro n
  simp only [Function.comp_apply]
  rw [sqrt_mul (hN n).le]
  rw [show v n-u n=skew (u n) (v n)*sqrt (u n+v n) by
    unfold skew; exact (div_mul_cancel₀ _ (sqrt_pos.mpr (add_pos (hu n) (hv n))).ne').symm]
  ring

noncomputable def projection (m v s k x : ℝ) :=
  m*x+v*(x^2-1)/2+s*(x^3-3*x)/6+k*(x^4-6*x^2+3)/24

theorem projection_second (m v s k : ℝ) :
    (∫ x,(projection m v s k x)^2 ∂gaussianReal 0 1)=m^2+v^2/2+s^2/6+k^2/24 := by
  have H := NIGBoundaryNormalInformation.projection_second m v (s/3) (k/3)
  have he : projection m v s k = NIGBoundaryNormalInformation.projection m v (s/3) (k/3) := by
    funext x
    unfold projection NIGBoundaryNormalInformation.projection
    ring
  rw [he,H]
  ring

#print axioms inverse_rates
#print axioms projection_second
end Asymptotics.LeftGB2LeadingRates
