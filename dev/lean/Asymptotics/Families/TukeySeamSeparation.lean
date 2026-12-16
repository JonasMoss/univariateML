module

public import Asymptotics.Families.TukeySeamInformation
public import Asymptotics.Basic.QuadraticSeparation
public import Asymptotics.Families.TukeyWideAffinity
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false

/-! # Local Hellinger separation for Tukey lambda

The derivative of the square root ratio is half the directional score.
Almost sure rank suffices for a lower bound, even if the derivative has
infinite second moment.

## Deviations

The bound is one-sided and local at each fixed truth. It gives no matching
upper bound or quadratic mean differentiability in the nonregular range.
-/

public section

open Real Set Filter Topology MeasureTheory
open scoped InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {p : V}

theorem ratio_fderiv_physical (hs : 0 < p 1) (hl : p 2 < 1) {u : ℝ}
    (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasFDerivAt (fun q ↦ ratio p q (physical p u))
      ((1 / 2 : ℝ) • innerSL ℝ (gradient p (physical p u))) p := by
  let x := physical p u
  have h := ((log_fderiv_physical hs hl hu).sub_const (log (density x p))).const_smul
    (1 / 2 : ℝ)
  have he := h.exp
  simp only [Pi.smul_apply,smul_eq_mul,x,sub_self,mul_zero,exp_zero,one_smul] at he
  apply he.congr_of_eventuallyEq
  have ht : Tendsto (fun q ↦ (q,physical p u)) (𝓝 p) (𝓝 (p,physical p u)) :=
    tendsto_id.prodMk_nhds tendsto_const_nhds
  have hp := (eventually_log_eq hs hl hu).self_of_nhds.1
  filter_upwards [ht.eventually (eventually_log_eq hs hl hu)] with q hq
  change ratio p q x = exp ((1 / 2 : ℝ) * (log (density x q) - log (density x p)))
  have hpos : 0 < density x q := hq.1
  rw [ratio,sqrt_eq_rpow,rpow_def_of_pos (div_pos hpos hp),log_div hpos.ne' hp.ne',mul_comm]

theorem ratio_fderiv_ae (hs : 0 < p 1) (hl : p 2 < 1) :
    ∀ᵐ x ∂law p, HasFDerivAt (fun q ↦ ratio p q x)
      ((1 / 2 : ℝ) • innerSL ℝ (gradient p x)) p := by
  apply ae_of_physical ⟨hs,hl.le⟩ hl
  exact fun _ hu ↦ ratio_fderiv_physical hs hl hu

/-- Local quadratic lower bound for the full squared Hellinger integral.
The neighborhood and the constant can depend on the true parameter. -/
theorem hellinger_lower (hs : 0 < p 1) (hl : p 2 < 1) :
    ∃ c > 0, ∀ᶠ q in 𝓝[wideDomain] p, c * ‖q - p‖ ^ 2 ≤
      ∫ x, (Real.sqrt (density x p) - Real.sqrt (density x q)) ^ 2 := by
  have hp : p ∈ wideDomain := ⟨hs, hl.le⟩
  let D (x : ℝ) := (1 / 2 : ℝ) • innerSL ℝ (gradient p x)
  have hr (v : V) (hv : ∀ᵐ x ∂law p, D x v = 0) : v = 0 := by
    apply gradient_rank hs hl v
    filter_upwards [hv] with x hx
    simpa [D, innerSL_apply_apply] using hx
  obtain ⟨c, hc, he⟩ := quadratic_separation (S := wideDomain)
    (fun x q ↦ ratio p q x) D (ratio_fderiv_ae hs hl) hr
    (fun _ hq ↦ (ratio_sq_gap hp hl hq).1)
  refine ⟨c, hc, ?_⟩
  filter_upwards [self_mem_nhdsWithin, he] with q hq h
  exact (h.trans (ratio_sq_gap hp hl hq).2).trans_eq (wide_hellinger_identity hp hq).2.symm

theorem affinity_upper (hs : 0 < p 1) (hl : p 2 < 1) :
    ∃ c > 0, ∀ᶠ q in 𝓝[wideDomain] p,
      (∫ x, ratio p q x ∂law p) ≤ 1 - c * ‖q - p‖ ^ 2 := by
  obtain ⟨c, hc, he⟩ := hellinger_lower hs hl
  refine ⟨c / 2, half_pos hc, ?_⟩
  filter_upwards [self_mem_nhdsWithin, he] with q hq h
  rw [(wide_hellinger_identity ⟨hs, hl.le⟩ hq).2] at h
  linarith

end Asymptotics.TukeyLambdaRegular.Seam
