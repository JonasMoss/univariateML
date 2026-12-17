module

public import Asymptotics.Families.NIGNormalCompact
import Asymptotics.Families.NIGIGExpansionCompact
import Mathlib.Tactic

set_option linter.style.header false

/-! # A uniform cubic remainder at the NIG normal seam

Write the observation in bounded coordinates using r = 1/(1+|x|).
Taylor expansion of the rescaled smooth likelihood costs r⁻² for
the output and r⁻⁶ for the cubic displacement. The log-Bessel error
is uniformly cubic even before this rescaling.

## Deviations

The actual likelihood is evaluated only at positive fourth coordinate.
The local radius for the displacement shrinks as (1+|x|)⁻².
-/

@[expose] public section
open Set Real RealInnerProductSpace
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGBoundaryNormalSeam NIGContinuationNormalJointScore
open NIGContinuationNormalQuadratic NIGIGExpansion NIGContinuationJet

private theorem packed_jet (r x : ℝ) (v : V) (hr : 0 < r) :
    Jet (fun k : ℝ ↦ packed r (r*x) (k • v))
      (r^2 * truth x) (r^4 * ⟪v,score x⟫) (2*r^6 * quad v x) := by
  have hj : Jet (fun t : ℝ ↦ proxy (t • v) x) (truth x) ⟪v,score x⟫ (2*quad v x) := by
    rw [real_inner_comm,projection_eq]
    convert smooth_joint_jet (v 0) (v 1) (v 2) (v 3) x using 1 <;> try rfl
    funext t
    simp only [proxy,smoothJoint,PiLp.smul_apply,smul_eq_mul,mul_comm t]
  have ht := NIGContinuationJet.mul (NIGContinuationJet.const r) (rescale hj r 0 0)
  convert ht using 1
  · funext k
    rw [packed_eq r x _ hr,smul_smul]
    ring
  all_goals ring

private theorem quad_scale (t : ℝ) (v : V) (x : ℝ) :
    quad (t • v) x = t^2 * quad v x := by
  simp only [quad,quadratic,PiLp.smul_apply,smul_eq_mul]
  ring

private theorem proxy_cubic :
    ∃ δ > 0, ∃ C > 0, ∀ u : V, ∀ x : ℝ, 0 < u 3 → ‖u‖*(1+|x|)^2 ≤ δ →
      |proxy u x - truth x - ⟪u,score x⟫ - quad u x| ≤ C*‖u‖^3*weight x := by
  let K := Metric.closedBall (0 : ℝ × ℝ × V) 1
  let F := fun z : ℝ × ℝ × V ↦ fun k : ℝ ↦ packed z.1 z.2.1 (k • z.2.2)
  have hs : ∀ z ∈ K, ContDiffAt ℝ 3 (Function.uncurry F) (z, 0) := by
    intro z _
    let f := fun p : (ℝ × ℝ × V) × ℝ ↦ (p.1.1,p.1.2.1,p.2 • p.1.2.2)
    have hf : ContDiffAt ℝ 3 f (z,0) := by unfold f; fun_prop
    have hg : ContDiffAt ℝ 3 (fun p : ℝ × ℝ × V ↦ packed p.1 p.2.1 p.2.2) (f (z,0)) := by
      simpa only [f,zero_smul] using packed_smooth z.1 z.2.1
    exact hg.comp _ hf
  obtain ⟨δ,hδ,C,hC,ht⟩ := compact_cubic (isCompact_closedBall _ _) hs
  refine ⟨δ,hδ,C,hC,?_⟩
  intro u x hu hux
  let r := (1+|x|)⁻¹
  let v := ‖u‖⁻¹ • u
  let k := ‖u‖*(1+|x|)^2
  have hr : 0 < r := by unfold r; positivity
  have h1 : r ≤ 1 := inv_le_one_of_one_le₀ (by simp)
  have hx : |r*x| ≤ 1 := by
    rw [abs_mul,abs_of_pos hr,inv_mul_le_iff₀ (by positivity : 0 < 1+|x|)]
    linarith
  have hn : ‖u‖ ≠ 0 := norm_ne_zero_iff.mpr (by intro h; simp [h] at hu)
  have hv : ‖v‖ = 1 := by
    rw [show v = ‖u‖⁻¹ • u by rfl,norm_smul,norm_inv,norm_norm,inv_mul_cancel₀ hn]
  have hz : (r,r*x,v) ∈ K := by
    simp only [K,Metric.mem_closedBall,dist_zero_right,Prod.norm_def,Real.norm_eq_abs,
      abs_of_pos hr,max_le_iff]
    exact ⟨h1,hx,hv.le⟩
  have hk : k ∈ Icc 0 δ := ⟨by unfold k; positivity,hux⟩
  have H := ht _ hz k hk _ _ _ (packed_jet r x v hr)
  change |packed r (r*x) (k • v) - _ - _ - _| ≤ _ at H
  rw [packed_eq r x _ hr,smul_smul] at H
  have hev : (r^2*k) • v = u := by
    have he : r^2*k = ‖u‖ := by unfold r k; field_simp
    rw [he]
    exact smul_inv_smul₀ hn u
  conv_lhs => rw [← hev,quad_scale,real_inner_smul_left]
  apply le_of_mul_le_mul_left _ (sq_pos_of_pos hr)
  rw [← abs_of_pos (sq_pos_of_pos hr),← abs_mul,abs_of_pos (sq_pos_of_pos hr)]
  convert H using 1
  · congr 1
    ring
  · unfold r k weight
    field_simp

private theorem bessel_cubic (u : V) (x : ℝ) (hu : 0 < u 3) (hn : ‖u‖ ≤ 1 / 2) :
    |actual u x - proxy u x| ≤ 8*‖u‖^3*weight x := by
  have h2 : |u 2| ≤ ‖u‖ := PiLp.norm_apply_le u 2
  have h3 : u 3 ≤ ‖u‖ := (le_abs_self _).trans (PiLp.norm_apply_le u 3)
  have ht : T (u 2) (u 3) ≤ 2*‖u‖ := by
    unfold T
    nlinarith [sq_le_sq.mpr (h2.trans (le_abs_self ‖u‖)), norm_nonneg u]
  have ht1 : T (u 2) (u 3) ≤ 1 := ht.trans (by linarith)
  have hw : 1 ≤ weight x := one_le_pow₀ (by simp)
  unfold actual proxy
  rw [sub_sub_sub_cancel_right]
  refine (log_density_cubic hu ht1).trans ?_
  calc
    _ ≤ (2*‖u‖)^3 := pow_le_pow_left₀ (by unfold T; positivity) ht _
    _ = 8*‖u‖^3 := by ring
    _ ≤ _ := le_mul_of_one_le_right (by positivity) hw

theorem cubic :
    ∃ δ > 0, ∃ C > 0, ∀ u : V, ∀ x : ℝ, 0 < u 3 → ‖u‖*(1+|x|)^2 ≤ δ →
      |residual u x| ≤ C*‖u‖^3*weight x := by
  obtain ⟨δ,hδ,C,hC,hp⟩ := proxy_cubic
  refine ⟨min δ (1/2),by positivity,8+C,by positivity,?_⟩
  intro u x hu hk
  have hn : ‖u‖ ≤ 1/2 :=
    (le_mul_of_one_le_right (norm_nonneg u) (one_le_pow₀ (by simp))).trans
      (le_min_iff.mp hk).2
  rw [show residual u x = (actual u x - proxy u x) +
    (proxy u x - truth x - ⟪u,score x⟫ - quad u x) by unfold residual; ring]
  refine (abs_add_le _ _).trans ?_
  rw [add_mul,add_mul]
  exact add_le_add (bessel_cubic u x hu hn) (hp u x hu (le_min_iff.mp hk).1)

end Asymptotics.NIGNormalFit
