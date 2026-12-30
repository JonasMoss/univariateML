module

public import Asymptotics.Families.PearsonIVCompact
import Mathlib.Analysis.InnerProductSpace.LinearMap
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Bounded derivatives of the compact Pearson IV residual

Partial derivatives in the parameter are jointly continuous. On a
single neighborhood of the truth the score is bounded by a constant
plus the log quadratic and the Hessian is uniformly bounded.

## Deviations

All constants may depend on the true parameter. The bounds are in the
original four public coordinates, without a change of fitted scale.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

def grad (l : V → ℝ) (p : V) := (InnerProductSpace.toDual ℝ V).symm (fderiv ℝ l p)

def hes (l : V → ℝ) := fderiv ℝ (grad l)

def score (x : ℝ) := grad (L x)

def hessian (x : ℝ) := hes (L x)

def information (p : V) := scoreCovariance (law p) (fun x ↦ score x p)

section Partial

variable {X : Type*} [NormedAddCommGroup X] [NormedSpace ℝ X] {x : X} {p : V}

theorem partial_smooth {l : X → V → ℝ}
    (h : ContDiffAt ℝ 2 (Function.uncurry l) (x, p)) :
    ContDiffAt ℝ 1 (Function.uncurry (fun u ↦ grad (l u))) (x,p) := by
  let F (z : X × V) (q : V) := l z.1 q
  have hh : ContDiffAt ℝ 2 (Function.uncurry F) ((x,p),p) :=
    h.comp (f := fun z : (X × V) × V ↦ (z.1.1,z.2)) ((x,p),p)
      (show ContDiffAt ℝ 2 (fun z : (X × V) × V ↦ (z.1.1,z.2))
      ((x,p),p) by fun_prop)
  exact ((InnerProductSpace.toDual ℝ V).symm.toContinuousLinearEquiv.contDiff.contDiffAt).comp
    (x,p) (hh.fderiv (f := F) (g := Prod.snd) (m := 1) contDiffAt_snd (by norm_num))

theorem partial_cont {l : X → V → ℝ}
    (h : ContDiffAt ℝ 2 (Function.uncurry l) (x, p)) :
    ContinuousAt (Function.uncurry (fun u ↦ hes (l u))) (x,p) := by
  let F (z : X × V) (q : V) := grad (l z.1) q
  have hh : ContDiffAt ℝ 1 (Function.uncurry F) ((x,p),p) :=
    (partial_smooth h).comp (f := fun z : (X × V) × V ↦ (z.1.1,z.2)) ((x,p),p)
      (show ContDiffAt ℝ 1
      (fun z : (X × V) × V ↦ (z.1.1,z.2)) ((x,p),p) by fun_prop)
  exact (hh.fderiv (f := F) (g := Prod.snd) (m := 0) contDiffAt_snd (by norm_num)).continuousAt

end Partial

variable {p q : V}

theorem score_apply (x : ℝ) (p t : V) : ⟪score x p, t⟫_ℝ = fderiv ℝ (L x) p t :=
  InnerProductSpace.toDual_symm_apply

theorem smooth (hp : p ∈ proper) (x : ℝ) : ContDiffAt ℝ 2 (L x) p :=
  (smooth_L hp x).comp p (show ContDiffAt ℝ 2 (fun u : V ↦ (x,u)) p by fun_prop)

theorem score_smooth (hp : p ∈ proper) (x : ℝ) : ContDiffAt ℝ 1 (score x) p :=
  (partial_smooth (smooth_L hp x)).comp p
    (show ContDiffAt ℝ 1 (fun u : V ↦ (x,u)) p by fun_prop)

theorem score_cont (hp : p ∈ proper) : Continuous (fun x ↦ score x p) :=
  continuous_iff_continuousAt.mpr fun x ↦
    (partial_smooth (smooth_L hp x)).continuousAt.comp (f := fun u : ℝ ↦ (u,p))
      (show ContinuousAt (fun u : ℝ ↦ (u,p)) x by fun_prop)

theorem hessian_cont (hp : p ∈ proper) : Continuous (fun x ↦ hessian x p) :=
  continuous_iff_continuousAt.mpr fun x ↦
    (partial_cont (smooth_L hp x)).comp (f := fun u : ℝ ↦ (u,p))
      (show ContinuousAt (fun u : ℝ ↦ (u,p)) x by fun_prop)

theorem has_score (hp : p ∈ proper) (x : ℝ) :
    HasFDerivAt (L x) (innerSL ℝ (score x p)) p :=
  ((smooth hp x).differentiableAt (by norm_num)).hasFDerivAt.congr_fderiv
    (ContinuousLinearMap.ext (score_apply x p)).symm

theorem has_hessian (hp : p ∈ proper) (x : ℝ) :
    HasFDerivAt (score x) (hessian x p) p :=
  ((score_smooth hp x).differentiableAt (by norm_num)).hasFDerivAt

private theorem compact_bound {E : Type*} [NormedAddCommGroup E] (u : Box → V → E)
    (hc : ∀ w, ContinuousAt (Function.uncurry u) (w, p)) :
    ∃ K : ℝ, ∀ᶠ q in 𝓝 p, ∀ w ∈ box, ‖u w q‖ ≤ K := by
  have hh : Continuous (fun w ↦ u w p) := continuous_iff_continuousAt.mpr fun w ↦
    (hc w).comp (x := w) (f := fun t : Box ↦ (t,p))
      (continuous_id.prodMk continuous_const).continuousAt
  obtain ⟨B, hB⟩ := compact_box.exists_bound_of_continuousOn hh.continuousOn
  refine ⟨B+1, compact_box.eventually_forall_of_forall_eventually ?_⟩
  intro w hw
  have h : ContinuousAt (fun z : V × Box ↦ u z.2 z.1) (p,w) :=
    (hc w).comp (x := (p,w)) (f := fun z : V × Box ↦ (z.2,z.1))
      (continuous_snd.prodMk continuous_fst).continuousAt
  exact (h.norm.eventually (eventually_lt_nhds ((hB w hw).trans_lt (lt_add_one _)))).mono
    fun z hz ↦ hz.le

private theorem residual_near (hp : p ∈ proper) (w : Box) :
    ContDiffAt ℝ 2 (Function.uncurry (residual p)) (w,p) :=
  residual_smooth p hp (w := w) (by rw [ratio_self hp]; norm_num)
    (by rw [cross_self]; exact hp.1)

private theorem compact_near (hp : p ∈ proper) :
    ∃ K ≥ (0 : ℝ), ∀ᶠ q in 𝓝 p, ∀ w ∈ box, 0 < cross p w q ∧
      |residual p w q| ≤ K ∧ ‖grad (residual p w) q‖ ≤ K ∧ ‖hes (residual p w) q‖ ≤ K := by
  obtain ⟨A, ha⟩ := compact_bound (residual p) (p := p)
    (fun w ↦ (residual_near hp w).continuousAt)
  obtain ⟨B, hb⟩ := compact_bound (fun w ↦ grad (residual p w)) (p := p)
    (fun w ↦ (partial_smooth (residual_near hp w)).continuousAt)
  obtain ⟨C, hc⟩ := compact_bound (fun w ↦ hes (residual p w)) (p := p)
    (fun w ↦ partial_cont (residual_near hp w))
  have hd : ∀ᶠ q in 𝓝 p, ∀ w ∈ box, 0 < cross p w q := by
    apply compact_box.eventually_forall_of_forall_eventually
    intro w _
    have h : ContinuousAt (fun z : V × Box ↦ cross p z.2 z.1) (p,w) := by
      unfold cross
      fun_prop
    exact h.eventually (eventually_gt_nhds (show 0 < cross p w p by rw [cross_self]; exact hp.1))
  let K := max (max 0 A) (max B C)
  refine ⟨K, le_max_of_le_left (le_max_left _ _), ?_⟩
  filter_upwards [ha, hb, hc, hd] with q h1 h2 h3 h4 w hw
  exact ⟨h4 w hw, (Real.norm_eq_abs _).symm.trans_le
    ((h1 w hw).trans (le_max_of_le_left (le_max_right _ _))),
    (h2 w hw).trans (le_max_of_le_right (le_max_left _ _)),
    (h3 w hw).trans (le_max_of_le_right (le_max_right _ _))⟩

theorem local_bounds (hp : p ∈ proper) :
    ∃ K ≥ (0:ℝ), ∀ᶠ q in 𝓝 p, ∀ x, L x q ≤ K - tailLog (std p x) * q 2 ∧
      ‖score x q‖ ≤ K + tailLog (std p x) ∧ ‖hessian x q‖ ≤ K := by
  obtain ⟨K, hK, hk⟩ := compact_near hp
  let A (x : ℝ) : V →L[ℝ] ℝ := tailLog (std p x) • EuclideanSpace.proj 2
  have hA (x : ℝ) : ‖A x‖ ≤ tailLog (std p x) := by
    refine ContinuousLinearMap.opNorm_le_bound _ (tailLog_nonneg _) (fun v ↦ ?_)
    change ‖tailLog (std p x) * v 2‖ ≤ _
    rw [norm_mul, Real.norm_of_nonneg (tailLog_nonneg _)]
    exact mul_le_mul_of_nonneg_left (PiLp.norm_apply_le _ _) (tailLog_nonneg _)
  let R (x : ℝ) := residual p (point (std p x))
  have he : ∀ᶠ q in 𝓝 p, ∀ x, R x q = L x q + A x q := by
    filter_upwards [hk, open_proper.eventually_mem hp] with q hq hq' x
    exact (eq_sub_iff_add_eq.mp (decompose hp hq' x (hq _ (point_mem _)).1)).symm
  have hg : ∀ᶠ q in 𝓝 p, ∀ x, score x q =
      grad (R x) q - (InnerProductSpace.toDual ℝ V).symm (A x) := by
    filter_upwards [eventually_eventually_nhds.mpr he, open_proper.eventually_mem hp]
      with q hq hq' x
    have hd : HasFDerivAt (R x) (fderiv ℝ (L x) q + A x) q :=
      ((((smooth hq' x).differentiableAt (by norm_num)).hasFDerivAt).add
        (A x).hasFDerivAt).congr_of_eventuallyEq (hq.mono fun r hr ↦ hr x)
    unfold score grad
    rw [hd.fderiv, map_add, add_sub_cancel_right]
  refine ⟨K, hK, ?_⟩
  filter_upwards [hk, he, hg, eventually_eventually_nhds.mpr hg]
    with q hq hq' hq'' hq''' x
  obtain ⟨_, hb, hd, hh⟩ := hq _ (point_mem (std p x))
  have hess : hessian x q = hes (R x) q := by
    have heq : score x =ᶠ[𝓝 q] fun r ↦ grad (R x) r -
        (InnerProductSpace.toDual ℝ V).symm (A x) := hq'''.mono fun _ hr ↦ hr x
    change fderiv ℝ (score x) q = _
    rw [heq.fderiv_eq, fderiv_sub_const]
    rfl
  refine ⟨?_, ?_, (congrArg norm hess).trans_le hh⟩
  · exact le_sub_iff_add_le.mpr ((hq' x).symm.trans_le (abs_le.mp hb).2)
  · rw [hq'']
    apply (norm_sub_le _ _).trans
    rw [LinearIsometryEquiv.norm_map]
    exact add_le_add hd (hA x)

end
end Asymptotics.PearsonIV.Mixed
end
