module

public import Asymptotics.Basic.Limit
public import Mathlib.Analysis.Convex.Deriv
public import Mathlib.Analysis.InnerProductSpace.Calculus

set_option linter.style.header false

/-! # Local maxima in a curvature ball are global

A criterion whose Hessian stays within half the curvature of a positive
information operator is concave on every segment of a ball. An affine
reparametrization then turns a local maximum in the ball into a global
maximum on any set on which the criterion falls by a fixed gap outside
the ball (`global_of_ball`). The conditional nuisance fits of the
generalized beta and Pareto clan families are instances.
-/

@[expose] public section

open Set Filter Topology MeasureTheory Real RealInnerProductSpace
open scoped InnerProductSpace

namespace Asymptotics.BallGlobal

/-- On a convex slice a local maximum of a concave criterion is a
global maximum on that slice. -/
theorem local_max_global {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {D : Set E} {f : E→ℝ} (hc : ConcaveOn ℝ D f) {x : E}
    (hx : x∈D) (hm : IsLocalMax f x) : IsMaxOn f D x := by
  intro y hy
  by_contra! h
  let g (t : ℝ) := (1-t)•x+t•y
  have hg : Tendsto g (𝓝[>] 0) (𝓝 x) := by
    have hc' : Continuous g := by unfold g; fun_prop
    have H := hc'.continuousAt (x:=0)
    rw [ContinuousAt,show g 0=x by simp [g]] at H
    exact H.mono_left nhdsWithin_le_nhds
  have hlocal : ∀ᶠ t : ℝ in 𝓝[>] 0,f (g t)≤f x := hg.eventually hm
  have hlow : ∀ᶠ t : ℝ in 𝓝[>] 0,0<t := self_mem_nhdsWithin
  have hhigh : ∀ᶠ t : ℝ in 𝓝[>] 0,t<1 := mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds (by norm_num))
  have hsmall := hlow.and hhigh
  obtain ⟨t,ht,ht'⟩ := (hsmall.and hlocal).exists
  have H := hc.2 hx hy (show 0≤1-t by linarith [ht.2]) ht.1.le
    (show 1-t+t=1 by ring)
  change (1-t)*f x+t*f y≤f (g t) at H
  change ¬ f y≤f x at h
  nlinarith [mul_pos ht.1 (sub_pos.mpr (lt_of_not_ge h))]

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]

/-- A mean Hessian within half the curvature `c` of `J` gives
concavity of the mean log likelihood on every segment in the ball. -/
theorem line_concave {ℓ : ℝ → E → ℝ} {s : ℝ → E → E} {h : ℝ → E → E →L[ℝ] E}
    {J : E →L[ℝ] E} {c : ℝ} (hc : 0 ≤ c) (hJ : ∀ u, c*‖u‖^2 ≤ ⟪J u,u⟫) {p : E} {r : ℝ}
    (hℓ : ∀ q ∈ Metric.closedBall p r, ∀ z, HasFDerivAt (ℓ z) (innerSL ℝ (s z q)) q)
    (hs : ∀ q ∈ Metric.closedBall p r, ∀ z, HasFDerivAt (s z) (h z q) q)
    {n : ℕ} (d : Fin n→ℝ)
    (hH : ∀ q ∈ Metric.closedBall p r, ‖(n:ℝ)⁻¹•∑ i,h (d i) q+J‖ ≤ c/2)
    {x y : E} (hx : x∈Metric.closedBall p r) (hy : y∈Metric.closedBall p r) :
    ConcaveOn ℝ (Icc 0 1) (fun t : ℝ ↦ (n:ℝ)⁻¹*∑ i,ℓ (d i) (x+t•(y-x))) := by
  let a (t : ℝ) := x+t•(y-x)
  let u := y-x
  let B (q : E) := (n:ℝ)⁻¹•∑ i,h (d i) q
  let g (t : ℝ) := (n:ℝ)⁻¹*⟪∑ i : Fin n,s (d i) (a t),u⟫
  let k (t : ℝ) := ⟪B (a t) u,u⟫
  have hm (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : a t∈Metric.closedBall p r := by
    have he : a t=(1-t)•x+t•y := by unfold a; module
    rw [he]
    exact (convex_closedBall p r) hx hy (by linarith [ht.2]) ht.1 (by ring)
  have hd (t : ℝ) : HasDerivAt a u t := by
    simpa [a,u] using ((hasDerivAt_id t).smul_const (y-x)).const_add x
  have hf (t : ℝ) (ht : t∈Icc (0:ℝ) 1) :
      HasDerivAt (fun t ↦ (n:ℝ)⁻¹*∑ i,ℓ (d i) (a t)) (g t) t := by
    have hd' (i : Fin n) : HasDerivAt (fun t ↦ ℓ (d i) (a t)) ⟪s (d i) (a t),u⟫ t := by
      simpa [Function.comp_def] using (hℓ _ (hm t ht) (d i)).comp_hasDerivAt t (hd t)
    have H' := (HasDerivAt.fun_sum (u:=Finset.univ) fun i _ ↦ hd' i).const_mul ((n:ℝ)⁻¹)
    convert H' using 1
    unfold g
    rw [sum_inner]
  have hg (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : HasDerivAt g (k t) t := by
    have hd' (i : Fin n) : HasDerivAt (fun t ↦ s (d i) (a t)) (h (d i) (a t) u) t := by
      simpa [Function.comp_def] using (hs _ (hm t ht) (d i)).comp_hasDerivAt t (hd t)
    have hh : HasDerivAt (fun t ↦ ∑ i : Fin n,s (d i) (a t)) (∑ i : Fin n,h (d i) (a t) u) t :=
      HasDerivAt.fun_sum fun i _ ↦ hd' i
    have H' := (hh.inner ℝ (hasDerivAt_const t u)).const_mul ((n:ℝ)⁻¹)
    convert H' using 1
    simp [k,B,ContinuousLinearMap.smul_apply,ContinuousLinearMap.sum_apply,real_inner_smul_left,sum_inner]
  have hb (t : ℝ) (ht : t∈Icc (0:ℝ) 1) : k t≤0 := by
    have H' := hH (a t) (hm t ht)
    have H'' : |⟪(B (a t)+J) u,u⟫|≤c/2*‖u‖^2 := by
      calc
        _ ≤ ‖(B (a t)+J) u‖*‖u‖ := by
          simpa only [Real.norm_eq_abs] using (norm_inner_le_norm (𝕜:=ℝ) ((B (a t)+J) u) u)
        _ ≤ (‖B (a t)+J‖*‖u‖)*‖u‖ :=
          mul_le_mul_of_nonneg_right (ContinuousLinearMap.le_opNorm _ _) (norm_nonneg _)
        _ ≤ c/2*‖u‖^2 := by
          rw [pow_two,← mul_assoc]
          exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right H' (norm_nonneg _)) (norm_nonneg _)
    rw [add_apply,inner_add_left] at H''
    change ⟪B (a t) u,u⟫≤0
    linarith [le_abs_self (⟪B (a t) u,u⟫+⟪J u,u⟫),hJ u,mul_nonneg hc (sq_nonneg ‖u‖)]
  apply concaveOn_of_hasDerivWithinAt2_nonpos (convex_Icc _ _) (f':=g) (f'':=k)
  · exact fun t ht ↦ (hf t ht).continuousAt.continuousWithinAt
  · exact fun t ht ↦ (hf t (interior_subset ht)).hasDerivWithinAt
  · exact fun t ht ↦ (hg t (interior_subset ht)).hasDerivWithinAt
  · exact fun t ht ↦ hb t (interior_subset ht)

/-- **Local to global.** Under an affine reparametrization `φ` with
`φ 0 = p`, a local maximum inside a ball on whose segments the criterion
is concave is a maximum on any set `S` on which the criterion lies a gap
`δ` below its value at `p` outside the ball. -/
theorem global_of_ball {F : Type*} [NormedAddCommGroup F] [NormedSpace ℝ F]
    {f : E → ℝ} {p : E} {r δ : ℝ} (hr : 0 ≤ r) (hδ : 0 ≤ δ)
    (hconc : ∀ x ∈ Metric.closedBall p r, ∀ y ∈ Metric.closedBall p r,
      ConcaveOn ℝ (Icc 0 1) (fun t : ℝ ↦ f (x+t•(y-x))))
    {φ : F → E} (hφ0 : φ 0 = p) (hφa : ∀ u v (t : ℝ), φ (v+t•(u-v)) = φ v+t•(φ u-φ v))
    {S : Set F} (hfar : ∀ u ∈ S, r ≤ dist (φ u) p → δ ≤ f p-f (φ u))
    {v : F} (hv : φ v ∈ Metric.closedBall p r) (hmax : IsLocalMax (fun u ↦ f (φ u)) v) :
    IsMaxOn (fun u ↦ f (φ u)) S v := by
  let Q (u : F) := f (φ u)
  have hball (u : F) (hu : φ u∈Metric.closedBall p r) : Q u≤Q v := by
    let a (t : ℝ) := v+t•(u-v)
    have hc : ConcaveOn ℝ (Icc 0 1) (Q ∘ a) := by
      have H := hconc _ hv _ hu
      convert H using 1
      funext t
      exact congrArg f (hφa u v t)
    have hlim : Tendsto a (𝓝 (0:ℝ)) (𝓝 v) := by
      have H : Continuous a := by unfold a; fun_prop
      have HH := H.continuousAt (x:=0)
      rw [ContinuousAt,show a 0=v by simp [a]] at HH
      exact HH
    have hL : IsLocalMax (Q ∘ a) 0 := by
      have H := hlim.eventually hmax
      change ∀ᶠ t in 𝓝 (0:ℝ),Q (a t)≤Q (a 0)
      rw [show a 0=v by simp [a]]
      exact H
    have h := local_max_global hc (by norm_num : (0:ℝ)∈Icc 0 1) hL
      (show (1:ℝ)∈Icc 0 1 by norm_num)
    simpa [Q,a,Function.comp_def] using h
  have hpv : f p≤Q v := by
    have h := hball 0 (by rw [hφ0]; exact Metric.mem_closedBall_self hr)
    simpa [Q,hφ0] using h
  intro u hu
  by_cases hh : φ u∈Metric.closedBall p r
  · exact hball u hh
  · have H := hfar u hu (lt_of_not_ge hh).le
    change Q u≤Q v
    linarith

/-- Reindex the retained observations by the complement of the
deleted index. -/
theorem sum_residual {n : ℕ} (j : Fin (n+1)) (f : Fin (n+1)→ℝ) :
    ∑ i ∈ Finset.univ.erase j,f i = ∑ i : Fin n,f (j.succAbove i) := by
  have H := Fin.sum_univ_succAbove f j
  have H' := Finset.sum_erase_add (s:=Finset.univ) (f:=f) (Finset.mem_univ j)
  linarith

omit [InnerProductSpace ℝ E] in
/-- A tight sequence rescaled by `n^{-1/2}` around `p` leaves every
ball with vanishing probability. -/
theorem scaled_in_ball {Ω F : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    [NormedAddCommGroup F] [MeasurableSpace F] [BorelSpace F]
    {φ : ℕ → F → E} {p : E} (hφ : ∀ n, 0<n → ∀ v, dist (φ n v) p = ‖v‖/sqrt (n:ℝ))
    {m : ℕ→Ω→F} {L : Measure F} [IsProbabilityMeasure L]
    (hlim : TendstoInDistribution m atTop id (fun _ ↦ P) L) {r : ℝ} (hr : 0<r) :
    Tendsto (fun n ↦ P {w | φ n (m n w)∉Metric.closedBall p r}) atTop (𝓝 0) := by
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit hlim η hη
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hT,hs.eventually (eventually_gt_atTop (R/r)),eventually_gt_atTop (0:ℕ)] with n hT hS hn
  apply (measure_mono ?_).trans_lt hT
  intro w hw
  by_contra hh
  have hh' : ‖m n w‖≤R := le_of_not_gt hh
  apply hw
  rw [Metric.mem_closedBall,hφ n hn]
  have h := (div_lt_iff₀ hr).mp hS
  exact (div_le_iff₀ (sqrt_pos.mpr (Nat.cast_pos.mpr hn))).mpr (by linarith)

end Asymptotics.BallGlobal
end
