module

public import UnivariateML.Family.Base8bBNBinom
public import UnivariateML.Family.Gamma
import UnivariateML.Generic.CX1Analytic
import Mathlib.Analysis.Complex.LocallyUniformLimit
import Mathlib.Analysis.Calculus.ContDiff.RCLike
import Mathlib.Analysis.Calculus.InverseFunctionTheorem.Analytic
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Beta-negative-binomial with one numerator shape held: the finite list

For every sample with a positive count and every positive real value of the held beta (or held
size) the pairs at which both scores vanish are finite in number, and the global maximizers are
exactly the pairs of greatest likelihood on that list that reach the fitted negative binomial
face. All-zero samples have no maximizer. Uniqueness is false on some samples, so the finite list
is the whole answer.

## Proof

Write `D s = digamma (s + b) - digamma s` and `R s` for the mean of `∑ j < X, 1 / (s + j)`. The two
scores vanish exactly when `R r = D a` and `D a = D (a + r) + R (a + r + b)`. Eliminating `r`
leaves one real analytic equation in `a`. It has no roots near zero, so the only difficulty is
to exclude roots accumulating at infinity.

The written proof does this by comparing asymptotic series and using their divergence. Here the
argument is softer. In the coordinate `x = 1 / a` the equation says that the graph of
`f x = D (1 / x) / x` is mapped to itself by an analytic planar map that contracts `x`. That map
has an invariant curve that is analytic at `x = 0` (`invariant_curve`). The exact difference
equation `D (s + 1) - D s = 1 / (s + b) - 1 / s` shows that the distance from `f` to this curve
either vanishes for all large arguments or is asymptotic to a nonzero multiple of a positive
power of `x` (`solution_dichotomy`). In the second case the defect of the scalar equation is
asymptotic to a nonzero multiple of the same power, so there are no large roots. In the first
case the scalar equation holds identically by analyticity, which the behavior near zero excludes.
No asymptotic series and no case distinction in the held value or the dispersion is needed.

## Deviations

None from the written statement: every positive real hold and every sample with a positive count is
covered, exact equidispersion included. The list is finite but no numerical bound on its length
or location is given.
-/

@[expose] public section

open Set Filter Metric
open scoped Topology BigOperators

open UnivariateML.Base8bBNBinom

namespace UnivariateML.AE17BNBinom

noncomputable section

/-- An analytic planar map whose second coordinate is fixed on the line `x = 0`, and which
contracts the first coordinate there, has an analytic invariant curve through `(0, b)`. -/
theorem invariant_curve {H q : ℂ × ℂ → ℂ} {b : ℂ}
    (hH : AnalyticAt ℂ H (0, b)) (hq : AnalyticAt ℂ q (0, b)) (hl : ‖H (0, b)‖ < 1) :
    ∃ f : ℂ → ℂ, AnalyticAt ℂ f 0 ∧ f 0 = b ∧
      ∀ᶠ x in 𝓝 0, f x = f (x * H (x, f x)) + x * q (x, f x) := by
  obtain ⟨ρ, hρ0, hρ⟩ := exists_between hl
  have hρpos : 0 < ρ := (norm_nonneg _).trans_lt hρ0
  let A := ‖q (0,b)‖ + 1
  have hA : 0 < A := by positivity
  obtain ⟨K₁, t₁, ht₁, hL₁⟩ := hH.contDiffAt.of_le (m := 1) le_top |>.exists_lipschitzOnWith
  obtain ⟨K₂, t₂, ht₂, hL₂⟩ := hq.contDiffAt.of_le (m := 1) le_top |>.exists_lipschitzOnWith
  let L : ℝ := max K₁ K₂
  have hL0 : 0 ≤ L := le_max_of_le_left K₁.2
  have hev : ∀ᶠ p in 𝓝 ((0 : ℂ), b), ‖H p‖ < ρ ∧ ‖q p‖ < A ∧ DifferentiableAt ℂ H p ∧
      DifferentiableAt ℂ q p ∧ p ∈ t₁ ∧ p ∈ t₂ := by
    filter_upwards [hH.continuousAt.norm.eventually (gt_mem_nhds hρ0),
      hq.continuousAt.norm.eventually (gt_mem_nhds (lt_add_one ‖q (0,b)‖)),
      hH.eventually_analyticAt, hq.eventually_analyticAt, ht₁, ht₂] with p h1 h2 h3 h4 h5 h6
    exact ⟨h1, h2, h3.differentiableAt, h4.differentiableAt, h5, h6⟩
  obtain ⟨η, hη, hball⟩ := Metric.eventually_nhds_iff_ball.mp hev
  let Λ := max 1 (2 * A / (1 - ρ))
  have h1ρ : 0 < 1 - ρ := sub_pos.mpr hρ
  have hΛ1 : 1 ≤ Λ := le_max_left _ _
  have hΛ : 0 < Λ := one_pos.trans_le hΛ1
  have hAΛ : A ≤ Λ * ((1 - ρ) / 2) := by
    have h : 2 * A / (1 - ρ) ≤ Λ := le_max_right _ _
    rw [div_le_iff₀ h1ρ] at h
    linarith
  let δ := min (η / (2 * Λ)) ((1 - ρ) / 2 / ((L + 1) * (Λ + 1)))
  have hδ : 0 < δ := lt_min (by positivity) (by positivity)
  have hδη : Λ * δ < η := by
    have h : δ ≤ η / (2 * Λ) := min_le_left _ _
    rw [le_div_iff₀ (by positivity)] at h
    nlinarith
  have hδL : δ * L * (Λ + 1) ≤ (1 - ρ) / 2 := by
    have h : δ ≤ _ := min_le_right _ _
    rw [le_div_iff₀ (by positivity)] at h
    nlinarith [mul_pos hδ (show 0 < Λ + 1 by positivity)]
  let P (f : ℂ → ℂ) := f 0 = b ∧ ∀ x ∈ ball (0 : ℂ) δ, ∀ y ∈ ball (0 : ℂ) δ,
    ‖f x - f y‖ ≤ Λ * ‖x - y‖
  have mem0 : (0 : ℂ) ∈ ball (0 : ℂ) δ := mem_ball_self hδ
  have hin (v : ℂ → ℂ) (hv : P v) (x : ℂ) (hx : x ∈ ball (0 : ℂ) δ) :
      (x, v x) ∈ ball ((0 : ℂ), b) η := by
    have h := hv.2 x hx 0 mem0
    rw [hv.1, sub_zero] at h
    have hx' : ‖x‖ < δ := by simpa using hx
    rw [mem_ball, dist_eq_norm, Prod.mk_sub_mk, sub_zero, Prod.norm_mk]
    refine max_lt ?_ ?_
    · nlinarith
    · exact h.trans_lt ((mul_lt_mul_of_pos_left hx' hΛ).trans hδη)
  have hLH (p r : ℂ × ℂ) (hp : p ∈ ball ((0 : ℂ), b) η) (hr : r ∈ ball ((0 : ℂ), b) η) :
      ‖H p - H r‖ ≤ L * ‖p - r‖ ∧ ‖q p - q r‖ ≤ L * ‖p - r‖ := by
    constructor
    · have h := hL₁.dist_le_mul p (hball p hp).2.2.2.2.1 r (hball r hr).2.2.2.2.1
      rw [dist_eq_norm, dist_eq_norm] at h
      exact h.trans (mul_le_mul_of_nonneg_right (le_max_left _ _) (norm_nonneg _))
    · have h := hL₂.dist_le_mul p (hball p hp).2.2.2.2.2 r (hball r hr).2.2.2.2.2
      rw [dist_eq_norm, dist_eq_norm] at h
      exact h.trans (mul_le_mul_of_nonneg_right (le_max_right _ _) (norm_nonneg _))
  have hstep (v : ℂ → ℂ) (hv : P v) (x : ℂ) (hx : x ∈ ball (0 : ℂ) δ) :
      ‖x * H (x, v x)‖ ≤ ρ * ‖x‖ ∧ x * H (x, v x) ∈ ball (0 : ℂ) δ := by
    have h : ‖x * H (x, v x)‖ ≤ ρ * ‖x‖ := by
      rw [norm_mul, mul_comm]
      exact mul_le_mul_of_nonneg_right (hball _ (hin v hv x hx)).1.le (norm_nonneg _)
    refine ⟨h, ?_⟩
    have hx' : ‖x‖ < δ := by simpa using hx
    rw [mem_ball_zero_iff]
    nlinarith [norm_nonneg x]
  let Φ (f : ℂ → ℂ) (x : ℂ) := f (x * H (x, f x)) + x * q (x, f x)
  have hΦP (v : ℂ → ℂ) (hv : P v) : P (Φ v) := by
    refine ⟨by simp [Φ, hv.1], fun x hx y hy ↦ ?_⟩
    have hx' : ‖x‖ < δ := by simpa using hx
    have hy' : ‖y‖ < δ := by simpa using hy
    have hxy : ‖(x, v x) - (y, v y)‖ ≤ Λ * ‖x - y‖ := by
      rw [Prod.mk_sub_mk, Prod.norm_mk]
      exact max_le (by nlinarith [norm_nonneg (x - y)]) (hv.2 x hx y hy)
    have hl := hLH _ _ (hin v hv x hx) (hin v hv y hy)
    have hb1 := hball _ (hin v hv x hx)
    have key (g : ℂ × ℂ → ℂ) (B : ℝ) (hB : ‖g (x, v x)‖ ≤ B)
        (hg : ‖g (x, v x) - g (y, v y)‖ ≤ L * ‖(x, v x) - (y, v y)‖) :
        ‖x * g (x, v x) - y * g (y, v y)‖ ≤ (B + δ * L * Λ) * ‖x - y‖ := by
      rw [show x * g (x, v x) - y * g (y, v y) =
        (x - y) * g (x, v x) + y * (g (x, v x) - g (y, v y)) by ring]
      calc _ ≤ ‖x - y‖ * ‖g (x, v x)‖ + ‖y‖ * ‖g (x, v x) - g (y, v y)‖ :=
            (norm_add_le _ _).trans_eq (by rw [norm_mul, norm_mul])
        _ ≤ ‖x - y‖ * B + δ * (L * (Λ * ‖x - y‖)) := by
            gcongr
            exact hg.trans (mul_le_mul_of_nonneg_left hxy hL0)
        _ = _ := by ring
    have k1 := key H ρ hb1.1.le hl.1
    have k2 := key q A hb1.2.1.le hl.2
    have k3 := hv.2 _ (hstep v hv x hx).2 _ (hstep v hv y hy).2
    calc ‖Φ v x - Φ v y‖ = ‖(v (x * H (x, v x)) - v (y * H (y, v y))) +
          (x * q (x, v x) - y * q (y, v y))‖ := by simp only [Φ]; congr 1; ring
      _ ≤ Λ * ((ρ + δ * L * Λ) * ‖x - y‖) + (A + δ * L * Λ) * ‖x - y‖ :=
          (norm_add_le _ _).trans (add_le_add (k3.trans (mul_le_mul_of_nonneg_left k1 hΛ.le)) k2)
      _ = (Λ * ρ + A + Λ * (δ * L * (Λ + 1))) * ‖x - y‖ := by ring
      _ ≤ Λ * ‖x - y‖ := by
          apply mul_le_mul_of_nonneg_right _ (norm_nonneg _)
          nlinarith [mul_le_mul_of_nonneg_left hδL hΛ.le]
  have hΦd (v : ℂ → ℂ) (hv : P v) (hd : DifferentiableOn ℂ v (ball 0 δ)) :
      DifferentiableOn ℂ (Φ v) (ball 0 δ) := by
    intro x hx
    have hdx := (hd x hx).differentiableAt (isOpen_ball.mem_nhds hx)
    have hpair : DifferentiableAt ℂ (fun x ↦ (x, v x)) x := differentiableAt_id.prodMk hdx
    have hb1 := hball _ (hin v hv x hx)
    have hHc : DifferentiableAt ℂ (fun x ↦ x * H (x, v x)) x :=
      differentiableAt_id.mul (DifferentiableAt.comp x hb1.2.2.1 hpair)
    have hqc : DifferentiableAt ℂ (fun x ↦ x * q (x, v x)) x :=
      differentiableAt_id.mul (DifferentiableAt.comp x hb1.2.2.2.1 hpair)
    have hmem := (hstep v hv x hx).2
    have hvc := (hd _ hmem).differentiableAt (isOpen_ball.mem_nhds hmem)
    exact ((DifferentiableAt.comp x hvc hHc).add hqc).differentiableWithinAt
  let θ := (1 + ρ) / 2
  have hθ0 : 0 < θ := by positivity
  have hθ1 : θ < 1 := by dsimp [θ]; linarith
  have hcon (v w : ℂ → ℂ) (hv : P v) (hw : P w) (d : ℝ) (hd : 0 ≤ d)
      (h : ∀ x ∈ ball (0 : ℂ) δ, ‖v x - w x‖ ≤ d * ‖x‖) :
      ∀ x ∈ ball (0 : ℂ) δ, ‖Φ v x - Φ w x‖ ≤ (d * θ) * ‖x‖ := by
    intro x hx
    have hx' : ‖x‖ < δ := by simpa using hx
    have hvw : ‖(x, v x) - (x, w x)‖ ≤ d * ‖x‖ := by
      rw [Prod.mk_sub_mk, Prod.norm_mk, sub_self, norm_zero]
      exact max_le (by positivity) (h x hx)
    have hl := hLH _ _ (hin v hv x hx) (hin w hw x hx)
    have m1 := hstep v hv x hx
    have m2 := hstep w hw x hx
    have a1 := h _ m1.2
    have a2 := hw.2 _ m1.2 _ m2.2
    have key (g : ℂ × ℂ → ℂ)
        (hg : ‖g (x, v x) - g (x, w x)‖ ≤ L * ‖(x, v x) - (x, w x)‖) :
        ‖x * g (x, v x) - x * g (x, w x)‖ ≤ δ * L * d * ‖x‖ := by
      rw [← mul_sub, norm_mul]
      calc _ ≤ δ * (L * (d * ‖x‖)) := by
            gcongr
            exact hg.trans (mul_le_mul_of_nonneg_left hvw hL0)
        _ = _ := by ring
    have k1 := key H hl.1
    have k2 := key q hl.2
    calc ‖Φ v x - Φ w x‖ = ‖(v (x * H (x, v x)) - w (x * H (x, v x))) +
          (w (x * H (x, v x)) - w (x * H (x, w x))) +
          (x * q (x, v x) - x * q (x, w x))‖ := by simp only [Φ]; congr 1; ring
      _ ≤ d * (ρ * ‖x‖) + Λ * (δ * L * d * ‖x‖) + δ * L * d * ‖x‖ := by
          refine (norm_add₃_le).trans (add_le_add (add_le_add ?_ ?_) k2)
          · exact a1.trans (mul_le_mul_of_nonneg_left m1.1 hd)
          · exact a2.trans (mul_le_mul_of_nonneg_left k1 hΛ.le)
      _ = d * (ρ + δ * L * (Λ + 1)) * ‖x‖ := by ring
      _ ≤ d * θ * ‖x‖ := by
          apply mul_le_mul_of_nonneg_right _ (norm_nonneg _)
          apply mul_le_mul_of_nonneg_left _ hd
          dsimp [θ]; linarith
  let F (k : ℕ) := Φ^[k] (fun _ ↦ b)
  have hFs (k : ℕ) : F (k+1) = Φ (F k) := Function.iterate_succ_apply' Φ k _
  have hP0 : P (fun _ ↦ b) := ⟨rfl, fun x _ y _ ↦ by rw [sub_self, norm_zero]; positivity⟩
  have hFP (k : ℕ) : P (F k) := by
    induction k with
    | zero => exact hP0
    | succ k ih => rw [hFs]; exact hΦP _ ih
  have hFd (k : ℕ) : DifferentiableOn ℂ (F k) (ball 0 δ) := by
    induction k with
    | zero => exact differentiableOn_const _
    | succ k ih => rw [hFs]; exact hΦd _ (hFP k) ih
  have hgeo (k : ℕ) : ∀ x ∈ ball (0 : ℂ) δ, ‖F (k+1) x - F k x‖ ≤ (A * θ^k) * ‖x‖ := by
    induction k with
    | zero =>
      intro x hx
      have := (hball _ (hin (fun _ ↦ b) hP0 x hx)).2.1
      rw [hFs]
      change ‖b + x * q (x, b) - b‖ ≤ _
      rw [add_sub_cancel_left, norm_mul, pow_zero, mul_one, mul_comm]
      exact mul_le_mul_of_nonneg_right this.le (norm_nonneg _)
    | succ k ih =>
      intro x hx
      have h := hcon _ _ (hFP (k+1)) (hFP k) (A * θ^k) (by positivity) ih x hx
      rw [← hFs, ← hFs] at h
      rwa [pow_succ, ← mul_assoc]
  have hdist (x : ℂ) (hx : x ∈ ball (0 : ℂ) δ) (k : ℕ) :
      dist (F k x) (F (k+1) x) ≤ (A * δ) * θ^k := by
    rw [dist_comm, dist_eq_norm]
    have hx' : ‖x‖ < δ := by simpa using hx
    refine (hgeo k x hx).trans ?_
    rw [show A * δ * θ^k = A * θ^k * δ by ring]
    exact mul_le_mul_of_nonneg_left hx'.le (by positivity)
  have hlim (x : ℂ) : ∃ y, x ∈ ball (0 : ℂ) δ → Tendsto (fun k ↦ F k x) atTop (𝓝 y) := by
    by_cases hx : x ∈ ball (0 : ℂ) δ
    · obtain ⟨y, hy⟩ := cauchySeq_tendsto_of_complete
        (cauchySeq_of_le_geometric θ _ hθ1 (hdist x hx))
      exact ⟨y, fun _ ↦ hy⟩
    · exact ⟨0, fun h ↦ absurd h hx⟩
  choose f hf using hlim
  have hunif : TendstoUniformlyOn F f atTop (ball 0 δ) := by
    rw [Metric.tendstoUniformlyOn_iff]
    intro ε hε
    have ht : Tendsto (fun k ↦ A * δ * θ^k / (1 - θ)) atTop (𝓝 0) := by
      have := ((tendsto_pow_atTop_nhds_zero_of_lt_one hθ0.le hθ1).const_mul
        (A * δ)).div_const (1 - θ)
      simpa using this
    filter_upwards [ht.eventually (gt_mem_nhds hε)] with k hk x hx
    rw [dist_comm]
    exact (dist_le_of_le_geometric_of_tendsto θ _ hθ1 (hdist x hx) (hf x hx) k).trans_lt hk
  have hfd : DifferentiableOn ℂ f (ball 0 δ) :=
    hunif.tendstoLocallyUniformlyOn.differentiableOn (Eventually.of_forall hFd) isOpen_ball
  have hf0 : f 0 = b := tendsto_nhds_unique (hf 0 mem0)
    (tendsto_const_nhds.congr fun k ↦ (hFP k).1.symm)
  have hfP : P f := by
    refine ⟨hf0, fun x hx y hy ↦ ?_⟩
    exact le_of_tendsto ((hf x hx).sub (hf y hy)).norm
      (Eventually.of_forall fun k ↦ (hFP k).2 x hx y hy)
  refine ⟨f, hfd.analyticAt (ball_mem_nhds 0 hδ), hf0, ?_⟩
  filter_upwards [ball_mem_nhds (0 : ℂ) hδ] with x hx
  have hb1 := hball _ (hin f hfP x hx)
  have hpair : Tendsto (fun k ↦ (x, F k x)) atTop (𝓝 (x, f x)) :=
    tendsto_const_nhds.prodMk_nhds (hf x hx)
  have hz : Tendsto (fun k ↦ x * H (x, F k x)) atTop (𝓝 (x * H (x, f x))) :=
    (hb1.2.2.1.continuousAt.tendsto.comp hpair).const_mul x
  have hmem := (hstep f hfP x hx).2
  have h1 : Tendsto (fun k ↦ F k (x * H (x, F k x))) atTop (𝓝 (f (x * H (x, f x)))) := by
    refine hunif.tendsto_comp ((hfd.continuousOn) _ hmem) ?_
    exact tendsto_nhdsWithin_iff.mpr
      ⟨hz, Eventually.of_forall fun k ↦ (hstep _ (hFP k) x hx).2⟩
  have h2 : Tendsto (fun k ↦ x * q (x, F k x)) atTop (𝓝 (x * q (x, f x))) :=
    (hb1.2.2.2.1.continuousAt.tendsto.comp hpair).const_mul x
  refine tendsto_nhds_unique ((tendsto_add_atTop_iff_nat 1).mpr (hf x hx)) ?_
  refine (h1.add h2).congr fun k ↦ ?_
  rw [hFs]

private theorem telescope_bound {g : ℝ → ℂ} {B : ℝ → ℝ} {S : ℝ}
    (h : ∀ s ≥ S, ‖g (s + 1) - g s‖ ≤ B s - B (s + 1))
    (hg : Tendsto g atTop (𝓝 0)) (hB : Tendsto B atTop (𝓝 0)) {s : ℝ} (hs : S ≤ s) :
    ‖g s‖ ≤ B s := by
  have hk (k : ℕ) : ‖g s‖ ≤ ‖g (s+k)‖ + (B s - B (s+k)) := by
    induction k with
    | zero => simp
    | succ k ih =>
      have h1 := h (s+k) (by linarith [Nat.cast_nonneg (α := ℝ) k])
      have h2 := norm_sub_norm_le (g (s+k)) (g (s+k+1))
      rw [norm_sub_rev] at h2
      push_cast
      rw [← add_assoc]
      linarith
  have ht : Tendsto (fun k : ℕ ↦ s + (k : ℝ)) atTop atTop :=
    tendsto_atTop_add_const_left _ _ tendsto_natCast_atTop_atTop
  have hlim := (hg.comp ht).norm.add ((hB.comp ht).const_sub (B s))
  simp only [norm_zero, sub_zero, zero_add] at hlim
  exact ge_of_tendsto hlim (Eventually.of_forall hk)

private theorem power_step (j : ℕ) :
    Tendsto (fun s : ℝ ↦ s^(j+1) * ((s^j)⁻¹ - ((s+1)^j)⁻¹)) atTop (𝓝 (j : ℝ)) := by
  have hd : HasDerivAt (fun x : ℝ ↦ -((1+x)^j)⁻¹) (j : ℝ) 0 := by
    have h1 : HasDerivAt (fun x : ℝ ↦ (1+x)^j) ((j : ℝ) * (1+0)^(j-1) * 1) 0 :=
      ((hasDerivAt_id (0 : ℝ)).const_add 1).pow j
    have h2 := (h1.inv (by simp)).neg
    convert h2 using 1
    simp
  have ht := hd.tendsto_slope.comp (tendsto_nhdsWithin_iff.mpr
    ⟨tendsto_inv_atTop_zero (𝕜 := ℝ), (eventually_gt_atTop (0 : ℝ)).mono fun s hs ↦
      (inv_pos.mpr hs).ne'⟩)
  refine ht.congr' ?_
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with s hs
  have hs1 : 0 < s + 1 := by linarith
  simp only [Function.comp_apply, slope_def_field, sub_zero, add_zero, one_pow, inv_one]
  rw [show 1 + s⁻¹ = (s+1)/s by field_simp, div_pow]
  field_simp
  ring

/-- A discrete l'Hopital rule for power-law increments. -/
private theorem stolz_power {ε : ℝ → ℂ} {G : ℝ → ℂ} {γ : ℂ} {j : ℕ} (hj : 1 ≤ j)
    (hε : Tendsto ε atTop (𝓝 0)) (hgs : Tendsto G atTop (𝓝 γ))
    (hinc : ∀ᶠ s : ℝ in atTop, (s : ℂ) ^ (j + 1) * (ε (s + 1) - ε s) = G s) :
    Tendsto (fun s : ℝ ↦ (s : ℂ)^j * ε s) atTop (𝓝 (-γ / j)) := by
  have hj0 : (j : ℂ) ≠ 0 := by exact_mod_cast (show j ≠ 0 by omega)
  have hjr : (0 : ℝ) < j := by exact_mod_cast hj
  let c : ℂ := -γ / j
  let β (s : ℝ) : ℝ := (s^j)⁻¹
  have hβ : Tendsto β atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (tendsto_pow_atTop (by omega))
  have hβstep : Tendsto (fun s : ℝ ↦ s^(j+1) * (β s - β (s+1))) atTop (𝓝 (j : ℝ)) :=
    power_step j
  let e (s : ℝ) : ℂ := ε s - c * β s
  have he : Tendsto e atTop (𝓝 0) := by
    have := hε.sub (((Complex.continuous_ofReal.tendsto 0).comp hβ).const_mul c)
    simpa using this
  have hestep : Tendsto (fun s : ℝ ↦ (s : ℂ)^(j+1) * (e (s+1) - e s)) atTop (𝓝 0) := by
    have h := hgs.add (((Complex.continuous_ofReal.tendsto _).comp hβstep).const_mul c)
    have hz : γ + c * ((j : ℝ) : ℂ) = 0 := by
      simp only [c, Complex.ofReal_natCast]
      field_simp
      ring
    rw [hz] at h
    refine h.congr' ?_
    filter_upwards [hinc] with s h
    simp only [Function.comp_apply, e]
    push_cast
    linear_combination -h
  change Tendsto (fun s : ℝ ↦ (s : ℂ)^j * ε s) atTop (𝓝 c)
  rw [Metric.tendsto_atTop']
  intro η hη
  have hη2 : 0 < η / 2 := half_pos hη
  have hev : ∀ᶠ s : ℝ in atTop, 0 < s ∧
      ‖e (s+1) - e s‖ ≤ (η/2 * β s) - (η/2 * β (s+1)) := by
    filter_upwards [eventually_gt_atTop (0 : ℝ),
      hestep.norm.eventually (gt_mem_nhds (show ‖(0 : ℂ)‖ < η/2 * (j/2) by
        rw [norm_zero]; positivity)),
      hβstep.eventually (lt_mem_nhds (show (j : ℝ)/2 < j by linarith))] with s hs h1 h2
    refine ⟨hs, ?_⟩
    rw [norm_mul, norm_pow, Complex.norm_real, Real.norm_of_nonneg hs.le] at h1
    have hp : 0 < s^(j+1) := by positivity
    refine le_of_mul_le_mul_left ?_ hp
    nlinarith
  obtain ⟨S, hS⟩ := eventually_atTop.mp hev
  refine ⟨S, fun s hs ↦ ?_⟩
  have hpos := (hS s hs.le).1
  have hb0 : Tendsto (fun s ↦ η/2 * β s) atTop (𝓝 0) := by simpa using hβ.const_mul (η/2)
  have h := telescope_bound (g := e) (B := fun s ↦ η/2 * β s) (S := S)
    (fun s hs ↦ (hS s hs).2) he hb0 hs.le
  have hs' : (s : ℂ) ≠ 0 := by exact_mod_cast hpos.ne'
  have h3 : (s : ℂ)^j * ε s - c = (s : ℂ)^j * e s := by
    simp only [e, β]
    push_cast
    field_simp
  rw [dist_eq_norm, h3, norm_mul, norm_pow, Complex.norm_real, Real.norm_of_nonneg hpos.le]
  have hp : 0 < s^j := by positivity
  calc s^j * ‖e s‖ ≤ s^j * (η/2 * β s) := mul_le_mul_of_nonneg_left h hp.le
    _ = η/2 := by simp only [β]; field_simp
    _ < η := half_lt_self hη

private theorem inv_cast_tendsto : Tendsto (fun s : ℝ ↦ (s : ℂ)⁻¹) atTop (𝓝 0) := by
  have := (Complex.continuous_ofReal.tendsto 0).comp (tendsto_inv_atTop_zero (𝕜 := ℝ))
  simpa [Function.comp_def] using this

/-- An error with analytic increments vanishes or has a nonzero power tail. -/
private theorem increment_dichotomy {ε : ℝ → ℂ} {d : ℂ → ℂ} (hd : AnalyticAt ℂ d 0)
    (hstep : ∀ s : ℝ, 0 < s → ε (s+1) - ε s = d ((s : ℂ)⁻¹))
    (hsε : Tendsto (fun s : ℝ ↦ (s : ℂ) * ε s) atTop (𝓝 0)) :
    (∀ᶠ s in atTop, ε s = 0) ∨ ∃ k ≥ 1, ∃ c : ℂ, c ≠ 0 ∧
      Tendsto (fun s : ℝ ↦ (s : ℂ)^(k+1) * ε s) atTop (𝓝 c) := by
  have hinv := inv_cast_tendsto
  have hε : Tendsto ε atTop (𝓝 0) := by
    have h := hinv.mul hsε
    rw [zero_mul] at h
    refine h.congr' ?_
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with s hs
    have hs' : (s : ℂ) ≠ 0 := by exact_mod_cast hs.ne'
    field_simp
  by_cases hz : ∀ᶠ x in 𝓝 (0 : ℂ), d x = 0
  · left
    obtain ⟨S, hS⟩ := eventually_atTop.mp ((hinv.eventually hz).and (eventually_gt_atTop 0))
    filter_upwards [eventually_ge_atTop S] with s hs
    have h := telescope_bound (g := ε) (B := fun _ ↦ 0) (S := S)
      (fun s hs ↦ by rw [hstep s (hS s hs).2, (hS s hs).1]; simp) hε tendsto_const_nhds hs
    exact norm_le_zero_iff.mp h
  · right
    obtain ⟨m, g, hg, hg0, hgd⟩ := hd.exists_eventuallyEq_pow_smul_ne_zero_iff.mpr hz
    simp only [sub_zero, smul_eq_mul] at hgd
    have hgs : Tendsto (fun s : ℝ ↦ g ((s : ℂ)⁻¹)) atTop (𝓝 (g 0)) :=
      hg.continuousAt.tendsto.comp hinv
    have hsd : Tendsto (fun s : ℝ ↦ (s : ℂ) * d ((s : ℂ)⁻¹)) atTop (𝓝 0) := by
      have hs1 : Tendsto (fun s : ℝ ↦ s + 1) atTop atTop :=
        tendsto_atTop_add_const_right _ _ tendsto_id
      have h := ((hsε.comp hs1).sub (hε.comp hs1)).sub hsε
      simp only [sub_zero] at h
      refine h.congr' ?_
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with s hs
      rw [← hstep s hs]
      simp only [Function.comp_apply]
      push_cast
      ring
    have hm2 : 2 ≤ m := by
      by_contra! hm
      have hpow : Tendsto (fun s : ℝ ↦ (s : ℂ)⁻¹^(1-m) * ((s : ℂ) * d ((s : ℂ)⁻¹)))
          atTop (𝓝 0) := by
        simpa using (hinv.pow (1-m)).mul hsd
      refine hg0 (tendsto_nhds_unique hgs (hpow.congr' ?_))
      filter_upwards [hinv.eventually hgd, eventually_gt_atTop (0 : ℝ)] with s h hs
      have hs' : (s : ℂ) ≠ 0 := by exact_mod_cast hs.ne'
      rw [h]
      interval_cases m <;> simp <;> field_simp
    obtain ⟨j, rfl⟩ : ∃ j, m = j + 1 := ⟨m - 1, by omega⟩
    have hj : 1 ≤ j := by omega
    have hj0 : (j : ℂ) ≠ 0 := by exact_mod_cast (show j ≠ 0 by omega)
    have hc : -(g 0) / (j : ℂ) ≠ 0 := div_ne_zero (neg_ne_zero.mpr hg0) hj0
    have hlimc : Tendsto (fun s : ℝ ↦ (s : ℂ)^j * ε s) atTop (𝓝 (-(g 0) / (j : ℂ))) := by
      refine stolz_power hj hε hgs ?_
      filter_upwards [hinv.eventually hgd, eventually_gt_atTop (0 : ℝ)] with s h hs
      have hs' : (s : ℂ) ≠ 0 := by exact_mod_cast hs.ne'
      rw [hstep s hs, h, ← mul_assoc, ← mul_pow, mul_inv_cancel₀ hs', one_pow, one_mul]
    rcases Nat.lt_or_ge j 2 with h2 | h2
    · obtain rfl : j = 1 := by omega
      exact (hc (tendsto_nhds_unique hlimc (by simpa using hsε))).elim
    · obtain ⟨k, rfl⟩ : ∃ k, j = k + 1 := ⟨j - 1, by omega⟩
      exact ⟨k, by omega, _, hc, hlimc⟩

/-- The increment of the difference from an analytic germ, in the coordinate at infinity. -/
private def incr (b : ℂ) (f : ℂ → ℂ) (x : ℂ) : ℂ :=
  (x / (1 + b * x) - x) - (x / (1+x) * f (x / (1+x)) - x * f x)

private theorem increment_analytic {b : ℂ} {f : ℂ → ℂ} (hf : AnalyticAt ℂ f 0) :
    AnalyticAt ℂ (incr b f) 0 := by
  have hx1 : AnalyticAt ℂ (fun x : ℂ ↦ x / (1+x)) 0 :=
    AnalyticAt.fun_div (by fun_prop) (by fun_prop) (by simp)
  have h1 : AnalyticAt ℂ (fun x : ℂ ↦ x / (1 + b * x)) 0 :=
    AnalyticAt.fun_div (by fun_prop) (by fun_prop) (by simp)
  have h2 : AnalyticAt ℂ (fun x : ℂ ↦ f (x / (1+x))) 0 :=
    AnalyticAt.comp_of_eq (g := f) (f := fun x : ℂ ↦ x / (1+x)) hf hx1 (by simp)
  have hx : AnalyticAt ℂ (fun x : ℂ ↦ x) 0 := analyticAt_id
  exact (h1.fun_sub hx).fun_sub ((hx1.fun_mul h2).fun_sub (hx.fun_mul hf))

private theorem increment_formula {D : ℝ → ℝ} (f : ℂ → ℂ) {b s : ℝ} (hb : 0 < b) (hs : 0 < s)
    (hD : D (s + 1) - D s = 1 / (s + b) - 1 / s) :
    ((D (s+1) : ℂ) - ((s+1 : ℝ) : ℂ)⁻¹ * f (((s+1 : ℝ) : ℂ)⁻¹)) -
      ((D s : ℂ) - (s : ℂ)⁻¹ * f ((s : ℂ)⁻¹)) = incr b f ((s : ℂ)⁻¹) := by
  have hs' : (s : ℂ) ≠ 0 := by exact_mod_cast hs.ne'
  have hs1 : (s : ℂ) + 1 ≠ 0 := by exact_mod_cast (show s + 1 ≠ 0 by positivity)
  have hsb : (s : ℂ) + b ≠ 0 := by exact_mod_cast (show s + b ≠ 0 by positivity)
  have h := congrArg (fun z : ℝ ↦ (z : ℂ)) hD
  push_cast at h
  have e1 : (s : ℂ)⁻¹ / (1 + (s : ℂ)⁻¹) = ((s : ℂ)+1)⁻¹ := by field_simp
  have e2 : (s : ℂ)⁻¹ / (1 + b * (s : ℂ)⁻¹) = 1 / ((s : ℂ)+b) := by field_simp
  simp only [incr, e1, e2]
  push_cast
  linear_combination h

/-- Comparison of a solution of the difference equation with an analytic germ at infinity. -/
theorem solution_dichotomy {D : ℝ → ℝ} {b : ℝ} {f : ℂ → ℂ}
    (hD : ∀ s > 0, D (s + 1) - D s = 1 / (s + b) - 1 / s)
    (hb : 0 < b) (hlim : Tendsto (fun s ↦ s * D s) atTop (𝓝 b))
    (hf : AnalyticAt ℂ f 0) (hf0 : f 0 = b) :
    (∀ᶠ s : ℝ in atTop, ((s * D s : ℝ) : ℂ) = f ((s : ℂ)⁻¹)) ∨
      ∃ k ≥ 1, ∃ c : ℂ, c ≠ 0 ∧
        Tendsto (fun s : ℝ ↦ (s : ℂ)^k * (((s * D s : ℝ) : ℂ) - f ((s : ℂ)⁻¹)))
          atTop (𝓝 c) := by
  have hfs : Tendsto (fun s : ℝ ↦ f ((s : ℂ)⁻¹)) atTop (𝓝 (b : ℂ)) :=
    hf0 ▸ hf.continuousAt.tendsto.comp inv_cast_tendsto
  let ε (s : ℝ) : ℂ := (D s : ℂ) - (s : ℂ)⁻¹ * f ((s : ℂ)⁻¹)
  have hmul (s : ℝ) (hs : 0 < s) :
      ((s * D s : ℝ) : ℂ) - f ((s : ℂ)⁻¹) = (s : ℂ) * ε s := by
    have hs' : (s : ℂ) ≠ 0 := by exact_mod_cast hs.ne'
    simp only [ε, Complex.ofReal_mul]
    field_simp
  have hsε : Tendsto (fun s : ℝ ↦ (s : ℂ) * ε s) atTop (𝓝 0) := by
    have h := ((Complex.continuous_ofReal.tendsto b).comp hlim).sub hfs
    rw [sub_self] at h
    exact h.congr' ((eventually_gt_atTop (0 : ℝ)).mono hmul)
  have hd := increment_analytic (b := (b : ℂ)) hf
  have hstep (s : ℝ) (hs : 0 < s) : ε (s+1) - ε s = _ := increment_formula f hb hs (hD s hs)
  rcases increment_dichotomy hd hstep hsε with h | ⟨k, hk, c, hc, h⟩
  · left
    filter_upwards [h, eventually_gt_atTop (0 : ℝ)] with s h0 hs
    rw [← sub_eq_zero, hmul s hs, h0, mul_zero]
  · refine Or.inr ⟨k, hk, c, hc, h.congr' ?_⟩
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with s hs
    rw [hmul s hs, pow_succ, mul_assoc]

/-- Either the defect vanishes for all large arguments or it has no large zeros. -/
theorem defect_dichotomy {H q : ℂ × ℂ → ℂ} {D T : ℝ → ℝ} {b : ℝ} (hb : 0 < b)
    (hH : AnalyticAt ℂ H (0, (b : ℂ))) (hq : AnalyticAt ℂ q (0, (b : ℂ)))
    (hl : ‖H (0, (b : ℂ))‖ < 1)
    (hD : ∀ s > 0, D (s + 1) - D s = 1 / (s + b) - 1 / s)
    (hlim : Tendsto (fun s ↦ s * D s) atTop (𝓝 b))
    (hT : ∀ᶠ s : ℝ in atTop, 0 < T s ∧
      ((T s : ℂ))⁻¹ = (s : ℂ)⁻¹ * H ((s : ℂ)⁻¹, ((s * D s : ℝ) : ℂ))) :
    let E := fun s : ℝ ↦ ((s * D s : ℝ) : ℂ) - ((T s * D (T s) : ℝ) : ℂ) -
      (s : ℂ)⁻¹ * q ((s : ℂ)⁻¹, ((s * D s : ℝ) : ℂ))
    (∀ᶠ s in atTop, E s = 0) ∨ (∀ᶠ s in atTop, E s ≠ 0) := by
  intro E
  obtain ⟨f, hf, hf0, hfix⟩ := invariant_curve hH hq hl
  have hinv : Tendsto (fun s : ℝ ↦ (s : ℂ)⁻¹) atTop (𝓝 0) := by
    have := (Complex.continuous_ofReal.tendsto 0).comp (tendsto_inv_atTop_zero (𝕜 := ℝ))
    simpa [Function.comp_def] using this
  have hv : Tendsto (fun s : ℝ ↦ ((s * D s : ℝ) : ℂ)) atTop (𝓝 (b : ℂ)) :=
    (Complex.continuous_ofReal.tendsto b).comp hlim
  have hfs : Tendsto (fun s : ℝ ↦ f ((s : ℂ)⁻¹)) atTop (𝓝 (b : ℂ)) :=
    hf0 ▸ hf.continuousAt.tendsto.comp hinv
  have hHs : Tendsto (fun s : ℝ ↦ H ((s : ℂ)⁻¹, ((s * D s : ℝ) : ℂ))) atTop
      (𝓝 (H (0,(b : ℂ)))) := hH.continuousAt.tendsto.comp (hinv.prodMk_nhds hv)
  have hTtop : Tendsto T atTop atTop := by
    have h0 : Tendsto (fun s ↦ (T s)⁻¹) atTop (𝓝 0) := by
      have h := (hinv.mul hHs).norm
      rw [zero_mul, norm_zero] at h
      refine h.congr' ?_
      filter_upwards [hT] with s hs
      rw [← hs.2, norm_inv, Complex.norm_real, Real.norm_of_nonneg hs.1.le]
    have h1 := tendsto_inv_nhdsGT_zero.comp (tendsto_nhdsWithin_iff.mpr
      ⟨h0, hT.mono fun s hs ↦ inv_pos.mpr hs.1⟩)
    refine h1.congr fun s ↦ inv_inv _
  rcases solution_dichotomy hD hb hlim hf hf0 with h | ⟨k, hk, c, hc, hck⟩
  · left
    filter_upwards [h, hTtop.eventually h, hinv.eventually hfix, hT] with s h1 h2 h3 h4
    simp only [E]
    rw [h2, h1, h4.2, h1, sub_sub, sub_eq_zero]
    exact h3
  · right
    let M (p : ℂ × ℂ) : ℂ := f (p.1 * H p) + p.1 * q p
    have hfst : AnalyticAt ℂ (fun p : ℂ × ℂ ↦ p.1) (0,(b : ℂ)) := analyticAt_fst
    have hM : AnalyticAt ℂ M (0,(b : ℂ)) := by
      have h1 : AnalyticAt ℂ (fun p : ℂ × ℂ ↦ p.1 * H p) (0,(b : ℂ)) := hfst.mul hH
      exact (AnalyticAt.comp_of_eq (g := f) (f := fun p : ℂ × ℂ ↦ p.1 * H p)
        hf h1 (by simp)).add (hfst.mul hq)
    have hs := hM.hasStrictFDerivAt
    have hvert : ∀ w : ℂ, fderiv ℂ M (0,(b : ℂ)) (0,w) = 0 := by
      intro w
      have h1 : HasDerivAt (fun t : ℂ ↦ ((0 : ℂ), (b : ℂ) + t * w)) (0, w) 0 := by
        have h2 : HasDerivAt (fun t : ℂ ↦ (b : ℂ) + t * w) w 0 := by
          simpa using ((hasDerivAt_id (0 : ℂ)).mul_const w).const_add (b : ℂ)
        exact (hasDerivAt_const (0 : ℂ) (0 : ℂ)).prodMk h2
      have h3 : HasFDerivAt M (fderiv ℂ M (0,(b : ℂ))) ((0 : ℂ), (b : ℂ) + 0 * w) := by
        simpa using hs.hasFDerivAt
      have h4 := h3.comp_hasDerivAt (0 : ℂ) h1
      have h5 : (M ∘ fun t : ℂ ↦ ((0 : ℂ), (b : ℂ) + t * w)) = fun _ ↦ f 0 := by
        funext t; simp [M]
      rw [h5] at h4
      exact h4.unique (hasDerivAt_const _ _)
    have hpairs : Tendsto (fun s : ℝ ↦ (((s : ℂ)⁻¹, ((s * D s : ℝ) : ℂ)),
        ((s : ℂ)⁻¹, f ((s : ℂ)⁻¹)))) atTop (𝓝 ((0,(b : ℂ)),(0,(b : ℂ)))) :=
      (hinv.prodMk_nhds hv).prodMk_nhds (hinv.prodMk_nhds hfs)
    have hlittle := hs.isLittleO.comp_tendsto hpairs
    let w (s : ℝ) : ℂ := ((s * D s : ℝ) : ℂ) - f ((s : ℂ)⁻¹)
    have hMo : (fun s : ℝ ↦ M ((s : ℂ)⁻¹, ((s * D s : ℝ) : ℂ)) - M ((s : ℂ)⁻¹, f ((s : ℂ)⁻¹)))
        =o[atTop] w := by
      have h1 : (fun s : ℝ ↦ M ((s : ℂ)⁻¹, ((s * D s : ℝ) : ℂ)) -
          M ((s : ℂ)⁻¹, f ((s : ℂ)⁻¹))) =o[atTop] fun s ↦ ((0 : ℂ), w s) := by
        refine hlittle.congr (fun s ↦ ?_) (fun s ↦ ?_)
        · simp only [Function.comp_apply, Prod.mk_sub_mk, sub_self]
          rw [hvert, sub_zero]
        · simp [w]
      refine h1.trans_isBigO (Asymptotics.isBigO_of_le _ fun s ↦ ?_)
      rw [Prod.norm_mk, norm_zero]
      exact max_le (norm_nonneg _) le_rfl
    have hrem : Tendsto (fun s : ℝ ↦ (s : ℂ)^k *
        (M ((s : ℂ)⁻¹, ((s * D s : ℝ) : ℂ)) - M ((s : ℂ)⁻¹, f ((s : ℂ)⁻¹)))) atTop (𝓝 0) := by
      have h1 := (Asymptotics.isBigO_refl (fun s : ℝ ↦ (s : ℂ)^k) atTop).mul_isLittleO hMo
      exact h1.trans_isBigO (hck.isBigO_one ℂ) |>.tendsto_zero_of_tendsto tendsto_const_nhds
    have hTk : Tendsto (fun s : ℝ ↦ (s : ℂ)^k * w (T s)) atTop
        (𝓝 (H (0,(b : ℂ))^k * c)) := by
      refine ((hHs.pow k).mul (hck.comp hTtop)).congr' ?_
      filter_upwards [hT, eventually_gt_atTop (0 : ℝ)] with s h1 h2
      have hs' : (s : ℂ) ≠ 0 := by exact_mod_cast h2.ne'
      have ht' : (T s : ℂ) ≠ 0 := by exact_mod_cast h1.1.ne'
      have h3 : H ((s : ℂ)⁻¹, ((s * D s : ℝ) : ℂ)) * (T s : ℂ) = s := by
        have h4 : H ((s : ℂ)⁻¹, ((s * D s : ℝ) : ℂ)) = s * (T s : ℂ)⁻¹ := by
          rw [h1.2, ← mul_assoc, mul_inv_cancel₀ hs', one_mul]
        rw [h4, mul_assoc, inv_mul_cancel₀ ht', mul_one]
      simp only [Function.comp_apply]
      rw [← mul_assoc, ← mul_pow, h3]
    have htotal : Tendsto (fun s : ℝ ↦ (s : ℂ)^k * E s) atTop
        (𝓝 (c - H (0,(b : ℂ))^k * c - 0)) := by
      refine ((hck.sub hTk).sub hrem).congr' ?_
      filter_upwards [hinv.eventually hfix, hT] with s h1 h2
      have h3 : M ((s : ℂ)⁻¹, f ((s : ℂ)⁻¹)) = f ((s : ℂ)⁻¹) := h1.symm
      rw [h3]
      simp only [E, M, w]
      rw [← h2.2]
      ring
    have hne : c - H (0,(b : ℂ))^k * c - 0 ≠ 0 := by
      rw [sub_zero, ← one_sub_mul]
      refine mul_ne_zero (fun h ↦ ?_) hc
      have h1 : ‖H (0,(b : ℂ))^k‖ = 1 := by rw [← sub_eq_zero.mp h, norm_one]
      rw [norm_pow] at h1
      exact (pow_lt_one₀ (norm_nonneg _) hl (by omega)).ne h1
    filter_upwards [htotal.eventually (isOpen_ne.mem_nhds hne)] with s hs h0
    exact hs (by rw [h0, mul_zero])

/-- The empirical mean of the reciprocals below each count. -/
def harmonic {n : ℕ} (x : Fin n → ℕ) (s : ℝ) : ℝ :=
  (∑ i, ∑ j ∈ Finset.range (x i), (s + (j : ℝ))⁻¹) / n

/-- The digamma difference across the held shape. -/
def digammaGap (b s : ℝ) : ℝ := Gamma.digamma (s + b) - Gamma.digamma s

variable {n : ℕ}

private theorem logGamma_deriv {s : ℝ} (hs : 0 < s) :
    HasDerivAt (Real.log ∘ Real.Gamma) (Gamma.digamma s) s :=
  ((Real.hasDerivAt_Gamma_of_pos hs).log
    (Real.Gamma_pos_of_pos hs).ne').differentiableAt.hasDerivAt

private theorem logGamma_comp {f : ℝ → ℝ} {u : ℝ} (hf : HasDerivAt f 1 u) (hp : 0 < f u) :
    HasDerivAt (fun t ↦ Real.log (Real.Gamma (f t))) (Gamma.digamma (f u)) u := by
  simpa [Function.comp_def] using (logGamma_deriv hp).comp u hf

private theorem digamma_step {s : ℝ} (hs : 0 < s) :
    Gamma.digamma (s + 1) = Gamma.digamma s + s⁻¹ := by
  have h := logGamma_comp ((hasDerivAt_id' s).add_const 1) (by positivity)
  have h' := (Real.hasDerivAt_log hs.ne').add (logGamma_deriv hs)
  have he : (fun t ↦ Real.log (Real.Gamma (t + 1))) =ᶠ[𝓝 s]
      Real.log + (Real.log ∘ Real.Gamma) := by
    filter_upwards [Ioi_mem_nhds hs] with t ht
    simp only [Pi.add_apply, Function.comp_apply]
    rw [Real.Gamma_add_one ht.ne', Real.log_mul ht.ne' (Real.Gamma_pos_of_pos ht).ne']
  rw [h.unique (h'.congr_of_eventuallyEq he), add_comm]

/-- Digamma at a natural shift is a finite sum of reciprocals. -/
theorem digamma_add_nat {s : ℝ} (hs : 0 < s) (k : ℕ) :
    Gamma.digamma (s + k) = Gamma.digamma s + ∑ j ∈ Finset.range k, (s + (j : ℝ))⁻¹ := by
  induction k with
  | zero => simp
  | succ k ih =>
    rw [Finset.sum_range_succ, ← add_assoc, ← ih, Nat.cast_succ, ← add_assoc,
      digamma_step (by positivity)]

private theorem digamma_mono : MonotoneOn Gamma.digamma (Ioi 0) :=
  Real.convexOn_log_Gamma.monotoneOn_deriv (fun _ hs ↦ (logGamma_deriv hs).differentiableAt)

private theorem digamma_le_log {s : ℝ} (hs : 0 < s) : Gamma.digamma s ≤ Real.log s := by
  have h : Gamma.digamma s ≤ slope (Real.log ∘ Real.Gamma) s (s + 1) :=
    Real.convexOn_log_Gamma.deriv_le_slope hs (show 0 < s + 1 by linarith)
      (by linarith) (logGamma_deriv hs).differentiableAt
  rw [slope_def_field, Function.comp_apply, Function.comp_apply,
    Real.Gamma_add_one hs.ne', Real.log_mul hs.ne' (Real.Gamma_pos_of_pos hs).ne'] at h
  simpa using h

private theorem log_le_digamma {s : ℝ} (hs : 0 < s) : Real.log s - s⁻¹ ≤ Gamma.digamma s := by
  have hs1 : 0 < s + 1 := by linarith
  have h : slope (Real.log ∘ Real.Gamma) s (s + 1) ≤ Gamma.digamma (s + 1) :=
    Real.convexOn_log_Gamma.slope_le_deriv hs hs1
      (by linarith) (logGamma_deriv hs1).differentiableAt
  rw [slope_def_field, Function.comp_apply, Function.comp_apply, digamma_step hs,
    Real.Gamma_add_one hs.ne', Real.log_mul hs.ne' (Real.Gamma_pos_of_pos hs).ne'] at h
  simp only [add_sub_cancel_right, add_sub_cancel_left, div_one] at h
  linarith

/-- Digamma is real analytic on the positive half-line. -/
theorem digamma_analytic {s : ℝ} (hs : 0 < s) : AnalyticAt ℝ Gamma.digamma s := by
  have h : AnalyticAt ℂ Complex.Gamma (s : ℂ) := by
    apply Complex.analyticAt_iff_eventually_differentiableAt.mpr
    filter_upwards [Complex.continuous_re.continuousAt (Ioi_mem_nhds
      (show 0 < (s : ℂ).re from hs))] with z hz
    apply Complex.differentiableAt_Gamma
    intro i hi
    have he := congrArg Complex.re hi
    simp only [Complex.neg_re, Complex.natCast_re] at he
    exact (not_lt_of_ge (show z.re ≤ 0 by rw [he]; exact neg_nonpos.mpr (Nat.cast_nonneg i))) hz
  exact (h.re_ofReal.log (Real.Gamma_pos_of_pos hs)).deriv

private theorem average_eq (hn : 0 < n) (x : Fin n → ℕ) (s t c : ℝ) :
    (∑ i, (c + (∑ j ∈ Finset.range (x i), (s + (j : ℝ))⁻¹) -
      ∑ j ∈ Finset.range (x i), (t + (j : ℝ))⁻¹)) / n = c + harmonic x s - harmonic x t := by
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  rw [Finset.sum_sub_distrib, Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, harmonic, harmonic]
  field_simp

/-- The size score in finite sums and a digamma difference. -/
theorem size_deriv (hn : 0 < n) (x : Fin n → ℕ) {r a b : ℝ} (hr : 0 < r) (ha : 0 < a)
    (hb : 0 < b) :
    HasDerivAt (fun t ↦ FinishBNBinom.averageLogMass x t a b)
      (harmonic x r - digammaGap b (a + r) - harmonic x (a + r + b)) r := by
  have h := (HasDerivAt.fun_sum (u := (Finset.univ : Finset (Fin n))) (fun i _ ↦
    ((((logGamma_comp ((hasDerivAt_id' r).const_add a) (by positivity)).add_const
      (Real.log (Real.Gamma (a + b)))).sub_const (Real.log (Real.Gamma a))).fun_sub
      (logGamma_comp ((((hasDerivAt_id' r).const_add a).add_const b).add_const (x i : ℝ))
        (by positivity))).fun_add
      ((((logGamma_comp ((hasDerivAt_id' r).add_const (x i : ℝ)) (by positivity)).fun_sub
        (logGamma_comp (hasDerivAt_id' r) hr)).add_const
          (Real.log (Real.Gamma (b + (x i : ℝ))))).sub_const
          (Real.log (Real.Gamma b)) |>.sub_const (Real.log ((x i).factorial : ℝ))))).div_const
          (n : ℝ)
  refine h.congr_deriv (Eq.symm ?_)
  have he := average_eq hn x r (a + r + b) (-digammaGap b (a + r))
  rw [show harmonic x r - digammaGap b (a + r) - harmonic x (a + r + b) =
    -digammaGap b (a + r) + harmonic x r - harmonic x (a + r + b) by ring, ← he]
  congr 1
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [digamma_add_nat hr, digamma_add_nat (show 0 < a + r + b by positivity), digammaGap]
  ring

/-- The alpha score in finite sums and digamma differences. -/
theorem alpha_deriv (hn : 0 < n) (x : Fin n → ℕ) {r a b : ℝ} (hr : 0 < r) (ha : 0 < a)
    (hb : 0 < b) :
    HasDerivAt (fun t ↦ FinishBNBinom.averageLogMass x r t b)
      (digammaGap b a - digammaGap b (a + r) - harmonic x (a + r + b)) a := by
  have h := (HasDerivAt.fun_sum (u := (Finset.univ : Finset (Fin n))) (fun i _ ↦
    ((((logGamma_comp ((hasDerivAt_id' a).add_const r) (by positivity)).fun_add
      (logGamma_comp ((hasDerivAt_id' a).add_const b) (by positivity))).fun_sub
      (logGamma_comp (hasDerivAt_id' a) ha)).fun_sub
      (logGamma_comp ((((hasDerivAt_id' a).add_const r).add_const b).add_const (x i : ℝ))
        (by positivity))).add_const
      (Real.log (Real.Gamma (r + (x i : ℝ))) - Real.log (Real.Gamma r) +
        Real.log (Real.Gamma (b + (x i : ℝ))) - Real.log (Real.Gamma b) -
          Real.log ((x i).factorial : ℝ)))).div_const (n : ℝ)
  have hsum : (∑ i, (digammaGap b a - digammaGap b (a + r) -
      ∑ j ∈ Finset.range (x i), (a + r + b + (j : ℝ))⁻¹)) / n =
      digammaGap b a - digammaGap b (a + r) - harmonic x (a + r + b) := by
    have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul, harmonic]
    field_simp
  rw [← hsum]
  refine h.congr_deriv (Eq.symm ?_)
  congr 1
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [digamma_add_nat (show 0 < a + r + b by positivity), digammaGap, digammaGap]
  ring

private theorem harmonic_nonneg (x : Fin n → ℕ) {s : ℝ} (hs : 0 < s) : 0 ≤ harmonic x s := by
  unfold harmonic; positivity

private theorem harmonic_lower {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {s : ℝ} (hs : 0 < s) :
    (n : ℝ)⁻¹ / s ≤ harmonic x s := by
  obtain ⟨i, hi⟩ := hx
  have h1 : (s + ((0 : ℕ) : ℝ))⁻¹ ≤ ∑ j ∈ Finset.range (x i), (s + (j : ℝ))⁻¹ :=
    Finset.single_le_sum (f := fun j : ℕ ↦ (s + (j : ℝ))⁻¹)
      (fun j _ ↦ by positivity) (Finset.mem_range.mpr hi)
  have h2 : ∑ j ∈ Finset.range (x i), (s + (j : ℝ))⁻¹ ≤
      ∑ i, ∑ j ∈ Finset.range (x i), (s + (j : ℝ))⁻¹ :=
    Finset.single_le_sum (f := fun i ↦ ∑ j ∈ Finset.range (x i), (s + (j : ℝ))⁻¹)
      (fun i _ ↦ by positivity) (Finset.mem_univ i)
  simp only [Nat.cast_zero, add_zero] at h1
  unfold harmonic
  rw [show (n : ℝ)⁻¹ / s = s⁻¹ / n by ring]
  exact div_le_div_of_nonneg_right (h1.trans h2) (Nat.cast_nonneg n)

/-- The empirical mean, written as the harmonic numerator at infinity. -/
private def mu (x : Fin n → ℕ) : ℝ := (∑ i, (x i : ℝ)) / n

private theorem mu_pos {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) : 0 < mu x := by
  obtain ⟨i, hi⟩ := hx
  have hn : 0 < n := i.pos
  refine div_pos (Finset.sum_pos' (fun i _ ↦ Nat.cast_nonneg _) ⟨i, Finset.mem_univ i, ?_⟩) ?_
  · exact_mod_cast hi
  · exact_mod_cast hn

private theorem harmonic_upper (x : Fin n → ℕ) {s : ℝ} (hs : 0 < s) :
    harmonic x s ≤ mu x / s := by
  unfold harmonic mu
  rw [show (∑ i, (x i : ℝ)) / n / s = (∑ i, (x i : ℝ) / s) / n by rw [← Finset.sum_div]; ring]
  refine div_le_div_of_nonneg_right ?_ (Nat.cast_nonneg n)
  refine Finset.sum_le_sum fun i _ ↦ ?_
  refine (Finset.sum_le_card_nsmul _ _ s⁻¹ fun j _ ↦ ?_).trans_eq ?_
  · exact inv_anti₀ hs (by linarith [Nat.cast_nonneg (α := ℝ) j])
  · rw [Finset.card_range, nsmul_eq_mul, div_eq_mul_inv]

private theorem harmonic_deriv {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {s : ℝ} (hs : 0 < s) :
    ∃ c < 0, HasDerivAt (harmonic x) c s := by
  have h : HasDerivAt (harmonic x)
      ((∑ i, ∑ j ∈ Finset.range (x i), (-1 / (s + (j : ℝ))^2)) / n) s := by
    refine (HasDerivAt.fun_sum fun i _ ↦ HasDerivAt.fun_sum fun j _ ↦ ?_).div_const _
    exact ((hasDerivAt_id' s).add_const (j : ℝ)).fun_inv (by positivity)
  refine ⟨_, ?_, h⟩
  obtain ⟨i, hi⟩ := hx
  have hn : (0 : ℝ) < n := by exact_mod_cast i.pos
  have ht (j : ℕ) : -1 / (s + (j : ℝ))^2 < 0 := div_neg_of_neg_of_pos (by norm_num) (by positivity)
  refine div_neg_of_neg_of_pos ?_ hn
  refine Finset.sum_neg' (fun i _ ↦ Finset.sum_nonpos fun j _ ↦ (ht j).le)
    ⟨i, Finset.mem_univ i, ?_⟩
  exact Finset.sum_neg (fun j _ ↦ ht j) ⟨0, Finset.mem_range.mpr hi⟩

private theorem harmonic_strictAnti {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) :
    StrictAntiOn (harmonic x) (Ioi 0) := by
  refine strictAntiOn_of_deriv_neg (convex_Ioi 0) (fun s hs ↦ ?_) (fun s hs ↦ ?_)
  · obtain ⟨c, _, h⟩ := harmonic_deriv hx hs
    exact h.continuousAt.continuousWithinAt
  · rw [interior_Ioi] at hs
    obtain ⟨c, hc, h⟩ := harmonic_deriv hx hs
    rwa [h.deriv]

private theorem harmonic_analytic (x : Fin n → ℕ) {s : ℝ} (hs : 0 < s) :
    AnalyticAt ℝ (harmonic x) s := by
  unfold harmonic
  simp_rw [div_eq_mul_inv]
  refine AnalyticAt.fun_mul ?_ analyticAt_const
  refine Finset.analyticAt_fun_sum _ fun i _ ↦ Finset.analyticAt_fun_sum _ fun j _ ↦ ?_
  have hid : AnalyticAt ℝ (fun t : ℝ ↦ t) s := analyticAt_id
  exact (hid.fun_add analyticAt_const).fun_inv (by positivity)

/-- The finite sum attains every positive value exactly once. -/
theorem harmonic_root {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {u : ℝ} (hu : 0 < u) :
    ∃ r > 0, harmonic x r = u := by
  have hn : (0 : ℝ) < n := by obtain ⟨i, _⟩ := hx; exact_mod_cast i.pos
  let l := (n : ℝ)⁻¹ / u
  have hl : 0 < l := by positivity
  have hm := mu_pos hx
  let m := mu x / u
  have hmp : 0 < m := by positivity
  have h1 : u ≤ harmonic x l := by
    refine le_trans (le_of_eq ?_) (harmonic_lower hx hl)
    simp only [l]; field_simp
  have h2 : harmonic x m ≤ u := by
    refine (harmonic_upper x hmp).trans (le_of_eq ?_)
    simp only [m]; field_simp
  have hlm : l ≤ m := by
    by_contra! h
    exact ((harmonic_strictAnti hx hmp hl h).trans_le h2).not_ge h1
  have hc : ContinuousOn (harmonic x) (Icc l m) := fun s hs ↦
    (harmonic_analytic x (hl.trans_le hs.1)).continuousAt.continuousWithinAt
  obtain ⟨r, hr, he⟩ := intermediate_value_Icc' hlm hc ⟨h2, h1⟩
  exact ⟨r, hl.trans_le hr.1, he⟩

private theorem gap_step {b s : ℝ} (hb : 0 < b) (hs : 0 < s) :
    digammaGap b (s + 1) - digammaGap b s = 1 / (s + b) - 1 / s := by
  unfold digammaGap
  rw [show s + 1 + b = s + b + 1 by ring, digamma_step hs, digamma_step (by positivity)]
  ring

private theorem gap_nonneg {b s : ℝ} (hb : 0 < b) (hs : 0 < s) : 0 ≤ digammaGap b s :=
  sub_nonneg.mpr (digamma_mono hs (show 0 < s + b by positivity) (by linarith))

/-- The digamma difference across a positive held shape is positive. -/
theorem gap_pos {b s : ℝ} (hb : 0 < b) (hs : 0 < s) : 0 < digammaGap b s := by
  have h1 := gap_step hb hs
  have h2 := gap_nonneg hb (show 0 < s + 1 by linarith)
  have h3 : 1 / (s + b) < 1 / s := one_div_lt_one_div_of_lt hs (by linarith)
  linarith

private theorem gap_upper {b s : ℝ} (hb : 0 < b) (hs : 0 < s) : digammaGap b s ≤ (b + 1) / s := by
  have h1 := digamma_le_log (show 0 < s + b by positivity)
  have h2 := log_le_digamma hs
  have h3 : Real.log (s + b) - Real.log s ≤ b / s := by
    rw [← Real.log_div (by positivity) hs.ne']
    refine (Real.log_le_sub_one_of_pos (by positivity)).trans (le_of_eq ?_)
    field_simp; ring
  unfold digammaGap
  rw [add_div, one_div]
  linarith

private theorem gap_analytic {b s : ℝ} (hb : 0 < b) (hs : 0 < s) :
    AnalyticAt ℝ (digammaGap b) s := by
  have h : AnalyticAt ℝ (fun t ↦ Gamma.digamma (t + b)) s :=
    AnalyticAt.comp_of_eq (g := Gamma.digamma) (f := fun t : ℝ ↦ t + b)
      (digamma_analytic (show 0 < s + b by positivity))
      (analyticAt_id.add analyticAt_const) rfl
  exact h.fun_sub (digamma_analytic hs)

private theorem gap_tendsto {b : ℝ} (hb : 0 < b) : Tendsto (digammaGap b) atTop (𝓝 0) := by
  refine squeeze_zero' ((eventually_gt_atTop 0).mono fun s hs ↦ gap_nonneg hb hs)
    ((eventually_gt_atTop 0).mono fun s hs ↦ gap_upper hb hs) ?_
  exact tendsto_const_nhds.div_atTop tendsto_id

private theorem gap_scaled {b : ℝ} (hb : 0 < b) :
    Tendsto (fun s ↦ s * digammaGap b s) atTop (𝓝 b) := by
  have h1 : Tendsto (fun s : ℝ ↦ ((-(b / (1 + b / s)) : ℝ) : ℂ)) atTop (𝓝 ((-b : ℝ) : ℂ)) := by
    refine (Complex.continuous_ofReal.tendsto _).comp ?_
    have h : Tendsto (fun s : ℝ ↦ 1 + b / s) atTop (𝓝 (1 + 0)) :=
      (tendsto_const_nhds.div_atTop tendsto_id).const_add 1
    simpa using ((tendsto_const_nhds (x := b)).div h (by norm_num)).neg
  have h2 := stolz_power (j := 1) le_rfl
    (ε := fun s ↦ (digammaGap b s : ℂ))
    (by simpa [Function.comp_def] using
      (Complex.continuous_ofReal.tendsto 0).comp (gap_tendsto hb)) h1 (by
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with s hs
      rw [← Complex.ofReal_sub, gap_step hb hs]
      norm_cast
      have : s + b ≠ 0 := by positivity
      field_simp
      ring)
  have h3 := (Complex.continuous_re.tendsto _).comp h2
  have he : (-((-b : ℝ) : ℂ) / ((1 : ℕ) : ℂ)).re = b := by simp
  rw [he] at h3
  refine h3.congr fun s ↦ ?_
  simp

/-- The harmonic sum in the coordinate at infinity. -/
private def germ (x : Fin n → ℕ) (c z : ℂ) : ℂ :=
  (∑ i, ∑ j ∈ Finset.range (x i), (1 + (c + (j : ℂ)) * z)⁻¹) / n

/-- Its divided difference at infinity. -/
private def germDiff (x : Fin n → ℕ) (c z : ℂ) : ℂ :=
  (∑ i, ∑ j ∈ Finset.range (x i), (c + (j : ℂ)) * (1 + (c + (j : ℂ)) * z)⁻¹) / n

private theorem germ_zero (x : Fin n → ℕ) (c : ℂ) : germ x c 0 = (mu x : ℂ) := by
  simp [germ, mu]

private theorem germ_analytic (x : Fin n → ℕ) (c : ℂ) :
    AnalyticAt ℂ (germ x c) 0 ∧ AnalyticAt ℂ (germDiff x c) 0 := by
  have hid : AnalyticAt ℂ (fun t : ℂ ↦ t) 0 := analyticAt_id
  have h (j : ℕ) : AnalyticAt ℂ (fun z : ℂ ↦ (1 + (c + (j : ℂ)) * z)⁻¹) 0 :=
    (analyticAt_const.fun_add (analyticAt_const.fun_mul hid)).fun_inv (by simp)
  constructor
  · unfold germ
    simp_rw [div_eq_mul_inv]
    refine AnalyticAt.fun_mul ?_ analyticAt_const
    exact Finset.analyticAt_fun_sum _ fun i _ ↦ Finset.analyticAt_fun_sum _ fun j _ ↦ h j
  · unfold germDiff
    simp_rw [div_eq_mul_inv]
    refine AnalyticAt.fun_mul ?_ analyticAt_const
    exact Finset.analyticAt_fun_sum _ fun i _ ↦ Finset.analyticAt_fun_sum _ fun j _ ↦
      analyticAt_const.fun_mul (h j)

private theorem germ_diff (x : Fin n → ℕ) {c t : ℝ} (hc : 0 ≤ c) (ht : 0 < t) :
    germ x c ((t : ℂ)⁻¹) = (mu x : ℂ) - (t : ℂ)⁻¹ * germDiff x c ((t : ℂ)⁻¹) := by
  have key (j : ℕ) : (1 + ((c : ℂ) + (j : ℂ)) * (t : ℂ)⁻¹)⁻¹ =
      1 - (t : ℂ)⁻¹ * (((c : ℂ) + (j : ℂ)) * (1 + ((c : ℂ) + (j : ℂ)) * (t : ℂ)⁻¹)⁻¹) := by
    have h : (1 + ((c : ℂ) + (j : ℂ)) * (t : ℂ)⁻¹) ≠ 0 := by
      have : 1 + (c + (j : ℝ)) * t⁻¹ ≠ 0 := by positivity
      exact_mod_cast this
    have h2 := mul_inv_cancel₀ h
    linear_combination h2
  unfold germ germDiff mu
  rw [Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ key j]
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, ← Finset.mul_sum]
  push_cast
  simp only [nsmul_eq_mul, mul_one]
  ring

private theorem harmonic_germ (x : Fin n → ℕ) (c : ℝ) {t : ℝ} (ht : 0 < t) :
    ((harmonic x (t + c) : ℝ) : ℂ) = (t : ℂ)⁻¹ * germ x c ((t : ℂ)⁻¹) := by
  have key (j : ℕ) : ((t : ℂ) + c + (j : ℂ))⁻¹ =
      (t : ℂ)⁻¹ * (1 + ((c : ℂ) + (j : ℂ)) * (t : ℂ)⁻¹)⁻¹ := by
    have ht' : (t : ℂ) ≠ 0 := by exact_mod_cast ht.ne'
    rw [← mul_inv]
    congr 1
    field_simp
    ring
  unfold harmonic germ
  push_cast
  rw [Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ key j]
  simp only [← Finset.mul_sum]
  ring

/-- The scalar equation left after eliminating the free numerator shape. -/
def reduced (x : Fin n → ℕ) (b : ℝ) (ρ : ℝ → ℝ) (s : ℝ) : ℝ :=
  digammaGap b s - digammaGap b (s + ρ s) - harmonic x (s + ρ s + b)

/-- The tail of the scalar equation is eventually identically zero or eventually nonzero. -/
private theorem reduced_tail {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {b : ℝ} (hb : 0 < b)
    {ρ : ℝ → ℝ} (hρ : ∀ s > 0, 0 < ρ s ∧ harmonic x (ρ s) = digammaGap b s) :
    (∀ᶠ s in atTop, reduced x b ρ s = 0) ∨ (∀ᶠ s in atTop, reduced x b ρ s ≠ 0) := by
  have hμ := mu_pos hx
  have hμ' : (mu x : ℂ) ≠ 0 := by exact_mod_cast hμ.ne'
  have hn : (0 : ℝ) < n := by obtain ⟨i, _⟩ := hx; exact_mod_cast i.pos
  -- local inverse of the harmonic sum at infinity
  let g (y : ℂ) : ℂ := y * germ x 0 y
  have hg : AnalyticAt ℂ g 0 := analyticAt_id.fun_mul (germ_analytic x 0).1
  have hg' : deriv g 0 ≠ 0 := by
    have h := (hasDerivAt_id' (0 : ℂ)).fun_mul (germ_analytic x 0).1.differentiableAt.hasDerivAt
    rw [show deriv g 0 = _ from h.deriv, germ_zero]
    simpa using hμ'
  let h := hg.hasStrictDerivAt.localInverse _ _ _ hg'
  have hg0 : g 0 = 0 := by simp [g]
  have hh : AnalyticAt ℂ h 0 := by simpa [hg0] using hg.analyticAt_localInverse hg'
  have hleft : ∀ᶠ y in 𝓝 (0 : ℂ), h (g y) = y :=
    HasStrictDerivAt.eventually_left_inverse _ _
  have hh0 : h 0 = 0 := by simpa [hg0] using hleft.self_of_nhds
  -- the two germs
  let y (p : ℂ × ℂ) : ℂ := h (p.1 * p.2)
  let η (p : ℂ × ℂ) : ℂ := p.2 / germ x 0 (y p)
  let H (p : ℂ × ℂ) : ℂ := η p / (1 + η p)
  let q (p : ℂ × ℂ) : ℂ := η p * germDiff x 0 (y p) - H p * germDiff x b (p.1 * H p)
  have h1 : AnalyticAt ℂ (fun p : ℂ × ℂ ↦ p.1) (0,(b : ℂ)) := analyticAt_fst
  have h2 : AnalyticAt ℂ (fun p : ℂ × ℂ ↦ p.2) (0,(b : ℂ)) := analyticAt_snd
  have hy0 : y (0,(b : ℂ)) = 0 := by simp [y, hh0]
  have hy : AnalyticAt ℂ y (0,(b : ℂ)) :=
    AnalyticAt.comp_of_eq (g := h) (f := fun p : ℂ × ℂ ↦ p.1 * p.2) hh (h1.fun_mul h2) (by simp)
  have hη0 : η (0,(b : ℂ)) = ((b / mu x : ℝ) : ℂ) := by
    simp only [η, hy0, germ_zero]
    push_cast; rfl
  have hη : AnalyticAt ℂ η (0,(b : ℂ)) :=
    h2.fun_div (AnalyticAt.comp_of_eq (g := germ x 0) (f := y) (germ_analytic x 0).1 hy hy0)
      (by rw [hy0, germ_zero]; exact hμ')
  have hη1 : 1 + η (0,(b : ℂ)) ≠ 0 := by
    rw [hη0]
    exact_mod_cast (show 1 + b / mu x ≠ 0 by positivity)
  have hH : AnalyticAt ℂ H (0,(b : ℂ)) := hη.fun_div (analyticAt_const.fun_add hη) hη1
  have hq : AnalyticAt ℂ q (0,(b : ℂ)) := by
    refine (hη.fun_mul (AnalyticAt.comp_of_eq (g := germDiff x 0) (f := y)
      (germ_analytic x 0).2 hy hy0)).fun_sub (hH.fun_mul ?_)
    exact AnalyticAt.comp_of_eq (g := germDiff x b) (f := fun p : ℂ × ℂ ↦ p.1 * H p)
      (germ_analytic x b).2 (h1.fun_mul hH) (by simp)
  have hl : ‖H (0,(b : ℂ))‖ < 1 := by
    have he : H (0,(b : ℂ)) = ((b / mu x / (1 + b / mu x) : ℝ) : ℂ) := by
      simp only [H, hη0]
      push_cast; rfl
    have hpos : 0 < b / mu x := by positivity
    rw [he, Complex.norm_real, Real.norm_of_nonneg (by positivity), div_lt_one (by positivity)]
    linarith
  -- the free shape tends to infinity
  have hρtop : Tendsto (fun s ↦ (ρ s)⁻¹) atTop (𝓝 0) := by
    refine squeeze_zero' ((eventually_gt_atTop 0).mono fun s hs ↦ (inv_pos.mpr (hρ s hs).1).le)
      ((eventually_gt_atTop 0).mono fun s hs ↦ ?_) (g := fun s ↦ n * digammaGap b s)
      (by simpa using (gap_tendsto hb).const_mul (n : ℝ))
    have h := harmonic_lower hx (hρ s hs).1
    rw [(hρ s hs).2] at h
    calc (ρ s)⁻¹ = n * ((n : ℝ)⁻¹ / ρ s) := by field_simp
      _ ≤ _ := mul_le_mul_of_nonneg_left h hn.le
  have hρc : Tendsto (fun s ↦ ((ρ s : ℂ))⁻¹) atTop (𝓝 0) := by
    simpa [Function.comp_def] using (Complex.continuous_ofReal.tendsto 0).comp hρtop
  have hrel : ∀ᶠ s : ℝ in atTop, 0 < s ∧
      y ((s : ℂ)⁻¹, ((s * digammaGap b s : ℝ) : ℂ)) = (ρ s : ℂ)⁻¹ ∧
      η ((s : ℂ)⁻¹, ((s * digammaGap b s : ℝ) : ℂ)) = (s : ℂ) / ρ s ∧
      H ((s : ℂ)⁻¹, ((s * digammaGap b s : ℝ) : ℂ)) = (s : ℂ) / ((s + ρ s : ℝ) : ℂ) ∧
      ((digammaGap b s : ℝ) : ℂ) = (ρ s : ℂ)⁻¹ * germ x 0 ((ρ s : ℂ)⁻¹) := by
    filter_upwards [hρc.eventually hleft, eventually_gt_atTop (0 : ℝ)] with s h3 hs
    obtain ⟨hr, he⟩ := hρ s hs
    have hs' : (s : ℂ) ≠ 0 := by exact_mod_cast hs.ne'
    have hr' : (ρ s : ℂ) ≠ 0 := by exact_mod_cast hr.ne'
    have hD : ((digammaGap b s : ℝ) : ℂ) = (ρ s : ℂ)⁻¹ * germ x 0 ((ρ s : ℂ)⁻¹) := by
      rw [← he]
      simpa using harmonic_germ x 0 hr
    have hD0 : ((digammaGap b s : ℝ) : ℂ) ≠ 0 := by exact_mod_cast (gap_pos hb hs).ne'
    have hG0 : germ x 0 ((ρ s : ℂ)⁻¹) ≠ 0 := by
      intro h0; rw [h0, mul_zero] at hD; exact hD0 hD
    have e1 : y ((s : ℂ)⁻¹, ((s * digammaGap b s : ℝ) : ℂ)) = (ρ s : ℂ)⁻¹ := by
      change h ((s : ℂ)⁻¹ * ((s * digammaGap b s : ℝ) : ℂ)) = _
      rw [Complex.ofReal_mul, ← mul_assoc, inv_mul_cancel₀ hs', one_mul, hD]
      exact h3
    have e2 : η ((s : ℂ)⁻¹, ((s * digammaGap b s : ℝ) : ℂ)) = (s : ℂ) / ρ s := by
      simp only [η]
      rw [e1, Complex.ofReal_mul, hD, ← mul_assoc, mul_div_cancel_right₀ _ hG0, div_eq_mul_inv]
    have hsr : (s : ℂ) + ρ s ≠ 0 := by exact_mod_cast (show s + ρ s ≠ 0 by positivity)
    refine ⟨hs, e1, e2, ?_, hD⟩
    simp only [H]
    rw [e2, Complex.ofReal_add]
    rw [show 1 + (s : ℂ) / ρ s = (s + ρ s) / ρ s by field_simp; ring,
      div_div_div_cancel_right₀ hr']
  have hdich := defect_dichotomy (T := fun s ↦ s + ρ s) (D := digammaGap b) hb hH hq hl
    (fun s hs ↦ gap_step hb hs) (gap_scaled hb) (by
      filter_upwards [hrel] with s hs
      refine ⟨add_pos hs.1 (hρ s hs.1).1, ?_⟩
      have hs' : (s : ℂ) ≠ 0 := by exact_mod_cast hs.1.ne'
      rw [hs.2.2.2.1]
      field_simp)
  have hid : ∀ᶠ s : ℝ in atTop, 0 < s ∧ ((s * digammaGap b s : ℝ) : ℂ) -
      (((s + ρ s) * digammaGap b (s + ρ s) : ℝ) : ℂ) -
      (s : ℂ)⁻¹ * q ((s : ℂ)⁻¹, ((s * digammaGap b s : ℝ) : ℂ)) =
      ((s + ρ s : ℝ) : ℂ) * ((reduced x b ρ s : ℝ) : ℂ) := by
    filter_upwards [hrel] with s ⟨hs, e1, e2, e3, hD⟩
    refine ⟨hs, ?_⟩
    have hr := (hρ s hs).1
    have hT : 0 < s + ρ s := by positivity
    have hs' : (s : ℂ) ≠ 0 := by exact_mod_cast hs.ne'
    have hr' : (ρ s : ℂ) ≠ 0 := by exact_mod_cast hr.ne'
    have hT' : ((s + ρ s : ℝ) : ℂ) ≠ 0 := by exact_mod_cast hT.ne'
    have hP := harmonic_germ x b hT
    have d1 := germ_diff x (le_refl (0 : ℝ)) hr
    have d2 := germ_diff x hb.le hT
    rw [Complex.ofReal_zero] at d1
    have hq' : (s : ℂ)⁻¹ * q ((s : ℂ)⁻¹, ((s * digammaGap b s : ℝ) : ℂ)) =
        germ x b (((s + ρ s : ℝ) : ℂ)⁻¹) - germ x 0 ((ρ s : ℂ)⁻¹) := by
      simp only [q]
      rw [e1, e2, e3, d1, d2,
        show (s : ℂ)⁻¹ * ((s : ℂ) / ((s + ρ s : ℝ) : ℂ)) = ((s + ρ s : ℝ) : ℂ)⁻¹ by field_simp]
      field_simp
      ring
    have hP' : germ x b (((s + ρ s : ℝ) : ℂ)⁻¹) =
        ((s + ρ s : ℝ) : ℂ) * ((harmonic x (s + ρ s + b) : ℝ) : ℂ) := by
      rw [hP, ← mul_assoc, mul_inv_cancel₀ hT', one_mul]
    have hD' : germ x 0 ((ρ s : ℂ)⁻¹) = (ρ s : ℂ) * ((digammaGap b s : ℝ) : ℂ) := by
      rw [hD, ← mul_assoc, mul_inv_cancel₀ hr', one_mul]
    rw [hq', hP', hD', reduced]
    push_cast
    ring
  rcases hdich with h | h
  · left
    filter_upwards [h, hid] with s h0 h4
    have h5 := h4.2.symm.trans h0
    have hT' : ((s + ρ s : ℝ) : ℂ) ≠ 0 := by
      exact_mod_cast (add_pos h4.1 (hρ s h4.1).1).ne'
    exact_mod_cast (mul_eq_zero.mp h5).resolve_left hT'
  · right
    filter_upwards [h, hid] with s h0 h4 h5
    exact h0 (h4.2.trans (by rw [h5, Complex.ofReal_zero, mul_zero]))

/-- The scalar equation has no roots near zero. -/
private theorem reduced_near_zero {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {b : ℝ} (hb : 0 < b)
    {ρ : ℝ → ℝ} (hρ : ∀ s > 0, 0 < ρ s ∧ harmonic x (ρ s) = digammaGap b s) :
    ∃ δ > 0, ∀ s > 0, reduced x b ρ s = 0 → δ ≤ s := by
  have hn : (0 : ℝ) < n := by obtain ⟨i, _⟩ := hx; exact_mod_cast i.pos
  have hB := harmonic_nonneg x hb
  let κ := (n : ℝ)⁻¹ / (b + 1)
  have hκ : 0 < κ := by positivity
  let K := harmonic x b + 1 / b + (b + 1)
  have hK : 0 < K := by positivity
  refine ⟨κ / ((1 + κ) * K), by positivity, fun s hs h0 ↦ ?_⟩
  obtain ⟨hr, he⟩ := hρ s hs
  have hT : 0 < s + ρ s := by positivity
  have h1 : κ * s ≤ ρ s := by
    have h2 := (harmonic_lower hx hr).trans (he.le.trans (gap_upper hb hs))
    rw [div_le_div_iff₀ hr hs] at h2
    simp only [κ]
    rw [div_mul_eq_mul_div, div_le_iff₀ (by positivity)]
    linarith
  have h3 : harmonic x (s + ρ s + b) ≤ harmonic x b :=
    (harmonic_strictAnti hx).antitoneOn hb (show 0 < s + ρ s + b by positivity) (by linarith)
  have h4 := gap_step hb hs
  have h5 := gap_step hb hT
  have h6 := gap_nonneg hb (show 0 < s + 1 by positivity)
  have h7 : digammaGap b (s + ρ s + 1) ≤ b + 1 :=
    (gap_upper hb (by positivity)).trans (div_le_self (by positivity) (by linarith))
  have h8 : 1 / (s + b) ≤ 1 / b := one_div_le_one_div_of_le hb (by linarith)
  have h9 : 0 < 1 / (s + ρ s + b) := by positivity
  have h10 : 1 / s - 1 / (s + ρ s) ≤ K := by
    unfold reduced at h0
    simp only [K]
    linarith
  have h11 : 1 / (s + ρ s) ≤ 1 / ((1 + κ) * s) :=
    one_div_le_one_div_of_le (by positivity) (by linarith)
  have h12 : κ / ((1 + κ) * s) ≤ K := by
    have : κ / ((1 + κ) * s) = 1 / s - 1 / ((1 + κ) * s) := by field_simp; ring
    linarith
  rw [div_le_iff₀ (by positivity)] at h12 ⊢
  linarith

private theorem root_analytic {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {b : ℝ} (hb : 0 < b)
    {ρ : ℝ → ℝ} (hρ : ∀ s > 0, 0 < ρ s ∧ harmonic x (ρ s) = digammaGap b s) :
    AnalyticOnNhd ℝ ρ (Ioi 0) := by
  intro s hs
  obtain ⟨hr, he⟩ := hρ s hs
  obtain ⟨c, hc, hd⟩ := harmonic_deriv hx hr
  have hQ : AnalyticAt ℝ (fun p : ℝ × ℝ ↦ harmonic x p.2 - digammaGap b p.1) (s, ρ s) :=
    (AnalyticAt.comp_of_eq (g := harmonic x) (f := fun p : ℝ × ℝ ↦ p.2)
      (harmonic_analytic x hr) analyticAt_snd rfl).fun_sub
    (AnalyticAt.comp_of_eq (g := digammaGap b) (f := fun p : ℝ × ℝ ↦ p.1)
      (gap_analytic hb hs) analyticAt_fst rfl)
  obtain ⟨G, hG, hG0, hz⟩ := CX1Analytic.implicit_second hQ (hd.sub_const (digammaGap b s)) hc.ne
  refine hG.congr ?_
  filter_upwards [hz, Ioi_mem_nhds hs,
    hG.continuousAt.eventually (Ioi_mem_nhds (show 0 < G s by rwa [hG0]))] with t h1 h2 h3
  rw [he, sub_self, sub_eq_zero, ← (hρ t h2).2] at h1
  exact (harmonic_strictAnti hx).injOn h3 (hρ t h2).1 h1

private theorem reduced_analytic {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {b : ℝ} (hb : 0 < b)
    {ρ : ℝ → ℝ} (hρ : ∀ s > 0, 0 < ρ s ∧ harmonic x (ρ s) = digammaGap b s) :
    AnalyticOnNhd ℝ (reduced x b ρ) (Ioi 0) := by
  intro s hs
  have hid : AnalyticAt ℝ (fun t : ℝ ↦ t) s := analyticAt_id
  have hT : 0 < s + ρ s := add_pos hs (hρ s hs).1
  have h1 : AnalyticAt ℝ (fun t ↦ t + ρ t) s := hid.fun_add (root_analytic hx hb hρ s hs)
  exact ((gap_analytic hb hs).fun_sub (AnalyticAt.comp_of_eq (g := digammaGap b)
    (f := fun t ↦ t + ρ t) (gap_analytic hb hT) h1 rfl)).fun_sub
    (AnalyticAt.comp_of_eq (g := harmonic x) (f := fun t ↦ t + ρ t + b)
      (harmonic_analytic x (add_pos hT hb)) (h1.fun_add analyticAt_const) rfl)

/-- The scalar stationary equation has finitely many positive roots, at every held shape. -/
theorem reduced_zeros_finite {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {b : ℝ} (hb : 0 < b)
    {ρ : ℝ → ℝ} (hρ : ∀ s > 0, 0 < ρ s ∧ harmonic x (ρ s) = digammaGap b s) :
    {s : ℝ | 0 < s ∧ reduced x b ρ s = 0}.Finite := by
  obtain ⟨δ, hδ, hnear⟩ := reduced_near_zero hx hb hρ
  have han := reduced_analytic hx hb hρ
  have hne : ∃ s ∈ Ioi (0 : ℝ), reduced x b ρ s ≠ 0 :=
    ⟨δ / 2, half_pos hδ, fun h ↦ (half_lt_self hδ).not_ge (hnear _ (half_pos hδ) h)⟩
  have htail : ∀ᶠ s in atTop, reduced x b ρ s ≠ 0 := by
    refine (reduced_tail hx hb hρ).resolve_left fun h ↦ ?_
    obtain ⟨S, hS⟩ := eventually_atTop.mp (h.and (eventually_gt_atTop (0 : ℝ)))
    have hS1 : S + 1 ∈ Ioi (0 : ℝ) := (hS (S + 1) (by linarith)).2
    have hz : reduced x b ρ =ᶠ[𝓝 (S + 1)] 0 := by
      filter_upwards [Ioi_mem_nhds (show S < S + 1 by linarith)] with s hs
      exact (hS s (le_of_lt hs)).1
    obtain ⟨s, hs, hs0⟩ := hne
    exact hs0 (han.eqOn_zero_of_preconnected_of_eventuallyEq_zero
      (convex_Ioi _).isPreconnected hS1 hz hs)
  obtain ⟨S, hS⟩ := eventually_atTop.mp htail
  refine (CX1Analytic.finite_zeros (convex_Ioi (0 : ℝ)).isPreconnected
    (isCompact_Icc (a := δ) (b := S)) (fun s hs ↦ hδ.trans_le hs.1) han hne).subset ?_
  rintro s ⟨hs, h0⟩
  refine ⟨⟨hnear s hs h0, ?_⟩, h0⟩
  by_contra! h
  exact hS s h.le h0

/-- With beta held at `b`, the pairs `(size, alpha)` at which both coordinate scores vanish. -/
def betaStationary (x : Fin n → ℕ) (b : ℝ) : Set (ℝ × ℝ) :=
  {q ∈ Ioi (0 : ℝ) ×ˢ Ioi 0 |
    HasDerivAt (fun r ↦ FinishBNBinom.averageLogMass x r q.2 b) 0 q.1 ∧
      HasDerivAt (fun a ↦ FinishBNBinom.averageLogMass x q.1 a b) 0 q.2}

/-- With size held at `b`, the pairs `(beta, alpha)` at which both coordinate scores vanish. -/
def sizeStationary (x : Fin n → ℕ) (b : ℝ) : Set (ℝ × ℝ) :=
  {q ∈ Ioi (0 : ℝ) ×ˢ Ioi 0 |
    HasDerivAt (fun t ↦ FinishBNBinom.averageLogMass x b q.2 t) 0 q.1 ∧
      HasDerivAt (fun a ↦ FinishBNBinom.averageLogMass x b a q.1) 0 q.2}

/-- The two score equations at held beta decouple through the digamma difference. -/
theorem mem_betaStationary_iff (hn : 0 < n) (x : Fin n → ℕ) {b : ℝ} (hb : 0 < b) (q : ℝ × ℝ) :
    q ∈ betaStationary x b ↔ 0 < q.1 ∧ 0 < q.2 ∧ harmonic x q.1 = digammaGap b q.2 ∧
      digammaGap b q.2 = digammaGap b (q.2 + q.1) + harmonic x (q.2 + q.1 + b) := by
  constructor
  · rintro ⟨⟨hr, ha⟩, h1, h2⟩
    have e1 := h1.unique (size_deriv hn x hr ha hb)
    have e2 := h2.unique (alpha_deriv hn x hr ha hb)
    exact ⟨hr, ha, by linarith, by linarith⟩
  · rintro ⟨hr, ha, h1, h2⟩
    exact ⟨⟨hr, ha⟩, (size_deriv hn x hr ha hb).congr_deriv (by linarith),
      (alpha_deriv hn x hr ha hb).congr_deriv (by linarith)⟩

/-- At every positive held beta, a sample with a positive count has finitely many joint
stationary pairs. -/
theorem betaStationary_finite (hn : 0 < n) {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {b : ℝ}
    (hb : 0 < b) : (betaStationary x b).Finite := by
  have hroot (s : ℝ) : ∃ r, 0 < s → 0 < r ∧ harmonic x r = digammaGap b s := by
    by_cases hs : 0 < s
    · obtain ⟨r, hr, h⟩ := harmonic_root hx (gap_pos hb hs)
      exact ⟨r, fun _ ↦ ⟨hr, h⟩⟩
    · exact ⟨0, fun h ↦ absurd h hs⟩
  choose ρ hρ using hroot
  refine ((reduced_zeros_finite hx hb hρ).image fun s ↦ (ρ s, s)).subset ?_
  intro q hq
  obtain ⟨hr, ha, h1, h2⟩ := (mem_betaStationary_iff hn x hb q).mp hq
  have he : ρ q.2 = q.1 :=
    (harmonic_strictAnti hx).injOn (hρ _ ha).1 hr ((hρ _ ha).2.trans h1.symm)
  refine ⟨q.2, ⟨ha, ?_⟩, by simp only [he]⟩
  rw [reduced, he]
  linarith

private theorem maximizer_stationary (hn : 0 < n) (x : Fin n → ℕ) {b : ℝ} (hb : 0 < b)
    {q : ℝ × ℝ} (hq : q ∈ Ioi (0 : ℝ) ×ˢ Ioi 0)
    (hm : IsMaxOn (fun q : ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 q.2 b) (Ioi 0 ×ˢ Ioi 0) q) :
    q ∈ betaStationary x b := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hle (p : ℝ × ℝ) (hp : p ∈ Ioi (0 : ℝ) ×ˢ Ioi 0) :
      FinishBNBinom.averageLogMass x p.1 p.2 b ≤ FinishBNBinom.averageLogMass x q.1 q.2 b := by
    have h : (∏ i, gammaMass (x i) p.1 p.2 b) ≤ ∏ i, gammaMass (x i) q.1 q.2 b := hm hp
    rw [gamma_likelihood_eq_exp_averageLogMass hn x hp.1 hp.2 hb,
      gamma_likelihood_eq_exp_averageLogMass hn x hq.1 hq.2 hb, Real.exp_le_exp] at h
    exact le_of_mul_le_mul_left h hn'
  refine ⟨hq, ?_, ?_⟩
  · have hd := size_deriv hn x hq.1 hq.2 hb
    have hl : IsLocalMax (fun r ↦ FinishBNBinom.averageLogMass x r q.2 b) q.1 := by
      filter_upwards [Ioi_mem_nhds hq.1] with r hr
      exact hle (r, q.2) ⟨hr, hq.2⟩
    exact hd.congr_deriv (hl.hasDerivAt_eq_zero hd)
  · have hd := alpha_deriv hn x hq.1 hq.2 hb
    have hl : IsLocalMax (fun a ↦ FinishBNBinom.averageLogMass x q.1 a b) q.2 := by
      filter_upwards [Ioi_mem_nhds hq.2] with a ha
      exact hle (q.1, a) ⟨hq.1, ha⟩
    exact hd.congr_deriv (hl.hasDerivAt_eq_zero hd)

/-- **Held beta.** All-zero samples have no maximizer. For every sample with a positive count and
every positive held beta, the joint stationary pairs are finite in number, and the global
maximizers are exactly the stationary pairs of greatest likelihood among them whose likelihood is
at least that of the fitted negative binomial face. -/
theorem held_beta_finite_list (hn : 0 < n) (x : Fin n → ℕ) {b : ℝ} (hb : 0 < b) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 q.2 b
    let F := ∏ i, faceMass (x i) b (NegBinomial.prob x b)
    let S := betaStationary x b
    ((∀ i, x i = 0) → ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
    ((∃ i, 0 < x i) → S.Finite ∧ {q ∈ D | IsMaxOn L D q}.Finite ∧
      ∀ q, (q ∈ D ∧ IsMaxOn L D q) ↔ (q ∈ S ∧ F ≤ L q ∧ ∀ s ∈ S, L s ≤ L q)) := by
  intro D L F S
  have hcrit : (∃ q ∈ D, IsMaxOn L D q) ↔ _ := held_beta_criterion hn x hb
  constructor
  · intro hz h
    obtain ⟨⟨i, hi⟩, _⟩ := hcrit.mp h
    exact hi.ne' (hz i)
  · intro hx
    have hS : S.Finite := betaStationary_finite hn hx hb
    have hface : (∃ q ∈ D, IsMaxOn L D q) ↔ ∃ q ∈ D, F ≤ L q :=
      held_beta_face_comparison hn x hx hb
    have hst (q : ℝ × ℝ) (hq : q ∈ D) (hm : IsMaxOn L D q) : q ∈ S :=
      maximizer_stationary hn x hb hq hm
    refine ⟨hS, hS.subset fun q hq ↦ hst q hq.1 hq.2, fun q ↦ ⟨?_, ?_⟩⟩
    · rintro ⟨hq, hm⟩
      obtain ⟨p, hp, hF⟩ := hface.mp ⟨q, hq, hm⟩
      exact ⟨hst q hq hm, hF.trans (hm hp), fun s hs ↦ hm hs.1⟩
    · rintro ⟨hq, hF, hmax⟩
      obtain ⟨p, hp, hm⟩ := hface.mpr ⟨q, hq.1, hF⟩
      exact ⟨hq.1, fun s hs ↦ (hm hs).trans (hmax p (hst p hp hm))⟩

/-- The average log mass is symmetric in the two numerator shapes. -/
theorem averageLogMass_swap (x : Fin n → ℕ) (r a b : ℝ) :
    FinishBNBinom.averageLogMass x r a b = FinishBNBinom.averageLogMass x b a r := by
  unfold FinishBNBinom.averageLogMass
  congr 1
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  rw [show a + b + r + (x i : ℝ) = a + r + b + (x i : ℝ) by ring]
  ring

/-- The mass is symmetric in the two numerator shapes. -/
theorem gammaMass_swap (k : ℕ) (r a b : ℝ) : gammaMass k r a b = gammaMass k b a r := by
  unfold gammaMass
  rw [show a + b + r = a + r + b by ring, mul_comm (Real.Gamma (a + b))]
  congr 1
  exact Finset.prod_congr rfl fun j _ ↦ by rw [mul_comm (r + (j : ℝ))]

/-- Swapping the numerator shapes identifies the two stationary lists. -/
theorem sizeStationary_eq (x : Fin n → ℕ) (b : ℝ) : sizeStationary x b = betaStationary x b := by
  unfold sizeStationary betaStationary
  simp only [averageLogMass_swap x b]

/-- At every positive held size, a sample with a positive count has finitely many joint
stationary pairs. -/
theorem sizeStationary_finite (hn : 0 < n) {x : Fin n → ℕ} (hx : ∃ i, 0 < x i) {b : ℝ}
    (hb : 0 < b) : (sizeStationary x b).Finite :=
  sizeStationary_eq x b ▸ betaStationary_finite hn hx hb

/-- **Held size.** All-zero samples have no maximizer. For every sample with a positive count and
every positive held size, the joint stationary pairs `(beta, alpha)` are finite in number, and the
global maximizers are exactly the stationary pairs of greatest likelihood among them whose
likelihood is at least that of the fitted negative binomial face. -/
theorem held_size_finite_list (hn : 0 < n) (x : Fin n → ℕ) {b : ℝ} (hb : 0 < b) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ ↦ ∏ i, gammaMass (x i) b q.2 q.1
    let F := ∏ i, faceMass (x i) b (NegBinomial.prob x b)
    let S := sizeStationary x b
    ((∀ i, x i = 0) → ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
    ((∃ i, 0 < x i) → S.Finite ∧ {q ∈ D | IsMaxOn L D q}.Finite ∧
      ∀ q, (q ∈ D ∧ IsMaxOn L D q) ↔ (q ∈ S ∧ F ≤ L q ∧ ∀ s ∈ S, L s ≤ L q)) := by
  simp only [sizeStationary_eq, gammaMass_swap _ b]
  exact held_beta_finite_list hn x hb

end

end UnivariateML.AE17BNBinom
