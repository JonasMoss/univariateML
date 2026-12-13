module

public import UnivariateML.Generic.SectorContour
public import UnivariateML.Generic.DigammaSubstitutionSector
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Stable complex root counts for a sector germ

Every initial zero coefficient allows division by the sector variable.
When all coefficients vanish, a common half-plane chart gives a single
positive interval of vanishing for every transverse point.

## Deviations

This is the complex counting step. The passage to ordered real analytic
graphs requires a reality condition and local separation of the roots.
-/

@[expose] public section

namespace UnivariateML.SectorSeries

open Set Finset Filter Topology Metric FlatExpansion ContourRootCount
open scoped Nat
noncomputable section

variable {r : ℕ} {a ε C A ρ : ℝ} {c : ℂ} {f : ℂ × ℂ → ℂ} {b : ℕ → ℂ → ℂ}

lemma M_succ_le (hr : 0 < r) (k : ℕ) : M r (k+1) ≤ 2 ^ k * M r k := by
  unfold M
  rw [Nat.factorial_succ, Nat.cast_mul, Real.mul_rpow (by positivity) (by positivity)]
  apply mul_le_mul_of_nonneg_right _ (by positivity)
  refine (Real.rpow_le_self_of_one_le (by norm_cast; omega)
    (inv_le_one_of_one_le₀ (by exact_mod_cast hr : (1 : ℝ) ≤ r))).trans ?_
  exact_mod_cast k.lt_two_pow_self

lemma Bound.shift {S Y : Set ℂ} {g : ℂ → ℂ → ℂ}
    (h : Bound r S Y g b C A) (hr : 0 < r) (hx₀ : ∀ x ∈ S, x ≠ 0)
    (hb : ∀ y ∈ Y, b 0 y = 0) :
    Bound r S Y (fun x y ↦ g x y / x) (fun k ↦ b (k + 1)) (C*A) (2*A) := by
  have hC := h.nonneg
  have hA := h.pos
  refine ⟨by positivity, by positivity, ?_⟩
  intro x hx y hy k
  have hne := hx₀ x hx
  have hi : x * err (g x y / x) (fun i ↦ b (i + 1) y) x k =
      err (g x y) (fun i ↦ b i y) x (k+1) := by
    rw [err, err, sum_range_succ', hb y hy, zero_mul, add_zero, mul_sub,
      mul_div_cancel₀ _ hne, Finset.mul_sum]
    congr 1
    exact sum_congr rfl fun i _ ↦ by rw [pow_succ]; ring
  apply le_of_mul_le_mul_left _ (norm_pos_iff.mpr hne)
  rw [← norm_mul, hi]
  refine (h.estimate _ hx _ hy (k+1)).trans ?_
  calc
    _ ≤ C * A ^ (k + 1) * (2 ^ k * M r k) * ‖x‖ ^ (k + 1) := by
      gcongr
      exact M_succ_le hr k
    _ = _ := by rw [mul_pow]; ring

/-- Flatness is uniform over the entire transverse disc. -/
theorem flat (hr : 0 < r) (ha : 0 < a) (ha' : a ≤ 2) (har : 1 < a * r)
    (hε : 0 < ε) (h : Bound r (sector a ε) (ball c ρ) (fun x y ↦ f (x, y)) b C A)
    (hf : AnalyticOnNhd ℂ f (sector a ε ×ˢ ball c ρ))
    (hb : ∀ k, ∀ y ∈ ball c ρ, b k y = 0) :
    ∀ᶠ t : ℝ in 𝓝[>] 0, ∀ y ∈ ball c ρ, f (t, y) = 0 := by
  obtain ⟨R,w,hR,hs,hd,hw,hcov⟩ := sector_chart r ha ha' hε
  filter_upwards [hcov] with t ht
  obtain ⟨z,hz,hzt⟩ := ht
  intro y hy
  rw [← hzt]
  refine pullback (f := fun x ↦ f (x, y)) hr (pow_nonneg h.nonneg r) (pow_pos h.pos r)
    har hR (chart_diffContOnCl hd (fun u hu ↦
      (hf (w u,y) ⟨hs u hu,hy⟩).curry_left.differentiableAt)) hw ?_ z hz
  intro u hu k
  have ht := pow_le_pow_left₀ (norm_nonneg _) (h.estimate _ (hs u hu) y hy k) r
  rw [mul_pow, mul_pow, mul_pow, pow_right_comm A, pow_right_comm ‖w u‖, M,
    Real.rpow_inv_natCast_pow (by positivity) hr.ne'] at ht
  simpa [err, fun j ↦ hb j y hy] using ht

/-- Stability for every sufficiently small choice of disc. -/
def Stable (f : ℂ × ℂ → ℂ) (c : ℂ) : Prop :=
  ∀ᶠ R : ℝ in 𝓝[>] 0, ∃ d : ℕ, ∀ᶠ t : ℝ in 𝓝[>] 0,
    Regular f c R t ∧ {z | z ∈ ball c R ∧ f (t, z) = 0}.ncard = d

private lemma stable_of_leading (hr : 0 < r) (ha : 0 < a) (ha' : a ≤ 2) (har : 1 < a * r)
    (hε : 0 < ε) (hρ : 0 < ρ) (h : Bound r (sector a ε) (ball c ρ) (fun x y ↦ f (x, y)) b C A)
    (hf : AnalyticOnNhd ℂ f (sector a ε ×ˢ ball c ρ))
    (hb : ∀ i, AnalyticOnNhd ℂ (b i) (ball c ρ))
    (h₀ : ¬ ∀ z ∈ ball c ρ, b 0 z = 0) : Stable f c := by
  have hne := ((hb 0 c (mem_ball_self hρ)).eventually_eq_zero_or_eventually_ne_zero).resolve_left
    (fun he ↦ h₀ fun _ hz ↦ (hb 0).eqOn_zero_of_preconnected_of_eventuallyEq_zero
      (convex_ball c ρ).isPreconnected (mem_ball_self hρ) he hz)
  obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhdsWithin_iff.mp hne
  filter_upwards [self_mem_nhdsWithin, (gt_mem_nhds (lt_min hρ hδ)).filter_mono
    (nhdsWithin_le_nhds : 𝓝[>] (0 : ℝ) ≤ 𝓝 0)] with R hR hle
  have hR' : 0 < R := hR
  obtain ⟨D,d,_,hc⟩ := counts hr ha ha' har hε h hf hb hR' (lt_min_iff.mp hle).1 (by
    intro y hy
    have hy' := mem_sphere.mp hy
    exact hδ' ⟨mem_ball.mpr (hy'.trans_lt (lt_min_iff.mp hle).2),
      (dist_pos.mp (hy'.symm ▸ hR' : 0 < dist y c))⟩)
  exact ⟨d,hc.mono fun _ ht ↦ ⟨ht.1,ht.2.2⟩⟩

private lemma stable_of_nonzero (hr : 0 < r) (ha : 0 < a) (ha' : a ≤ 2) (har : 1 < a * r)
    (hε : 0 < ε) (hρ : 0 < ρ) (h : Bound r (sector a ε) (ball c ρ) (fun x y ↦ f (x, y)) b C A)
    (hf : AnalyticOnNhd ℂ f (sector a ε ×ˢ ball c ρ))
    (hb : ∀ i, AnalyticOnNhd ℂ (b i) (ball c ρ))
    {n : ℕ} (hn : ∃ z ∈ ball c ρ, b n z ≠ 0) : Stable f c := by
  induction n generalizing f b C A with
  | zero =>
    obtain ⟨z,hz,hz'⟩ := hn
    exact stable_of_leading hr ha ha' har hε hρ h hf hb (fun h₀ ↦ hz' (h₀ z hz))
  | succ n ih =>
    by_cases h₀ : ∀ z ∈ ball c ρ, b 0 z = 0
    case neg => exact stable_of_leading hr ha ha' har hε hρ h hf hb h₀
    have hg := ih (f := fun z ↦ f z / z.1) (h.shift hr (fun _ hx ↦ hx.1) h₀)
      (fun z hz ↦ (hf z hz).div analyticAt_fst hz.1.1) (fun i ↦ hb (i+1)) hn
    filter_upwards [hg, (gt_mem_nhds hρ).filter_mono
      (nhdsWithin_le_nhds : 𝓝[>] (0 : ℝ) ≤ 𝓝 0)] with R hR hle
    obtain ⟨d,hd⟩ := hR
    refine ⟨d,?_⟩
    filter_upwards [hd,radial_sector ha hε] with t ht hts
    refine ⟨⟨fun z hz ↦ hf _ ⟨hts,closedBall_subset_ball hle hz⟩,
      fun z hz he ↦ ht.1.2 z hz (by simp [he])⟩,?_⟩
    simpa [div_eq_zero_iff, hts.1] using ht.2

/-- The alternatives needed at a singular edge, including the case of an
identically vanishing expansion. No contour hypotheses are needed. -/
theorem Germ.dichotomy (hr : 0 < r) (ha : 0 < a) (ha' : a ≤ 2) (har : 1 < a * r)
    (h : Germ r a c f) :
    (∃ ρ : ℝ, 0 < ρ ∧ ∀ᶠ t : ℝ in 𝓝[>] 0, ∀ y ∈ ball c ρ, f (t, y) = 0) ∨ Stable f c := by
  obtain ⟨ε,ρ,C,A,b,hε,hρ,hf,hb,he⟩ := h
  by_cases hz : ∀ i, ∀ y ∈ ball c ρ, b i y = 0
  · exact Or.inl ⟨ρ,hρ,flat hr ha ha' har hε he hf hz⟩
  push Not at hz
  obtain ⟨n,hn⟩ := hz
  exact Or.inr (stable_of_nonzero hr ha ha' har hε hρ he hf hb hn)

end
end UnivariateML.SectorSeries
