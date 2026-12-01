module

public import Asymptotics.Convex.Uniform
public import Mathlib.Analysis.Normed.Module.FiniteDimension

set_option linter.style.header false

/-! # Nearness of minimizers

The comparison criterion is encoded by its deterministic quadratic part,
random linear part, and center. A uniform quadratic lower bound on its
increase from the center suffices for localization.
-/

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics

variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]

/-- A sequence is eventually bounded in probability. -/
@[expose] def BoundedInProbability {Ω : Type*} [MeasurableSpace Ω]
    (P : Measure Ω) (X : ℕ → Ω → E) : Prop :=
  ∀ η : ℝ≥0∞, 0 < η → ∃ R : ℝ, 0 ≤ R ∧
    ∀ᶠ n in atTop, P {ω | R < ‖X n ω‖} < η

/-- A comparison at the center and on one sphere excludes distant minimizers,
by restricting the convex criterion to a line segment. -/
theorem dist_lt_of_min_on_of_sphere_lt {D : Set E} {A : E → ℝ} {b m : E} {δ : ℝ}
    (hA : ConvexOn ℝ D A) (hb : b ∈ D) (hm : m ∈ D) (hmin : IsMinOn A D m)
    (hδ : 0 < δ) (hs : ∀ x ∈ Metric.sphere b δ, x ∈ D → A b < A x) :
    dist m b < δ := by
  by_contra! hfar
  have hd : 0 < ‖m - b‖ := by rw [← dist_eq_norm]; exact hδ.trans_le hfar
  let t := δ / ‖m - b‖
  have ht₀ : 0 ≤ t := div_nonneg hδ.le hd.le
  have ht₁ : t ≤ 1 := (div_le_one hd).2 (by rwa [← dist_eq_norm])
  let x := (1 - t) • b + t • m
  have hx : x ∈ D := hA.1 hb hm (sub_nonneg.mpr ht₁) ht₀ (sub_add_cancel 1 t)
  have hxs : x ∈ Metric.sphere b δ := by
    rw [Metric.mem_sphere, dist_eq_norm]
    have he : x - b = t • (m - b) := by dsimp [x]; module
    rw [he, norm_smul, Real.norm_eq_abs, abs_of_nonneg ht₀]
    exact div_mul_cancel₀ δ hd.ne'
  have hle := hA.2 hb hm (sub_nonneg.mpr ht₁) ht₀ (sub_add_cancel 1 t)
  have hle' : A x ≤ (1 - t) * A b + t * A m := hle
  have hmin' : A m ≤ A b := hmin hb
  have hprod := mul_nonneg ht₀ (sub_nonneg.mpr hmin')
  linarith [hs x hxs hx]

variable [FiniteDimensional ℝ E]

/-- Hjort–Pollard's basic corollary, in quadratic-growth form. The varying
convex domains include each fixed local parameter eventually. Optimality may
fail on an event whose probability tends to zero. -/
theorem convex_argmin_in_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {D : ℕ → Set E} (hD : ∀ K : Set E, IsCompact K → ∀ᶠ n in atTop, K ⊆ D n)
    {A : ℕ → Ω → E → ℝ} (hA : ∀ n ω, ConvexOn ℝ (D n) (A n ω))
    {q : E → ℝ} (hq : ConvexOn ℝ univ q) (L : ℕ → Ω → E →ₗ[ℝ] ℝ)
    (hpoint : ∀ x, TendstoInMeasure P (fun n ω ↦ A n ω x - L n ω x) atTop (fun _ ↦ q x))
    {b m : ℕ → Ω → E} (hb : BoundedInProbability P b)
    {κ : ℝ} (hκ : 0 < κ)
    (hgrowth : ∀ n ω x, κ * ‖x - b n ω‖ ^ 2 ≤
      (q x + L n ω x) - (q (b n ω) + L n ω (b n ω)))
    (hmin : Tendsto (fun n ↦ P {ω | ¬ (m n ω ∈ D n ∧ IsMinOn (A n ω) (D n) (m n ω))})
      atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ m n ω - b n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  simp only [sub_zero, ← dist_eq_norm]
  intro δ hδ
  apply tendsto_order.2
  refine ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  have hthird : 0 < η / 3 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R, hR, htail⟩ := hb (η / 3) hthird
  let K := Metric.closedBall (0 : E) (R + δ)
  let ε := κ * δ ^ 2 / 3
  have hε : 0 < ε := by dsimp [ε]; positivity
  have hlin (n : ℕ) (ω : Ω) : ConcaveOn ℝ (D n) (L n ω : E → ℝ) := by
    refine ⟨(hA n ω).1, ?_⟩
    intro x hx y hy a c ha hc hac
    simp only [map_add, map_smul, le_refl]
  have huni := convex_uniform_in_probability (D := univ) isOpen_univ
    (fun x _ ↦ (hD {x} isCompact_singleton).mono fun _ h ↦ h (mem_singleton x))
    hq (fun n ω ↦ (hA n ω).sub (hlin n ω)) (fun x _ ↦ hpoint x)
    (K := K) (isCompact_closedBall _ _) (subset_univ _) hε
  have hcover := hD K (isCompact_closedBall _ _)
  filter_upwards [htail, huni.eventually (Iio_mem_nhds hthird),
    hmin.eventually (Iio_mem_nhds hthird), hcover] with n ht hu hm hc
  let B₁ := {ω | R < ‖b n ω‖}
  let B₂ := {ω | ∃ x ∈ K, ε ≤ |A n ω x - L n ω x - q x|}
  let B₃ := {ω | ¬ (m n ω ∈ D n ∧ IsMinOn (A n ω) (D n) (m n ω))}
  have hsub : {ω | δ ≤ dist (m n ω) (b n ω)} ⊆ B₁ ∪ B₂ ∪ B₃ := by
    intro ω hω
    by_contra hout
    have hout' : (ω ∉ B₁ ∧ ω ∉ B₂) ∧ ω ∉ B₃ := by simpa only [mem_union, not_or] using hout
    have ht' : ‖b n ω‖ ≤ R := le_of_not_gt hout'.1.1
    have hm' : m n ω ∈ D n ∧ IsMinOn (A n ω) (D n) (m n ω) := not_not.mp hout'.2
    have hbK : b n ω ∈ K := by
      rw [Metric.mem_closedBall, dist_zero_right]
      linarith
    have herr (x : E) (hx : x ∈ K) : |A n ω x - L n ω x - q x| < ε :=
      lt_of_not_ge (fun h ↦ hout'.1.2 ⟨x, hx, h⟩)
    change δ ≤ dist (m n ω) (b n ω) at hω
    apply (not_lt_of_ge hω)
    apply dist_lt_of_min_on_of_sphere_lt (hA n ω) (hc hbK) hm'.1 hm'.2 hδ
    intro x hx _
    have hxδ : ‖x - b n ω‖ = δ := by rwa [← dist_eq_norm, ← Metric.mem_sphere]
    have hxK : x ∈ K := by
      rw [Metric.mem_closedBall, dist_zero_right]
      calc
        ‖x‖ = ‖x - b n ω + b n ω‖ := by rw [sub_add_cancel]
        _ ≤ ‖x - b n ω‖ + ‖b n ω‖ := norm_add_le _ _
        _ ≤ R + δ := by rw [hxδ]; linarith
    have hg := hgrowth n ω x
    rw [hxδ] at hg
    have ha := (abs_lt.mp (herr x hxK)).1
    have hh := (abs_lt.mp (herr (b n ω) hbK)).2
    dsimp [ε] at ha hh hε
    linarith
  calc
    _ ≤ P (B₁ ∪ B₂ ∪ B₃) := measure_mono hsub
    _ ≤ P B₁ + P B₂ + P B₃ :=
      (measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl)
    _ < η := by
      have hsum : P B₁ + P B₂ + P B₃ < η / 3 + η / 3 + η / 3 := by
        exact ENNReal.add_lt_add (ENNReal.add_lt_add ht hu) hm
      simpa [← add_mul, ENNReal.div_mul_cancel] using hsum

end Asymptotics

end
