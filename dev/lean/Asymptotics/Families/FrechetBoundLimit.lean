module

public import Asymptotics.Families.FrechetBoundWindow
public import Asymptotics.Face.BoundMajorant
public import Asymptotics.Local.OneBound

set_option linter.style.header false

/-!
# Fréchet fits at a moving threshold and an active shape bound

An isometric affine slice preserves the support comparison, the
quadratic expansion and strict concavity. The pulled-back normal
describes which side of the shape bound the slice permits.

## Deviations

The fit uses shape at least one and positive scale. The projected
limit is pointwise at shape one and requires the shape direction
to vary on the slice. The uniqueness conclusion also holds in the
interior and for a slice contained in the boundary.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.Frechet

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "U" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

private theorem step_window {b : ℕ → Ω → U} (hb : BoundedInProbability P b) :
    ∀ᶠ nw in Face.highProbability P, ‖b nw.1 nw.2‖ < Real.sqrt (nw.1 : ℝ) * window nw.1 / 2 := by
  have hw : Tendsto (fun n : ℕ ↦ Real.sqrt (n : ℝ) * (window n / 2)) atTop atTop := by
    simpa only [mul_div_assoc] using rootN_window_tendsto.atTop_div_const two_pos
  rw [Face.highProbability_iff]
  simpa only [not_lt, mul_div_assoc] using MovingSupport.tight_shrinking_window hb hw

private theorem strict_chart {A : U →L[ℝ] V} (ha : Isometry A) {p : V} (t : U)
    {G : V → ℝ} {r : ℝ} (hg : StrictConcaveOn ℝ (Metric.closedBall p r) G) :
    StrictConcaveOn ℝ (Metric.closedBall t r) (fun x ↦ G (Held.chart A p t x)) := by
  have mem (x : U) (hx : x ∈ Metric.closedBall t r) :
      Held.chart A p t x ∈ Metric.closedBall p r := by
    have he : Held.chart A p t t = p := by simp [Held.chart]
    have hh := (Held.chart_isometry A ha p t).dist_eq x t
    rw [he] at hh
    exact Metric.mem_closedBall.mpr (hh.trans_le (Metric.mem_closedBall.mp hx))
  refine ⟨convex_closedBall _ _, ?_⟩
  intro x hx y hy hxy a b ha' hb hab
  have he : Held.chart A p t (a • x + b • y) =
      a • Held.chart A p t x + b • Held.chart A p t y := by
    unfold Held.chart
    simp only [map_sub, map_add, map_smul, smul_add, smul_sub]
    have hu (q : V) : a • q + b • q = q := by rw [← add_smul, hab, one_smul]
    nth_rw 1 [← hu p]
    nth_rw 1 [← hu (A t)]
    abel
  simp only [he]
  exact hg.2 (mem x hx) (mem y hy) ((Held.chart_isometry A ha p t).injective.ne hxy) ha' hb hab

/-- The same comparison controls both the constrained estimate and
the unrestricted estimate that decides the sign. -/
private theorem slice_comparison {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physicalV p))) (A : U →L[ℝ] V) (ha : Isometry A) (t v : U)
    (hd : ∀ᶠ x in 𝓝 t, Held.chart A p t x ∈ vectorDomain ↔ 0 ≤ ⟪v, x - t⟫)
    {δ : ℝ} (hδ : 0 < δ) :
    let f := Held.chart A p t
    let I := Held.information A (information (p 0) (p 2))
    let b := fun n w ↦ op I⁻¹ (normalizedScore s
      (fun x ↦ A.adjoint (reportedScore (p 0) (p 1) (p 2) x)) n w)
    let D := f ⁻¹' vectorDomain
    ∀ᶠ nw in Face.highProbability P,
      let n := nw.1
      let w := nw.2
      let L := fun x ↦ ∑ i ∈ Finset.range n, VLogE (s.obs i w) (f x)
      let G := fun x ↦ sampleLogLikelihood s (VUpper p) n w (f x)
      let u := Real.sqrt (n : ℝ) • (Face.windowFit G t (window n) - t)
      let c := Face.project v (op I⁻¹ v) (b n w)
      (∃! a, a ∈ D ∧ IsMaxOn L D a) ∧ ‖u - b n w‖ ≤ δ * ‖b n w‖ ∧
        ∀ a ∈ D, IsMaxOn L D a →
          ‖Real.sqrt (n : ℝ) • (a - t) - c‖ ≤ δ * ‖c‖ ∧
          (⟪v, Real.sqrt (n : ℝ) • (a - t)⟫ = 0 ↔ ⟪v, u⟫ ≤ 0) := by
  intro f I b D
  have hf := Held.chart_isometry A ha p t
  have hft : f t = p := by simp [f, Held.chart]
  have M := Held.scoreMoments_restrict
    (reportedScoreMoments (μ := p 1) (zero_lt_one.trans_le hp.1) hp.2) A ha.injective
  have hJ : I.PosDef := M.posDef
  let H := Face.matrixInformation hJ
  have hclt : TendstoInDistribution b atTop id (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) :=
    M.inverse_information_clt s
  have hproj := hclt.continuous_comp (Face.continuous_project v (op I⁻¹ v))
  have hi (y : U) : op I (op I⁻¹ y) = y := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit), map_one]
    rfl
  have hpos : v = 0 ∨ 0 < ⟪v, op I⁻¹ v⟫ :=
    or_iff_not_imp_left.mpr (inverse_information_pos hJ)
  obtain ⟨ε, hε, hcomp⟩ := Face.relative_comparison U H.positive (lt_min hδ one_pos)
  obtain ⟨R, hR, hD⟩ := Metric.mem_nhds_iff.mp hd
  obtain ⟨r, hr, hrR, he⟩ := window_comparison hp s (half_pos hR) hε
  have hDr (x : U) (hx : x ∈ Metric.closedBall t r) : x ∈ D ↔ 0 ≤ ⟪v, x - t⟫ :=
    hD (Metric.closedBall_subset_ball (hrR.trans_lt (half_lt_self hR)) hx)
  have mem (ρ : ℝ) (x : U) (hx : x ∈ Metric.closedBall t ρ) : f x ∈ Metric.closedBall p ρ := by
    rw [Metric.mem_closedBall, ← hft, hf.dist_eq]
    exact hx
  filter_upwards [he, step_window (boundedInProbability_of_limit hclt),
    step_window (boundedInProbability_of_limit hproj)] with nw h hw hw'
  obtain ⟨n, w⟩ := nw
  let G := fun x ↦ sampleLogLikelihood s (VUpper p) n w (f x)
  let L := fun x ↦ ∑ i ∈ Finset.range n, VLogE (s.obs i w) (f x)
  let z := normalizedScore s (fun x ↦ A.adjoint (reportedScore (p 0) (p 1) (p 2) x)) n w
  have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr h.positive)
  have hh := Face.majorant_bound (F := G) (L := L) (b := b n w) H (hi z) (hi v) hpos
    hs hr h.small (min_le_right δ 1) hcomp hw hw' hDr
    (h.cont.comp hf.continuous.continuousOn (mem r)) (strict_chart ha t h.strict)
    (by
      intro x hx
      have hq := h.approx _ (mem r x hx)
      have hx' : Real.sqrt (n : ℝ) • (f x - p) = A (Real.sqrt (n : ℝ) • (x - t)) := by
        simp [f, Held.chart]
      have hz : z = A.adjoint (normalizedScore s (reportedScore (p 0) (p 1) (p 2)) n w) := by
        simp [z, normalizedScore, map_sum]
      dsimp only [Face.criterion] at hq
      rw [hx', ← Held.information_quadratic, ← ContinuousLinearMap.adjoint_inner_left, ← hz,
        ha.norm_map_of_map_zero (map_zero A)] at hq
      unfold G
      rw [hft]
      exact hq)
    (fun x hx ↦ h.upper _ ⟨mem r x hx.1, hx.2⟩) (fun x hx ↦ h.eq _ (mem _ x hx))
    (by
      intro x hx hle
      unfold L at hle
      rw [hft] at hle
      have hm := h.gap (f x) hx hle
      rw [Metric.mem_closedBall, ← hft, hf.dist_eq] at hm
      exact hm)
  refine ⟨hh.1, hh.2.1.trans (mul_le_mul_of_nonneg_right (min_le_left _ _) (norm_nonneg _)), ?_⟩
  intro a ha' hm
  obtain ⟨he', hs'⟩ := hh.2.2 a ha' hm
  exact ⟨he'.trans (mul_le_mul_of_nonneg_right (min_le_left _ _) (norm_nonneg _)), hs'⟩

private theorem bound_domain {p : V} (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (A : U →L[ℝ] V) (ha : Isometry A) (t : U) :
    ∀ᶠ x in 𝓝 t, Held.chart A p t x ∈ vectorDomain ↔
      0 ≤ ⟪A.adjoint (EuclideanSpace.single 0 1), x - t⟫ := by
  have ht : Held.chart A p t t ∈ vectorAmbient := by
    simpa [Held.chart] using vectorDomain_subset_ambient hp
  have h := (Held.chart_isometry A ha p t).continuous.continuousAt (x := t)
  filter_upwards [h.eventually (vectorAmbient_open.mem_nhds ht)] with x hx
  change 1 ≤ Held.chart A p t x 0 ∧ 0 < Held.chart A p t x 2 ↔ _
  rw [and_iff_left hx.2, ContinuousLinearMap.adjoint_inner_left]
  change 1 ≤ p 0 + A (x - t) 0 ↔ _
  simp [h1, EuclideanSpace.inner_single_left]

/-- With high probability there is exactly one global maximum, even
when the truth lies on the shape bound. -/
theorem slice_unique {p : V} (hp : p ∈ vectorDomain) (s : IIDSample P (law (physicalV p)))
    (A : U →L[ℝ] V) (ha : Isometry A) (t : U) :
    Tendsto (fun n ↦ P {w | ¬ ∃! a, a ∈ Held.chart A p t ⁻¹' vectorDomain ∧
      IsMaxOn (fun x ↦ ∑ i ∈ Finset.range n, VLogE (s.obs i w) (Held.chart A p t x))
        (Held.chart A p t ⁻¹' vectorDomain) a}) atTop (𝓝 0) := by
  have he : ∃ v : U, ∀ᶠ x in 𝓝 t, Held.chart A p t x ∈ vectorDomain ↔
      0 ≤ ⟪v, x - t⟫ := by
    rcases hp.1.eq_or_lt with h | h
    · exact ⟨_, bound_domain hp h.symm A ha t⟩
    have ht : Held.chart A p t t ∈ vectorInterior := by
      simpa [Held.chart] using (show p ∈ vectorInterior from ⟨h, hp.2⟩)
    refine ⟨0, ?_⟩
    have hc := (Held.chart_isometry A ha p t).continuous.continuousAt (x := t)
    filter_upwards [hc.eventually (vectorInterior_open.mem_nhds ht)] with x hx
    exact iff_of_true (vectorInterior_subset hx) (by simp)
  obtain ⟨v, hd⟩ := he
  exact (slice_comparison hp s A ha t v hd one_pos).mono fun _ h ↦ h.1

/-- A free shape at one. The normal in the slice is the pullback of
the shape coordinate, which need not itself be a coordinate axis. -/
theorem slice_bound_limit {p : V} (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) (A : U →L[ℝ] V) (ha : Isometry A)
    (t : U) (hv : A.adjoint (EuclideanSpace.single 0 1) ≠ 0)
    (m : EstimatorSequence Ω U)
    (hm : ExtendedMaximizes s (fun x z ↦ VLogE x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' vectorDomain) m) :
    OneBoundLimit P m.estimate t (A.adjoint (EuclideanSpace.single 0 1))
      (Held.information A (information (p 0) (p 2))) := by
  let f := Held.chart A p t
  let D := f ⁻¹' vectorDomain
  let v := A.adjoint (EuclideanSpace.single 0 1)
  let I := Held.information A (information (p 0) (p 2))
  let b := fun n w ↦ op I⁻¹ (normalizedScore s
    (fun x ↦ A.adjoint (reportedScore (p 0) (p 1) (p 2) x)) n w)
  let u := fun (n : ℕ) w ↦ Real.sqrt (n : ℝ) •
    (Face.windowFit (fun x ↦ sampleLogLikelihood s (VUpper p) n w (f x)) t (window n) - t)
  have M := Held.scoreMoments_restrict
    (reportedScoreMoments (μ := p 1) (zero_lt_one.trans_le hp.1) hp.2) A ha.injective
  have hc : TendstoInDistribution b atTop id (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) :=
    M.inverse_information_clt s
  have hc' := hc.continuous_comp (Face.continuous_project v (op I⁻¹ v))
  have H (δ : ℝ) (hδ : 0 < δ) := slice_comparison hp s A ha t v (bound_domain hp h1 A ha t) hδ
  have hm' : ∀ᶠ nw in Face.highProbability P, m.estimate nw.1 nw.2 ∈ D ∧
      IsMaxOn (fun x ↦ ∑ i ∈ Finset.range nw.1, VLogE (s.obs i nw.2) (f x)) D
        (m.estimate nw.1 nw.2) := hm
  refine oneBoundLimit_of_approx (a := u) (b := b) M.posDef hv m
    (slice_consistent hp s A ha t m hm) hc ?_ ?_ ?_
  · apply Face.relative_tendsto (boundedInProbability_of_limit hc')
    intro δ hδ
    exact ((H δ hδ).and hm').mono fun _ h ↦ (h.1.2.2 _ h.2.1 h.2.2).1
  · apply Face.relative_tendsto (boundedInProbability_of_limit hc)
    intro δ hδ
    exact (H δ hδ).mono fun _ h ↦ h.2.1
  · exact ((H 1 one_pos).and hm').mono fun _ h ↦ (h.1.2.2 _ h.2.1 h.2.2).2

/-- A slice lying entirely in the boundary has an ordinary Gaussian
limit. There is no random choice between the two sides. -/
theorem slice_fixed_unit_shape {p : V} (hp : p ∈ vectorDomain) (h1 : p 0 = 1)
    (s : IIDSample P (law (physicalV p))) (A : U →L[ℝ] V) (ha : Isometry A)
    (t : U) (hv : A.adjoint (EuclideanSpace.single 0 1) = 0)
    (m : EstimatorSequence Ω U)
    (hm : ExtendedMaximizes s (fun x z ↦ VLogE x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' vectorDomain) m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t
      (Held.information A (information (p 0) (p 2))) := by
  let f := Held.chart A p t
  let I := Held.information A (information (p 0) (p 2))
  let b := fun n w ↦ op I⁻¹ (normalizedScore s
    (fun x ↦ A.adjoint (reportedScore (p 0) (p 1) (p 2) x)) n w)
  have M := Held.scoreMoments_restrict
    (reportedScoreMoments (μ := p 1) (zero_lt_one.trans_le hp.1) hp.2) A ha.injective
  have hc : TendstoInDistribution b atTop id (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) :=
    M.inverse_information_clt s
  have hd := bound_domain hp h1 A ha t
  rw [hv] at hd
  have hm' : ∀ᶠ nw in Face.highProbability P, m.estimate nw.1 nw.2 ∈ f ⁻¹' vectorDomain ∧
      IsMaxOn (fun x ↦ ∑ i ∈ Finset.range nw.1, VLogE (s.obs i nw.2) (f x))
        (f ⁻¹' vectorDomain) (m.estimate nw.1 nw.2) := hm
  have hproj (y : U) : Face.project (0 : U) (op I⁻¹ 0) y = y := by simp [Face.project]
  have hrel (δ : ℝ) (hδ : 0 < δ) : ∀ᶠ nw in Face.highProbability P,
      ‖rootNError m.estimate t nw.1 nw.2 - b nw.1 nw.2‖ ≤ δ * ‖b nw.1 nw.2‖ := by
    filter_upwards [slice_comparison hp s A ha t 0 hd hδ, hm'] with nw h hf
    have he := (h.2.2 _ hf.1 hf.2).1
    rw [hproj] at he
    exact he
  have herr := Face.relative_tendsto (x := rootNError m.estimate t)
    (boundedInProbability_of_limit hc) (fun δ hδ ↦ Face.highProbability_iff.mp (hrel δ hδ))
  have hx (n : ℕ) : AEMeasurable (rootNError m.estimate t n) P :=
    (((m.measurable_estimate n).sub_const t).const_smul (Real.sqrt (n : ℝ))).aemeasurable
  exact ⟨slice_consistent hp s A ha t m hm, M.posDef, limit_of_sub_tendstoInMeasure hc hx herr⟩

end Asymptotics.Frechet

end
