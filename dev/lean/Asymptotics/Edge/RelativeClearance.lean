module

public import Asymptotics.Edge.General
import all Asymptotics.Edge.General
import all Asymptotics.Edge.PoissonWindow
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Stability of support tests at fixed endpoint displacements

Outside a narrow strip, small changes of a test displacement preserve
the support decision and every positive gap retains a fixed fraction
of its original value. Only the power CDF at the edge is used.

## Deviations

The perturbation radius depends on the displacement and on the allowed
failure probability. No assertion is made uniformly over adaptive trials.
-/

@[expose] public section
open MeasureTheory ProbabilityTheory Real Filter Topology Set
namespace Asymptotics.Edge

def Clear (r u η : ℝ) (n : ℕ) (d : ℕ → ℝ) : Prop :=
  ∀ i < n, 0 < d i ∧ ∀ v : ℝ, |v-u| ≤ η →
    (0 < r*d i+v ↔ 0 < r*d i+u) ∧
      (0 < r*d i+u → η*(r*d i) < r*d i+v)

theorem Clear.stable {r u v η : ℝ} {n : ℕ} {d : ℕ → ℝ}
    (h : Clear r u η n d) (hv : |v - u| ≤ η) :
    feasible r n d v ↔ feasible r n d u :=
  ⟨fun hv' i hi ↦ ((h i hi).2 v hv).1.mp (hv' i hi),
    fun hu i hi ↦ ((h i hi).2 v hv).1.mpr (hu i hi)⟩

theorem Clear.gap {r u L η : ℝ} {n : ℕ} {d : ℕ → ℝ}
    (h : Clear r u η n d) (hr : 0 < r) (hv : |r * L - u| ≤ η)
    (hu : feasible r n d u) (i : ℕ) (hi : i < n) :
    η*d i < d i + L := by
  have ht := ((h i hi).2 _ hv).2 (hu i hi)
  apply lt_of_mul_lt_mul_left _ hr.le
  linarith

private theorem away {y u v δ η : ℝ} (hy : 0 < y)
    (hu : y ∉ Ioc (max 0 (-u - δ)) (max 0 (-u + δ)))
    (hη : 0 < η) (h1 : η < 1 / 2) (hδ : η * (2 * |u| + 4) < δ) (hv : |v - u| ≤ η) :
    (0 < y+v ↔ 0 < y+u) ∧ (0 < y+u → η*y < y+v) := by
  obtain ⟨hl,hr⟩ := abs_le.mp hv
  have hd : η < δ := by nlinarith [mul_nonneg hη.le (abs_nonneg u)]
  have hor : y ≤ -u-δ ∨ -u+δ < y := by
    by_contra! hn
    exact hu ⟨max_lt hy hn.1,hn.2.trans (le_max_right _ _)⟩
  rcases hor with h|h
  · exact ⟨iff_of_false (by linarith) (by linarith),by intro; linarith⟩
  refine ⟨iff_of_true (by linarith) (by linarith),fun _ ↦ ?_⟩
  rcases le_total y (2*|u|+2) with hle|hge
  · linarith [mul_le_mul_of_nonneg_left hle hη.le]
  · nlinarith [neg_le_abs u]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν] {c α : ℝ}

theorem relative_clearance (h : EdgeLaw ν c α) (s : IIDSample P ν) (u : ℝ)
    {ε : ℝ} (he : 0 < ε) :
    ∃ η ∈ Ioo (0 : ℝ) 1, ∀ᶠ n in atTop,
      P.real {w | ¬ Clear (scale c α n) u η n (fun j ↦ s.obs j w)} ≤ ε := by
  let a (δ : ℝ) := max 0 (-u-δ)
  let b (δ : ℝ) := max 0 (-u+δ)
  have hc : Continuous (fun δ ↦ (b δ)^α - (a δ)^α) := by
    have ha : Continuous a := by unfold a; fun_prop
    have hb : Continuous b := by unfold b; fun_prop
    exact (hb.rpow_const (fun _ ↦ Or.inr h.exponent_pos.le)).sub
      (ha.rpow_const (fun _ ↦ Or.inr h.exponent_pos.le))
  have hh : (b 0)^α - (a 0)^α < ε := by simpa [a,b]
  obtain ⟨δ,hδ,hh'⟩ := (eventually_mem_nhdsWithin.and
    (((hc.tendsto 0).eventually (gt_mem_nhds hh)).filter_mono
      (show 𝓝[>] (0 : ℝ) ≤ 𝓝 0 from nhdsWithin_le_nhds))).exists
  change 0 < δ at hδ
  have hp : 0 < 2*|u|+4 := by positivity
  obtain ⟨η,hη,hη'⟩ := exists_between (lt_min (show (0 : ℝ) < 1/2 by norm_num) (div_pos hδ hp))
  obtain ⟨h1,h2⟩ := lt_min_iff.mp hη'
  have hlim := scaled_box (a := a δ) (b := b δ) h (le_max_left _ _)
    (max_le_max le_rfl (by linarith))
  refine ⟨η,⟨hη,by linarith⟩,?_⟩
  filter_upwards [hlim.eventually (gt_mem_nhds hh'),eventually_gt_atTop 0] with n hn hn'
  let r := scale c α n
  have hr : 0 < r := scale_pos h hn'
  let B := Ioc (a δ/r) (b δ/r)
  have hB (j : ℕ) : P.real (s.obs j ⁻¹' B) = ν.real B := by
    unfold Measure.real
    rw [← Measure.map_apply_of_aemeasurable (s.law j).aemeasurable
      (show MeasurableSet B from measurableSet_Ioc),(s.law j).map_eq]
  have hd : ∀ᵐ w ∂P, ∀ j, 0 < s.obs j w :=
    ae_all_iff.mpr fun j ↦ ((s.law j).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr
      h.distance_pos
  have hsub : {w | ¬ Clear r u η n (fun j ↦ s.obs j w)} ≤ᵐ[P]
      ⋃ j ∈ Finset.range n, s.obs j ⁻¹' B := by
    filter_upwards [hd] with w hw
    intro hbad
    by_contra hn
    apply hbad
    intro j hj
    refine ⟨hw j,fun v hv ↦ away (mul_pos hr (hw j)) ?_ hη h1 ((lt_div_iff₀ hp).mp h2) hv⟩
    intro hmem
    apply hn
    refine mem_iUnion₂.mpr ⟨j,Finset.mem_range.mpr hj,?_⟩
    exact ⟨(div_lt_iff₀' hr).mpr hmem.1,(le_div_iff₀' hr).mpr hmem.2⟩
  refine (Endpoint.measureReal_mono_ae' hsub).trans
    ((measureReal_biUnion_finset_le _ _).trans ?_)
  simpa only [hB,Finset.sum_const,Finset.card_range,nsmul_eq_mul] using hn.le

end Asymptotics.Edge
