module

public import Asymptotics.Families.ZipfMandelbrotMass
public import UnivariateML.Family.ZipfMandelbrotShape
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fitting both finite Zipf–Mandelbrot shapes

At a nonzero true exponent and with three or more available ranks,
the two log odds recover both shapes. Every likelihood upper set above
the value at the truth eventually fits inside any neighborhood of the
truth. A compact neighborhood then gives eventual attainment.

## Deviations

The shape restriction is the intersection of the open model domain and
a fixed closed set containing the truth, which covers coordinate holds.
The statements are pathwise. They do not assert a Gaussian limit for two
free shapes, finite-sample uniqueness, or convergence of a numerical search.
-/

@[expose] public section

open Set Filter Topology MeasureTheory UnivariateML.ZipfMandelbrot

namespace Asymptotics.ZipfMandelbrot.Exponent

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 1)
variable {r : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {v : ℝ} {s : V} (sample : IIDSample P ((model r v).law s))

def shapes : Set (ℝ × ℝ) := {θ | -1 < θ.2}

def productAt (n : ℕ) (ω : Ω) (θ : ℝ × ℝ) :=
  likelihood θ.1 θ.2 (observations sample n ω) (r + 1)

omit [IsProbabilityMeasure P] in
theorem continuous_product (n : ℕ) (ω : Ω) : ContinuousOn (productAt sample n ω) shapes := by
  intro θ hθ
  change -1 < θ.2 at hθ
  have hw (k : ℕ) :
      ContinuousAt (fun u : ℝ × ℝ ↦ weight u.1 u.2 (k + 1)) θ := by
    have hk : (1 : ℝ) ≤ ((k + 1 : ℕ) : ℝ) := by exact_mod_cast Nat.succ_pos _
    unfold weight
    fun_prop (disch := linarith)
  have hp : ContinuousAt (fun u : ℝ × ℝ ↦ partition u.1 u.2 (r + 1)) θ :=
    tendsto_finsetSum _ (fun k _ ↦ hw k)
  apply ContinuousAt.continuousWithinAt
  unfold productAt likelihood
  apply tendsto_finsetProd
  intro i _
  have he (u : ℝ × ℝ) :
      mass u.1 u.2 (r + 1) (observations sample n ω i) =
      weight u.1 u.2 ((sample.obs i ω).val + 1) / partition u.1 u.2 (r + 1) :=
    ite_eq_left ⟨Nat.succ_pos _, (sample.obs i ω).isLt⟩
  simp_rw [he]
  exact (hw _).div hp (partition_pos _ _ (Nat.succ_pos _)).ne'

/-- On one event of full measure, every sequence with likelihood
eventually at least the true value converges to the true shapes. -/
theorem recover_shapes (hr : 3 ≤ r + 1) (hv : -1 < v) (hs : s 0 ≠ 0) :
    ∀ᵐ ω ∂P, ∀ q : ℕ → ℝ × ℝ,
      (∀ᶠ n in atTop, q n ∈ shapes ∧
        productAt sample n ω (s 0, v) ≤ productAt sample n ω (q n)) →
      Tendsto q atTop (𝓝 (s 0, v)) := by
  filter_upwards [strong_mass_consistency sample] with ω h
  intro q hq
  have hm := h (fun n ↦ (q n).1) (fun n ↦ (q n).2) (hq.mono fun _ hn ↦ hn.2)
  have hrec := joint_recovery (a := fun n ↦ (q n).1) (b := fun n ↦ (q n).2)
    hr hs hv (hq.mono fun _ hn ↦ hn.1) (by
      intro j hj hj'
      cases j with
      | zero => omega
      | succ k => exact hm ⟨k, hj'⟩)
  exact hrec.1.prodMk_nhds hrec.2

theorem confine (hr : 3 ≤ r + 1) (hv : -1 < v) (hs : s 0 ≠ 0) :
    ∀ᵐ ω ∂P, ∀ U ∈ 𝓝 (s 0, v), ∀ᶠ n in atTop, ∀ q ∈ shapes,
      productAt sample n ω (s 0, v) ≤ productAt sample n ω q → q ∈ U := by
  classical
  filter_upwards [recover_shapes sample hr hv hs] with ω h
  intro U hU
  let good (n : ℕ) (q : ℝ × ℝ) :=
    q ∈ shapes ∧ productAt sample n ω (s 0, v) ≤ productAt sample n ω q
  have hpick (n : ℕ) : ∃ q, good n q ∧ (q ∈ U → ∀ u, good n u → u ∈ U) := by
    by_cases hbad : ∃ u, good n u ∧ u ∉ U
    · obtain ⟨u, hu, hout⟩ := hbad
      exact ⟨u, hu, fun he ↦ (hout he).elim⟩
    · exact ⟨(s 0, v), ⟨hv, le_rfl⟩, fun _ u hu ↦
        Classical.byContradiction fun hout ↦ hbad ⟨u, hu, hout⟩⟩
  choose q hq using hpick
  have ht := h q (Eventually.of_forall fun n ↦ (hq n).1)
  filter_upwards [ht.eventually hU] with n hn
  exact fun u hu he ↦ (hq n).2 hn u ⟨hu, he⟩

theorem eventually_attained (hr : 3 ≤ r + 1) (hv : -1 < v) (hs : s 0 ≠ 0)
    {C : Set (ℝ × ℝ)} (hc : IsClosed C) (hp : (s 0, v) ∈ C) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ q,
      FixedEndpointFit (shapes ∩ C) (observations sample n ω) (r + 1) q ∧
      GlobalFit (shapes ∩ C) (observations sample n ω) (r + 1) q := by
  have ho : IsOpen shapes := isOpen_lt continuous_const continuous_snd
  obtain ⟨δ, hδ, hd⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (ho.mem_nhds (show (s 0, v) ∈ shapes from hv))
  let K := Metric.closedBall (s 0, v) δ ∩ C
  have hk : IsCompact K := (isCompact_closedBall _ _).inter_right hc
  have hsub : K ⊆ shapes := fun _ hu ↦ hd hu.1
  have hmem : (s 0, v) ∈ K := ⟨Metric.mem_closedBall_self hδ.le, hp⟩
  filter_upwards [confine sample hr hv hs, eventual_peak sample] with ω h he
  filter_upwards [h _ (Metric.closedBall_mem_nhds _ hδ), he, eventually_gt_atTop 0]
    with n hn hpeak hpos
  obtain ⟨q, hq, hmax⟩ := hk.exists_isMaxOn ⟨_, hmem⟩ ((continuous_product sample n ω).mono hsub)
  have hfit : FixedEndpointFit (shapes ∩ C) (observations sample n ω) (r + 1) q := by
    refine ⟨⟨hsub hq, hq.2⟩, fun u hu ↦ ?_⟩
    rcases le_total (productAt sample n ω (s 0, v)) (productAt sample n ω u) with hle | hle
    · exact hmax (show u ∈ K from ⟨hn u hu.1 hle, hu.2⟩)
    · exact hle.trans (hmax hmem)
  refine ⟨q, hfit, ?_⟩
  rw [profile_iff hpos _ (observations sample n ω) (fun _ ↦ Nat.succ_pos _) _ _, hpeak]
  exact ⟨rfl, hfit⟩

end

end Asymptotics.ZipfMandelbrot.Exponent
