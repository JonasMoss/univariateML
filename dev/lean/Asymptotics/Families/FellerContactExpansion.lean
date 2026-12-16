module

public import Asymptotics.Families.FellerContactKernel
public import Asymptotics.Families.ParetoClanConditionalUnitFit
public import Asymptotics.Local.ScalarPeak

set_option linter.style.header false

/-!
# Restoring the observation at the minimum

At unit lower power, moving either scale or upper shape leaves a
continuous log likelihood at excess zero. The full contrast equals
the deleted contrast plus exactly one log density difference. The
extra term vanishes uniformly on bounded root-n intervals.

## Deviations

The expansion is pointwise at unit lower power, with the threshold
set to the minimum. The nuisance coordinate is either 2 or 3.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics
open ParetoClanEdgeScore ParetoClanMixed ParetoClanCriticalJoint
open ParetoClanConditionalUnitContrast ParetoClanConditionalUnitFit

namespace Asymptotics.FellerContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter} {i : Fin 4}

local notation "F" => EuclideanSpace ℝ (Fin 1)

def coord (i : Fin 4) : Fin 1 ↪ Fin 4 := ⟨fun _ ↦ i, fun _ _ _ ↦ Subsingleton.elim _ _⟩

noncomputable def vec (v : ℝ) : F := WithLp.toLp 2 (fun _ ↦ v)

noncomputable def trial (p : GB2.Parameter) (i : Fin 4) (n : ℕ) (z : ℝ) :=
  p i + (sqrt (n : ℝ))⁻¹ * z

theorem coord_pos (hp : p ∈ GB2.domain) (hi : i = 2 ∨ i = 3) : 0 < p i := by
  rcases hi with rfl | rfl
  · exact hp.2.2.1
  · exact hp.2.2.2

theorem norm_one (v : F) : ‖v‖ = |v 0| := by
  rw [PiLp.norm_eq_of_L2, Fin.sum_univ_one, Real.sqrt_sq (norm_nonneg _), Real.norm_eq_abs]

theorem scaled_eq (p : GB2.Parameter) (i : Fin 4) (n : ℕ) (z : ℝ) :
    scaledNuisance p (coord i) n (vec z) =
      WithLp.toLp 2 (Function.update (fun j ↦ p j) i (trial p i n z)) := by
  have hcoord (l : Fin 1) : coord i l = i := rfl
  ext j
  by_cases h : j = i
  · subst j
    simp [scaledNuisance, Held.includeCoordinates_apply, vec, hcoord, trial]
  · simp [scaledNuisance, Held.includeCoordinates_apply, vec, hcoord, h, Ne.symm h]

private theorem near_zero (hp : p ∈ GB2.domain) (hi : i = 2 ∨ i = 3)
    (hc : ContinuousOn (Function.uncurry (ell p i)) (Ici 0 ×ˢ Ioi 0))
    {M ε : ℝ} (hM : 0 < M) (hε : 0 < ε) :
    ∀ᶠ n in atTop, ∀ z : ℝ, |z| ≤ M → 0 < trial p i n z ∧
      |ell p i 0 (trial p i n z) - ell p i 0 (p i)| < ε := by
  have hpi := coord_pos hp hi
  have hcont : ContinuousOn (ell p i 0) (Ioi 0) :=
    hc.comp (f := fun t : ℝ ↦ (0, t)) (by fun_prop) (fun t ht ↦ ⟨le_rfl, ht⟩)
  have h := (hcont.continuousAt (isOpen_Ioi.mem_nhds hpi)).tendsto
  obtain ⟨r, hr, hsub⟩ := Metric.mem_nhds_iff.mp (inter_mem (isOpen_Ioi.mem_nhds hpi)
    (h (Metric.ball_mem_nhds (ell p i 0 (p i)) hε)))
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n : ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hs.eventually (eventually_gt_atTop (M / r))] with n hn
  intro z hz
  have hs' := (div_pos hM hr).trans hn
  have hd : trial p i n z ∈ Metric.ball (p i) r := by
    rw [Metric.mem_ball, Real.dist_eq, trial, add_sub_cancel_left, abs_mul,
      abs_of_pos (inv_pos.mpr hs'), ← div_eq_inv_mul, div_lt_iff₀ hs', mul_comm]
    exact hz.trans_lt ((div_lt_iff₀ hr).mp hn)
  exact ⟨(hsub hd).1, by simpa only [mem_preimage, Metric.mem_ball, Real.dist_eq] using (hsub hd).2⟩

noncomputable def total (p : GB2.Parameter) (i : Fin 4) (s : IIDSample P (distanceLaw p))
    (n : ℕ) (w : Ω) (t : ℝ) :=
  ∑ j : Fin n, ell p i (s.obs j w - Threshold.sampleMin s n w) t

omit [IsProbabilityMeasure P] in
private theorem restore (hp : p ∈ GB2.domain) (hi : i = 2 ∨ i = 3)
    (he : ∀ {y t : ℝ}, 0 < y → 0 < t →
      ell p i y t = GB2.logDensity (log y)
        (WithLp.toLp 2 (Function.update (fun j ↦ p j) i t)) - log y)
    (s : IIDSample P (distanceLaw p)) {n : ℕ} (w : Ω) (j : Fin n)
    (hj : s.obs j w = Threshold.sampleMin s n w)
    (hu : ∀ l : Fin n, l ≠ j → Threshold.sampleMin s n w < s.obs l w)
    (z : ℝ) (hz : 0 < trial p i n z) :
    total p i s n w (trial p i n z) - total p i s n w (p i) =
      conditionalContrast p (coord i) s n w (vec z) +
        (ell p i 0 (trial p i n z) - ell p i 0 (p i)) := by
  let m := Threshold.sampleMin s n w
  let b := scaledNuisance p (coord i) n (vec z)
  have ht : WithLp.toLp 2 (Function.update (fun j ↦ p j) i (p i)) = p := by
    ext l
    by_cases h : l = i <;> simp [h]
  have hsum : (∑ l ∈ Finset.univ.erase j,
      (ell p i (s.obs l w - m) (trial p i n z) - ell p i (s.obs l w - m) (p i))) =
      ∑ l ∈ Finset.univ.erase j, kernel p b (s.obs l w - m) := by
    apply Finset.sum_congr rfl
    intro l hl
    have hy : 0 < s.obs l w - m := sub_pos.mpr (hu l (Finset.mem_erase.mp hl).1)
    rw [he hy hz, he hy (coord_pos hp hi), ht, sub_sub_sub_cancel_right]
    unfold b kernel
    rw [scaled_eq]
  unfold total conditionalContrast
  dsimp only
  rw [← Finset.sum_sub_distrib, ← Finset.sum_erase_add _ _ (Finset.mem_univ j),
    ← Finset.sum_erase_add _ (fun l : Fin n ↦ kernel p b (s.obs l w - m)) (Finset.mem_univ j)]
  change (∑ l ∈ Finset.univ.erase j,
      (ell p i (s.obs l w - m) (trial p i n z) - ell p i (s.obs l w - m) (p i))) + _ = _
  rw [hsum]
  simp only [m, hj, sub_self, log_zero, kernel, b, add_sub_cancel_right]

/-- The full log likelihood at the minimum has the same local quadratic
approximation as the deleted likelihood for both free coordinates. -/
theorem full_quadratic (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1)
    (hi : i = 2 ∨ i = 3)
    (s : IIDSample P (distanceLaw p)) {M ε : ℝ} (hM : 0 < M) (hε : 0 < ε) :
    ∀ᶠ nw in Face.highProbability P, ∀ z : ℝ, |z| ≤ M →
      let n := nw.1
      let w := nw.2
      0 < trial p i n z ∧
      |total p i s n w (trial p i n z) - total p i s n w (p i) -
        quadratic p (coord i) s n w (vec z)| < ε := by
  have hgood : ∀ᶠ nw in Face.highProbability P, ∃ j : Fin nw.1,
      s.obs j nw.2 = Threshold.sampleMin s nw.1 nw.2 ∧
      (∀ l : Fin nw.1, 0 < s.obs l nw.2) ∧
      (∀ l : Fin nw.1, l ≠ j → Threshold.sampleMin s nw.1 nw.2 < s.obs l nw.2) := by
    rw [Face.highProbability_iff]
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    exact (ae_iff.mp (sample_good hp s hn)).symm
  have hq : ∀ᶠ nw in Face.highProbability P, ¬ ∃ v : F, ‖v‖ ≤ M ∧ ε / 2 ≤
      |conditionalContrast p (coord i) s nw.1 nw.2 v - quadratic p (coord i) s nw.1 nw.2 v| := by
    rw [Face.highProbability_iff]
    simpa only [not_not] using uniform_quadratic hp ha.le (coord i) s M _ hM (half_pos hε)
  filter_upwards [hgood, hq,
      Face.highProbability_atTop P (near_zero hp hi (ell_continuous hp hi) hM (half_pos hε))]
    with nw hgood' hq' hzero
  obtain ⟨n, w⟩ := nw
  obtain ⟨j, hj, _, hu⟩ := hgood'
  intro z hz n' w'
  obtain ⟨ht, hsmall⟩ := hzero z hz
  refine ⟨ht, ?_⟩
  have hnorm : ‖vec z‖ ≤ M := by rw [norm_one]; exact hz
  have hbound : |conditionalContrast p (coord i) s n w (vec z) -
      quadratic p (coord i) s n w (vec z)| < ε / 2 :=
    lt_of_not_ge fun h ↦ hq' ⟨vec z, hnorm, h⟩
  change |total p i s n w (trial p i n z) - total p i s n w (p i) -
    quadratic p (coord i) s n w (vec z)| < ε
  rw [restore hp hi (ell_log hp ha hi) s w j hj hu z ht, add_sub_right_comm]
  exact (abs_add_le _ _).trans_lt ((add_lt_add hbound hsmall).trans_eq (add_halves ε))

end Asymptotics.FellerContact

end
