module

public import Asymptotics.Families.ParetoClanMovingConsistency
import all Asymptotics.Families.LocalRootDensityRatio
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-!
# Compact consistency for superunit Pareto thresholds

The physical density is continuous through the moving support boundary once
the lower exponent exceeds one. On compact sets of thresholds the right
tail supplies a shared integrable envelope. Distinct support endpoints give
identification. The compact density-ratio argument therefore applies even
when the threshold score has infinite variance.

## Deviations

All coordinates except the threshold are held at truth. This step assumes
a compact fitting set and an integrable true log density. The latter is
proved by `ParetoThresholdGlobal.truth_log_integrable` in the exterior
comparison. The estimator may have vanishing total log likelihood error.
-/

public section

open Set Filter Topology MeasureTheory Real

namespace Asymptotics.ParetoThresholdGlobal

open ParetoClanMoving

variable {p : GB2.Parameter}

theorem joint_continuous (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) :
    Continuous (fun z : ℝ × ℝ ↦ D z.1 (z.2, p)) := by
  have hγ := hp.1
  have hs := hp.2.2.2
  have hz : 1 < p 1 * p 0 := by rwa [mul_comm]
  simp only [D, density_eq hs hγ hz]
  have H : Continuous (fun z : ℝ × ℝ ↦ max (z.1 - z.2) 0) :=
    (continuous_fst.sub continuous_snd).max continuous_const
  apply Continuous.div
  · exact continuous_const.mul (H.rpow_const (fun _ ↦ Or.inr (sub_nonneg.mpr hz.le)))
  · apply (continuous_const.add (continuous_const.mul
      (H.rpow_const (fun _ ↦ Or.inr hγ.le)))).rpow_const
    intro z
    apply Or.inl
    change 1 + p 3 ^ (-p 0) * (max (z.1 - z.2) 0) ^ (p 0) ≠ 0
    exact (show 0 < 1 + p 3 ^ (-p 0) * (max (z.1 - z.2) 0) ^ (p 0) by positivity).ne'
  · intro z
    exact (Real.rpow_pos_of_pos (by positivity) _).ne'

theorem threshold_identifiable (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {t u : ℝ} (he : (fun x ↦ D x (t, p)) =ᵐ[volume] fun x ↦ D x (u, p)) : t = u := by
  have hc (y : ℝ) : Continuous (fun x ↦ D x (y, p)) :=
    (joint_continuous hp ha).comp (continuous_id.prodMk continuous_const)
  have h := Measure.eq_of_ae_eq he (hc t) (hc u)
  rcases lt_trichotomy t u with htu | htu | htu
  · have hu := congrFun h u
    simp only [D, density, ite_eq_left htu, lt_self_iff_false, ite_false] at hu
    exact ((exp_pos _).ne' hu).elim
  · exact htu
  · have ht := congrFun h t
    simp only [D, density, ite_eq_left htu, lt_self_iff_false, ite_false] at ht
    exact ((exp_pos _).ne' ht.symm).elim

/-- A fixed integrated tail bound and continuity give a common envelope
for all threshold translates on a compact set. -/
theorem compact_envelope (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {K : Set ℝ} (hK : IsCompact K) :
    ∃ G : ℝ → ℝ, Measurable G ∧ (∀ x, 0 ≤ G x) ∧ Integrable G ∧
      ∀ x u, u ∈ K → D x (u, p) ≤ G x := by
  obtain ⟨M, hM⟩ := hK.exists_bound_of_continuousOn continuous_id.continuousOn
  let B := 2 * |M| + 1
  have hB : 0 < B := by unfold B; positivity
  obtain ⟨C, hC⟩ := (isCompact_Icc (a := -B) (b := B) |>.prod hK).exists_bound_of_continuousOn
    (joint_continuous hp ha).continuousOn
  let d := -p 2 * p 0 - 1
  have hd : d < -1 := by
    unfold d
    linarith [mul_pos hp.2.2.1 hp.1]
  let A := exp (log (p 0) - UnivariateML.Beta.logBeta (p 1, p 2) + p 2 * p 0 * log (p 3))
  let T (x : ℝ) := A * (1 / 2 : ℝ) ^ d * x ^ d
  have hA : 0 ≤ A := (exp_pos _).le
  have hT : IntegrableOn T (Ioi B) :=
    (integrableOn_Ioi_rpow_of_lt hd hB).const_mul _
  let G := (Icc (-B) B).indicator (fun _ ↦ |C|) + (Ioi B).indicator T
  have hG (x : ℝ) : 0 ≤ G x := by
    apply add_nonneg (indicator_nonneg (fun _ _ ↦ abs_nonneg C) _)
    apply indicator_nonneg _ x
    intro y hy
    have hy' : 0 < y := hB.trans hy
    unfold T
    positivity
  refine ⟨G, ?_, hG, ?_, ?_⟩
  · have hm : Measurable T := by unfold T; fun_prop
    exact (measurable_const.indicator measurableSet_Icc).add (hm.indicator measurableSet_Ioi)
  · exact ((integrableOn_const measure_Icc_lt_top.ne).integrable_indicator
      measurableSet_Icc).add (hT.integrable_indicator measurableSet_Ioi)
  intro x u hu
  have hu' : |u| ≤ |M| := (show |u| ≤ M by simpa using hM u hu).trans (le_abs_self M)
  obtain ⟨hlu, hru⟩ := abs_le.mp hu'
  by_cases hx : u < x
  · by_cases hxB : x ≤ B
    · have hxm : -B ≤ x := by dsimp [B]; linarith [abs_nonneg M]
      have h := hC (x, u) ⟨⟨hxm, hxB⟩, hu⟩
      have hGx : G x = |C| := by
        simp [G, Set.indicator_of_mem (show x ∈ Icc (-B) B from ⟨hxm, hxB⟩),
          Set.indicator_of_notMem (show x ∉ Ioi B from not_lt.mpr hxB)]
      rw [hGx]
      exact (le_abs_self _).trans
        ((show |D x (u, p)| ≤ C by simpa using h).trans (le_abs_self C))
    · have hBx : B < x := lt_of_not_ge hxB
      have hx0 := hB.trans hBx
      have hGx : G x = T x := by
        simp [G, Set.indicator_of_notMem (show x ∉ Icc (-B) B from fun h ↦ hxB h.2),
          Set.indicator_of_mem (show x ∈ Ioi B from hBx)]
      rw [hGx]
      have hhalf : 1 / 2 * x ≤ x - u := by dsimp [B] at hBx; linarith
      calc
        _ ≤ A * (x - u) ^ d := density_tail_bound hx hp.2.1 hp.2.2.1
        _ ≤ A * (1 / 2 * x) ^ d := mul_le_mul_of_nonneg_left
          (Real.rpow_le_rpow_of_nonpos (by positivity) hhalf (by linarith)) hA
        _ = T x := by unfold T; rw [Real.mul_rpow (by norm_num) hx0.le, mul_assoc]
  · simp only [D, density, ite_eq_right hx]
    exact hG x

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Simultaneous exclusion of a compact annulus, independently of the
choice of maximizer. -/
theorem compact_exclusion (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {K : Set ℝ} (hK : IsCompact K) {t : ℝ} (ht : t ∈ K)
    (hi : Integrable (fun x ↦ log (D x (t, p))) (law t (p 3) (p 0) (p 1) (p 2)))
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (extendedMeanGap s (fun x ↦ log (D x (t, p)))
      (sliceLog (fun u ↦ (u, p)))) (K ∩ {u | ε ≤ dist u t}) δ := by
  have hm' (u : ℝ) : Measurable (fun x ↦ D x (u, p)) := density_measurable _ _ _ _ _
  have hA : IsCompact (K ∩ {u | ε ≤ dist u t}) :=
    hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hnot : t ∉ K ∩ {u | ε ≤ dist u t} := by simp [hε]
  let : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal (D x (t, p)))) :=
    law_probability t hp.1 hp.2.1 hp.2.2.1
  obtain ⟨G, hGm, hGn, hGi, hG⟩ := compact_envelope hp ha hK
  exact LocalRootExtended.compact_excludes_of_density
    (f := fun x u ↦ D x (u, p)) s hA inter_subset_left ht hnot (fun u _ ↦ hm' u)
    (fun u _ x ↦ density_nonneg _ _ _ _ _ _)
    (fun u _ ↦ density_integrable _ hp.1 hp.2.1 hp.2.2.1)
    (fun x ↦ ((joint_continuous hp ha).comp (continuous_const.prodMk continuous_id)).continuousOn)
    hi hGm hGn hGi hG
    (fun u _ hne hEq ↦ hne (threshold_identifiable hp ha hEq).symm)

/-- Compact near-maximizers are consistent, including at the critical
exponent and throughout the fractional range. -/
theorem compact_consistent (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {K : Set ℝ} (hK : IsCompact K) {t : ℝ} (ht : t ∈ K)
    (hi : Integrable (fun x ↦ log (D x (t, p))) (law t (p 3) (p 0) (p 1) (p 2)))
    (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2))) (m : EstimatorSequence Ω ℝ)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0 ≤ slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s (sliceLog (fun u ↦ (u, p))) K m slack) :
    Consistent P m.estimate t := by
  have hm' (u : ℝ) : Measurable (fun x ↦ D x (u, p)) := density_measurable _ _ _ _ _
  have hpos : ∀ᵐ x ∂(law t (p 3) (p 0) (p 1) (p 2)), 0 < D x (t, p) := by
    apply (ae_withDensity_iff (hm' t).ennreal_ofReal).mpr
    exact ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h
  have he : ∀ᵐ x ∂(law t (p 3) (p 0) (p 1) (p 2)),
      sliceLog (fun u ↦ (u, p)) x t = (log (D x (t, p)) : EReal) := by
    filter_upwards [hpos] with x hx
    simp [sliceLog, LocalRootExtended.densityLog, hx]
  apply LocalRootExtended.consistent_of_exclusion s ht he ?_ m slack hs0 hs hm
  exact compact_exclusion hp ha hK ht hi s

end Asymptotics.ParetoThresholdGlobal
end
